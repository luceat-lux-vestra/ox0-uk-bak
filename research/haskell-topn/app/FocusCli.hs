{-# LANGUAGE OverloadedStrings #-}
module FocusCli (focusDiagnostic, featuredDiagnostic, readPolicy, readBoundPolicy, focusObservation) where

import Control.Monad.Trans.Except (ExceptT(..))
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Time (UTCTime, getCurrentTime, utctDay)
import System.Exit (die)
import System.IO (IOMode(ReadMode),withBinaryFile)
import qualified Text.JSON as J
import WireJson (decodeWire)
import CurationRank
import FocusSource
import qualified GitHubEvidence as GitHub
import PolicyRegex (withPattern)
import qualified FeaturedSource as Featured
import Publications (fetchMarketplace)
import PublicArtifact (digestBytes)
import SiteContract (regularPublicFile)

readPolicy :: FilePath -> IO J.JSValue
readPolicy path = snd <$> readBoundPolicy path

readBoundPolicy :: FilePath -> IO (T.Text, J.JSValue)
readBoundPolicy path = do
  regular <- regularPublicFile path
  if regular then pure () else die "policy must be a regular file"
  raw <- withBinaryFile path ReadMode (\h -> B.hGet h 262145)
  if B.length raw > 262144 then die "policy exceeds 256 KiB" else pure ()
  str <- either (const (die "policy not UTF-8")) (pure . T.unpack) (T.decodeUtf8' raw)
  case decodeWire str of
    J.Ok x -> pure (digestBytes raw,x)
    J.Error _ -> die "invalid JSON policy"

focusDiagnostic :: FilePath -> IO ()
focusDiagnostic path = do
  policy <- readPolicy path
  now <- getCurrentTime
  client <- GitHub.publicClient
  (focus,projects,snapshot) <- focusObservation client policy now >>= either (die . show) pure
  let ids = M.fromList [(projectId x,projectFamily x)|x<-projects]
  ordered <- either die pure (focusRank focus ids (eligible snapshot) (observed snapshot) now)
  selection <- either die pure (focusSelect focus ordered (utctDay now) Nothing)
  let result = J.makeObj
        [("eligible_families",J.showJSON (S.toAscList (eligible snapshot)))
        ,("evidence_rows",J.showJSON (length (observed snapshot)))
        ,("selected",J.showJSON (selected selection))
        ,("ranked",J.JSArray [J.makeObj [("family",J.showJSON (focusFamily x)),
          ("completed",J.showJSON (completedCount x)),("score",J.showJSON (focusScore x))] | x<-ordered])]
  putStrLn (J.encode result)

focusObservation :: GitHub.Client -> J.JSValue -> UTCTime -> IO (Either GitHub.Failure (FocusPolicy,[Project],Snapshot))
focusObservation client policy now = case decodeFocusPolicy policy of
 Left e -> pure (Left e)
 Right (owner,focus,projects,patterns) -> do
  let run n use = case M.lookup n patterns of
        Nothing -> pure (Left (GitHub.SourceFailure "missing classification rule"))
        Just p -> withPattern p (use . (\match text -> ExceptT (fmap (either (Left . GitHub.SourceFailure) Right) (match text))))
          >>= either (pure . Left . GitHub.SourceFailure) pure
  evaluated <- run "noise_title" $ \noise ->
    run "proof_title" $ \proof ->
    run "proof_noise_title" $ \noiseProof ->
    run "product_path" $ \productRule ->
    run "proof_path" $ \testPath ->
    run "excluded_path" $ \excluded ->
    run "support_path" $ \support ->
      collectFocus client (Rules noise proof noiseProof productRule testPath excluded support) owner focus projects now
  pure (fmap (\x -> (focus,projects,x)) evaluated)

featuredDiagnostic :: FilePath -> IO ()
featuredDiagnostic path = do
  policy <- readPolicy path
  (owner,portfolio,page,marketBytes,projects) <- either (die . show) pure (Featured.decodeFeaturedPolicy policy)
  now <- getCurrentTime
  client <- GitHub.publicClient
  rows <- Featured.collectFeatured client (fetchMarketplace marketBytes) portfolio page marketBytes owner projects S.empty now >>= either (die . show) pure
  putStrLn (J.encode (J.JSArray [J.makeObj [("id",J.showJSON (Featured.featuredId (Featured.project r))),
    ("score",J.showJSON (Featured.portfolioScore r)),("name",J.showJSON (T.unpack (Featured.displayName (Featured.project r))))] | r<-rows]))
