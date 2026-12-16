{-# LANGUAGE OverloadedStrings #-}
module Observation
  ( Observation(..), readObservation, writeObservation, distinctState, readPolicyDigest
  ) where

import Control.Exception (IOException, bracketOnError, try)
import Control.Monad (unless, when)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Time (Day, UTCTime(..), defaultTimeLocale, diffUTCTime, formatTime, parseTimeM)
import CurationRank
import GitHubEvidence (asObject, number, value)
import PublicArtifact (digestBytes, validateManifest)
import System.Directory (canonicalizePath, doesDirectoryExist, doesPathExist, pathIsSymbolicLink, removeFile, renameFile)
import System.FilePath ((</>), isRelative, makeRelative, splitDirectories, takeDirectory, takeFileName)
import System.IO (IOMode(ReadMode), withBinaryFile, openBinaryTempFile, hClose)
import qualified Text.JSON as J

data Observation = Observation
  { policyDigest :: T.Text, observedAt :: UTCTime, selection :: Selection
  , managedFiles :: M.Map FilePath T.Text } deriving (Eq,Show)

readBounded :: Int -> FilePath -> IO B.ByteString
readBounded maximumBytes path = withBinaryFile path ReadMode $ \handle -> do
  bytes <- B.hGet handle (maximumBytes+1)
  when (B.length bytes > maximumBytes) (ioError (userError "state or policy input too large"))
  pure bytes

readPolicyDigest :: FilePath -> IO T.Text
readPolicyDigest p = digestBytes <$> readBounded 262144 p

readObservation :: FilePath -> T.Text -> UTCTime -> IO (Maybe Observation)
readObservation p bind now = do
  opened <- try $ do
    bad <- pathIsSymbolicLink p
    when bad (ioError (userError "observation cannot be a symlink"))
    raw <- readBounded 262144 p
    let parsed = either (const Nothing) Just (T.decodeUtf8' raw)
    pure (parsed >>= parseObservation bind now)
  pure (either (const Nothing) id (opened :: Either IOException (Maybe Observation)))

parseObservation :: T.Text -> UTCTime -> T.Text -> Maybe Observation
parseObservation bind now raw = do
  let object v = either (const Nothing) Just (asObject v)
  obj <- case J.decodeStrict (T.unpack raw) of J.Ok v -> object v; J.Error _ -> Nothing
  let integer o k = number (M.lookup k o)
      string o k = T.unpack <$> value (M.lookup k o)
      field o k = M.lookup k o >>= object
  schema <- integer obj "schema"
  digest <- value (M.lookup "policy_sha256" obj)
  stamp <- string obj "as_of" >>= parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ"
  unless (schema == 2 && digest == bind && stamp <= now && diffUTCTime now stamp <= 7*86400) Nothing
  settle <- field obj "selection"
  chosen <- case M.lookup "selected" settle of
    Just (J.JSArray xs) -> traverse (number . Just) xs
    _ -> Nothing
  day <- string settle "date" >>= parseTimeM False defaultTimeLocale "%Y-%m-%d"
  unless (day == utctDay stamp && length chosen <= 2 && length chosen == S.size (S.fromList chosen) && all (>0) chosen) Nothing
  waiting <- case M.lookup "challenge" settle of
    Just J.JSNull -> Just Nothing
    Just node -> do
      t <- object node
      next <- integer t "challenger"
      lastOne <- integer t "incumbent"
      count <- integer t "count"
      unless (next > 0 && lastOne `elem` chosen && next `notElem` chosen && count > 0 && count < 1000) Nothing
      pure (Just (Challenge next lastOne (fromInteger count)))
    _ -> Nothing
  filesObject <- field obj "files"
  files <- traverse (value . Just) filesObject
  unless (validateManifest files) Nothing
  pure (Observation digest stamp (Selection chosen waiting (Just day)) files)

writeObservation :: FilePath -> Observation -> IO ()
writeObservation path record = do
  let parent = takeDirectory path
      picked = selection record
      timestamp = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" (observedAt record)
      day = maybe (utctDay (observedAt record)) id (observationDay picked) :: Day
      waiting = case challenge picked of
        Nothing -> J.JSNull
        Just a -> J.makeObj [("challenger",J.showJSON (challenger a)),("incumbent",J.showJSON (incumbent a)),
          ("count",J.showJSON (challengeCount a))]
      frame = J.makeObj [("schema",J.showJSON (2::Int)),("policy_sha256",J.showJSON (T.unpack (policyDigest record))),
        ("as_of",J.showJSON timestamp),("files",J.makeObj [(name,J.showJSON (T.unpack digest))|(name,digest)<-M.toAscList (managedFiles record)]),
        ("selection",J.makeObj [("selected",J.showJSON (selected picked)),("date",J.showJSON (show day)),("challenge",waiting)])]
      bytes = T.encodeUtf8 (T.pack (J.encode frame))
  unless (validateManifest (managedFiles record) && B.length bytes <= 262144 && isJust (observationDay picked))
    (ioError (userError "invalid native observation"))
  bracketOnError (openBinaryTempFile parent ".ox0-observation") (\(staged,h) -> hClose h >> removeFile staged) $ \(staged,h) -> do
    B.hPut h bytes
    hClose h
    renameFile staged path

distinctState :: FilePath -> FilePath -> IO FilePath
distinctState destination state = do
  stage <- canonicalizePath destination
  stateParent <- canonicalizePath (takeDirectory state)
  let entry = stateParent </> takeFileName state
  existing <- doesPathExist entry
  symlinkCheck <- try (pathIsSymbolicLink entry)
  let symlink = either (const False) id (symlinkCheck :: Either IOException Bool)
  directory <- doesDirectoryExist entry
  actual <- if existing then canonicalizePath entry else pure entry
  unless (takeFileName state `notElem` ["",".",".."] && not directory && not symlink &&
    not (overlap stage entry || overlap stage actual)) (ioError (userError "invalid or overlapping state destination"))
  pure entry
  where
    overlap a b = a == b || parentOf a b || parentOf b a
    parentOf a b = let p=makeRelative a b
                   in isRelative p && case splitDirectories p of ("..":_) -> False; _ -> True
