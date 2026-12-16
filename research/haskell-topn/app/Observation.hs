{-# LANGUAGE OverloadedStrings #-}
module Observation
  ( Observation(..), readObservation, writeObservation, withPreparedObservation, prepareObservation, distinctState
  ) where

import Control.Exception (IOException, bracket, bracketOnError, try)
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
import PublicArtifact (Card(..), Presentation(..), Render(..), validateManifest)
import WireJson (decodeWire)
import SiteContract (regularPublicFile)
import System.IO.Error (catchIOError)
import System.Directory (canonicalizePath, doesDirectoryExist, doesPathExist, pathIsSymbolicLink, removeFile, renameFile)
import System.FilePath ((</>), isRelative, makeRelative, splitDirectories, takeDirectory, takeFileName)
import System.IO (IOMode(ReadMode), withBinaryFile, openBinaryTempFile, hClose)
import qualified Text.JSON as J

data Observation = Observation
  { policyDigest :: T.Text, observedAt :: UTCTime, selection :: Selection
  , managedFiles :: M.Map FilePath T.Text, previousCards :: Maybe Render } deriving (Eq,Show)

readBounded :: Int -> FilePath -> IO B.ByteString
readBounded maximumBytes path = withBinaryFile path ReadMode $ \handle -> do
  bytes <- B.hGet handle (maximumBytes+1)
  when (B.length bytes > maximumBytes) (ioError (userError "state or policy input too large"))
  pure bytes

readObservation :: FilePath -> T.Text -> UTCTime -> IO (Maybe Observation)
readObservation p bind now = do
  opened <- try $ do
    regular <- regularPublicFile p
    unless regular (ioError (userError "observation must be a regular file"))
    raw <- readBounded 262144 p
    let parsed = either (const Nothing) Just (T.decodeUtf8' raw)
    pure (parsed >>= parseObservation bind now)
  pure (either (const Nothing) id (opened :: Either IOException (Maybe Observation)))

parseObservation :: T.Text -> UTCTime -> T.Text -> Maybe Observation
parseObservation bind now raw = do
  let object v = either (const Nothing) Just (asObject v)
  obj <- case decodeWire (T.unpack raw) of J.Ok v -> object v; J.Error _ -> Nothing
  let integer o k = number (M.lookup k o)
      string o k = T.unpack <$> value (M.lookup k o)
      field o k = M.lookup k o >>= object
  schema <- integer obj "schema"
  digest <- value (M.lookup "policy_sha256" obj)
  stamp <- string obj "as_of" >>= parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ"
  unless (schema `elem` [2,3] && digest == bind && stamp <= now && diffUTCTime now stamp <= 7*86400) Nothing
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
      unless (next > 0 && lastOne `elem` chosen && next `notElem` chosen && count > 0 && count < fromIntegral confirmationDayLimit) Nothing
      pure (Just (Challenge next lastOne (fromInteger count)))
    _ -> Nothing
  filesObject <- field obj "files"
  files <- traverse (value . Just) filesObject
  unless (validateManifest files) Nothing
  snapshot <- if schema == 2 then pure Nothing else
    case M.lookup "cards" obj of
      Just J.JSNull -> pure Nothing
      Just v -> Just <$> parseCards v
      _ -> Nothing
  pure (Observation digest stamp (Selection chosen waiting (Just day)) files snapshot)

parseCards :: J.JSValue -> Maybe Render
parseCards v = do
  obj <- either (const Nothing) Just (asObject v)
  unless (M.keysSet obj == S.fromList ["focus","featured","latest","notable"]) Nothing
  focus <- rows obj "focus" 2
  featured <- rows obj "featured" 4
  latest <- rows obj "latest" 3
  notable <- rows obj "notable" 4
  pure (Render focus featured latest notable S.empty [])
  where
    rows obj key n = case M.lookup key obj of
      Just (J.JSArray entries) | length entries <= n -> do
        parsed <- traverse card entries
        unless (S.size (S.fromList (map target parsed)) == length parsed) Nothing
        pure parsed
      _ -> Nothing
    card row = do
      obj <- either (const Nothing) Just (asObject row)
      unless (M.keysSet obj == S.fromList ["caption","detail","label","target","presentation"]) Nothing
      let text key = value (M.lookup key obj)
      Card <$> text "caption" <*> text "detail" <*> text "label" <*> text "target" <*> (M.lookup "presentation" obj >>= parsePresentation)

encodeCards :: Render -> J.JSValue
encodeCards rows = J.makeObj [(k, J.JSArray (map card xs)) | (k,xs) <-
  [("focus",focusCards rows),("featured",featureCards rows),("latest",latestCards rows),("notable",notableCards rows)]]
  where
    card x = J.makeObj (("presentation",encodePresentation (presentation x)) :
      [(k,J.showJSON (T.unpack t)) | (k,t)<-
       [("caption",caption x),("detail",detail x),("label",label x),("target",target x)]])

encodePresentation :: Presentation -> J.JSValue
encodePresentation display = case display of
  Basic -> J.JSNull
  FocusCounts n d -> J.JSArray [J.showJSON n,J.showJSON d]
  DistributionChannels xs -> J.makeObj [("channels",J.showJSON (map T.unpack xs))]
  ArticleDetails article -> J.makeObj [("article",J.showJSON (T.unpack article))]
  ContributionDetails day fix -> J.makeObj [("date",J.showJSON (T.unpack day)),
    ("fix",maybe J.JSNull (J.showJSON . T.unpack) fix)]

parsePresentation :: J.JSValue -> Maybe Presentation
parsePresentation J.JSNull = Just Basic
parsePresentation (J.JSArray [n,d]) = do
  a <- number (Just n)
  b <- number (Just d)
  unless (a > 0 && a <= 1000000 && b > 0 && b <= a) Nothing
  pure (FocusCounts (fromInteger a) (fromInteger b))
parsePresentation v = do
  obj <- either (const Nothing) Just (asObject v)
  case M.toAscList obj of
    [("channels",J.JSArray xs)] -> DistributionChannels <$> traverse (value . Just) xs
    [("article",details)] -> ArticleDetails <$> value (Just details)
    [("date",day),("fix",fix)] -> ContributionDetails <$> value (Just day) <*>
      (if fix == J.JSNull then pure Nothing else Just <$> value (Just fix))
    _ -> Nothing

writeObservation :: FilePath -> Observation -> IO ()
writeObservation path record = withPreparedObservation path record id

withPreparedObservation :: FilePath -> Observation -> (IO () -> IO a) -> IO a
withPreparedObservation path record publish =
  bracket (prepareObservation path record) snd (publish . fst)

prepareObservation :: FilePath -> Observation -> IO (IO (), IO ())
prepareObservation path record = do
  let parent = takeDirectory path
      picked = selection record
      timestamp = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" (observedAt record)
      day = maybe (utctDay (observedAt record)) id (observationDay picked) :: Day
      waiting = case challenge picked of
        Nothing -> J.JSNull
        Just a -> J.makeObj [("challenger",J.showJSON (challenger a)),("incumbent",J.showJSON (incumbent a)),
          ("count",J.showJSON (challengeCount a))]
      frame = J.makeObj [("schema",J.showJSON (3::Int)),("cards",maybe J.JSNull encodeCards (previousCards record)),("policy_sha256",J.showJSON (T.unpack (policyDigest record))),
        ("as_of",J.showJSON timestamp),("files",J.makeObj [(name,J.showJSON (T.unpack digest))|(name,digest)<-M.toAscList (managedFiles record)]),
        ("selection",J.makeObj [("selected",J.showJSON (selected picked)),("date",J.showJSON (show day)),("challenge",waiting)])]
      bytes = T.encodeUtf8 (T.pack (J.encode frame))
  unless (validateManifest (managedFiles record) && B.length bytes <= 262144 && isJust (observationDay picked) && maybe True (\r -> S.null (unavailable r) && null (partialPublications r)) (previousCards record))
    (ioError (userError "invalid native observation"))
  bracketOnError (openBinaryTempFile parent ".ox0-observation") clean $ \pending@(staged,h) -> do
    B.hPut h bytes
    hClose h
    pure (renameFile staged path, clean pending)
  where
    clean (staged,h) = do
      catchIOError (hClose h) (const (pure ()))
      catchIOError (removeFile staged) (const (pure ()))

distinctState :: FilePath -> FilePath -> FilePath -> IO FilePath
distinctState root destination state = do
  inputs <- canonicalizePath root
  stage <- canonicalizePath destination
  stateParent <- canonicalizePath (takeDirectory state)
  let entry = stateParent </> takeFileName state
  existing <- doesPathExist entry
  symlinkCheck <- try (pathIsSymbolicLink entry)
  let symlink = either (const False) id (symlinkCheck :: Either IOException Bool)
  directory <- doesDirectoryExist entry
  actual <- if existing then canonicalizePath entry else pure entry
  unless (takeFileName state `notElem` ["",".",".."] && not directory && not symlink &&
    not (overlap stage entry || overlap stage actual || overlap inputs entry || overlap inputs actual)) (ioError (userError "invalid or overlapping state destination"))
  pure entry
  where
    overlap a b = a == b || parentOf a b || parentOf b a
    parentOf a b = let p=makeRelative a b
                   in isRelative p && case splitDirectories p of ("..":_) -> False; _ -> True
