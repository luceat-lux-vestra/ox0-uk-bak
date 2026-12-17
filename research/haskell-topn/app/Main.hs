{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (unless, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as Bytes
import Data.Char (isControl, isSpace)
import qualified Data.Set as Set
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Ratio (denominator, numerator)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (UTCTime, defaultTimeLocale, parseTimeM)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (IOMode (ReadMode), withBinaryFile)
import qualified Text.JSON as JSON
import qualified Publications as Live
import SiteContract (validateAndStage,readUtf8Template)
import FocusCli (focusDiagnostic, featuredDiagnostic)
import Pipeline (candidate, candidateWithState, refreshPages)
import PublicVerify (verifyFile)
import Text.Read (readMaybe)
import qualified GitHubEvidence as GitHub
import TopN (Candidate (..), topN)

data Feed = Feed Integer [Article]
data Article = Article
  { ident :: Integer
  , published :: Text
  , sortAt :: Maybe Text
  , source :: Text
  , url :: Text
  , title :: Text
  }

parseFeed :: JSON.JSValue -> Either String Feed
parseFeed value = do
  fields <- object value
  n <- field "limit" fields >>= integer
  rows <- field "articles" fields >>= array
  Feed n <$> traverse parseArticle rows

parseArticle :: JSON.JSValue -> Either String Article
parseArticle value = do
  fields <- object value
  let required name = field name fields >>= string
  sortKey <- case Map.lookup "sort_at" fields of
    Nothing -> Right Nothing
    Just JSON.JSNull -> Right Nothing
    Just timestampValue -> Just <$> string timestampValue
  Article <$> (field "id" fields >>= integer) <*> required "published" <*> pure sortKey
          <*> required "source" <*> required "url" <*> required "title"

object :: JSON.JSValue -> Either String (Map.Map String JSON.JSValue)
object (JSON.JSObject raw) =
  let pairs = JSON.fromJSObject raw
      values = Map.fromList pairs
  in if length pairs == Map.size values then Right values else Left "duplicate JSON field"
object _ = Left "expected JSON object"

field :: String -> Map.Map String JSON.JSValue -> Either String JSON.JSValue
field key = maybe (Left ("missing field: " <> key)) Right . Map.lookup key

array :: JSON.JSValue -> Either String [JSON.JSValue]
array (JSON.JSArray values) = Right values
array _ = Left "expected JSON array"

integer :: JSON.JSValue -> Either String Integer
integer (JSON.JSRational _ value) | denominator value == 1 = Right (numerator value)
integer _ = Left "expected JSON integer"

string :: JSON.JSValue -> Either String Text
string (JSON.JSString value) = Right (Text.pack (JSON.fromJSString value))
string _ = Left "expected JSON string"

feedFromBytes :: Bytes.ByteString -> Either String Feed
feedFromBytes raw = do
  utf8 <- either (const (Left "fixture is not valid UTF-8")) Right (Text.decodeUtf8' (Bytes.toStrict raw))
  case JSON.decodeStrict (Text.unpack utf8) of
    JSON.Error reason -> Left ("invalid JSON: " <> reason)
    JSON.Ok value -> parseFeed value

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["ids", input] -> do
      articles <- load input
      putStrLn (JSON.encode (map ident articles))
    ["preview", input, template] -> do
      articles <- load input
      shell <- readUtf8Template template
      either die (B.putStr . Text.encodeUtf8) (renderPreview shell articles)
    ["live-preview", template] -> do
      updates <- Live.previewUpdates
      when (null updates) (die "no live source supplied admissible evidence")
      shell <- readUtf8Template template
      either die (B.putStr . Text.encodeUtf8) (renderUpdates shell [(Live.label (Live.origin item), Live.articleUrl item, Live.headline item) | item <- updates])
    ["candidate", root, destination] -> candidate root destination
    ["candidate", root, destination, "--state", state] -> candidateWithState root destination (Just state)
    ["refresh-pages", root, destination, state] -> refreshPages root destination state
    ["verify-live", manifest, seconds] -> maybe (die "invalid verification budget") (verifyFile manifest) (readMaybe seconds)
    ["focus-diagnostic", policy] -> focusDiagnostic policy
    ["featured-diagnostic", policy] -> featuredDiagnostic policy
    ["github-releases", slug] -> do
      client <- GitHub.publicClient
      repo <- GitHub.repository client (Text.pack slug) Nothing >>= either (die . show) pure
      releases <- GitHub.stableReleases client repo >>= either (die . show) pure
      putStrLn (Text.unpack (GitHub.fullName repo) <> ": " <> show (length releases) <> " verified stable release records")
    ["validate-site", root] -> checkSite root Nothing
    ["validate-site", root, "--stage", dst] -> checkSite root (Just dst)
    _ -> die "usage: ox0-haskell-topn ids FEED.json | preview FEED.json INDEX.html | live-preview INDEX.html | validate-site ROOT [--stage NEW_DIR] | github-releases OWNER/REPO | focus-diagnostic POLICY.json | featured-diagnostic POLICY.json"

checkSite :: FilePath -> Maybe FilePath -> IO ()
checkSite root stage = validateAndStage root stage >>= either die (const (putStrLn "PASS: public site contract"))

load :: FilePath -> IO [Article]
load path = withBinaryFile path ReadMode $ \input -> do
  raw <- Bytes.hGet input (2 * 1024 * 1024 + 1)
  when (Bytes.length raw > 2 * 1024 * 1024) (die "fixture exceeds 2 MiB")
  either die pure (feedFromBytes raw >>= normalizeAndSelect)

normalizeAndSelect :: Feed -> Either String [Article]
normalizeAndSelect (Feed n rows) = do
  unless (n >= 0 && n <= 20) (Left "limit must be between 0 and 20")
  unless (length rows <= 1000) (Left "fixture contains more than 1000 articles")
  unless (Set.size (Set.fromList (map ident rows)) == length rows) (Left "duplicate article ID")
  times <- traverse validate rows
  let timeRanks = ranks times
      sourceRanks = ranks (map source rows)
      urlRanks = ranks (map url rows)
      byId = Map.fromList [(ident a, a) | a <- rows]
  candidates <- traverse (toCandidate timeRanks sourceRanks urlRanks) (zip rows times)
  traverse (\c -> lookupRank "selected article" (candidateId c) byId) (topN n candidates)

toCandidate :: Map.Map UTCTime Integer -> Map.Map Text Integer -> Map.Map Text Integer
            -> (Article, UTCTime) -> Either String Candidate
toCandidate t s u (a, at) =
  Candidate (ident a) <$> lookupRank "timestamp" at t <*> lookupRank "source" (source a) s
                      <*> lookupRank "URL" (url a) u

lookupRank :: Ord k => String -> k -> Map.Map k v -> Either String v
lookupRank label key = maybe (Left ("unmapped " <> label)) Right . Map.lookup key

ranks :: Ord a => [a] -> Map.Map a Integer
ranks values = Map.fromAscList (zip (Set.toAscList (Set.fromList values)) [0..])

sources :: Map.Map Text Text
sources = Map.fromList [("knowledge", "Knowledge"), ("research", "Research"), ("writing", "Writing")]

validate :: Article -> Either String UTCTime
validate a = do
  unless (ident a > 0) (Left "article ID must be positive")
  unless (Map.member (source a) sources) (Left "source is outside the preview allowlist")
  unless (safeUrl (url a)) (Left "URL is outside the preview HTTPS allowlist")
  unless (not (Text.null (Text.strip (title a))) && Text.length (title a) <= 300 &&
          not (Text.any isControl (title a))) (Left "invalid article title")
  _ <- timestamp (published a)
  timestamp (fromMaybe (published a) (sortAt a))

safeUrl :: Text -> Bool
safeUrl value =
  Text.length value <= 2048
    && any (`Text.isPrefixOf` value) ["https://ek.ox0.uk/", "https://r2a.ox0.uk/", "https://blog.ox0.uk/"]
    && not (Text.any (\c -> c == '\\' || isControl c || isSpace c) value)

timestamp :: Text -> Either String UTCTime
timestamp raw = do
  let normalized = maybe raw (<> "+00:00") (Text.stripSuffix "Z" raw)
      frac = Text.takeWhile (\c -> c >= '0' && c <= '9') . Text.drop 1 . snd $ Text.breakOn "." normalized
  unless (Text.length frac <= 6) (Left "fixture timestamp exceeds microsecond precision")
  maybe (Left "invalid timezone-aware fixture timestamp") Right
    (parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q%Ez" (Text.unpack normalized))

renderPreview :: Text -> [Article] -> Either String Text
renderPreview shell articles = renderUpdates shell [(Map.findWithDefault "" (source a) sources, url a, title a) | a <- articles]

renderUpdates :: Text -> [(Text, Text, Text)] -> Either String Text
renderUpdates shell articles = do
  let start = "<section class=\"section side-section\" aria-labelledby=\"updates-title\">"
      stop = "</section>"
      (before, block) = Text.breakOn start shell
      (_, ending) = Text.breakOn stop block
  unless (Text.count start shell == 1 && not (Text.null ending))
    (Left "expected exactly one Selected Updates section in template")
  pure (before <> start <> heading <> body <> ending)
  where
    heading = "\n          <div class=\"section-heading\"><h2 id=\"updates-title\"><span class=\"bar\" aria-hidden=\"true\"></span>Selected Updates</h2></div>\n"
    body
      | null articles = "          <p>No updates selected.</p>\n        "
      | otherwise = "          <div class=\"update-list\">\n" <> Text.concat (map card articles) <> "          </div>\n        "
    card (label, link, name) = "            <a class=\"update-item\" href=\"" <> escape link <>
      "\"><span class=\"update-icon\" aria-hidden=\"true\">&#9657;</span><span><small>" <>
      escape label <> "</small><strong>" <>
      escape name <> "</strong></span></a>\n"

escape :: Text -> Text
escape = Text.concatMap $ \c -> case c of
  '&' -> "&amp;"
  '<' -> "&lt;"
  '>' -> "&gt;"
  '"' -> "&quot;"
  '\'' -> "&#39;"
  _ -> Text.singleton c
