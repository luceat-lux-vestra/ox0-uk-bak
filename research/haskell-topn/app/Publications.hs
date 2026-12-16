{-# LANGUAGE OverloadedStrings #-}
-- Publication transport and admission for the isolated Haskell preview.
module Publications (Origin(..), Update(..), parseFeed, admit, previewUpdates, origins) where

import Control.Exception (IOException, bracket, try)
import Control.Monad (unless, when)
import qualified Data.ByteString as B
import Data.Char (GeneralCategory(Format), generalCategory, isAsciiLower, isAsciiUpper, isAscii, isAlpha, isControl)
import Data.Maybe (catMaybes, listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Time (UTCTime, defaultTimeLocale, getCurrentTime, parseTimeM)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (getTemporaryDirectory, removeFile)
import System.Exit (ExitCode(..))
import System.IO (hClose, hPutStrLn, openBinaryTempFile, stderr, withBinaryFile, IOMode(ReadMode))
import System.Process (readProcessWithExitCode)
import Text.HTML.TagSoup (Tag(..), parseTags)
import Text.XML.Light (elChildren, elName, parseXMLDoc, qName, qPrefix, qURI, strContent)

data Origin = Origin
  { label :: Text, host :: Text, feedPath :: Text, writing :: Bool } deriving (Eq, Show)

data Update = Update
  { origin :: Origin, headline :: Text, articleUrl :: Text, publishedAt :: Maybe UTCTime } deriving (Eq, Show)

data Entry = Entry Text Text Text deriving (Eq, Show)

origins :: [Origin]
origins = [ Origin "Knowledge" "ek.ox0.uk" "/index.xml" False
          , Origin "Research" "r2a.ox0.uk" "/index.xml" False
          , Origin "Writing" "blog.ox0.uk" "/rss/" True ]

parseFeed :: Text -> Either String [Entry]
parseFeed xml = do
  -- Reject declarations before parsing. Declaration-looking CDATA/comment
  -- is also rejected by this intentionally conservative preview boundary.
  unless (not (any (`T.isInfixOf` T.toUpper xml) ["<!DOCTYPE", "<!ENTITY"])) (Left "unsupported XML declaration")
  root <- maybe (Left "invalid RSS document") Right (parseXMLDoc (T.unpack xml))
  unless (named "rss" root) (Left "not plain RSS")
  channel <- exactly "channel" (filter (named "channel") (elChildren root))
  let items = filter (named "item") (elChildren channel)
  unless (length items <= 100) (Left "RSS exceeds 100 entries")
  pure (catMaybes (map entry items))
  where
    entry x = Entry <$> field "title" <*> field "link" <*> pure (maybe "" id (field "pubDate"))
      where
        field name = case filter (named name) (elChildren x) of
          [y] | null (elChildren y) -> Just (T.strip (T.pack (strContent y)))
          _ -> Nothing
    named name node =
      let q = elName node in qName q == name && qURI q == Nothing && qPrefix q == Nothing

exactly :: String -> [a] -> Either String a
exactly _ [a] = Right a
exactly name _ = Left ("expected exactly one " <> name)

ownedPrefix :: Origin -> Text
ownedPrefix o = "https://" <> host o <> "/"

strictArticleUrl :: Origin -> Text -> Bool
strictArticleUrl o x = case T.stripPrefix (ownedPrefix o) x of
  Just path ->
    not (T.null path) && T.length x <= 2048 &&
    all (`notElem` ["", ".", ".."]) (T.splitOn "/" (T.dropWhileEnd (== '/') path)) &&
    not ("//" `T.isInfixOf` path) &&
    T.all (\c -> isAsciiLower c || isAsciiUpper c || (c >= '0' && c <= '9') || c `elem` ("-_.~/"::String)) path &&
    (not (writing o) || "-en/" `T.isSuffixOf` x)
  _ -> False

admit :: UTCTime -> Origin -> Entry -> Text -> Either String Update
admit now o (Entry title url date) html = do
  unless (strictArticleUrl o url) (Left "URL outside the origin's supported article paths")
  (lang, canonical, ogTitle) <- documentMetadata html
  unless (canonical == url) (Left "page canonical does not match RSS entry")
  unless (lang `elem` (if writing o then ["en", "en-us", "en-gb"] else ["ko", "ko-kr", "en", "en-us", "en-gb"]))
    (Left "page language not admitted")
  let value = T.unwords (T.words (maybe title (stripSiteSuffix o) ogTitle))
  unless (isEditorial value) (Left "title outside the preview editorial contract")
  -- Quartz stamps all current items at build time. Keep feed order, and
  -- do not turn that stamp into either a publication date or a cross-feed score.
  timestamp <- if writing o then Just <$> blogDate else pure Nothing
  pure (Update o value url timestamp)
  where
    blogDate = do
      t <- maybe (Left "missing or invalid writing publication date") Right
        (parseTimeM False defaultTimeLocale "%a, %d %b %Y %H:%M:%S GMT" (T.unpack date) :: Maybe UTCTime)
      if t <= now then Right t else Left "future writing publication date"

stripSiteSuffix :: Origin -> Text -> Text
stripSiteSuffix o s = case T.stripSuffix suffix s of
  Just t | not (T.null suffix) -> t
  _ -> s
  where suffix | label o == "Knowledge" = " · EK"
               | label o == "Research" = " · R2A"
               | otherwise = ""

isEditorial :: Text -> Bool
isEditorial value =
  T.length value <= 240 && T.any isLetterAscii value &&
  all (\h -> not (h `T.isInfixOf` T.toCaseFold value)) ["npm.ox0.uk", "stats.ox0.uk", "syncthing.ox0.uk"] &&
  T.all (\c -> not (isControl c || generalCategory c == Format || c `elem` ("<>"::String)) &&
          (not (isAlpha c) || isAscii c)) value
  where isLetterAscii c = isAsciiLower c || isAsciiUpper c

documentMetadata :: Text -> Either String (Text, Text, Maybe Text)
documentMetadata html = do
  let tags = parseTags html
      (preamble, fromHead) = break (== TagOpen "head" []) tags
      (inside, endHead) = break (== TagClose "head") (drop 1 fromHead)
      canonicals = [v | TagOpen "link" attrs <- inside, lookup "rel" attrs == Just "canonical", Just v <- [lookup "href" attrs]]
      titles = [v | TagOpen "meta" attrs <- inside, lookup "property" attrs == Just "og:title", Just v <- [lookup "content" attrs]]
      badTag (TagOpen name attrs) = name `elem` ["body", "head", "template", "noscript", "svg", "math", "plaintext", "xmp", "textarea", "iframe"] ||
                                    Set.size (Set.fromList (map fst attrs)) /= length attrs
      badTag _ = False
  unless (not (null endHead) && not (any badTag inside) &&
          all (\t -> case t of TagOpen n _ -> n == "html" || n == "!DOCTYPE"; _ -> True) preamble)
    (Left "unsupported HTML metadata context")
  attrs <- exactly "document root" [a | TagOpen "html" a <- preamble]
  lang <- exactly "root language" [T.toLower v | (k,v) <- attrs, k == "lang"]
  canonical <- exactly "canonical link" canonicals
  when (length titles > 1) (Left "ambiguous Open Graph title")
  pure (lang, canonical, listToMaybe titles)

previewUpdates :: IO [Update]
previewUpdates = do
  now <- getCurrentTime
  catMaybes <$> mapM (collect now) origins
  where
    collect now o = do
      start <- getMonotonicTimeNSec
      let budget = start + 50 * 1000000000
          get kind url = do
            current <- getMonotonicTimeNSec
            if current >= budget then pure (Left "origin budget elapsed") else do
              let seconds = min 10.0 (fromIntegral (budget - current) / 1000000000 :: Double)
              fetch kind seconds url
      feed <- get "rss" (ownedPrefix o <> T.drop 1 (feedPath o))
      case feed >>= parseFeed of
        Left err -> hPutStrLn stderr (T.unpack (label o) <> ": " <> err) >> pure Nothing
        Right entries -> go (get "html") entries (0 :: Int)
      where
        go getHtml xs failures = case dropWhile (\(Entry _ link _) -> not (strictArticleUrl o link)) xs of
          [] -> missing failures
          _ | failures >= 10 -> missing failures
          (e@(Entry _ link _):rest) -> do
            page <- getHtml link
            case page >>= admit now o e of
              Right update -> pure (Just update)
              Left err -> hPutStrLn stderr (T.unpack (label o) <> ": skipped candidate (" <> err <> ")") >>
                          go getHtml rest (failures + 1)
        missing failures = hPutStrLn stderr (T.unpack (label o) <> ": no admitted entry (" <> show failures <> " tried)") >> pure Nothing

fetch :: String -> Double -> Text -> IO (Either String Text)
fetch kind timeout url = do
  tmp <- getTemporaryDirectory
  outcome <- try $ bracket (openBinaryTempFile tmp "ox0-web") (removeFile . fst) $ \(path,h) -> do
    hClose h
    let maxBytes = 4 * 1024 * 1024
        args = ["-q", "--silent", "--show-error", "--fail", "--globoff", "--proto", "=https",
                "--max-time", show timeout, "--max-filesize", show maxBytes, "--header", "Accept-Encoding: identity",
                "--output", path, "--write-out", "%{http_code} %{content_type}", "--", T.unpack url]
    (exit, status, _) <- readProcessWithExitCode "curl" args ""
    let media = takeWhile (/= ';') . drop 4 $ status
        allowed = if kind == "rss" then ["application/rss+xml","application/xml","text/xml"] else ["text/html"]
    if exit /= ExitSuccess || take 4 status /= "200 " || media `notElem` allowed
      then pure (Left ("HTTP/media rejected (" <> take 3 status <> ")"))
      else withBinaryFile path ReadMode $ \input -> do
        bytes <- B.hGet input (maxBytes + 1)
        pure $ if B.length bytes > maxBytes then Left "body exceeds byte limit" else
          either (const (Left "expected UTF-8")) Right (T.decodeUtf8' bytes)
  pure $ either (const (Left "HTTP worker failed")) id (outcome :: Either IOException (Either String Text))
