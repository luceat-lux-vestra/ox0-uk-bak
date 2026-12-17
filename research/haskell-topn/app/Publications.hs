{-# LANGUAGE OverloadedStrings #-}
-- Publication transport and admission for the isolated Haskell preview.
module Publications (Origin(..), Update(..), parseFeed, admit, previewUpdates, origins, fetchMarketplace, collectAuthority, PublicationResult(..), publicationDate, rankPublications) where

import BoundedSelection (takeDistinctBy)
import Control.Exception (IOException, bracket, try)
import Control.Monad (unless, when)
import qualified Data.Map.Strict as M
import Data.List (sortOn)
import Data.Ord (Down(..))
import qualified Data.ByteString as B
import Data.Char (GeneralCategory(Format), generalCategory, isAsciiLower, isAsciiUpper, isHexDigit, digitToInt, isAlpha, isControl, toLower)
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
import StrictXML (strictXml)
import SiteContract (allowedDisplay)
import Representation (Media(..),EvidenceFailure(..),validateHeaders)

data Origin = Origin
  { label :: Text, host :: Text, feedPath :: Text, writing :: Bool } deriving (Eq, Show)

data Update = Update
  { origin :: Origin, headline :: Text, articleUrl :: Text, publishedAt :: Maybe UTCTime, metadataLanguage :: Text } deriving (Eq, Show)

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
strictArticleUrl o x = case articlePath o x of
  Just _ -> True
  Nothing -> False

articlePath :: Origin -> Text -> Maybe Text
articlePath o raw = do
  wire <- T.stripPrefix (ownedPrefix o) raw
  when (T.null wire || T.length raw > 8192 || "//" `T.isInfixOf` wire) Nothing
  bytes <- B.pack <$> readWire (T.unpack wire)
  path <- either (const Nothing) Just (T.decodeUtf8' bytes)
  when ("//" `T.isInfixOf` path || T.any (\c -> isControl c || c `elem` ("%\\<>?#"::String)) path ||
    any (`elem` ["",".",".."]) (T.splitOn "/" (T.dropWhileEnd (=='/') path)) ||
    any (`T.isInfixOf` T.toCaseFold path) ["npm.ox0.uk","stats.ox0.uk","syncthing.ox0.uk"]) Nothing
  pure path
  where
    pct c = isHexDigit c && fromEnum c < 128
    readWire [] = Just []
    readWire ('%':a:b:xs) | pct a && pct b =
      (fromIntegral (digitToInt a*16+digitToInt b):) <$> readWire xs
    readWire (x:xs)
      | isAsciiLower x || isAsciiUpper x || x >= '0' && x <= '9' ||
          x `elem` ("-_.~!$&'()*+,;=:@/"::String) = (fromIntegral (fromEnum x):) <$> readWire xs
      | otherwise = Nothing

admit :: UTCTime -> Origin -> Entry -> Text -> Either String Update
admit now o (Entry title url date) html = do
  unless (strictArticleUrl o url && (not (writing o) || "-en/" `T.isSuffixOf` url))
    (Left "URL outside the origin's supported article paths")
  (lang, canonical, ogTitle) <- documentMetadata html
  unless (canonical == url) (Left "page canonical does not match RSS entry")
  unless (lang `elem` (if writing o then ["en", "en-us", "en-gb"] else ["ko", "ko-kr", "en", "en-us", "en-gb"]))
    (Left "page language not admitted")
  let value = T.unwords (T.words (maybe title (stripSiteSuffix o) ogTitle))
  unless (isEditorial value) (Left "title outside the preview editorial contract")
  -- Quartz stamps all current items at build time. Keep feed order, and
  -- do not turn that stamp into either a publication date or a cross-feed score.
  timestamp <- if writing o then Just <$> blogDate else pure Nothing
  pure (Update o value url timestamp lang)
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
  allowedDisplay value &&
  T.length value <= 240 && T.any isAlpha value &&
  all (\h -> not (h `T.isInfixOf` T.toCaseFold value)) ["npm.ox0.uk", "stats.ox0.uk", "syncthing.ox0.uk"] &&
  T.all (\c -> not (isControl c || generalCategory c == Format || c `elem` ("<>"::String))) value

metadataHead :: Text -> Either String ([(Text,Text)],[Tag Text],[Tag Text])
metadataHead html = do
  unless (supportedLiteralSyntax html) (Left "unsupported article text syntax")
  let rawTags = parseTags html
  tags <- outsideTextOnly rawTags
  let (preamble,fromHead) = break (== TagOpen "head" []) tags
      (inside,endHead) = break (== TagClose "head") (drop 1 fromHead)
      -- Unlike TagSoup's flat tokens, HTML closes the head on a body element.
      headElements = ["base","link","meta","title","style","script"]
      bad (TagOpen name attrs) = name `notElem` headElements || Set.size (Set.fromList (map fst attrs)) /= length attrs ||
        (name=="meta" && maybe False (`notElem` ["utf-8","utf8"]) (fmap T.toLower (lookup "charset" attrs)))
      bad (TagClose name) = T.toCaseFold name `notElem` headElements
      bad (TagText v) = not (T.all htmlSpace v)
      bad _ = False
      -- Check the unfiltered tokens: the metadata-only text filter does
      -- not establish browser document-wide parsing context.
      refresh (TagOpen name attrs) = T.toCaseFold name == "meta" &&
        any (\(key,v) -> T.toCaseFold key == "http-equiv" && T.toCaseFold (T.strip v) == "refresh") attrs
      refresh _ = False
  unless (not (null endHead) && not (any bad inside) && not (any refresh rawTags) && not ("<![" `T.isInfixOf` html) &&
    all (\t -> case t of
      TagOpen n _ -> n=="html" || n=="!DOCTYPE" || n=="!doctype"
      TagText v -> T.all htmlSpace v
      TagClose _ -> False
      _ -> True) preamble)
      (Left "unsupported HTML metadata context")
  attrs <- exactly "document root" [a|TagOpen "html" a<-preamble]
  pure (attrs,inside,drop 1 endHead)

htmlSpace :: Char -> Bool
htmlSpace c = c `elem` (" \t\r\n\f" :: String)

-- Optional article evidence deliberately supports only the unambiguous
-- subset of text-element syntax. Check the source before TagSoup normalizes
-- token boundaries; uncertain documents are omitted rather than guessed.
supportedLiteralSyntax :: Text -> Bool
supportedLiteralSyntax html = all check names
  where
    source = T.map toLower html
    names = ["title","style","script","textarea","xmp","noembed","noframes","iframe"]
    check name = occurrences name source
    occurrences name input =
      case T.stripPrefix ("<" <> name) (snd (T.breakOn ("<" <> name) input)) of
        Nothing -> True
        Just rest -> case T.uncons rest of
          Just (c,_) | not (htmlSpace c || c == '/' || c == '>') -> occurrences name rest
          _ -> case opener Nothing False rest of
            Just (False, body)
              | name == "script" -> case scriptEnd body of
                  Just after -> occurrences name after
                  Nothing -> False
              | otherwise -> occurrences name body
            _ -> False
    scriptEnd input =
      let (content, end) = T.breakOn "</script" input
      in if "<!--" `T.isInfixOf` content then Nothing else case T.uncons (T.drop 8 end) of
           Just (c, rest) | not (htmlSpace c || c == '/' || c == '>') -> scriptEnd rest
           Just _ -> case opener Nothing False (T.drop 8 end) of
             Just (False, after) -> Just after
             _ -> Nothing
           Nothing -> Nothing
    opener quote slash input = case T.uncons input of
      Nothing -> Nothing
      Just (c,rest) -> case quote of
        Just q -> if c == q then opener Nothing False rest else opener quote slash rest
        Nothing
          | c == '>' -> Just (slash,rest)
          | c == '"' || c == '\'' -> opener (Just c) False rest
          | htmlSpace c -> opener Nothing slash rest
          | otherwise -> opener Nothing (c == '/') rest

-- TagSoup has flat tokens, not browser parsing contexts. Do not use tags
-- found inside elements where their contents are treated as literal text.
outsideTextOnly :: [Tag Text] -> Either String [Tag Text]
outsideTextOnly = walk [] []
  where
    walk seen _ [] = Right (reverse seen)
    walk seen foreignContexts (t@(TagOpen raw _):rest)
      | name == "noscript" = Left "unsupported noscript metadata context"
      | not (null foreignContexts) && name == "script" =
        Left "unsupported foreign script context"
      | name `elem` ["svg","math"] = walk (t:seen) (name:foreignContexts) rest
      | null foreignContexts && name `elem` ["title","style","script","textarea","xmp","noembed","noframes","iframe"] =
        case dropWhile (not . closing name) rest of
          end:more -> walk (end:t:seen) foreignContexts more
          [] -> Left "unclosed article text context"
      where name = T.toCaseFold raw
    walk seen (current:outer) (t:rest) | closing current t = walk (t:seen) outer rest
    walk seen foreignContexts (t:rest) = walk (t:seen) foreignContexts rest
    closing name (TagClose v) = T.toCaseFold v == name
    closing _ _ = False

documentMetadata :: Text -> Either String (Text, Text, Maybe Text)
documentMetadata html = do
  (attrs,inside,_) <- metadataHead html
  let canonicals = [v | TagOpen "link" a <- inside, lookup "rel" a == Just "canonical", Just v <- [lookup "href" a]]
      titles = [v | TagOpen "meta" a <- inside, lookup "property" a == Just "og:title", Just v <- [lookup "content" a]]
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

checkMedia :: String -> Text -> IO (Either String Text)
checkMedia kind txt
  | kind == "rss" = do valid <- strictXml txt; pure (if valid then Right txt else Left "malformed public XML or DTD")
  | otherwise = pure (Right txt)

fetch :: String -> Double -> Text -> IO (Either String Text)
fetch kind budget url = do
  detailed <- fetchEvidence kind budget url
  pure (either (Left . reason) Right detailed)
  where reason (Transport msg) = msg
        reason (NotArticle msg) = msg

fetchEvidence :: String -> Double -> Text -> IO (Either EvidenceFailure Text)
fetchEvidence = fetchEvidenceBounded 4194304

fetchEvidenceBounded :: Int -> String -> Double -> Text -> IO (Either EvidenceFailure Text)
fetchEvidenceBounded maxBytes kind deadline url = do
  tmp <- getTemporaryDirectory
  outcome <- try $ bracket (temporary tmp "ox0-web") removeFile $ \path ->
    bracket (temporary tmp "ox0-web-headers") removeFile $ \headers -> do
      let media = case kind of "rss" -> Feed; "json" -> Json; _ -> Article
          accept = case media of Feed -> "application/rss+xml, application/xml"; Json -> "application/json"; _ -> "text/html"
          args = ["-q","--silent","--show-error","--globoff","--proto","=https",
                  "--max-time",show deadline,"--max-filesize",show maxBytes,
                  "--header","Accept: " <> accept,"--header","Accept-Encoding: identity",
                  "--dump-header",headers,"--output",path,"--write-out","%{http_code}","--",T.unpack url]
      (exit,status,_) <- readProcessWithExitCode "curl" args ""
      if exit /= ExitSuccess || status /= "200" then pure (Left (Transport ("HTTP response rejected (" <> take 3 status <> ")")))
      else do
        rawHeaders <- withBinaryFile headers ReadMode (`B.hGet` 131073)
        case validateHeaders media rawHeaders of
          Left why -> pure (Left why)
          Right () -> withBinaryFile path ReadMode $ \input -> do
            bytes <- B.hGet input (maxBytes+1)
            if B.length bytes > maxBytes then pure (Left (Transport "body exceeds byte limit"))
            else case T.decodeUtf8' bytes of
              Left _ -> pure (Left (Transport "expected UTF-8"))
              Right txt -> either (Left . Transport) Right <$> checkMedia kind (maybe txt id (T.stripPrefix "\xfeff" txt))
  pure (either (const (Left (Transport "HTTP worker failed"))) id (outcome :: Either IOException (Either EvidenceFailure Text)))
  where
    temporary tmp prefix = do
      (p,h) <- openBinaryTempFile tmp prefix
      hClose h
      pure p

fetchMarketplace :: Int -> Text -> IO (Either String Text)
fetchMarketplace maxBytes path
  | maxBytes >= 1 && maxBytes <= 1048576 && "/api/plugins/" `T.isPrefixOf` path &&
    T.all (\c -> isAsciiLower c || isAsciiUpper c || c >= '0' && c <= '9' || c `elem` ("/_.-?=&"::String)) path &&
    not (".." `T.isInfixOf` path || "//" `T.isInfixOf` path) =
      either (Left . displayFailure) Right <$> fetchEvidenceBounded maxBytes "json" 15 ("https://plugins.jetbrains.com" <> path)
  | otherwise = pure (Left "unsupported Marketplace policy or path")
  where
    displayFailure (Transport msg) = msg
    displayFailure (NotArticle msg) = msg

data PublicationResult = PublicationResult
  { accepted :: [Update], unavailableOrigins :: [Text] } deriving (Eq,Show)

-- Authoritative candidate collection: Blogging additionally requires the
-- GitHub locale catalogue and reports total origin failures independently.
collectAuthority :: IO (Either String (M.Map Text Text)) -> IO PublicationResult
collectAuthority readCatalogue = do
  now <- getCurrentTime
  rows <- mapM (one now) origins
  let ordered = rankPublications (concat [x | (_,Right x)<-rows])
      failureNames = [label o | (o,Left _) <- rows]
  pure (PublicationResult (takeDistinctBy (label . origin) articleUrl 3 ordered) failureNames)
  where
    one :: UTCTime -> Origin -> IO (Origin,Either String [Update])
    one now o = do
      start <- getMonotonicTimeNSec
      let deadline = start + 120*1000000000
          get kind url = do
            current <- getMonotonicTimeNSec
            if current >= deadline then pure (Left "publication origin budget exhausted") else
              fetch kind (min 20 (fromIntegral (deadline-current) / 1000000000)) url
          articleSlug u = fmap (T.takeWhileEnd (/='/') . T.dropWhileEnd (=='/')) (articlePath o u)
          permitted locales (Entry _ url _) =
            strictArticleUrl o url && (not (writing o) || (articleSlug url >>= (`M.lookup` locales)) == Just "en")
      budgeted <- get "rss" (ownedPrefix o <> T.drop 1 (feedPath o))
      result <- case budgeted >>= parseFeed of
        Left e -> pure (Left e)
        Right entries -> do
          allowed <- if writing o then readCatalogue else pure (Right M.empty)
          case allowed of
            Left e -> pure (Left e)
            Right catalogue -> do
              -- Avoid a sitemap request for sources that already provide a
              -- matching canonical. Fallbacks obtain one public sitemap.
              let candidates = filter (permitted catalogue) entries
              submit o now get deadline [] Nothing candidates
      pure (o,result)
    submit o now get deadline rows cached xs = do
      arrived <- getMonotonicTimeNSec
      if arrived >= deadline then pure (Left "publication origin budget exhausted") else
        case xs of
          [] -> pure (Right (reverse rows))
          (Entry title url feedDate:rest) -> do
            let remaining = max 1 (fromIntegral (deadline-arrived) / 1000000000)
            page <- fetchEvidence "html" (min 20 remaining) url
            case page of
              Left (NotArticle _) -> submit o now get deadline rows cached rest
              Left (Transport why) -> pure (Left why)
              Right html ->
                case confirmedMetadata o html of
                  Left _ -> submit o now get deadline rows cached rest
                  Right (lang,canonicalLink,ogUrl,dates)
                    | not (isEditorial (T.unwords (T.words title))) ||
                      lang `notElem` (if writing o then ["en","en-us","en-gb"] else ["en","en-us","en-gb","ko","ko-kr"]) ->
                        submit o now get deadline rows cached rest
                    | otherwise -> do
                        proof <- if canonicalLink == Just url then pure (Right (True,cached))
                          else if canonicalLink /= Nothing || writing o || ogUrl /= Just url then pure (Right (False,cached))
                          else do
                            result <- maybe (fmap (>>= readSitemap o) (get "rss" (ownedPrefix o <> "sitemap.xml"))) (pure . Right) cached
                            pure (fmap (\urls -> (url `Set.member` urls,Just urls)) result)
                        case proof of
                          Left reason -> pure (Left reason)
                          Right (matched,nextCache) ->
                            case publicationDate now o feedDate dates of
                              Just displayDate | matched ->
                                submit o now get deadline (Update o (T.unwords (T.words title)) url displayDate lang:rows) nextCache rest
                              _ -> submit o now get deadline rows nextCache rest

-- Quartz feed timestamps are rebuild times, not article timestamps. Keep the
-- source's declared order for undated articles and do not invent a cross-feed
-- date. Writing admits only an authoritative, non-future RSS publication date.
publicationDate :: UTCTime -> Origin -> Text -> [UTCTime] -> Maybe (Maybe UTCTime)
publicationDate now source rawFeed pageDates
  | writing source = parseRssTime rawFeed >>= admitDate
  | otherwise = case pageDates of
      [] -> Just Nothing
      [t] -> admitDate t
      _ -> Nothing
  where
    admitDate t = if t <= now then Just (Just t) else Nothing

rankPublications :: [Update] -> [Update]
rankPublications = sortOn (\item -> (Down (publishedAt item), label (origin item)))

parseRssTime :: Text -> Maybe UTCTime
parseRssTime raw = case parseTimeM False defaultTimeLocale "%a, %d %b %Y %H:%M:%S GMT" (T.unpack raw) of
  Just x -> Just x
  Nothing -> parseTimeM False defaultTimeLocale "%a, %d %b %Y %H:%M:%S %z" (T.unpack raw)

confirmedMetadata :: Origin -> Text -> Either String (Text,Maybe Text,Maybe Text,[UTCTime])
confirmedMetadata source html = do
  (attrs,inside,body) <- metadataHead html
  let fields name property content = [v|TagOpen tag a<-inside,tag==name,property a,Just v<-[lookup content a]]
      hrefs = fields "link" (\a -> lookup "rel" a == Just "canonical") "href"
      meta name = fields "meta" (\a -> lookup "property" a == Just name || lookup "name" a == Just name) "content"
      visibleDate = [v | TagOpen "time" a <- body, lookup "itemprop" a == Just "datePublished",
        Just v <- [lookup "datetime" a]]
  lang <- exactly "root language" [T.toLower v | (k,v)<-attrs,k=="lang"]
  unless (length hrefs <= 1 && length (meta "og:url") <= 1) (Left "ambiguous canonical metadata")
  -- Only head-owned publication metadata is accepted here. If another
  -- source of publication dates is present, don't guess at its ownership.
  unless (writing source || null visibleDate) (Left "publication date ownership not confirmed")
  dates <- if writing source then pure [] else traverse pageTime (meta "article:published_time" <> meta "datePublished")
  pure (lang,listToMaybe hrefs,listToMaybe (meta "og:url"),Set.toList (Set.fromList dates))
  where
    pageTime input =
      let normalized = maybe input (<> "+00:00") (T.stripSuffix "Z" input)
      in maybe (Left "unsupported publication timestamp") Right
        (parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q%Ez" (T.unpack normalized))

readSitemap :: Origin -> Text -> Either String (Set.Set Text)
readSitemap o xml = do
  unless (not (any (`T.isInfixOf` T.toUpper xml) ["<!DOCTYPE","<!ENTITY"])) (Left "unsupported sitemap declaration")
  root <- maybe (Left "invalid sitemap") Right (parseXMLDoc (T.unpack xml))
  let namespace = Just "http://www.sitemaps.org/schemas/sitemap/0.9"
      named tag item = qName (elName item) == tag && qURI (elName item) == namespace
      entries = elChildren root
  unless (named "urlset" root && all (named "url") entries && length entries <= 10000) (Left "invalid sitemap shape")
  urls <- traverse (\entry -> do
    loc <- exactly "sitemap loc" (filter (named "loc") (elChildren entry))
    unless (null (elChildren loc)) (Left "non-scalar sitemap loc")
    pure (T.strip (T.pack (strContent loc)))) entries
  pure (Set.fromList (filter (strictArticleUrl o) urls))
