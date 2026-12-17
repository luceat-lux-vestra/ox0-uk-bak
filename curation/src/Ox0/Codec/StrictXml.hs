{-# LANGUAGE OverloadedStrings #-}
-- | Pure-Haskell Zero-DTD bounded XML / RSS / Sitemap parser.
--
-- Replaces C FFI @Expat.hsc@ completely:
--   * Rejects @<!DOCTYPE@ and @<!ENTITY@ before parsing (eliminates XXE / Billion Laughs).
--   * Enforces explicit byte-size and item-count limits.
--   * Extracts RSS/Atom feed entries and Sitemap @<loc>@ entries cleanly via TagSoup.
module Ox0.Codec.StrictXml
  ( FeedEntry (..)
  , parseSitemapUrls
  , parseFeedEntries
  , rejectXmlDtdOrEntity
  ) where

import Control.Monad (unless)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Text.HTML.TagSoup (Tag (..), parseTags)

data FeedEntry = FeedEntry
  { feTitle       :: !Text
  , feLink        :: !Text
  , fePublishedAt :: !Text
  } deriving (Eq, Show)

-- | Fail-closed scan rejecting XML DTD or ENTITY declarations (case-insensitive).
rejectXmlDtdOrEntity :: Text -> Either String ()
rejectXmlDtdOrEntity txt = do
  let upper = T.toUpper txt
  unless (not ("<!DOCTYPE" `T.isInfixOf` upper) && not ("<!ENTITY" `T.isInfixOf` upper)) $
    Left "XML payload rejected: DTD or ENTITY declarations are forbidden"

decodeBoundedUtf8 :: Int -> ByteString -> Either String Text
decodeBoundedUtf8 maxBytes bs
  | BS.length bs > maxBytes =
      Left ("XML payload exceeds byte cap of " <> show maxBytes)
  | otherwise =
      case TE.decodeUtf8' bs of
        Left err  -> Left ("invalid UTF-8 XML payload: " <> show err)
        Right txt -> rejectXmlDtdOrEntity txt >> pure txt

-- | Strictly parse a fixed-format Sitemap XML document.
parseSitemapUrls :: Int -> Int -> ByteString -> Either String [Text]
parseSitemapUrls maxBytes maxUrls raw = do
  txt <- decodeBoundedUtf8 maxBytes raw
  let tags = parseTags txt
      hasUrlset = any isSitemapUrlset tags
  unless hasUrlset $
    Left "invalid sitemap: missing <urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">"
  let locs = extractTagTexts "loc" tags
  if length locs > maxUrls
    then Left ("sitemap exceeds max URL count of " <> show maxUrls)
    else pure locs
  where
    isSitemapUrlset (TagOpen name attrs) =
      T.toLower name == "urlset"
        && lookup "xmlns" [(T.toLower k, v) | (k, v) <- attrs]
             == Just "http://www.sitemaps.org/schemas/sitemap/0.9"
    isSitemapUrlset _ = False

-- | Parse bounded RSS 2.0 (<item>) or Atom (<entry>) feed items without DTD expansion.
parseFeedEntries :: Int -> Int -> ByteString -> Either String [FeedEntry]
parseFeedEntries maxBytes maxItems raw = do
  txt <- decodeBoundedUtf8 maxBytes raw
  let tags = parseTags txt
      rssItems  = extractBlocks "item" tags
      atomItems = extractBlocks "entry" tags
      blocks    = take maxItems (if null rssItems then atomItems else rssItems)
  pure (map toEntry blocks)
  where
    toEntry block =
      let title = firstOrEmpty (extractTagTexts "title" block)
          link  = firstLink block
          pub   = firstOrEmpty
                    (extractTagTexts "pubdate" block
                       <> extractTagTexts "published" block
                       <> extractTagTexts "updated" block)
      in FeedEntry (T.strip title) (T.strip link) (T.strip pub)

    firstLink block =
      case extractTagTexts "link" block of
        (l:_) | not (T.null (T.strip l)) -> l
        _ ->
          case [v | TagOpen name attrs <- block
                  , T.toLower name == "link"
                  , (k, v) <- attrs
                  , T.toLower k == "href"] of
            (h:_) -> h
            []    -> ""

    firstOrEmpty []    = ""
    firstOrEmpty (x:_) = x

extractBlocks :: Text -> [Tag Text] -> [[Tag Text]]
extractBlocks tagName = go
  where
    target = T.toLower tagName
    go [] = []
    go (TagOpen name _ : rest)
      | T.toLower name == target =
          let (inside, after) = span (not . isClose target) rest
          in inside : go (drop 1 after)
    go (_ : rest) = go rest

extractTagTexts :: Text -> [Tag Text] -> [Text]
extractTagTexts tagName = go
  where
    target = T.toLower tagName
    go [] = []
    go (TagOpen name _ : rest)
      | T.toLower name == target =
          let (inside, after) = span (not . isClose target) rest
              content = T.concat [t | TagText t <- inside]
          in content : go (drop 1 after)
    go (_ : rest) = go rest

isClose :: Text -> Tag Text -> Bool
isClose target (TagClose name) = T.toLower name == target
isClose _ _                    = False
