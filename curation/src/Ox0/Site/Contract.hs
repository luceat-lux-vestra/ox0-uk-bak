{-# LANGUAGE OverloadedStrings #-}
-- | Strict 4-file static public site contract validator.
--
-- Enforces the Zero-JS, Zero-Internal-Ops-Host, canonical @https://ox0.uk/@
-- contract across @index.html@, @styles.css@, @robots.txt@, and @sitemap.xml@.
module Ox0.Site.Contract
  ( PublicArtifactSet (..)
  , ContractError (..)
  , validatePublicSite
  ) where

import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (digitToInt, isHexDigit)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Ox0.Codec.StrictXml (parseSitemapUrls)
import Ox0.Policy (Policy (..), SitePolicy (..))
import Text.HTML.TagSoup (Tag (..), parseTags)

data PublicArtifactSet = PublicArtifactSet
  { pasIndexHtml  :: !ByteString
  , pasStylesCss  :: !ByteString
  , pasRobotsTxt  :: !ByteString
  , pasSitemapXml :: !ByteString
  } deriving (Eq, Show)

newtype ContractError = ContractError { unContractError :: Text }
  deriving (Eq, Show)

validatePublicSite :: Policy -> PublicArtifactSet -> Either ContractError ()
validatePublicSite pol art = do
  let sp = polSite pol
  requireNonEmpty "index.html"  (pasIndexHtml art)
  requireNonEmpty "styles.css"  (pasStylesCss art)
  requireNonEmpty "robots.txt"  (pasRobotsTxt art)
  requireNonEmpty "sitemap.xml" (pasSitemapXml art)

  htmlTxt   <- decodeUtf8Strict "index.html"  (pasIndexHtml art)
  cssTxt    <- decodeUtf8Strict "styles.css"  (pasStylesCss art)
  robotsTxt <- decodeUtf8Strict "robots.txt"  (pasRobotsTxt art)
  smapTxt   <- decodeUtf8Strict "sitemap.xml" (pasSitemapXml art)

  forbidOpsHosts sp "index.html"  htmlTxt
  forbidOpsHosts sp "styles.css"  cssTxt
  forbidOpsHosts sp "robots.txt"  robotsTxt
  forbidOpsHosts sp "sitemap.xml" smapTxt

  validateHtml sp htmlTxt
  validateSitemap sp (pasSitemapXml art)
  validateRobots sp robotsTxt

requireNonEmpty :: Text -> ByteString -> Either ContractError ()
requireNonEmpty name bs =
  unless (not (BS.null bs)) $
    Left (ContractError ("missing or empty public file: " <> name))

decodeUtf8Strict :: Text -> ByteString -> Either ContractError Text
decodeUtf8Strict name bs =
  case TE.decodeUtf8' bs of
    Left _    -> Left (ContractError ("invalid UTF-8 in public file: " <> name))
    Right txt -> pure txt

forbidOpsHosts :: SitePolicy -> Text -> Text -> Either ContractError ()
forbidOpsHosts sp ctx raw = do
  let lowered = T.toLower (percentDecode raw)
      leaked  = filter (`T.isInfixOf` lowered) (siteForbiddenHosts sp)
  unless (null leaked) $
    Left (ContractError ("operations host leaked in " <> ctx <> ": " <> T.intercalate ", " leaked))

validateHtml :: SitePolicy -> Text -> Either ContractError ()
validateHtml sp htmlTxt = do
  let tags = parseTags htmlTxt
  st <- foldTags tags initState
  unless (stHasLang st) $
    Left (ContractError "missing <html lang=\"...\"> declaration")
  unless (stH1Count st == 1) $
    Left (ContractError ("expected exactly one <h1>, found " <> T.pack (show (stH1Count st))))
  unless (stMainCount st == 1) $
    Left (ContractError ("expected exactly one <main>, found " <> T.pack (show (stMainCount st))))
  unless (stCanonicals st == [siteCanonicalUrl sp]) $
    Left (ContractError ("canonical URL mismatch: " <> T.intercalate ", " (stCanonicals st)))
  unless (stStylesheets st == ["./styles.css"]) $
    Left (ContractError ("stylesheet contract mismatch: " <> T.intercalate ", " (stStylesheets st)))
  let missingLinks = filter (`Set.notMember` stLinks st) (siteRequiredLinks sp)
  unless (null missingLinks) $
    Left (ContractError ("missing required links: " <> T.intercalate ", " missingLinks))
  let brokenFragments =
        [ T.drop 1 l
        | l <- Set.toList (stLinks st)
        , "#" `T.isPrefixOf` l
        , T.drop 1 l `Set.notMember` stIds st
        ]
  unless (null brokenFragments) $
    Left (ContractError ("broken fragment link(s): " <> T.intercalate ", " brokenFragments))
  where
    foldTags [] st     = pure st
    foldTags (t:ts) st = stepTag t st >>= foldTags ts

    stepTag (TagOpen rawName rawAttrs) st = do
      let tag   = T.toLower rawName
          attrs = [(T.toLower k, v) | (k, v) <- rawAttrs]
      when (length attrs /= Set.size (Set.fromList (map fst attrs))) $
        Left (ContractError ("duplicate attribute on <" <> tag <> ">"))
      when (tag `elem` ["script", "iframe", "object", "embed"]) $
        Left (ContractError ("forbidden runtime tag in zero-JS site: <" <> tag <> ">"))
      when (any (\(k, _) -> "on" `T.isPrefixOf` k) attrs) $
        Left (ContractError ("forbidden inline event handler on <" <> tag <> ">"))
      mapM_ (\(_, v) -> forbidOpsHosts sp ("attribute on <" <> tag <> ">") v) attrs

      ids' <- case lookup "id" attrs of
        Nothing -> pure (stIds st)
        Just ident -> do
          when (T.null ident || ident `Set.member` stIds st) $
            Left (ContractError ("empty or duplicate id: " <> ident))
          pure (Set.insert ident (stIds st))

      links' <- case (tag, lookup "href" attrs) of
        ("a", Just href) -> do
          unless ("#" `T.isPrefixOf` href || "https://" `T.isPrefixOf` href || href == "./") $
            Left (ContractError ("unsupported href scheme: " <> href))
          pure (Set.insert href (stLinks st))
        _ -> pure (stLinks st)

      let canon' = case (tag, lookup "rel" attrs, lookup "href" attrs) of
            ("link", Just "canonical", Just h) -> stCanonicals st <> [h]
            _                                  -> stCanonicals st
          css' = case (tag, lookup "rel" attrs, lookup "href" attrs) of
            ("link", Just "stylesheet", Just h) -> stStylesheets st <> [h]
            _                                   -> stStylesheets st
          lang' = stHasLang st || (tag == "html" && maybe False (not . T.null) (lookup "lang" attrs))
          h1'   = stH1Count st + if tag == "h1" then 1 else 0
          main' = stMainCount st + if tag == "main" then 1 else 0

      pure st
        { stIds         = ids'
        , stLinks       = links'
        , stCanonicals  = canon'
        , stStylesheets = css'
        , stHasLang     = lang'
        , stH1Count     = h1'
        , stMainCount   = main'
        }
    stepTag (TagText txt) st = do
      forbidOpsHosts sp "HTML text" txt
      pure st
    stepTag _ st = pure st

data HtmlState = HtmlState
  { stIds         :: !(Set.Set Text)
  , stLinks       :: !(Set.Set Text)
  , stCanonicals  :: ![Text]
  , stStylesheets :: ![Text]
  , stHasLang     :: !Bool
  , stH1Count     :: !Int
  , stMainCount   :: !Int
  }

initState :: HtmlState
initState = HtmlState Set.empty Set.empty [] [] False 0 0

validateSitemap :: SitePolicy -> ByteString -> Either ContractError ()
validateSitemap sp raw =
  case parseSitemapUrls (1024 * 1024) 100 raw of
    Left err -> Left (ContractError (T.pack err))
    Right locs ->
      unless (locs == [siteCanonicalUrl sp]) $
        Left (ContractError ("sitemap <loc> mismatch: " <> T.intercalate ", " locs))

validateRobots :: SitePolicy -> Text -> Either ContractError ()
validateRobots sp txt = do
  let expected = "Sitemap: " <> siteCanonicalUrl sp <> "sitemap.xml"
      lines'   = filter ("Sitemap:" `T.isPrefixOf`) (map T.strip (T.lines txt))
  unless (lines' == [expected]) $
    Left (ContractError ("robots.txt sitemap directive mismatch: expected " <> expected))

-- | Decode percent-encoded ASCII sequences so obfuscated forbidden hosts fail closed.
percentDecode :: Text -> Text
percentDecode = T.pack . go . T.unpack
  where
    go [] = []
    go ('%':a:b:rest)
      | isHexDigit a && isHexDigit b =
          toEnum (digitToInt a * 16 + digitToInt b) : go rest
    go (c:rest) = c : go rest
