{-# LANGUAGE OverloadedStrings #-}
-- | Pure deterministic Zero-JS HTML renderer hydrating @templates/index.html@.
module Ox0.Site.Render
  ( renderPublicSite
  , escapeHtml
  ) where

import Control.Monad (unless)
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Ox0.Evidence.Types
import Ox0.Policy (Policy (..), SitePolicy (..))
import Ox0.Site.Contract (PublicArtifactSet (..))

requiredSlots :: [Text]
requiredSlots =
  [ "{{FOCUS_ITEMS}}"
  , "{{FEATURED_ITEMS}}"
  , "{{PUBLICATION_ITEMS}}"
  , "{{IMPACT_ITEMS}}"
  ]

renderPublicSite
  :: Policy
  -> Text          -- ^ Template HTML (@templates/index.html@)
  -> ByteString    -- ^ Static stylesheet (@site/styles.css@)
  -> CuratedSiteData
  -> Either String PublicArtifactSet
renderPublicSite pol tmpl cssBytes dat = do
  mapM_
    (\slot ->
      unless (slot `T.isInfixOf` tmpl) $
        Left ("template missing required slot: " <> T.unpack slot))
    requiredSlots
  let renderedHtml =
        T.replace "{{FOCUS_ITEMS}}"       (renderFocusCards (csdFocus dat))
          . T.replace "{{FEATURED_ITEMS}}"    (renderFeaturedCards (csdFeatured dat))
          . T.replace "{{PUBLICATION_ITEMS}}" (renderPublicationRows (csdPublications dat))
          . T.replace "{{IMPACT_ITEMS}}"      (renderImpactRows (csdImpact dat))
          $ tmpl
      canonical = siteCanonicalUrl (polSite pol)
      robots =
        T.unlines
          [ "User-agent: *"
          , "Allow: /"
          , "Sitemap: " <> canonical <> "sitemap.xml"
          ]
      sitemap =
        T.unlines
          [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
          , "<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">"
          , "  <url><loc>" <> escapeHtml canonical <> "</loc></url>"
          , "</urlset>"
          ]
  pure PublicArtifactSet
    { pasIndexHtml  = TE.encodeUtf8 renderedHtml
    , pasStylesCss  = cssBytes
    , pasRobotsTxt  = TE.encodeUtf8 robots
    , pasSitemapXml = TE.encodeUtf8 sitemap
    }

renderFocusCards :: [FocusCard] -> Text
renderFocusCards = T.intercalate "\n" . map renderOne
  where
    renderOne c =
      T.unlines
        [ "            <article class=\"focus-card\">"
        , "              <p class=\"meta-line\">"
            <> escapeHtml (fcardLanguage c)
            <> " <span aria-hidden=\"true\">·</span> "
            <> escapeHtml (fcardCategory c)
            <> " <span aria-hidden=\"true\">·</span> Active Focus</p>"
        , "              <h3><a href=\"" <> escapeHtml (fcardRepoUrl c) <> "\">"
            <> escapeHtml (fcardName c) <> " <span aria-hidden=\"true\">↗</span></a></h3>"
        , "              <p class=\"card-desc\">" <> escapeHtml (fcardDescription c) <> "</p>"
        , "              <details class=\"evidence-disclosure\">"
        , "                <summary>Evidence summary</summary>"
        , "                <p>" <> escapeHtml (fcardHighlight c) <> "</p>"
        , "              </details>"
        , "            </article>"
        ]

renderFeaturedCards :: [FeaturedCard] -> Text
renderFeaturedCards = T.intercalate "\n" . map renderOne
  where
    renderOne c =
      let adoptionMarkup =
            if featDownloads c > 0
              then "<span class=\"num\">" <> escapeHtml (T.pack (show (featDownloads c)) <> "+") <> "</span> Marketplace installs"
              else "<span class=\"num\">" <> escapeHtml (T.pack (show (featStars c))) <> "</span> GitHub stars"
      in T.unlines
           [ "            <article class=\"project-card\">"
           , "              <p class=\"meta-line\">"
               <> escapeHtml (featLanguage c)
               <> " <span aria-hidden=\"true\">·</span> "
               <> escapeHtml (featCategory c)
               <> " <span aria-hidden=\"true\">·</span> "
               <> adoptionMarkup
               <> "</p>"
           , "              <h3><a href=\"" <> escapeHtml (featRepoUrl c) <> "\">"
               <> escapeHtml (featName c) <> " <span aria-hidden=\"true\">↗</span></a></h3>"
           , "              <p class=\"card-desc\">" <> escapeHtml (featDescription c) <> "</p>"
           , "            </article>"
           ]

renderPublicationRows :: [PublicationCard] -> Text
renderPublicationRows = T.intercalate "\n" . map renderOne
  where
    renderOne p =
      T.unlines
        [ "            <li class=\"index-row\">"
        , "              <a href=\"" <> escapeHtml (pubUrl p) <> "\">"
        , "                <span class=\"meta-line\">"
            <> escapeHtml (pubSource p)
            <> " <span aria-hidden=\"true\">·</span> "
            <> escapeHtml (pubHost p)
            <> "</span>"
        , "                <strong>" <> escapeHtml (pubTitle p) <> "</strong>"
        , "              </a>"
        , "            </li>"
        ]

renderImpactRows :: [ImpactCard] -> Text
renderImpactRows = T.intercalate "\n" . map renderOne
  where
    renderOne i =
      T.unlines
        [ "            <li class=\"index-row\">"
        , "              <a href=\"" <> escapeHtml (impUrl i) <> "\">"
        , "                <span class=\"meta-line\">"
            <> escapeHtml (impKindLabel i)
            <> " <span aria-hidden=\"true\">·</span> "
            <> escapeHtml (impRepo i)
            <> " <span aria-hidden=\"true\">·</span> <span class=\"num\">"
            <> escapeHtml (impDate i)
            <> "</span></span>"
        , "                <strong>" <> escapeHtml (impTitle i) <> "</strong>"
        , "              </a>"
        , "            </li>"
        ]

escapeHtml :: Text -> Text
escapeHtml =
  T.concatMap $ \c -> case c of
    '&'  -> "&amp;"
    '<'  -> "&lt;"
    '>'  -> "&gt;"
    '"'  -> "&quot;"
    '\'' -> "&#39;"
    _    -> T.singleton c
