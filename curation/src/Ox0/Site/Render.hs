{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Template slot verification and HTML card rendering driven by 'Ox0.Policy'.
module Ox0.Site.Render
  ( Card (..)
  , Presentation (..)
  , Render (..)
  , renderSite
  , validateSlots
  , notableLabelLimit
  ) where

import Control.Monad (forM_, unless)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Ox0.Policy
import Ox0.Site.Contract (allowedDisplay, allowedPublicDisplay, validateHtml)
import Text.HTML.TagSoup (Tag (..), parseTags)

data Card = Card
  { cardCaption      :: !Text
  , cardDetail       :: !Text
  , cardLabel        :: !Text
  , cardTarget       :: !Text
  , cardPresentation :: !Presentation
  } deriving (Eq, Show)

data Presentation
  = Basic
  | FocusCounts !Int !Int
  | DistributionChannels ![Text]
  | ArticleDetails !Text
  | ContributionDetails !Text !(Maybe Text)
  deriving (Eq, Show)

data Render = Render
  { focusCards          :: ![Card]
  , featureCards        :: ![Card]
  , latestCards         :: ![Card]
  , notableCards        :: ![Card]
  , unavailable         :: !(S.Set Text)
  , partialPublications :: ![Text]
  } deriving (Eq, Show)

-- | Maximum GitHub slug (39-char owner + '/' + 100-char repo) plus longest Notable tag.
notableLabelLimit :: Int
notableLabelLimit = 39 + 1 + 100 + T.length "Verified upstream fix · "

renderSite :: Policy -> Text -> Render -> Either String Text
renderSite pol template rows = do
  validateHtml template
  validateSlots template
  let fp = polFocus pol
      pf = polPortfolio pol
      pub = polPublications pol
      imp = polImpact pol
      slots =
        [ ("FOCUS",    focusSlots fp,                              focusCards rows)
        , ("FEATURED", pfSlots pf,                                 featureCards rows)
        , ("LATEST",   pubMaxItems pub,                            latestCards rows)
        , ("NOTABLE",  impReportSlots imp + impOutcomeSlots imp,   notableCards rows)
        ]
  built <- foldReplace template slots
  validateHtml built
  pure built
  where
    maxTitle = pubMaxTitleChars (polPublications pol)
    maxDesc  = pfMaxDescChars (polPortfolio pol)
    maxSources = max 1 (length (pubSources (polPublications pol)))

    foldReplace current [] = pure current
    foldReplace current ((slot, limit, cards) : xs) = do
      unless (length cards <= limit) (Left ("card limit exceeded for " <> T.unpack slot))
      forM_ cards (validateCard slot)
      let marker = "<!-- CURATION:" <> slot <> " -->"
          output
            | slot `S.member` unavailable rows =
                "<p class=\"curation-empty\">Source temporarily unavailable.</p>"
            | null cards =
                "<p class=\"curation-empty\">No public evidence currently meets the selection criteria.</p>"
            | otherwise =
                T.intercalate "\n            " (map (makeCard slot) cards)
          missing = partialPublications rows
          sectionOutput
            | slot == "LATEST" && not (null missing) && slot `S.notMember` unavailable rows =
                output
                  <> "\n            <p class=\"curation-empty\">Updates temporarily unavailable: "
                  <> escape (T.intercalate ", " missing)
                  <> ".</p>"
            | otherwise = output
      unless
        (all allowedDisplay missing
          && length missing <= maxSources
          && length missing == S.size (S.fromList missing))
        (Left "invalid publication availability labels")
      foldReplace (T.replace marker sectionOutput current) xs

    validateCard slot c = do
      unless
        (not (T.null (T.strip (cardCaption c)))
          && all allowedPublicDisplay [cardCaption c, cardDetail c, cardLabel c])
        (Left "invalid card display text")
      unless
        (T.length (cardCaption c) <= maxTitle
          && T.length (cardLabel c) <= (if slot == "NOTABLE" then notableLabelLimit else 100)
          && T.length (cardDetail c) <= maxDesc
          && safeUrl (cardTarget c))
        (Left "invalid card boundary")
      case cardPresentation c of
        Basic -> pure ()
        FocusCounts n days ->
          unless (slot == "FOCUS" && n > 0 && days > 0 && days <= n)
            (Left "invalid focus evidence counts")
        DistributionChannels xs ->
          unless
            (slot == "FEATURED"
              && not (null xs)
              && length xs == S.size (S.fromList xs)
              && all (`elem` ["GitHub Release", "JetBrains Marketplace"]) xs)
            (Left "invalid distribution evidence")
        ArticleDetails evidence ->
          unless (slot == "LATEST" && allowedDisplay evidence && T.length evidence <= 100)
            (Left "invalid publication evidence")
        ContributionDetails date fix ->
          unless
            (slot == "NOTABLE"
              && T.length date == 10
              && T.all (`elem` ("0123456789-" :: String)) date
              && maybe True (\u -> safeUrl u && "https://github.com/" `T.isPrefixOf` u) fix)
            (Left "invalid contribution evidence")

    safeUrl u =
      "https://" `T.isPrefixOf` u
        && T.length u <= 8192
        && not (T.any (\c -> c <= ' ' || c == '\\' || c >= '\x7f') u)

    makeCard slot c =
      let href cls = "<a class=\"" <> cls <> "\" href=\"" <> escape (cardTarget c) <> "\">"
          title = escape (cardCaption c)
          body = escape (cardDetail c)
          tag = escape (cardLabel c)
          count n word = T.pack (show n) <> " " <> word
          tags xs = "<div class=\"tags\">" <> T.concat ["<span>" <> escape x <> "</span>" | x <- xs] <> "</div>"
          icon symbol = "<span class=\"update-icon\" aria-hidden=\"true\">" <> symbol <> "</span>"
      in case cardPresentation c of
        FocusCounts n days ->
          href "feature-card"
            <> "<div class=\"card-icon\" aria-hidden=\"true\">◇</div><div><h3>"
            <> title <> "</h3> <p>" <> body <> "</p> "
            <> tags
                 [ count n ("completed " <> if n == 1 then "activity" else "activities")
                 , count days ("active " <> if days == 1 then "day" else "days")
                 ]
            <> "</div><span class=\"arrow\" aria-hidden=\"true\">→</span></a>"
        DistributionChannels xs ->
          href "project-card"
            <> "<h3>" <> title <> " <small aria-hidden=\"true\">↗</small></h3> <p>"
            <> body <> "</p> " <> tags xs <> "</a>"
        ArticleDetails evidence ->
          href "update-item"
            <> icon (case cardLabel c of
                      "Knowledge" -> "▱"
                      "Research"  -> "△"
                      "Writing"   -> "✎"
                      _           -> "•")
            <> "<span><small>" <> tag <> "</small> <strong>" <> title <> "</strong> "
            <> (if T.null evidence then "" else "<em>" <> escape evidence <> "</em>")
            <> "</span></a>"
        ContributionDetails date fix ->
          "<article class=\"update-item\">" <> icon "◇"
            <> "<div><small>" <> tag <> "</small> <a href=\"" <> escape (cardTarget c)
            <> "\"><strong>" <> title <> "</strong></a> <em>" <> escape date <> "</em>"
            <> maybe "" (\u -> "<a class=\"text-link\" href=\"" <> escape u <> "\">View upstream fix ↗</a>") fix
            <> "</div></article>"
        Basic ->
          href (if slot == "FOCUS" then "feature-card" else if slot == "FEATURED" then "project-card" else "update-item")
            <> "<span><small>" <> tag <> "</small><strong>" <> title <> "</strong></span></a>"

validateSlots :: Text -> Either String ()
validateSlots template = do
  forM_ (M.keys shapes) $ \s ->
    unless (T.count ("<!-- CURATION:" <> s <> " -->") template == 1)
      (Left "missing or duplicate template marker")
  (seen, headings) <- audit [] S.empty S.empty (map normalize (parseTags template))
  unless (seen == M.keysSet shapes && headings == S.fromList [h | (h, _) <- M.elems shapes])
    (Left "template slots or headings incomplete")
  where
    shapes = M.fromList
      [ ("FOCUS",    ("focus-title",    "focus-grid"))
      , ("FEATURED", ("projects-title", "project-grid"))
      , ("LATEST",   ("updates-title",  "update-list"))
      , ("NOTABLE",  ("notable-title",  "update-list"))
      ]
    voids = S.fromList (T.words "area base br col embed hr img input link meta param source track wbr")
    hidden attrs = any (\(k, v) -> k `elem` ["hidden", "inert", "popover", "style"]
      || (k == "aria-hidden" && T.toLower (T.strip v) == "true")) attrs
    normalize (TagOpen tag attrs) = TagOpen (T.toLower tag) [(T.toLower k, v) | (k, v) <- attrs]
    normalize (TagClose tag) = TagClose (T.toLower tag)
    normalize t = t
    alternate attrs = any ((`elem` ["role", "aria-label", "aria-labelledby"]) . fst) attrs
    inline = S.fromList (T.words "span em strong b i small mark code abbr bdi bdo cite data dfn kbd q s samp sub sup time u var")
    visibleHeading = findText []
      where
        findText _ [] = False
        findText _ (TagClose "h2" : _) = False
        findText stack (TagOpen t attrs : rest) =
          findText ((t, t `S.member` inline && not (hidden attrs || alternate attrs)) : stack) rest
        findText ((open, _) : stack) (TagClose t : rest) | t == open = findText stack rest
        findText stack (TagText t : rest) =
          (not (T.null (T.strip t)) && all snd stack) || findText stack rest
        findText stack (_ : rest) = findText stack rest
    audit stack seen h [] = if null stack then pure (seen, h) else Left "unbalanced template"
    audit stack seen h (TagOpen tag attrs : rest)
      | tag `elem` ["style", "textarea", "xmp", "noembed", "noframes"] = Left "unsupported authored text element"
      | tag `S.member` voids || "!" `T.isPrefixOf` tag = audit stack seen h rest
      | otherwise = do
          unless (length attrs == S.size (S.fromList (map fst attrs)))
            (Left "duplicate authored template attribute")
          h' <- case (tag, lookup "id" attrs) of
            ("h2", Just ident) | ident `elem` map fst (M.elems shapes) ->
              case [(section, a) | (section, a) <- stack, section == "section"] of
                (_, a) : _
                  | lookup "aria-labelledby" a == Just ident
                  , ident `S.notMember` h
                  , not (any (hidden . snd) ((tag, attrs) : stack))
                  , not (any ((`elem` ["svg", "math", "template", "details", "dialog", "textarea"]) . fst) stack)
                  , not (alternate attrs)
                  , visibleHeading rest -> pure (S.insert ident h)
                _ -> Left "template accessible heading mismatch"
            _ -> pure h
          audit ((tag, attrs) : stack) seen h' rest
    audit stack seen h (TagClose tag : rest)
      | tag `S.member` voids = audit stack seen h rest
      | otherwise = case stack of
          (top, _) : outer | top == tag -> audit outer seen h rest
          _ -> Left "unbalanced template"
    audit stack seen h (TagComment comment : rest) = case T.stripPrefix "CURATION:" (T.strip comment) of
      Nothing -> audit stack seen h rest
      Just s -> case (M.lookup s shapes, stack) of
        (Just (heading, grid), ("div", cardAttrs) : ("section", sectionAttrs) : _)
          | s `S.notMember` seen
          , lookup "class" cardAttrs == Just grid
          , lookup "aria-labelledby" sectionAttrs == Just heading
          , heading `S.member` h
          , not (any (hidden . snd) stack)
          , reverse (map fst stack) == ["html", "body", "main", "div", if s == "LATEST" then "aside" else "div", "section", "div"] ->
              audit stack (S.insert s seen) h rest
        _ -> Left "template marker is in the wrong context"
    audit stack seen h (_ : rest) = audit stack seen h rest

escape :: Text -> Text
escape = T.concatMap $ \case
  '&'  -> "&amp;"
  '<'  -> "&lt;"
  '>'  -> "&gt;"
  '"'  -> "&quot;"
  '\'' -> "&#39;"
  c    -> T.singleton c
