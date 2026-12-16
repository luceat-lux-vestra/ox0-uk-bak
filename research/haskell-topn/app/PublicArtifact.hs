{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}
module PublicArtifact
  ( Card(..), Presentation(..), Render(..), render, stageRendered, stageRenderedChecked, artifactManifest, validateManifest, digestBytes, renderedManifest
  ) where

import Control.Exception (bracket, bracketOnError, mask_, onException)
import CurationRank (focusCardLimit, featuredCardLimit, notableCardLimit, captionLimit)
import Control.Monad (forM, forM_, unless, when)
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as B
import Data.Char (intToDigit)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import SiteContract
import System.Directory (createDirectory, getFileSize, listDirectory, removeDirectoryRecursive, removeFile)
import System.IO.Error (catchIOError)
import System.FilePath ((</>), takeDirectory)
import System.IO (IOMode(ReadMode), hClose, openBinaryTempFile, withBinaryFile)
#if defined(linux_HOST_OS) || defined(darwin_HOST_OS)
import Foreign.C (CInt(..), CUInt(..), CString, throwErrnoIfMinus1_, withCString)
#endif
#if defined(mingw32_HOST_OS)
import System.Directory (renameDirectory)
#endif
import Text.HTML.TagSoup (Tag(..), parseTags)

data Card = Card { caption :: Text, detail :: Text, label :: Text, target :: Text
                 , presentation :: Presentation } deriving (Eq,Show)
data Presentation = Basic | FocusCounts Int Int | DistributionChannels [Text]
  | ArticleDetails Text | ContributionDetails Text (Maybe Text) deriving (Eq,Show)
data Render = Render
  { focusCards :: [Card], featureCards :: [Card], latestCards :: [Card], notableCards :: [Card]
  , unavailable :: S.Set Text, partialPublications :: [Text] } deriving (Eq,Show)

render :: Text -> Render -> Either String Text
render template rows = do
  validateHtml template
  validateSlots template
  built <- foldReplace template [("FOCUS",focusCardLimit,focusCards rows),
    ("FEATURED",featuredCardLimit,featureCards rows),("LATEST",3,latestCards rows),
    ("NOTABLE",notableCardLimit,notableCards rows)]
  validateHtml built
  pure built
  where
    foldReplace current [] = pure current
    foldReplace current ((slot,limit,cards):xs) = do
      unless (length cards <= limit) (Left "card limit exceeded")
      forM_ cards (validateCard slot)
      let marker = "<!-- CURATION:" <> slot <> " -->"
          output = if slot `S.member` unavailable rows then "<p class=\"curation-empty\">Source temporarily unavailable.</p>"
            else if null cards then "<p class=\"curation-empty\">No public evidence currently meets the selection criteria.</p>"
            else T.intercalate "\n            " (map (makeCard slot) cards)
          missing = partialPublications rows
          sectionOutput | slot == "LATEST" && not (null missing) && slot `S.notMember` unavailable rows =
                            output <> "\n            <p class=\"curation-empty\">Updates temporarily unavailable: " <>
                            escape (T.intercalate ", " missing) <> ".</p>"
                        | otherwise = output
      unless (all allowedDisplay missing && length missing <= 3 && length missing == S.size (S.fromList missing))
        (Left "invalid publication availability labels")
      foldReplace (T.replace marker sectionOutput current) xs
    validateCard slot c = do
      unless (not (T.null (T.strip (caption c))) && all allowedPublicDisplay [caption c,detail c,label c]) (Left "invalid card display text")
      unless (T.length (caption c) <= captionLimit && T.length (label c) <= (if slot == "NOTABLE" then notableLabelLimit else 100) && T.length (detail c) <= 480 &&
        safeUrl (target c)) (Left "invalid card boundary")
      case presentation c of
        Basic -> pure ()
        FocusCounts n days -> unless (slot == "FOCUS" && n > 0 && days > 0 && days <= n) (Left "invalid focus evidence counts")
        DistributionChannels xs -> unless (slot == "FEATURED" && not (null xs) && length xs == S.size (S.fromList xs) &&
          all (`elem` ["GitHub Release","JetBrains Marketplace"]) xs) (Left "invalid distribution evidence")
        ArticleDetails evidence -> unless (slot == "LATEST" && allowedDisplay evidence && T.length evidence <= 100)
          (Left "invalid publication evidence")
        ContributionDetails date fix -> unless (slot == "NOTABLE" && T.length date == 10 && T.all (`elem` ("0123456789-"::String)) date &&
          maybe True (\u -> safeUrl u && "https://github.com/" `T.isPrefixOf` u) fix) (Left "invalid contribution evidence")
    safeUrl u = "https://" `T.isPrefixOf` u && T.length u <= 8192 && not (T.any (\c -> c <= ' ' || c == '\\' || c >= '\x7f') u)
    makeCard slot c =
      let href cls = "<a class=\"" <> cls <> "\" href=\"" <> escape (target c) <> "\">"
          title = escape (caption c)
          body = escape (detail c)
          tag = escape (label c)
          count n word = T.pack (show n) <> " " <> word
          tags xs = "<div class=\"tags\">" <> T.concat ["<span>" <> escape x <> "</span>"|x<-xs] <> "</div>"
          icon symbol = "<span class=\"update-icon\" aria-hidden=\"true\">"<>symbol<>"</span>"
      in case presentation c of
        FocusCounts n days -> href "feature-card" <> "<div class=\"card-icon\" aria-hidden=\"true\">◇</div><div><h3>" <>
          title <> "</h3> <p>" <> body <> "</p> " <> tags
          [count n ("completed " <> if n == 1 then "activity" else "activities"),
           count days ("active " <> if days == 1 then "day" else "days")] <>
          "</div><span class=\"arrow\" aria-hidden=\"true\">→</span></a>"
        DistributionChannels xs -> href "project-card" <> "<h3>" <> title <> " <small aria-hidden=\"true\">↗</small></h3> <p>" <>
          body <> "</p> " <> tags xs <> "</a>"
        ArticleDetails evidence -> href "update-item" <> icon (case label c of "Knowledge" -> "▱"; "Research" -> "△"; "Writing" -> "✎"; _ -> "•") <>
          "<span><small>" <> tag <> "</small> <strong>" <> title <> "</strong> " <>
          (if T.null evidence then "" else "<em>" <> escape evidence <> "</em>") <> "</span></a>"
        ContributionDetails date fix ->
          "<article class=\"update-item\">" <> icon "◇" <> "<div><small>" <> tag <>
          "</small> <a href=\"" <> escape (target c) <> "\"><strong>" <> title <> "</strong></a> <em>" <> escape date <> "</em>" <>
          maybe "" (\u -> "<a class=\"text-link\" href=\"" <> escape u <> "\">View upstream fix ↗</a>") fix <>
          "</div></article>"
        Basic -> href (if slot == "FOCUS" then "feature-card" else if slot == "FEATURED" then "project-card" else "update-item") <>
          "<span><small>" <> tag <> "</small><strong>" <> title <> "</strong></span></a>"

validateSlots :: Text -> Either String ()
validateSlots template = do
  forM_ (M.keys shapes) $ \s ->
    unless (T.count ("<!-- CURATION:" <> s <> " -->") template == 1) (Left "missing or duplicate template marker")
  (seen,headings) <- audit [] S.empty S.empty (map normalize (parseTags template))
  unless (seen == M.keysSet shapes && headings == S.fromList [h|(h,_)<-M.elems shapes]) (Left "template slots or headings incomplete")
  where
    shapes = M.fromList [("FOCUS",("focus-title","focus-grid")),("FEATURED",("projects-title","project-grid")),
                         ("LATEST",("updates-title","update-list")),("NOTABLE",("notable-title","update-list"))]
    voids = S.fromList (T.words "area base br col embed hr img input link meta param source track wbr")
    hidden attrs = any (\(k,v) -> k `elem` ["hidden","inert","popover","style"] ||
      (k=="aria-hidden" && T.toLower (T.strip v)=="true")) attrs
    normalize (TagOpen tag attrs) = TagOpen (T.toLower tag) [(T.toLower k,v)|(k,v)<-attrs]
    normalize (TagClose tag) = TagClose (T.toLower tag)
    normalize t = t
    alternate attrs = any ((`elem` ["role","aria-label","aria-labelledby"]) . fst) attrs
    inline = S.fromList (T.words "span em strong b i small mark code abbr bdi bdo cite data dfn kbd q s samp sub sup time u var")
    visibleHeading = findText []
      where
        findText _ [] = False
        findText _ (TagClose "h2":_) = False
        findText stack (TagOpen t attrs:rest) =
          findText ((t,t `S.member` inline && not (hidden attrs || alternate attrs)):stack) rest
        findText ((open,_):stack) (TagClose t:rest) | t == open = findText stack rest
        findText stack (TagText t:rest) =
          (not (T.null (T.strip t)) && all snd stack) || findText stack rest
        findText stack (_:rest) = findText stack rest
    audit stack seen h [] = if null stack then pure (seen,h) else Left "unbalanced template"
    audit stack seen h (TagOpen tag attrs:rest)
      | tag == "style" = case break (== TagClose "style") rest of
          (_, _ : more) -> audit stack seen h more
          _ -> Left "unclosed stylesheet text"
      | tag `S.member` voids || "!" `T.isPrefixOf` tag = audit stack seen h rest
      | otherwise = do
          unless (length attrs == S.size (S.fromList (map fst attrs))) (Left "duplicate authored template attribute")
          h' <- case (tag,lookup "id" attrs) of
            ("h2",Just ident) | ident `elem` map fst (M.elems shapes) ->
              case [(section,a) | (section,a)<-stack,section=="section"] of
                (_,a):_ | lookup "aria-labelledby" a == Just ident && ident `S.notMember` h &&
                  not (any (hidden . snd) ((tag,attrs):stack)) &&
                  not (any ((`elem` ["svg","math","template","details","dialog","textarea"]) . fst) stack) &&
                  not (alternate attrs) && visibleHeading rest -> pure (S.insert ident h)
                _ -> Left "template accessible heading mismatch"
            _ -> pure h
          audit ((tag,attrs):stack) seen h' rest
    audit stack seen h (TagClose tag:rest)
      | tag `S.member` voids = audit stack seen h rest
      | otherwise = case stack of
          (top,_):outer | top == tag -> audit outer seen h rest
          _ -> Left "unbalanced template"
    audit stack seen h (TagComment comment:rest) = case T.stripPrefix "CURATION:" (T.strip comment) of
      Nothing -> audit stack seen h rest
      Just s -> case (M.lookup s shapes,stack) of
        (Just (heading,grid),("div",cardAttrs):("section",sectionAttrs):_ )
          | s `S.notMember` seen && lookup "class" cardAttrs == Just grid && lookup "aria-labelledby" sectionAttrs == Just heading &&
            heading `S.member` h && not (any (hidden . snd) stack) &&
            reverse (map fst stack) == ["html","body","main","div",if s == "LATEST" then "aside" else "div","section","div"] ->
              audit stack (S.insert s seen) h rest
        _ -> Left "template marker is in the wrong context"
    audit stack seen h (_:rest) = audit stack seen h rest

escape :: Text -> Text
escape = T.concatMap $ \c -> case c of
  '&' -> "&amp;"
  '<' -> "&lt;"
  '>' -> "&gt;"
  '"' -> "&quot;"
  '\'' -> "&#39;"
  _ -> T.singleton c

-- Maximum provider slug: 39-character owner, slash, 100-character repository.
-- Keep the complete identity with the longest Notable outcome prefix.
notableLabelLimit :: Int
notableLabelLimit = 39 + 1 + 100 + T.length "Verified upstream fix · "

stageRendered :: FilePath -> FilePath -> Text -> IO (M.Map FilePath Text)
stageRendered root destination html =
  stageRenderedChecked root destination html Nothing (const (pure (pure (),pure ())))

-- Check any required digest before publication, and prepare optional state
-- while the destination is still absent. When committing both fails, move
-- only the directory just installed back into our private scratch area.
stageRenderedChecked :: FilePath -> FilePath -> Text -> Maybe (M.Map FilePath Text) ->
  (M.Map FilePath Text -> IO (IO (), IO ())) -> IO (M.Map FilePath Text)
stageRenderedChecked root destination html expected prepare = bracket createScratch cleanup $ \(_,scratch) -> do
  let stage = scratch </> "public"
  createDirectory stage
  B.writeFile (stage </> "index.html") (T.encodeUtf8 html)
  forM_ (filter (/="index.html") publicFiles) $ \name -> do
    bytes <- boundedRegular (root </> name)
    B.writeFile (stage </> name) bytes
  verdict <- validateAndStage stage Nothing
  either (ioError . userError) pure verdict
  manifest <- artifactManifest stage
  unless (maybe True (==manifest) expected) (ioError (userError "staged public artifact changed"))
  bracket (prepare manifest) snd $ \(save,_) -> mask_ $ do
    commit stage destination
    save `onException` commit destination stage
  -- The staged bytes were hashed before the atomic no-replace rename.
  -- No post-commit read or scratch cleanup can turn success into a failed retry.
  pure manifest
  where
    createScratch = bracketOnError
      (openBinaryTempFile (takeDirectory destination) "ox0-stage")
      (\(marker,h) -> hClose h >> removeFile marker)
      (\(marker,h) -> do
        hClose h
        let scratch = marker <> ".d"
        createDirectory scratch
        pure (marker,scratch))
    cleanup (marker,scratch) = do
      catchIOError (removeDirectoryRecursive scratch) (const (pure ()))
      catchIOError (removeFile marker) (const (pure ()))

#if defined(linux_HOST_OS)
foreign import ccall unsafe "renameat2" renameExcl :: CInt -> CString -> CInt -> CString -> CUInt -> IO CInt
commit :: FilePath -> FilePath -> IO ()
commit from to = withCString from $ \a -> withCString to $ \b ->
  throwErrnoIfMinus1_ "commit without replacement" (renameExcl (-100) a (-100) b 1)
#elif defined(darwin_HOST_OS)
foreign import ccall unsafe "renamex_np" renameExcl :: CString -> CString -> CUInt -> IO CInt
commit :: FilePath -> FilePath -> IO ()
commit from to = withCString from $ \a -> withCString to $ \b ->
  throwErrnoIfMinus1_ "commit without replacement" (renameExcl a b 4)
#elif defined(mingw32_HOST_OS)
commit :: FilePath -> FilePath -> IO ()
commit = renameDirectory
#else
commit :: FilePath -> FilePath -> IO ()
commit _ _ = ioError (userError "atomic no-replace commit unavailable")
#endif

boundedRegular :: FilePath -> IO B.ByteString
boundedRegular p = do
  regular <- regularPublicFile p
  unless regular (ioError (userError "invalid public artifact file"))
  bytes <- getFileSize p
  unless (bytes > 0 && bytes <= 4194304) (ioError (userError "public artifact file limit exceeded"))
  withBinaryFile p ReadMode $ \h -> do
    let cap = 4194304
    b <- B.hGet h (cap+1)
    when (B.null b || B.length b > cap) (ioError (userError "public artifact file limit exceeded"))
    pure b

artifactManifest :: FilePath -> IO (M.Map FilePath Text)
artifactManifest path = do
  names <- listDirectory path
  unless (S.fromList names == S.fromList publicFiles) (ioError (userError "unexpected public artifact manifest files"))
  M.fromList <$> forM publicFiles (\name -> do b <- boundedRegular (path </> name); pure (name,digestBytes b))

renderedManifest :: FilePath -> Text -> IO (M.Map FilePath Text)
renderedManifest root html = M.fromList <$> forM publicFiles (\name -> do
  bytes <- if name == "index.html" then pure (T.encodeUtf8 html) else boundedRegular (root </> name)
  pure (name,digestBytes bytes))

digestBytes :: B.ByteString -> Text
digestBytes = T.pack . concatMap (\w -> [intToDigit (fromIntegral w `div` 16),intToDigit (fromIntegral w `mod` 16)]) . B.unpack . SHA256.hash

validateManifest :: M.Map FilePath Text -> Bool
validateManifest m = M.keysSet m == S.fromList publicFiles && all valid (M.elems m)
  where valid x = T.length x == 64 && T.all (`elem` ("0123456789abcdef"::String)) x
