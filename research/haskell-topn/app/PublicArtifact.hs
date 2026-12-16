{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}
module PublicArtifact
  ( Card(..), Render(..), render, stageRendered, artifactManifest, validateManifest, digestBytes
  ) where

import Control.Exception (bracket, bracketOnError)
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
import System.Directory (createDirectory, doesFileExist, getFileSize, listDirectory, pathIsSymbolicLink, removeDirectoryRecursive, removeFile)
import System.FilePath ((</>), takeDirectory)
import System.IO (IOMode(ReadMode), hClose, openBinaryTempFile, withBinaryFile)
#if defined(linux_HOST_OS) || defined(darwin_HOST_OS)
import Foreign.C (CInt(..), CUInt(..), CString, throwErrnoIfMinus1_, withCString)
#endif
#if defined(mingw32_HOST_OS)
import System.Directory (renameDirectory)
#endif
import Text.HTML.TagSoup (Tag(..), parseTags)

data Card = Card { caption :: Text, detail :: Text, label :: Text, target :: Text } deriving (Eq,Show)
data Render = Render
  { focusCards :: [Card], featureCards :: [Card], latestCards :: [Card], notableCards :: [Card]
  , unavailable :: S.Set Text } deriving (Eq,Show)

render :: Text -> Render -> Either String Text
render template rows = do
  validateHtml template
  validateSlots template
  built <- foldReplace template [("FOCUS",2,focusCards rows),
    ("FEATURED",4,featureCards rows),("LATEST",3,latestCards rows),
    ("NOTABLE",4,notableCards rows)]
  validateHtml built
  pure built
  where
    foldReplace current [] = pure current
    foldReplace current ((slot,limit,cards):xs) = do
      unless (length cards <= limit) (Left "card limit exceeded")
      forM_ cards validateCard
      let marker = "<!-- CURATION:" <> slot <> " -->"
          output = if slot `S.member` unavailable rows then "<p class=\"curation-empty\">Source temporarily unavailable.</p>"
            else if null cards then "<p class=\"curation-empty\">No public evidence currently meets the selection criteria.</p>"
            else T.intercalate "\n            " (map (makeCard slot) cards)
      foldReplace (T.replace marker output current) xs
    validateCard c = do
      unless (not (T.null (caption c)) && all allowedDisplay [caption c,detail c,label c]) (Left "invalid card display text")
      unless (T.length (caption c) <= 240 && T.length (label c) <= 100 && T.length (detail c) <= 480 &&
        "https://" `T.isPrefixOf` target c && T.length (target c) <= 8192 &&
        not (T.any (\ch -> ch <= ' ' || ch == '\\' || ch >= '\x7f') (target c)))
        (Left "invalid card boundary")
    makeCard slot c =
      let href = "<a class=\"" <> (if slot == "FOCUS" then "focus-card" else if slot == "FEATURED" then "project-card" else "update-item") <>
            "\" href=\"" <> escape (target c) <> "\">"
          title = escape (caption c)
          body = escape (detail c)
          tag = escape (label c)
      in if slot `elem` ["FOCUS","FEATURED"] then href <> "<span class=\"mini-icon\" aria-hidden=\"true\">&lt;/&gt;</span><h3>" <>
           title <> "</h3><p>" <> body <> "</p></a>"
         else href <> "<span class=\"update-icon\" aria-hidden=\"true\">&#9657;</span><span><small>" <>
           tag <> "</small><strong>" <> title <> "</strong></span></a>"

validateSlots :: Text -> Either String ()
validateSlots template = do
  forM_ (M.keys shapes) $ \s ->
    unless (T.count ("<!-- CURATION:" <> s <> " -->") template == 1) (Left "missing or duplicate template marker")
  (seen,headings) <- audit [] S.empty S.empty (parseTags template)
  unless (seen == M.keysSet shapes && headings == S.fromList [h|(h,_)<-M.elems shapes]) (Left "template slots or headings incomplete")
  where
    shapes = M.fromList [("FOCUS",("focus-title","focus-grid")),("FEATURED",("projects-title","project-grid")),
                         ("LATEST",("updates-title","update-list")),("NOTABLE",("notable-title","update-list"))]
    voids = S.fromList (T.words "area base br col embed hr img input link meta param source track wbr")
    hidden attrs = any (\(k,v) -> k `elem` ["hidden","inert","popover","style"] ||
      (k=="aria-hidden" && T.toLower (T.strip v)=="true")) attrs
    audit stack seen h [] = if null stack then pure (seen,h) else Left "unbalanced template"
    audit stack seen h (TagOpen tag attrs:rest)
      | tag `S.member` voids || "!" `T.isPrefixOf` tag = audit stack seen h rest
      | otherwise = do
          h' <- case (tag,lookup "id" attrs) of
            ("h2",Just ident) | ident `elem` map fst (M.elems shapes) ->
              case [(section,a) | (section,a)<-stack,section=="section"] of
                (_,a):_ | lookup "aria-labelledby" a == Just ident && ident `S.notMember` h &&
                  not (any (hidden . snd) ((tag,attrs):stack)) &&
                  not (any ((`elem` ["svg","math","template","details","dialog","textarea"]) . fst) stack) &&
                  not (any ((`elem` ["role","aria-label","aria-labelledby"]) . fst) attrs) &&
                  any (\token -> case token of TagText t -> not (T.null (T.strip t)); _ -> False)
                    (takeWhile (/= TagClose "h2") rest) -> pure (S.insert ident h)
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

stageRendered :: FilePath -> FilePath -> Text -> IO (M.Map FilePath Text)
stageRendered root destination html = bracket createScratch cleanup $ \(_,scratch) -> do
  let stage = scratch </> "public"
  createDirectory stage
  B.writeFile (stage </> "index.html") (T.encodeUtf8 html)
  forM_ (filter (/="index.html") publicFiles) $ \name -> do
    bytes <- boundedRegular (root </> name)
    B.writeFile (stage </> name) bytes
  verdict <- validateAndStage stage Nothing
  either (ioError . userError) pure verdict
  manifest <- artifactManifest stage
  commit stage destination
  verified <- artifactManifest destination
  unless (manifest == verified) (ioError (userError "committed artifact changed"))
  pure verified
  where
    createScratch = bracketOnError
      (openBinaryTempFile (takeDirectory destination) "ox0-stage")
      (\(marker,h) -> hClose h >> removeFile marker)
      (\(marker,h) -> do
        hClose h
        let scratch = marker <> ".d"
        createDirectory scratch
        pure (marker,scratch))
    cleanup (marker,scratch) = removeDirectoryRecursive scratch >> removeFile marker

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
  file <- doesFileExist p
  sym <- if file then pathIsSymbolicLink p else pure False
  unless (file && not sym) (ioError (userError "invalid public artifact file"))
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

digestBytes :: B.ByteString -> Text
digestBytes = T.pack . concatMap (\w -> [intToDigit (fromIntegral w `div` 16),intToDigit (fromIntegral w `mod` 16)]) . B.unpack . SHA256.hash

validateManifest :: M.Map FilePath Text -> Bool
validateManifest m = M.keysSet m == S.fromList publicFiles && all valid (M.elems m)
  where valid x = T.length x == 64 && T.all (`elem` ("0123456789abcdef"::String)) x
