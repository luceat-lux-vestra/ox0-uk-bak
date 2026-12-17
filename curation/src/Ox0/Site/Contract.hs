{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
module Ox0.Site.Contract (validateAndStage, validateHtml, validateSitemap, allowedDisplay, allowedPublicDisplay, publicFiles, regularPublicFile, readUtf8Template) where

import Control.Exception (bracketOnError)
import Control.Monad (forM, forM_, unless, when)
import qualified Data.ByteString as B
import Data.Char (GeneralCategory(Format), chr, digitToInt, generalCategory, isAlpha, isHexDigit, ord)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as E
import Data.Word (Word8)
import System.Directory (createDirectory, createDirectoryIfMissing, listDirectory, removeDirectoryRecursive)
import System.FilePath ((</>), takeDirectory)
import System.IO.Error (catchIOError)
#if defined(mingw32_HOST_OS)
import System.Directory (doesFileExist, pathIsSymbolicLink)
#else
import System.Posix.Files (getSymbolicLinkStatus, isRegularFile)
#endif
import System.IO (IOMode(ReadMode), withBinaryFile)
import Text.HTML.TagSoup (Tag(..), ParseOptions(..), parseOptions, parseTagsOptions, renderTags)

publicFiles :: [FilePath]
publicFiles = ["index.html","styles.css","robots.txt","sitemap.xml"]

canonical :: Text
canonical = "https://ox0.uk/"

list :: Text -> S.Set Text
list = S.fromList . T.words

require :: Bool -> String -> Either String ()
require yes reason = unless yes (Left reason)

publicText :: Text -> Bool
publicText txt = all (\h -> not (h `T.isInfixOf` T.toCaseFold txt)) ["npm.ox0.uk","stats.ox0.uk","syncthing.ox0.uk"]

containsRange :: [(Int, Int)] -> Char -> Bool
containsRange rs c = any (\(lo,hi) -> lo <= n && n <= hi) rs where n = ord c

publicChars :: Text -> Bool
publicChars = not . T.any (containsRange [(0x1100,0x11ff),(0x302e,0x302f),(0x3130,0x318f),
  (0x3200,0x321e),(0x3260,0x327f),(0xa960,0xa97f),(0xac00,0xd7a3),(0xd7b0,0xd7ff),
  (0xd800,0xdfff),(0xffa0,0xffdc)])

-- The landing page is English/Latin-script; the linked article may be Korean.
allowedDisplay :: Text -> Bool
allowedDisplay x = publicChars x && T.all (\c -> generalCategory c /= Format &&
  (not (isAlpha c) || containsRange latinRanges c)) x

allowedPublicDisplay :: Text -> Bool
allowedPublicDisplay x = publicText x && allowedDisplay x

-- Generated once from Unicode character names and kept as policy data so the
-- build and runtime do not need a second language or a Unicode database fetch.
latinRanges :: [(Int,Int)]
latinRanges = [(0x41,0x5a),(0x61,0x7a),(0xc0,0xd6),(0xd8,0xf6),(0xf8,0x2af),(0x1d00,0x1d25),(0x1d62,0x1d65),(0x1d6b,0x1d77),(0x1d79,0x1d9a),(0x1e00,0x1eff),(0x2071,0x2071),(0x207f,0x207f),(0x2090,0x209c),(0x2184,0x2184),(0x2c60,0x2c7c),(0x2c7e,0x2c7f),(0xa722,0xa76f),(0xa771,0xa787),(0xa78b,0xa7ca),(0xa7d0,0xa7d1),(0xa7d3,0xa7d3),(0xa7d5,0xa7d9),(0xa7f5,0xa7f7),(0xa7fa,0xa7ff),(0xab30,0xab5a),(0xab60,0xab64),(0xab66,0xab68),(0xfb00,0xfb06),(0xff21,0xff3a),(0xff41,0xff5a),(0x1df00,0x1df1e),(0x1df25,0x1df2a)]

data Audit = Audit
  { documentIds :: S.Set Text, activeIds :: S.Set Text, links :: S.Set Text
  , canonicals :: [Text], stylesheets :: [Text], h1Count :: Int, mainCount :: Int
  , texts :: [Text], scopes :: [Int], foreignElements :: [Text] }

initial :: Audit
initial = Audit S.empty S.empty S.empty [] [] 0 0 [] [0] []

data Positioned = Positioned Int Int (Tag Text)

tokenize :: Text -> [Positioned]
tokenize = go . parseTagsOptions (parseOptions {optTagPosition=True}) where
  go (TagPosition row col:t:ts) = Positioned row col t : go ts
  go (_:ts) = go ts
  go [] = []

lowerAscii :: Text -> Text
lowerAscii = T.map (\c -> if c >= 'A' && c <= 'Z' then chr (ord c + 32) else c)

walk :: Audit -> [Positioned] -> Either String Audit
walk s [] = Right s
walk s (Positioned _ _ (TagText t):xs) = do
  require (publicText t) "operations host in HTML text"
  walk s{texts=t:texts s} xs
walk s (Positioned row col (TagOpen raw attrs):xs) = do
  let tag = lowerAscii raw
      attrs' = [(lowerAscii k,v) | (k,v) <- attrs]
      syntheticClose = case xs of
        Positioned r c (TagClose close):rest | r == row && c == col && lowerAscii close == tag -> Just rest
        _ -> Nothing
  y <- openTag s tag attrs'
  if null (foreignElements y) && tag `S.member` rawText
    then do
      let input = maybe xs id syntheticClose
          (region, ending) = break (\(Positioned _ _ t) -> case t of TagClose n -> lowerAscii n == tag; _ -> False) input
          literal = T.concat [case t of TagText v -> v; _ -> renderTags [t]
            | Positioned _ _ t <- region]
      require (all plainTitleText region) "authored title must contain plain text"
      require (allowedDisplay literal) "invalid public text characters"
      require (not (null ending)) "unclosed text-only context"
      require (publicText literal) "operations host in HTML text"
      walk y{texts=literal:texts y} (drop 1 ending)
    else case syntheticClose of
      Nothing -> walk y xs
      Just rest | tag `elem` ["template","datalist"] && null (foreignElements y) -> walk y rest
                | otherwise -> closeTag y tag >>= \z -> walk z rest
walk s (Positioned _ _ (TagClose tag):xs) = closeTag s (lowerAscii tag) >>= \z -> walk z xs
walk s (_:xs) = walk s xs

plainTitleText :: Positioned -> Bool
plainTitleText (Positioned _ _ (TagText _)) = True
plainTitleText _ = False

rawText, foreignDecorations, foreignText, displayAttributes, nonDisplayInputs, socialMetadata, displayMetadata :: S.Set Text
rawText = list "title"
foreignDecorations = list "svg math g path rect circle ellipse line polyline polygon title desc defs lineargradient radialgradient stop clippath mask text tspan mrow mi mn mo ms mtext mspace mfrac msqrt mroot msub msup msubsup mover munder munderover mtable mtr mtd"
foreignText = list "title desc mi mn mo ms mtext"
displayAttributes = list "alt title aria-label aria-description aria-valuetext aria-roledescription aria-placeholder aria-braillelabel aria-brailleroledescription placeholder label summary"
nonDisplayInputs = list "hidden checkbox radio file image range color"
socialMetadata = list "og:title og:description og:site_name og:image:alt twitter:title twitter:description twitter:image:alt"
displayMetadata = S.union socialMetadata (list "description author keywords application-name")

closeTag :: Audit -> Text -> Either String Audit
closeTag s tag = case foreignElements s of
  top:rest -> do
    require (tag /= "template" && tag /= "datalist") "unsupported foreign template or datalist"
    require (tag == top) "unbalanced foreign decoration"
    pure s{foreignElements=rest}
  [] -> pure s{scopes=case (tag,scopes s) of
    ("template",_:outer@(_:_)) -> outer
    ("datalist",n:outer) -> max 0 (n-1):outer
    _ -> scopes s}

openTag :: Audit -> Text -> [(Text,Text)] -> Either String Audit
openTag s tag pairs = do
  let attrMap = M.fromList pairs
      get k = M.findWithDefault "" k attrMap
      foreignNode = not (null (foreignElements s)) || tag `elem` ["svg","math"]
      scope = case (tag,scopes s) of
        ("template",xs) -> 0:xs
        ("datalist",n:xs) -> (n+1):xs
        (_,xs) -> xs
      isActive = case scope of [_] -> True; _ -> False
      activeHtml = isActive && not foreignNode
      sharesIds = isActive || (tag == "template" && case scope of [_,_] -> True; _ -> False)
      rootId = get "id"
      display k = k `S.member` displayAttributes ||
        (k == "abbr" && tag == "th") ||
        (k == "value" && tag == "input" && not (lowerAscii (get "type") `S.member` nonDisplayInputs)) ||
        (k == "value" && tag == "option" && case scope of n:_ -> n > 0; _ -> False) ||
        (k == "content" && tag == "meta" &&
          (lowerAscii (get "name") `S.member` displayMetadata || lowerAscii (get "property") `S.member` socialMetadata))
      navigation = get "href"
  require (length pairs == M.size attrMap) "duplicate attribute"
  case foreignElements s of
    parent:_ -> do
      require (tag `notElem` ["template","datalist"]) "unsupported foreign template or datalist"
      require (tag `S.member` foreignDecorations && parent `S.notMember` foreignText) "unsupported foreign decoration"
    [] -> pure ()
  forM_ pairs $ \(k,v) -> do
    require (publicText (percentDecode v)) "operations host in HTML attribute"
    require (publicChars v && (not (display k) || allowedDisplay v)) "invalid public attribute characters"
  require (tag /= "base") "document base URL is unsupported"
  require (tag `notElem` ["style","textarea","xmp","noembed","noframes"]) "unsupported authored text element"
  require (tag `notElem` ["script","iframe","object","embed","noscript","plaintext"]) ("runtime content: " <> T.unpack tag)
  require (not (any (T.isPrefixOf "on" . fst) pairs)) "inline event handler"
  when (M.member "id" attrMap) $ require (rootId /= "" && (not sharesIds || rootId `S.notMember` documentIds s)) "duplicate or empty id"
  when (tag == "html" && activeHtml) $ require (not (T.null (get "lang"))) "missing document language"
  when (tag == "a") $ require (navigation == "./" || "#" `T.isPrefixOf` navigation || "https://" `T.isPrefixOf` navigation) "unsupported navigation"
  pure s
    { scopes=scope
    , foreignElements=if foreignNode then tag:foreignElements s else foreignElements s
    , documentIds=if sharesIds && rootId /= "" then S.insert rootId (documentIds s) else documentIds s
    , activeIds=if activeHtml && rootId /= "" then S.insert rootId (activeIds s) else activeIds s
    , links=if activeHtml && tag == "a" then S.insert navigation (links s) else links s
    , canonicals=if activeHtml && tag == "link" && get "rel" == "canonical" then navigation:canonicals s else canonicals s
    , stylesheets=if activeHtml && tag == "link" && get "rel" == "stylesheet" then navigation:stylesheets s else stylesheets s
    , h1Count=h1Count s + fromEnum (activeHtml && tag == "h1")
    , mainCount=mainCount s + fromEnum (activeHtml && tag == "main") }

percentDecode :: Text -> Text
percentDecode = E.decodeUtf8With (\_ _ -> Just '\xfffd') . B.pack . go . B.unpack . E.encodeUtf8
  where
    hex :: Word8 -> Bool
    hex a = a < 128 && isHexDigit (chr (fromIntegral a))
    digit = digitToInt . chr . fromIntegral
    go (37:a:b:xs) | hex a && hex b = fromIntegral (16 * digit a + digit b) : go xs
    go (c:xs) = c : go xs
    go [] = []

validateHtml :: Text -> Either String ()
validateHtml html = do
  require (publicText html) "operations host in index.html"
  require (publicChars html) "invalid public HTML characters"
  s <- walk initial (tokenize html)
  require (null (foreignElements s)) "unclosed foreign context"
  let combined = T.concat (reverse (texts s))
  require (publicText combined) "operations host in HTML text"
  require (allowedDisplay combined) "invalid public text characters"
  require (canonicals s == [canonical]) "canonical mismatch"
  require (stylesheets s == ["./styles.css"]) "stylesheet contract mismatch"
  require (h1Count s == 1 && mainCount s == 1) "expected one h1 and one main"
  require (list "#main #projects #about ./ https://ek.ox0.uk/ https://r2a.ox0.uk/ https://blog.ox0.uk/ https://github.com/luceat-lux-vestra" `S.isSubsetOf` links s) "missing links"
  require (all (\l -> not ("#" `T.isPrefixOf` l) || T.drop 1 l `S.member` activeIds s) (S.toList (links s))) "broken fragment link"

validateSitemap :: Text -> Either String ()
validateSitemap input = do
  require (not (any (`T.isInfixOf` T.toUpper input) ["<!DOCTYPE","<!ENTITY"])) "sitemap DTD or entity declaration"
  -- Validate the exact XML subset emitted by this site's renderer; reject
  -- malformed or extra XML rather than depending on recovery by a parser.
  let strip = T.dropWhile (`elem` (" \t\r\n"::String))
      declaration = "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
      body = maybe input id (T.stripPrefix declaration input)
      tags = ["<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">","<url>","<loc>"]
      after t x = maybe (Left "sitemap mismatch") Right (T.stripPrefix t (strip x))
      exact t x = maybe (Left "sitemap mismatch") Right (T.stripPrefix t x)
  inner <- foldl (\state tag -> state >>= after tag) (Right body) tags
  rest <- exact canonical inner >>= exact "</loc>" >>= after "</url>" >>= after "</urlset>"
  require (T.null (strip rest)) "sitemap mismatch"

-- Refuse symlinks and non-regular filesystem entries before opening them.
regularPublicFile :: FilePath -> IO Bool
regularPublicFile path = catchIOError check (const (pure False))
  where
#if defined(mingw32_HOST_OS)
    check = do
      exists <- doesFileExist path
      if exists then not <$> pathIsSymbolicLink path else pure False
#else
    check = isRegularFile <$> getSymbolicLinkStatus path
#endif

readUtf8Template :: FilePath -> IO Text
readUtf8Template path = do
  regular <- regularPublicFile path
  unless regular (ioError (userError "template must be a regular file"))
  bytes <- withBinaryFile path ReadMode (`B.hGet` (4194304+1))
  unless (B.length bytes <= 4194304) (ioError (userError "template exceeds size limit"))
  either (const (ioError (userError "template must be UTF-8"))) pure (E.decodeUtf8' bytes)

validateAndStage :: FilePath -> Maybe FilePath -> IO (Either String ())
validateAndStage root stage = do
  results <- forM publicFiles $ \name -> do
    let path = root </> name
    regular <- regularPublicFile path
    if not regular then pure (Left ("missing or non-regular public file: " <> name)) else
      withBinaryFile path ReadMode $ \h -> do
        let maxSize = 4 * 1024 * 1024
        bytes <- B.hGet h (maxSize+1)
        pure $ do
          require (not (B.null bytes) && B.length bytes <= maxSize) ("invalid file size: " <> name)
          t <- either (const (Left ("invalid UTF-8: " <> name))) Right (E.decodeUtf8' bytes)
          require (publicText t) ("operations host in " <> name)
          case name of
            "index.html" -> validateHtml t
            "sitemap.xml" -> validateSitemap t
            "robots.txt" -> require (filter (T.isPrefixOf "Sitemap:") (T.lines (T.replace "\r\n" "\n" t)) ==
                                       ["Sitemap: " <> canonical <> "sitemap.xml"]) "robots sitemap mismatch"
            _ -> pure ()
          pure (name,bytes)
  case sequence results of
    Left why -> pure (Left why)
    Right files -> case stage of
      Nothing -> pure (Right ())
      Just dst -> bracketOnError (createDirectoryIfMissing True (takeDirectory dst) >> createDirectory dst) (const (removeDirectoryRecursive dst)) $ \_ -> do
        forM_ files $ \(name,bytes) -> B.writeFile (dst </> name) bytes
        actual <- listDirectory dst
        unless (S.fromList actual == S.fromList publicFiles) (ioError (userError "unexpected artifact contents"))
        pure (Right ())
