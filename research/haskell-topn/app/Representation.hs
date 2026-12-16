{-# LANGUAGE OverloadedStrings #-}
module Representation (Media(..), EvidenceFailure(..), validateHeaders) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (isAsciiLower,isAsciiUpper,ord,toLower)
import qualified Data.Map.Strict as M
import Text.ParserCombinators.ReadP

data Media = Article | Feed | Json | PublicCss | PublicRobots deriving (Eq,Show)
data EvidenceFailure = Transport String | NotArticle String deriving (Eq,Show)

validateHeaders :: Media -> B.ByteString -> Either EvidenceFailure ()
validateHeaders media wire = do
  require (B.length wire <= 131072) "public response headers exceed limit"
  let blocks = filter (not . null) (segments (map stripCr (C.lines wire)))
  -- curl may append an HTTP trailer block after the final header.
  final <- case reverse (filter statusBlock blocks) of
    x:_ -> pure x
    _ -> Left (Transport "no final public response header")
  fields <- case final of
    status:headers | is200 status -> M.fromListWith (++) <$> traverse field headers
    _ -> Left (Transport "public source requires full HTTP 200")
  require (M.notMember "content-range" fields) "partial public response"
  require (media /= Article || M.notMember "refresh" fields) "HTML response has a browser refresh redirect"
  let codings = fieldsFor "content-encoding" fields
      lengths = fieldsFor "content-length" fields
      transfer = fieldsFor "transfer-encoding" fields
  require (all (\v -> not (B.null v) && all ((=="identity") . C.map toLower . trim) (C.split ',' v)) codings) "unsupported content coding"
  require (case lengths of [] -> True; [x] -> not (B.null x) && C.all asciiDigit x; _ -> False) "ambiguous content length"
  require (case transfer of [] -> True; [x] -> null lengths && C.map toLower x == "chunked"; _ -> False) "ambiguous transfer framing"
  mediaType <- case fieldsFor "content-type" fields of
    [] -> pure Nothing
    [""] -> pure Nothing
    [x] -> Just <$> parseFieldType Article "public Content-Type" x
    _ -> Left (Transport "ambiguous public Content-Type")
  let requiredType = case media of
        Article -> Just "text/html"
        PublicCss -> Just "text/css"
        PublicRobots -> Just "text/plain"
        _ -> Nothing
      (kind,parameters) = maybe ("",[]) id mediaType
  case requiredType of
    Just expected | kind /= expected ->
      Left (if media == Article then NotArticle "response is not an HTML document" else Transport "unexpected public artifact media type")
    _ -> pure ()
  let charsets = [map toLower (C.unpack (trim (C.pack v))) | (k,v)<-parameters,k=="charset"]
  require (null charsets || charsets `elem` [["utf-8"],["utf8"],["unicode-1-1-utf-8"],
    ["unicode11utf8"],["unicode20utf8"],["x-unicode20utf8"]]) "public response requires unambiguous UTF-8"
  case media of
    Article -> case fieldsFor "content-disposition" fields of
      [] -> pure ()
      [x] -> do
        (kind',_) <- parseFieldType Json "public Content-Disposition" x
        if kind' == "attachment" then Left (NotArticle "HTML attachment is not article evidence")
          else require (kind' == "inline") "unsupported article disposition"
      _ -> Left (Transport "ambiguous public Content-Disposition")
    _ -> pure ()
  where
    fieldsFor key fields = M.findWithDefault [] key fields
    asciiDigit c = c >= '0' && c <= '9'
    require b why = if b then Right () else Left (Transport why)
    stripCr raw = maybe raw id (B.stripSuffix "\r" raw)
    statusBlock (line:_) = case C.words line of a:_ -> "HTTP/" `C.isPrefixOf` a; _ -> False
    statusBlock [] = False
    is200 line = case C.words line of a:"200":_ -> "HTTP/" `C.isPrefixOf` a; _ -> False
    segments [] = []
    segments xs = let (seen,rest) = break B.null xs in seen:segments (drop 1 rest)
    field row = do
      let (k, rest) = C.break (==':') row
      require (not (B.null k) && C.all tokenChar k && not (B.null rest)) "malformed public header"
      let v = trim (B.drop 1 rest)
      require (C.all (\c -> c == '\t' || (ord c >= 32 && ord c /= 127)) v) "invalid public header bytes"
      pure (C.map toLower k,[v])

trim :: B.ByteString -> B.ByteString
trim = C.dropWhileEnd space . C.dropWhile space
  where space c = c==' ' || c=='\t'

tokenChar :: Char -> Bool
tokenChar c = isAsciiLower c || isAsciiUpper c || c >= '0' && c <= '9' ||
  c `elem` ("!#$%&'*+-.^`_|~"::String)

parseFieldType :: Media -> String -> B.ByteString -> Either EvidenceFailure (String,[(String,String)])
parseFieldType form label raw =
  case readP_to_S (field <* eof) (C.unpack raw) of
    [(value,"")] -> Right value
    _ -> Left (Transport ("invalid " <> label))
  where
    spaces = munch (\x -> x == ' ' || x == '\t') >> pure ()
    token = munch1 tokenChar
    typ = if form == Article
      then do first <- token; _ <- char '/'; sub <- token
              if '*' `elem` (first<>sub) then pfail else pure (first<>"/"<>sub)
      else token
    field = do
      name <- typ
      spaces
      parameters <- sequenceParameters
      pure (map toLower name,parameters)
    sequenceParameters = do
      remaining <- look
      case remaining of
        ';':_ -> do
          _ <- char ';'
          spaces
          more <- look
          fieldValue <- case more of
            [] -> pure []
            ';':_ -> pure []
            _ -> do
              key <- token
              spaces
              _ <- char '='
              spaces
              v <- quoted <++ token
              spaces
              pure [(map toLower key,v)]
          rest <- sequenceParameters
          pure (fieldValue<>rest)
        [] -> pure []
        _ -> pfail
    quoted = between (char '"') (char '"') (many fragment)
    fragment = (char '\\' >> satisfy (\c -> c=='\t' || ord c>=32 && ord c/=127)) <++
      satisfy (\c -> c /= '\\' && c /= '"' && (c=='\t' || ord c>=32 && ord c/=127))
