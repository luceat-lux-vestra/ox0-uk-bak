-- JSON boundary for evidence. Text.JSON does not preserve whether the wire
-- number was integer syntax or decimal/exponent syntax, so decode that
-- distinction here before admission of provider IDs and counters.
module WireJson (decodeWire) where

import Control.Monad (unless, when)
import qualified Data.Set as S
import qualified Text.JSON as J
import Text.ParserCombinators.ReadP

decodeWire :: String -> J.Result J.JSValue
decodeWire input = case readP_to_S (white *> node (0::Int) <* white <* eof) input of
  [(x,"")] -> J.Ok x
  _ -> J.Error "invalid or ambiguous JSON"

node :: Int -> ReadP J.JSValue
node depth = do
  when (depth > 128) pfail
  next <- look
  case next of
    ('{':_) -> object depth
    ('[':_) -> array depth
    ('"':_) -> J.JSString . J.toJSString <$> quoted
    ('t':_) -> string "true" >> pure (J.JSBool True)
    ('f':_) -> string "false" >> pure (J.JSBool False)
    ('n':_) -> string "null" >> pure J.JSNull
    ('-':_) -> numeral
    (c:_) | digit c -> numeral
    _ -> pfail

object :: Int -> ReadP J.JSValue
object depth = do
  fields <- between (char '{' *> white) (char '}') (sepBy entry (char ',' *> white))
  let keys = map fst fields
  unless (S.size (S.fromList keys) == length keys) pfail
  pure (J.JSObject (J.toJSObject fields))
  where entry = do
          name <- quoted <* white <* char ':' <* white
          v <- node (depth+1) <* white
          pure (name,v)

array :: Int -> ReadP J.JSValue
array depth = J.JSArray <$> between (char '[' *> white) (char ']')
  (sepBy (node (depth+1) <* white) (char ',' *> white))

quoted :: ReadP String
quoted = do
  (wire,_) <- gather (char '"' *> tokens <* char '"')
  case (J.decode wire :: J.Result J.JSValue) of
    J.Ok (J.JSString v) -> pure (J.fromJSString v)
    _ -> pfail
  where
    tokens = do
      _ <- munch (\c -> c /= '"' && c /= '\\' && c >= ' ')
      after <- look
      case after of
        ('\\':_) -> do
          _ <- char '\\' *> satisfy (\c -> c >= ' ' && c /= '\r' && c /= '\n')
          tokens
        ('"':_) -> pure ()
        _ -> pfail

numeral :: ReadP J.JSValue
numeral = do
  (wire,decimal) <- gather $ do
    _ <- option ' ' (char '-')
    _ <- (char '0' >> pure ()) <++ (satisfy (\c -> c >= '1' && c <= '9') >> munch digit >> pure ())
    fraction <- (char '.' >> munch1 digit >> pure True) <++ pure False
    power <- (satisfy (\c -> c == 'e' || c == 'E') >> option ' ' (satisfy (\c -> c == '+' || c == '-')) >>
      munch1 digit >>= \n -> if length n <= 3 then pure True else pfail) <++ pure False
    pure (fraction || power)
  unless (length wire <= 96) pfail
  case (J.decode wire :: J.Result J.JSValue) of
    J.Ok (J.JSRational _ value) -> pure (J.JSRational decimal value)
    _ -> pfail

white :: ReadP ()
white = munch (`elem` (" \t\r\n"::String)) >> pure ()

digit :: Char -> Bool
digit c = c >= '0' && c <= '9'
