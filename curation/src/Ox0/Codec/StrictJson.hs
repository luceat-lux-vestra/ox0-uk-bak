{-# LANGUAGE OverloadedStrings #-}
-- | Strict JSON boundary over Aeson:
--   1. Bounds maximum nesting depth before decoding.
--   2. Rejects unknown keys on closed policy/state objects.
--   3. Preserves integer vs. decimal/exponent wire semantics via 'Scientific'.
module Ox0.Codec.StrictJson
  ( decodeStrictBounded
  , checkClosedKeys
  , requireExactInt
  , requireExactInteger
  , requireFiniteDouble
  , requireNonEmptyText
  ) where

import Control.Monad (unless, when)
import Data.Aeson (FromJSON, Object, Value (..), eitherDecodeStrict')
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser)
import qualified Data.ByteString as BS
import Data.Scientific (Scientific, base10Exponent, coefficient, toRealFloat)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- | Decode UTF-8 JSON bytes with an upfront byte-length and nesting-depth cap.
decodeStrictBounded :: FromJSON a => Int -> Int -> BS.ByteString -> Either String a
decodeStrictBounded maxBytes maxDepth raw
  | BS.length raw > maxBytes = Left "JSON payload exceeds byte limit"
  | not (depthWithin maxDepth raw) = Left "JSON nesting depth exceeds limit"
  | otherwise = eitherDecodeStrict' raw

-- | Fast scanner that bounds '{' / '[' depth outside string literals.
depthWithin :: Int -> BS.ByteString -> Bool
depthWithin limit = go 0 False False . BS.unpack
  where
    go _ _ _ [] = True
    go depth True True (_:rest) = go depth True False rest
    go depth True False (w:rest)
      | w == 92   = go depth True True rest   -- '\\'
      | w == 34   = go depth False False rest -- '"'
      | otherwise = go depth True False rest
    go depth False _ (w:rest)
      | w == 34   = go depth True False rest
      | w == 123 || w == 91 = -- '{' or '['
          let d' = depth + 1
          in d' <= limit && go d' False False rest
      | w == 125 || w == 93 = -- '}' or ']'
          depth > 0 && go (depth - 1) False False rest
      | otherwise = go depth False False rest

-- | Fail closed if an object contains keys outside the allowed schema.
checkClosedKeys :: [Text] -> Object -> Parser ()
checkClosedKeys allowed obj = do
  let allowedSet = Set.fromList allowed
      actualKeys = map Key.toText (KM.keys obj)
      extras = filter (`Set.notMember` allowedSet) actualKeys
  unless (null extras) $
    fail ("unsupported policy/state keys: " <> T.unpack (T.intercalate ", " extras))

-- | Accept only integer wire syntax (no decimal fraction or negative exponent).
requireExactInteger :: Value -> Parser Integer
requireExactInteger (Number s)
  | base10Exponent s == 0 = pure (coefficient s)
  | base10Exponent s > 0 && base10Exponent s <= 18 =
      pure (coefficient s * (10 ^ base10Exponent s))
requireExactInteger _ = fail "expected exact JSON integer"

requireExactInt :: Int -> Int -> Value -> Parser Int
requireExactInt lo hi v = do
  n <- requireExactInteger v
  when (n < fromIntegral lo || n > fromIntegral hi) $
    fail ("integer out of bounds [" <> show lo <> ".." <> show hi <> "]")
  pure (fromInteger n)

requireFiniteDouble :: Value -> Parser Double
requireFiniteDouble (Number s) = do
  let d = toRealFloat s :: Double
  when (isNaN d || isInfinite d) (fail "non-finite JSON number")
  pure d
requireFiniteDouble _ = fail "expected finite JSON number"

requireNonEmptyText :: Int -> Value -> Parser Text
requireNonEmptyText maxLen (String t)
  | T.null (T.strip t) = fail "expected non-empty text"
  | T.length t > maxLen = fail "text exceeds length limit"
  | otherwise = pure t
requireNonEmptyText _ _ = fail "expected JSON string"
