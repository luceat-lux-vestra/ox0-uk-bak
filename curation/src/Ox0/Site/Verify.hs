{-# LANGUAGE OverloadedStrings #-}
-- | Monotonic-deadline live public-site verification over 'HttpTransport'.
module Ox0.Site.Verify
  ( liveMatches
  , retryLiveUntil
  , verifyLive
  , verifyManifestFile
  ) where

import Control.Concurrent (threadDelay)
import Control.Monad (unless)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Clock (getMonotonicTimeNSec)
import Ox0.Codec.StrictJson (decodeStrictBounded)
import Ox0.Net.Http
  ( HttpRequest (..)
  , HttpResponse (..)
  , HttpTransport (..)
  , MediaKind (..)
  )
import Ox0.Policy (RuntimeLimits (..))
import Ox0.Site.Artifact (digestBytes, validateManifest)
import Ox0.Site.Contract (publicFiles, regularPublicFile)
import System.Exit (die)
import System.IO (IOMode (ReadMode), withBinaryFile)

type Clock = IO Integer
type ReadFileAt = FilePath -> Int -> IO (Maybe B.ByteString)

mono :: Clock
mono = fromIntegral <$> getMonotonicTimeNSec

liveMatches :: Clock -> ReadFileAt -> Integer -> M.Map FilePath Text -> IO Bool
liveMatches clock request deadline expected
  | not (validateManifest expected) = pure False
  | otherwise = go (M.toAscList expected)
  where
    go [] = (< deadline) <$> clock
    go ((name, want) : xs) = do
      current <- clock
      let micros = fromInteger (min (20 * 1000000) ((deadline - current) `div` 1000))
      if micros < 1000
        then pure False
        else do
          raw <- request name micros
          after <- clock
          if after < deadline && maybe False ((== want) . digestBytes) raw
            then go xs
            else pure False

retryLiveUntil :: Clock -> IO () -> ReadFileAt -> Integer -> M.Map FilePath Text -> IO Bool
retryLiveUntil clock waitBetween request deadline expected
  | not (validateManifest expected) = pure False
  | otherwise = go
  where
    go = do
      matched <- liveMatches clock request deadline expected
      after <- clock
      if matched
        then pure (after < deadline)
        else if after + 10 * 1000000000 >= deadline
          then pure False
          else waitBetween >> go

verifyLive :: RuntimeLimits -> HttpTransport -> Integer -> M.Map FilePath Text -> IO Bool
verifyLive rt transport seconds expected
  | seconds <= 0 || seconds > 600 || not (validateManifest expected) = pure False
  | otherwise = do
      start <- mono
      retryLiveUntil
        mono
        (threadDelay (10 * 1000000))
        (fetchLive rt transport)
        (start + seconds * 1000000000)
        expected

fetchLive :: RuntimeLimits -> HttpTransport -> ReadFileAt
fetchLive rt transport name timeoutMicros
  | name `notElem` publicFiles || timeoutMicros <= 0 = pure Nothing
  | otherwise = do
      let url = "https://ox0.uk/" <> if name == "index.html" then "" else T.pack name
          media = case name of
            "index.html" -> MediaHtml
            "styles.css" -> MediaCss
            "robots.txt" -> MediaRobots
            _            -> MediaFeed
          req = HttpRequest
            { reqUrl = url
            , reqMethod = "GET"
            , reqHeaders = [("Cache-Control", "no-cache")]
            , reqBody = Nothing
            , reqMedia = media
            , reqMaxBytes = rtMaxLiveFileBytes rt
            , reqTimeoutMicros = timeoutMicros
            }
      res <- runHttp transport req
      pure $ case res of
        Right resp | respStatus resp == 200 -> Just (respBody resp)
        _ -> Nothing

verifyManifestFile :: RuntimeLimits -> HttpTransport -> FilePath -> Integer -> IO ()
verifyManifestFile rt transport manifestPath seconds = do
  unless (seconds > 0 && seconds <= 600) (die "invalid verification budget")
  regular <- regularPublicFile manifestPath
  unless regular (die "verification manifest must be a regular file")
  raw <- withBinaryFile manifestPath ReadMode (`B.hGet` 8193)
  manifest <- either die pure (decodeStrictBounded 8192 4 raw :: Either String (M.Map FilePath Text))
  unless (validateManifest manifest) (die "invalid verification manifest")
  passed <- verifyLive rt transport seconds manifest
  if passed
    then putStrLn "CURATION_PUBLIC_VERIFICATION=PASS"
    else die "CURATION_PUBLIC_VERIFICATION=FAIL"
