{-# LANGUAGE OverloadedStrings #-}
module PublicVerify (verifyFile, verifyLive, liveMatches, retryLiveUntil) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, try)
import Control.Monad (unless)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showFFloat)
import PublicArtifact
import Representation (Media(..), validateHeaders)
import SiteContract (publicFiles, regularPublicFile)
import System.Directory (getTemporaryDirectory, removeFile)
import System.Exit (ExitCode(..), die)
import System.IO (IOMode(ReadMode), hClose, openBinaryTempFile, withBinaryFile)
import System.Process (readProcessWithExitCode)
import qualified Text.JSON as J

type Clock = IO Integer
type ReadFileAt = FilePath -> Double -> IO (Maybe B.ByteString)

mono :: Clock
mono = fromIntegral <$> getMonotonicTimeNSec

liveMatches :: Clock -> ReadFileAt -> Integer -> M.Map FilePath T.Text -> IO Bool
liveMatches clock request deadline expected
  | not (validateManifest expected) = pure False
  | otherwise = go (M.toAscList expected)
  where
    go [] = (< deadline) <$> clock
    go ((name,want):xs) = do
      current <- clock
      let millis = min 20000 ((deadline-current) `div` 1000000)
      if millis < 1 then pure False else do
        raw <- request name (fromIntegral millis / 1000)
        after <- clock
        if after < deadline && maybe False ((==want) . digestBytes) raw
          then go xs else pure False

-- Retry within the caller's monotonic deadline. A fast stale response must
-- not use up an unrelated attempt count before the CDN has had time to settle.
retryLiveUntil :: Clock -> IO () -> ReadFileAt -> Integer -> M.Map FilePath T.Text -> IO Bool
retryLiveUntil clock waitBetween request deadline expected
  | not (validateManifest expected) = pure False
  | otherwise = go
  where
    go = do
      matches <- liveMatches clock request deadline expected
      after <- clock
      if matches then pure (after < deadline)
        else if after + 10 * 1000000000 >= deadline then pure False
        else waitBetween >> go

verifyLive :: Integer -> M.Map FilePath T.Text -> IO Bool
verifyLive seconds expected
  | seconds <= 0 || seconds > 600 || not (validateManifest expected) = pure False
  | otherwise = do
      start <- mono
      retryLiveUntil mono (threadDelay (10 * 1000000)) fetchLive
        (start + seconds * 1000000000) expected

verifyFile :: FilePath -> Integer -> IO ()
verifyFile manifestPath seconds = do
  unless (seconds > 0 && seconds <= 600) (die "invalid verification budget")
  regular <- regularPublicFile manifestPath
  unless regular (die "verification manifest must be a regular file")
  raw <- withBinaryFile manifestPath ReadMode (`B.hGet` 8193)
  unless (B.length raw <= 8192) (die "invalid verification manifest size")
  decoded <- either (const (die "invalid verification manifest UTF-8")) (pure . T.unpack) (T.decodeUtf8' raw)
  manifest <- case J.decodeStrict decoded of
    J.Ok (J.JSObject fields) -> do
      let pairs = J.fromJSObject fields
      parsed <- traverse (\(k,v) -> case v of
        J.JSString s -> pure (k,T.pack (J.fromJSString s))
        _ -> die "invalid verification digest") pairs
      let unique = M.fromList parsed
      unless (length parsed == M.size unique && validateManifest unique) (die "invalid verification manifest")
      pure unique
    _ -> die "invalid verification manifest JSON"
  passed <- verifyLive seconds manifest
  if passed then putStrLn "CURATION_PUBLIC_VERIFICATION=PASS" else die "CURATION_PUBLIC_VERIFICATION=FAIL"

fetchLive :: ReadFileAt
fetchLive name seconds
  | name `notElem` publicFiles || seconds <= 0 = pure Nothing
  | otherwise = do
      temp <- getTemporaryDirectory
      acquired <- try $ bracket (temporary temp) removeFile $ \body ->
        bracket (temporary temp) removeFile $ \headers -> do
          let maxSize = 4194304
              url = "https://ox0.uk/" <> (if name == "index.html" then "" else name)
          (code,status,_) <- readProcessWithExitCode "curl"
            ["-q","--silent","--show-error","--globoff","--proto","=https","--max-time",showFFloat (Just 3) seconds "",
             "--max-filesize",show maxSize,"--header","Cache-Control: no-cache","--header","Accept-Encoding: identity",
             "--dump-header",headers,"--output",body,"--write-out","%{http_code}","--",url] ""
          if code /= ExitSuccess || status /= "200" then pure Nothing else do
            rawHeaders <- withBinaryFile headers ReadMode (`B.hGet` 131073)
            let kind = case name of "index.html" -> Article; "styles.css" -> PublicCss; "robots.txt" -> PublicRobots; _ -> Feed
            case validateHeaders kind rawHeaders of
              Left _ -> pure Nothing
              Right () -> withBinaryFile body ReadMode $ \h -> do
                bytes <- B.hGet h (maxSize+1)
                pure (if B.length bytes <= maxSize then Just bytes else Nothing)
      pure (either (const Nothing) id (acquired :: Either IOException (Maybe B.ByteString)))
  where
    temporary dir = do
      (p,h) <- openBinaryTempFile dir "ox0-live"
      hClose h
      pure p
