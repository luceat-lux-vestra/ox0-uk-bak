{-# LANGUAGE OverloadedStrings #-}
-- | Atomic no-replace staging and SHA-256 manifest verification for the four
-- public static files, using 'Ox0.FFI.AtomicFs.commitNoReplace'.
module Ox0.Site.Artifact
  ( digestBytes
  , validateManifest
  , artifactManifest
  , renderedManifest
  , stageRenderedChecked
  ) where

import Control.Exception (bracket, bracketOnError, mask_, onException)
import Control.Monad (forM, forM_, unless, when)
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as B
import qualified Data.ByteString.Base16 as Base16
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Ox0.FFI.AtomicFs (commitNoReplace)
import Ox0.Policy (RuntimeLimits (..))
import Ox0.Site.Contract (publicFiles, regularPublicFile, validateAndStage)
import System.Directory (createDirectory, getFileSize, listDirectory, removeDirectoryRecursive, removeFile)
import System.FilePath (takeDirectory, (</>))
import System.IO (IOMode (ReadMode), hClose, openBinaryTempFile, withBinaryFile)
import System.IO.Error (catchIOError)

digestBytes :: B.ByteString -> Text
digestBytes = TE.decodeLatin1 . Base16.encode . SHA256.hash

validateManifest :: M.Map FilePath Text -> Bool
validateManifest m = M.keysSet m == S.fromList publicFiles && all isSha256 (M.elems m)
  where
    isSha256 x = T.length x == 64 && T.all (`elem` ("0123456789abcdef" :: String)) x

boundedRegular :: Int -> FilePath -> IO B.ByteString
boundedRegular cap p = do
  regular <- regularPublicFile p
  unless regular (ioError (userError "invalid public artifact file"))
  sz <- getFileSize p
  unless (sz > 0 && sz <= fromIntegral cap) (ioError (userError "public artifact file limit exceeded"))
  withBinaryFile p ReadMode $ \h -> do
    bytes <- B.hGet h (cap + 1)
    when (B.null bytes || B.length bytes > cap) (ioError (userError "public artifact file limit exceeded"))
    pure bytes

artifactManifest :: RuntimeLimits -> FilePath -> IO (M.Map FilePath Text)
artifactManifest rt path = do
  let cap = rtMaxLiveFileBytes rt
  names <- listDirectory path
  unless (S.fromList names == S.fromList publicFiles)
    (ioError (userError "unexpected public artifact manifest files"))
  M.fromList <$> forM publicFiles (\name -> do
    b <- boundedRegular cap (path </> name)
    pure (name, digestBytes b))

renderedManifest :: RuntimeLimits -> FilePath -> Text -> IO (M.Map FilePath Text)
renderedManifest rt root html = do
  let cap = rtMaxLiveFileBytes rt
  M.fromList <$> forM publicFiles (\name -> do
    bytes <- if name == "index.html"
      then pure (TE.encodeUtf8 html)
      else boundedRegular cap (root </> name)
    pure (name, digestBytes bytes))

stageRenderedChecked
  :: RuntimeLimits
  -> FilePath
  -> FilePath
  -> Text
  -> Maybe (M.Map FilePath Text)
  -> (M.Map FilePath Text -> IO (IO (), IO ()))
  -> IO (M.Map FilePath Text)
stageRenderedChecked rt root destination html expected prepare =
  bracket createScratch cleanup $ \(_, scratch) -> do
    let cap = rtMaxLiveFileBytes rt
        stage = scratch </> "public"
    createDirectory stage
    B.writeFile (stage </> "index.html") (TE.encodeUtf8 html)
    forM_ (filter (/= "index.html") publicFiles) $ \name -> do
      bytes <- boundedRegular cap (root </> name)
      B.writeFile (stage </> name) bytes
    verdict <- validateAndStage stage Nothing
    either (ioError . userError) pure verdict
    manifest <- artifactManifest rt stage
    unless (maybe True (== manifest) expected)
      (ioError (userError "staged public artifact changed"))
    bracket (prepare manifest) snd $ \(save, _) -> mask_ $ do
      commitNoReplace stage destination
      save `onException` commitNoReplace destination stage
    pure manifest
  where
    createScratch = bracketOnError
      (openBinaryTempFile (takeDirectory destination) "ox0-stage")
      (\(marker, h) -> hClose h >> removeFile marker)
      (\(marker, h) -> do
        hClose h
        let scratch = marker <> ".d"
        createDirectory scratch
        pure (marker, scratch))
    cleanup (marker, scratch) = do
      catchIOError (removeDirectoryRecursive scratch) (const (pure ()))
      catchIOError (removeFile marker) (const (pure ()))
