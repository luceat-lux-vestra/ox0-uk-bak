{-# LANGUAGE OverloadedStrings #-}
-- | Pure-Haskell 4-file artifact staging and SHA-256 manifest generation.
--
-- Replaces custom C FFI @AtomicFs.hsc@: refuses pre-existing staging directories,
-- writes strictly the 4 allowlisted public files via temporary sibling files +
-- @renameFile@, and emits a verifiable SHA-256 manifest.
module Ox0.Site.Staging
  ( publicFileNames
  , stagePublicArtifacts
  , loadPublicArtifacts
  , computeManifest
  ) where

import Control.Monad (unless)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as Base16
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Ox0.Site.Contract (PublicArtifactSet (..))
import System.Directory
  ( createDirectory
  , doesDirectoryExist
  , doesPathExist
  , listDirectory
  , renameFile
  )
import System.FilePath ((</>))

publicFileNames :: [FilePath]
publicFileNames = ["index.html", "styles.css", "robots.txt", "sitemap.xml"]

computeManifest :: PublicArtifactSet -> Map.Map FilePath Text
computeManifest art =
  Map.fromList
    [ ("index.html",  sha256Hex (pasIndexHtml art))
    , ("styles.css",  sha256Hex (pasStylesCss art))
    , ("robots.txt",  sha256Hex (pasRobotsTxt art))
    , ("sitemap.xml", sha256Hex (pasSitemapXml art))
    ]

sha256Hex :: ByteString -> Text
sha256Hex = TE.decodeLatin1 . Base16.encode . SHA256.hash

-- | Stage the 4 verified public files into a fresh, non-existent directory.
stagePublicArtifacts :: FilePath -> PublicArtifactSet -> IO (Either String (Map.Map FilePath Text))
stagePublicArtifacts stageDir art = do
  exists <- doesPathExist stageDir
  if exists
    then pure (Left ("refusing to stage into pre-existing path: " <> stageDir))
    else do
      createDirectory stageDir
      writeAtomic (stageDir </> "index.html")  (pasIndexHtml art)
      writeAtomic (stageDir </> "styles.css")  (pasStylesCss art)
      writeAtomic (stageDir </> "robots.txt")  (pasRobotsTxt art)
      writeAtomic (stageDir </> "sitemap.xml") (pasSitemapXml art)
      entries <- listDirectory stageDir
      let validSet = length entries == length publicFileNames
                     && all (`elem` publicFileNames) entries
      unless validSet $
        ioError (userError "staged directory contents violated 4-file contract")
      pure (Right (computeManifest art))

writeAtomic :: FilePath -> ByteString -> IO ()
writeAtomic target bytes = do
  let tmp = target <> ".tmp"
  BS.writeFile tmp bytes
  renameFile tmp target

-- | Load the 4 public files from an existing site directory for contract checks.
loadPublicArtifacts :: FilePath -> IO (Either String PublicArtifactSet)
loadPublicArtifacts dir = do
  isDir <- doesDirectoryExist dir
  if not isDir
    then pure (Left ("site directory does not exist: " <> dir))
    else do
      missing <- filterMissing dir publicFileNames
      if not (null missing)
        then pure (Left ("missing public files: " <> unwords missing))
        else do
          idx <- BS.readFile (dir </> "index.html")
          css <- BS.readFile (dir </> "styles.css")
          rob <- BS.readFile (dir </> "robots.txt")
          smp <- BS.readFile (dir </> "sitemap.xml")
          pure (Right (PublicArtifactSet idx css rob smp))

filterMissing :: FilePath -> [FilePath] -> IO [FilePath]
filterMissing _ [] = pure []
filterMissing dir (f:fs) = do
  ex   <- doesPathExist (dir </> f)
  rest <- filterMissing dir fs
  pure (if ex then rest else f : rest)
