{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Exception (bracket, try)
import Control.Monad (forM_, unless, when)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import Data.Ratio (denominator,numerator)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.Text.IO as T
import SiteContract
import System.Directory (createDirectory, getTemporaryDirectory, listDirectory, removeDirectoryRecursive, removeFile)
import System.Exit (die)
import System.FilePath ((</>))
import System.IO (hClose, openBinaryTempFile)
import System.IO.Error (isAlreadyExistsError)
import qualified Text.JSON as J

data Fixture = Fixture String [(FilePath,(Int,Int,Text))] (Maybe Text)

fromJson :: String -> Either String Fixture
fromJson line =
  case (J.decodeStrict line :: J.Result J.JSValue) of
    J.Ok (J.JSArray [J.JSString name,J.JSObject mods,want]) ->
      Fixture (J.fromJSString name) <$> traverse patch (J.fromJSObject mods) <*> expected want
    _ -> Left "invalid fixture row"
  where
    expected J.JSNull = Right Nothing
    expected (J.JSString v) = Right (Just (T.pack (J.fromJSString v)))
    expected _ = Left "invalid expected error"
    patch (name,J.JSArray [J.JSRational _ a,J.JSRational _ b,J.JSString insert])
      | denominator a == 1 && denominator b == 1 && a >= 0 && b >= 0 &&
        numerator a < 4194304 && numerator b < 4194304 =
          Right (name,(fromInteger (numerator a),fromInteger (numerator b),T.pack (J.fromJSString insert)))
    patch _ = Left "invalid fixture patch"

withSandbox :: (FilePath -> IO a) -> IO a
withSandbox action = do
  tmp <- getTemporaryDirectory
  bracket (do (marker,h) <- openBinaryTempFile tmp "ox0-contract"
              hClose h
              let dir = marker <> ".d"
              createDirectory dir
              removeFile marker
              pure dir) removeDirectoryRecursive action

main :: IO ()
main = withSandbox $ \root -> do
  raw <- T.readFile "tests/site-contract-cases.jsonl"
  fixtures <- either die pure (traverse (fromJson . T.unpack) (T.lines raw))
  pairs <- mapM (\p -> do content <- B.readFile ("../.." </> p); pure (p, content)) publicFiles
  let base = M.fromList pairs
  canonicalHtml <- readUtf8Template ("../.." </> "index.html")
  unless (validateHtml (T.replace "</head>" "<base href='https://ox0.uk/'></head>" canonicalHtml) ==
          Left "document base URL is unsupported") (die "document base tag passed public validation")
  forM_ fixtures $ \(Fixture scenario patches wanted) -> do
    forM_ pairs $ \(name, original) ->
      case lookup name patches of
        Nothing -> B.writeFile (root </> name) original
        Just (a,b,insert) -> do
          let txt = T.decodeUtf8 original
          when (a+b > T.length txt) (die ("invalid patch for " <> scenario))
          T.writeFile (root </> name) (T.take a txt <> insert <> T.takeEnd b txt)
    outcome <- validateAndStage root Nothing
    let matches = case (wanted,outcome) of
          (Nothing,Right ()) -> True
          (Just prefix,Left why) ->
             prefix `T.isPrefixOf` T.pack why || T.pack why `T.isPrefixOf` prefix
          _ -> False
    unless matches (die (scenario <> ": expected " <> show wanted <> ", got " <> show outcome))
  -- Exact byte staging, explicit allowlist and no reuse of a previous target.
  forM_ pairs $ \(name,original) -> B.writeFile (root </> name) original
  writeFile (root </> "README.md") "never include this file"
  let dst = root </> "nested" </> "output"
  verdict <- validateAndStage root (Just dst)
  unless (verdict == Right ()) (die ("valid stage failed: " <> show verdict))
  files <- listDirectory dst
  unless (S.fromList files == S.fromList publicFiles) (die "unexpected files staged")
  forM_ files $ \p -> do
    bytes <- B.readFile (dst </> p)
    unless (M.lookup p base == Just bytes) (die ("bytes changed: " <> p))
  reuse <- try (validateAndStage root (Just dst))
  case reuse of
    Left err | isAlreadyExistsError err -> pure ()
    _ -> die "existing stage directory accepted"
  putStrLn ("PASS: " <> show (length fixtures) <> " public contract fixtures and separate artifact staging test")
