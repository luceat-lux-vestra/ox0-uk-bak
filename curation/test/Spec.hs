{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Exception (bracket, try)
import Control.Monad (forM_, unless, when)
import Data.Aeson (Value (..), eitherDecodeStrict')
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as B
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import qualified Data.Vector as V
import Ox0.Core.BoundedSelection (takeDistinctBy)
import Ox0.Core.Rank (Mode (..), PublicationDecision (..), publicationDecision)
import Ox0.Policy (decodePolicyBytes, loadPolicy)
import Ox0.Site.Artifact (digestBytes)
import Ox0.Site.Contract (publicFiles, readUtf8Template, validateAndStage, validateHtml)
import Ox0.Site.Render (Card (..), Presentation (..), Render (..), renderSite)
import Ox0.Site.Verify (retryLiveUntil)
import System.Directory (createDirectory, getTemporaryDirectory, listDirectory, removeDirectoryRecursive, removeFile)
import System.Exit (die)
import System.FilePath ((</>))
import System.IO (hClose, openBinaryTempFile)
import System.IO.Error (isAlreadyExistsError)

assert :: String -> Bool -> IO ()
assert label ok = unless ok (die ("FAIL: " <> label))

data Fixture = Fixture String [(FilePath, (Int, Int, Text))] (Maybe Text)

parseFixture :: Text -> Either String Fixture
parseFixture line = do
  val <- eitherDecodeStrict' (TE.encodeUtf8 line)
  case val of
    Array arr | V.length arr == 3 -> do
      name <- case arr V.! 0 of
        String t -> Right (T.unpack t)
        _        -> Left "fixture name must be string"
      mods <- case arr V.! 1 of
        Object o -> traverse parsePatch (KM.toList o)
        _        -> Left "fixture patches must be object"
      want <- case arr V.! 2 of
        Null     -> Right Nothing
        String t -> Right (Just t)
        _        -> Left "fixture expected must be string or null"
      Right (Fixture name mods want)
    _ -> Left "invalid fixture row"
  where
    parsePatch (k, Array ps) | V.length ps == 3 = do
      a <- toInt (ps V.! 0)
      b <- toInt (ps V.! 1)
      ins <- case ps V.! 2 of
        String t -> Right t
        _        -> Left "patch text must be string"
      Right (T.unpack (Key.toText k), (a, b, ins))
    parsePatch _ = Left "invalid fixture patch"
    toInt (Number s) =
      let n = round s :: Int
      in if fromIntegral n == s && n >= 0 then Right n else Left "invalid patch offset"
    toInt _ = Left "patch offset must be integer"

withSandbox :: (FilePath -> IO a) -> IO a
withSandbox action = do
  tmp <- getTemporaryDirectory
  bracket
    (do (marker, h) <- openBinaryTempFile tmp "ox0-contract"
        hClose h
        let dir = marker <> ".d"
        createDirectory dir
        removeFile marker
        pure dir)
    removeDirectoryRecursive
    action

main :: IO ()
main = do
  -- 1. BoundedSelection contract
  let items = [("a", "u1"), ("a", "u2"), ("b", "u2"), ("c", "u3"), ("d", "u4")] :: [(String, String)]
      picked = takeDistinctBy fst snd 3 items
  assert "takeDistinctBy bounds length and deduplicates source/url"
    (picked == [("a", "u1"), ("b", "u2"), ("c", "u3")])

  -- 2. PublicationDecision contract
  assert "Retained never deploys" (publicationDecision Retained False == PublicationDecision False False)
  assert "Fresh deploys when live differs" (publicationDecision Fresh False == PublicationDecision True True)
  assert "Fresh skips deploy when live matches" (publicationDecision Fresh True == PublicationDecision False True)

  -- 3. Policy unknown-key rejection & real config/curation.json load
  case decodePolicyBytes "{\"schema\":2,\"unknown_key\":1}" of
    Left _  -> pure ()
    Right _ -> die "FAIL: unknown policy keys must be rejected"
  (_, pol) <- loadPolicy "../config/curation.json" >>= either die pure

  -- 4. Render contract: escaping & policy-driven slot rendering
  tmpl <- readUtf8Template "../templates/index.html"
  let xssCard = Card "<script>x</script>" "desc" "Writing" "https://blog.ox0.uk/a?x=1&y=\"2\"" (ArticleDetails "2026-12-14")
      emptyRender = Render [] [] [xssCard] [] S.empty []
  rendered <- either die pure (renderSite pol tmpl emptyRender)
  assert "renderSite escapes title" ("&lt;script&gt;x&lt;/script&gt;" `T.isInfixOf` rendered)
  assert "renderSite escapes URL" ("x=1&amp;y=&quot;2&quot;" `T.isInfixOf` rendered)

  -- 5. Verify retryLiveUntil monotonic deadline: 5 stale reads then exact bytes
  let files = M.fromList [(f, digestBytes (TE.encodeUtf8 (T.pack f))) | f <- publicFiles]
  nowRef <- newIORef (0 :: Integer)
  hitsRef <- newIORef (0 :: Int)
  let clock = readIORef nowRef
      wait10 = modifyIORef' nowRef (+ 10 * 1000000000)
      fetchStub name _ = do
        h <- readIORef hitsRef
        if name == "index.html" then modifyIORef' hitsRef (+ 1) else pure ()
        pure . Just . TE.encodeUtf8 $ if h < 5 then "stale" else T.pack name
  ok <- retryLiveUntil clock wait10 fetchStub (120 * 1000000000) files
  assert "retryLiveUntil passes after 5 stale reads before deadline" ok

  -- 6. All 126 site-contract-cases.jsonl regression fixtures + staging
  withSandbox $ \root -> do
    raw <- TIO.readFile "test/fixtures/site-contract-cases.jsonl"
    fixtures <- either die pure (traverse parseFixture (filter (not . T.null) (T.lines raw)))
    pairs <- mapM (\p -> do content <- B.readFile (".." </> p); pure (p, content)) publicFiles
    let base = M.fromList pairs
    canonicalHtml <- readUtf8Template (".." </> "index.html")
    assert "document base URL rejected"
      (validateHtml (T.replace "</head>" "<base href='https://ox0.uk/'></head>" canonicalHtml)
        == Left "document base URL is unsupported")
    forM_ fixtures $ \(Fixture scenario patches wanted) -> do
      forM_ pairs $ \(name, original) ->
        case lookup name patches of
          Nothing -> B.writeFile (root </> name) original
          Just (a, b, ins) -> do
            let txt = TE.decodeUtf8 original
            when (a + b > T.length txt) (die ("invalid patch for " <> scenario))
            TIO.writeFile (root </> name) (T.take a txt <> ins <> T.takeEnd b txt)
      outcome <- validateAndStage root Nothing
      let matched = case (wanted, outcome) of
            (Nothing, Right ()) -> True
            (Just prefix, Left why) ->
              prefix `T.isPrefixOf` T.pack why || T.pack why `T.isPrefixOf` prefix
            _ -> False
      unless matched (die (scenario <> ": expected " <> show wanted <> ", got " <> show outcome))
    -- Exact byte staging and no-reuse guard
    forM_ pairs $ \(name, original) -> B.writeFile (root </> name) original
    writeFile (root </> "README.md") "never publish"
    let dst = root </> "nested" </> "output"
    verdict <- validateAndStage root (Just dst)
    assert "valid stage succeeds" (verdict == Right ())
    staged <- listDirectory dst
    assert "only allowlisted files staged" (S.fromList staged == S.fromList publicFiles)
    forM_ staged $ \p -> do
      bytes <- B.readFile (dst </> p)
      assert ("bytes unchanged: " <> p) (M.lookup p base == Just bytes)
    reuse <- try (validateAndStage root (Just dst))
    case reuse of
      Left err | isAlreadyExistsError err -> pure ()
      _ -> die "FAIL: existing stage directory accepted"
    putStrLn ("PASS: ox0-curation spec + " <> show (length fixtures) <> " site-contract fixtures")
