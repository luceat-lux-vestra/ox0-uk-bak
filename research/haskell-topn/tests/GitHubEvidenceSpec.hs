{-# LANGUAGE OverloadedStrings #-}
module Main (main) where
import qualified Data.ByteString as B
import Data.Either (isLeft)
import qualified Data.Text as T
import Data.IORef (newIORef, atomicModifyIORef')
import Control.Monad (unless)
import GitHubEvidence
import System.Exit (die)

main :: IO ()
main = do
  let slug = "sample/tool"
      path = "/repos/" <> slug
      rel = path <> "/releases"
      metadata = "{\"id\":12,\"full_name\":\"sample/tool\",\"private\":false,\"visibility\":\"public\",\"fork\":false,\"archived\":false,\"default_branch\":\"main\",\"stargazers_count\":5}"
      stable = "{\"id\":1,\"prerelease\":false,\"draft\":false,\"published_at\":\"2026-12-12T00:00:00Z\",\"tag_name\":\"v1.0\"}"
      draft = "{\"id\":2,\"prerelease\":false,\"draft\":true}"
      client repoJson pages route _
        | route == path = pure (Right (HttpReply 200 repoJson))
        | route == rel = pure (Right (HttpReply 200 pages))
        | otherwise = pure (Left (SourceFailure "unexpected request"))
      normal = client metadata ("[" <> stable <> "," <> draft <> "]")
      check name v = unless v (die ("FAIL " <> name))
  check "bearer token framing allows supported opaque formats"
    (all bearerTextSafe ["ghs_example_test", "eyJ-example.abc_def.xyz", "opaque+base64/=="])
  check "bearer credential must never inject config or headers"
    (not (any bearerTextSafe ["", "abc\nheader=evil", "abc\rInjected", "abc\"evil", "abc\\evil", "a==b", "a b"]))
  repo <- repository normal slug (Just 12) >>= either (die . show) pure
  check "metadata ID, branch and stars" (repositoryId repo == 12 && defaultBranch repo == "main" && starCount repo == Just 5)
  verified <- stableReleases normal repo >>= either (die . show) pure
  check "draft ignored, stable admitted" (map releaseId verified == [1])
  decimalId <- repository (client ("{\"id\":12.0," <> B.drop 9 metadata) "[]") slug (Just 12)
  check "wire decimals are not repository integer identities" (isLeft decimalId)
  duplicateNested <- repository (client ("{\"unused\":{\"dup\":1,\"dup\":2}," <> B.drop 1 metadata) "[]") slug (Just 12)
  check "duplicate JSON fields rejected even when nested" (isLeft duplicateNested)
  badId <- repository normal slug (Just 11)
  check "repository transfer or ID mismatch fails closed" (case badId of Left (VisibilityFailure _) -> True; _ -> False)
  secret <- repository (client "{}" "[]") slug (Just 12)
  check "missing explicit public visibility" (case secret of Left (VisibilityFailure _) -> True; _ -> False)
  missing <- repository (\_ _ -> pure (Right (HttpReply 404 B.empty))) slug Nothing
  check "404 classified as visibility failure" (case missing of Left (VisibilityFailure _) -> True; _ -> False)
  redirect <- repository (\_ _ -> pure (Right (HttpReply 301 B.empty))) slug Nothing
  check "no redirect admission" (isLeft redirect)
  duplicate <- stableReleases (client metadata ("[" <> stable <> "," <> stable <> "]")) repo
  check "duplicate releases rejected" (isLeft duplicate)
  recheck <- newIORef (0 :: Int)
  changed <- stableReleases (\route params ->
    if route /= path then normal route params else do
      seen <- atomicModifyIORef' recheck (\n -> (n+1,n))
      unless (seen == 0) (die "unexpected repeats")
      pure (Right (HttpReply 404 B.empty))) repo
  check "release observations not trusted after repo visibility changes" (case changed of Left (VisibilityFailure _) -> True; _ -> False)
  check "branch literal safe" (refValid "feature/signed-v2" && not (any refValid (map T.pack ["../main","a/.bad","refs/heads/foo.lock","..","master@{1}"])))
  putStrLn "PASS: GitHub public identity and release evidence checks"
