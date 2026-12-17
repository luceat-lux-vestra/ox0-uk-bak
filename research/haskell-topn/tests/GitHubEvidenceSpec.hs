{-# LANGUAGE OverloadedStrings #-}
module Main (main) where
import qualified Data.ByteString as B
import qualified Data.Text.Encoding as TE
import WireJson (decodeWire)
import Data.Either (isLeft)
import qualified Data.Text as T
import qualified Data.Set as S
import qualified Data.Map.Strict as M
import BlogCatalogue (Catalogue(..), collectLocales)
import Data.Time (UTCTime)
import qualified FeaturedSource as F
import CurationRank (FeaturedPolicy(..))
import Data.IORef (newIORef, atomicModifyIORef')
import Control.Monad (unless)
import GitHubEvidence
import qualified Text.JSON as J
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
  let observedRevision = "0123456789abcdef0123456789abcdef01234567"
      localeClient route args
        | route == path = pure (Right (HttpReply 200 metadata))
        | route == path <> "/commits" && lookup "sha" args == Just "main" &&
            lookup "per_page" args == Just "1" =
            pure (Right (HttpReply 200 (TE.encodeUtf8 ("[{\"sha\":\"" <> observedRevision <> "\"}]"))))
        | route == path <> "/contents/posts" && lookup "ref" args == Just (T.unpack observedRevision) =
            pure (Right (HttpReply 200 "[]"))
        | otherwise = pure (Left (SourceFailure "locale catalogue did not resolve the observed branch by exact SHA"))
  locale <- collectLocales localeClient (Catalogue slug 12 "posts" "article.json" 1000)
  check "locale catalogue resolves the observed branch, then reads frozen contents" (locale == Right M.empty)
  check "bearer token framing allows supported opaque formats"
    (all bearerTextSafe ["ghs_example_test", "eyJ-example.abc_def.xyz", "opaque+base64/=="])
  check "bearer credential must never inject config or headers"
    (not (any bearerTextSafe ["", "abc\nheader=evil", "abc\rInjected", "abc\"evil", "abc\\evil", "a==b", "a b"]))
  repo <- repository normal slug (Just 12) >>= either (die . show) pure
  check "metadata ID, branch and stars" (repositoryId repo == 12 && defaultBranch repo == "main" && starCount repo == Just 5)
  verified <- stableReleases normal repo >>= either (die . show) pure
  check "draft ignored, stable admitted" (map releaseId verified == [1])
  let fullPages overflow route args
        | route == rel, Just p <- lookup "page" args =
            let page = read p :: Int
                offset = (page - 1) * 100
                ids = if page <= 20 then [offset+1..offset+100] else [2001 | overflow]
                row n = TE.encodeUtf8 ("{\"id\":" <> T.pack (show n) <> ",\"prerelease\":false,\"draft\":true}")
            in pure (Right (HttpReply 200 ("[" <> B.intercalate "," (map row ids) <> "]")))
        | otherwise = normal route args
  terminalFull <- stableReleases (fullPages False) repo
  check "exactly 20 full pages followed by an empty terminal page are accepted" (terminalFull == Right [])
  overflow <- stableReleases (fullPages True) repo
  check "a nonempty page beyond the release capacity is refused" (overflow == Left (SourceFailure "release pagination capacity exceeded"))
  decimalId <- repository (client ("{\"id\":12.0," <> B.drop 9 metadata) "[]") slug (Just 12)
  check "wire decimals are not repository integer identities" (isLeft decimalId)
  duplicateNested <- repository (client ("{\"unused\":{\"dup\":1,\"dup\":2}," <> B.drop 1 metadata) "[]") slug (Just 12)
  check "duplicate JSON fields rejected even when nested" (isLeft duplicateNested)
  badId <- repository normal slug (Just 11)
  check "repository transfer or ID mismatch fails closed" (case badId of Left (VisibilityFailure _) -> True; _ -> False)
  let alter a b = TE.encodeUtf8 . T.replace a b . TE.decodeUtf8 $ metadata
      escaped = decodeWire "\"Fix \\uD83D\\uDE00\""
      scalar = decodeWire "\"Fix 😀\""
  check "supplementary character parity"
    (case (escaped,scalar) of (J.Ok (J.JSString x),J.Ok (J.JSString y)) -> x == y; _ -> False)
  check "isolated surrogate refused"
    (case decodeWire "\"\\uD83D\"" of J.Error _ -> True; _ -> False)
  secret <- repository (client (alter "\"visibility\":\"public\"," "") "[]") slug (Just 12)
  hidden <- repository (client (alter "\"private\":false" "\"private\":true") "[]") slug (Just 12)
  check "missing explicit public visibility" (case secret of Left (VisibilityFailure _) -> True; _ -> False)
  check "positive public label cannot override private flag" (case hidden of Left (VisibilityFailure _) -> True; _ -> False)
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
  let time = read "2026-12-16 08:00:00 UTC" :: UTCTime
      absentRepo = alter "\"id\":12,\"full_name\":\"sample/tool\"" "\"id\":13,\"full_name\":\"sample/other\""
      verifyFeatured status moveBranch = do
        counter <- newIORef (0 :: Int)
        let api route args
              | route == "/repos/sample/other" = pure (Right (HttpReply 200 absentRepo))
              | route == "/repos/sample/other/readme" = pure (Right (HttpReply status B.empty))
              | route == path = do
                  seen <- atomicModifyIORef' counter (\n -> (n+1,n))
                  let fresh = alter "\"default_branch\":\"main\"" "\"default_branch\":\"next\""
                  pure (Right (HttpReply 200 (if moveBranch && seen >= 2 then fresh else metadata)))
              | route == path <> "/readme" && args == [("ref","main")] =
                  pure (Right (HttpReply 200 "{\"size\":1}"))
              | otherwise = normal route args
        F.collectFeatured api (\_ -> pure (Left "unexpected Marketplace call"))
          (FeaturedPolicy 2 1 1 1 0 0 [] []) 10 1048576 "sample"
          [F.FeaturedProject 13 "other" "Other" "" Nothing,F.FeaturedProject 12 "tool" "Tool" "" Nothing]
          S.empty time
  good <- verifyFeatured 404 False
  check "missing README only excludes that project" (fmap (map (F.featuredId . F.project)) good == Right [12])
  unavailable <- verifyFeatured 503 False
  check "README service failure is not ineligibility" (isLeft unavailable)
  branchChanged <- verifyFeatured 404 True
  check "Featured uses evidence from the current default branch"
    (case branchChanged of Left (VisibilityFailure _) -> True; _ -> False)
  let metadataText idWire = "{\"id\":" <> idWire <>
        ",\"xmlId\":\"sample.tool\",\"isHidden\":false,\"isBlocked\":false,\"downloads\":42}"
      market idWire url = pure (Right (if "/updates?" `T.isInfixOf` url then "[]" else metadataText idWire))
  marketOK <- F.marketplace (market "42") 10 1048576 time ("sample.tool",42)
  marketDecimal <- F.marketplace (market "42.0") 10 1048576 time ("sample.tool",42)
  marketTooLarge <- F.marketplace (market "42") 10 32 time ("sample.tool",42)
  check "Marketplace uses the configured byte limit" (isLeft marketTooLarge)
  check "Marketplace rejects a decimal identity while preserving plain integers"
    (marketOK == Right (Nothing,Just 42) && isLeft marketDecimal)
  shipped <- T.pack <$> readFile "../../config/curation.json"
  let decodePortfolio content = case decodeWire (T.unpack content) of
        J.Ok v -> F.decodeFeaturedPolicy v
        J.Error msg -> Left (SourceFailure msg)
      longDescription = T.replace "WYSIWYG Markdown editing for JetBrains IDEs." (T.replicate 241 "a") shipped
      longName = T.replace "\"display_name\": \"MarkFlow\"" ("\"display_name\": \"" <> T.replicate 241 "a" <> "\"") shipped
  check "Featured decoder rejects duplicate enabled IDs"
    (case decodePortfolio (T.replace "\"id\": 1315088383" "\"id\": 1198454552" shipped) of
      Left (SourceFailure "duplicate enabled Featured project ID") -> True
      _ -> False)
  check "Featured decoder rejects invalid Marketplace identity"
    (case decodeWire (T.unpack shipped) of
      J.Ok (J.JSObject o) -> case lookup "projects" (J.fromJSObject o) of
        Just (J.JSArray rows) ->
          let invalidate (J.JSObject project) = J.makeObj [(k, if k == "marketplace_id" then J.showJSON (0 :: Integer) else v)
                                                           | (k,v) <- J.fromJSObject project]
              invalidate row = row
          in case F.decodeFeaturedPolicy (J.makeObj [(k, if k == "projects" then J.JSArray (map invalidate rows) else v)
                                                     | (k,v) <- J.fromJSObject o]) of
               Left (SourceFailure "invalid Marketplace project identity") -> True
               _ -> False
        _ -> False
      _ -> False)
  check "Featured project name must have visible text"
    (isLeft (decodePortfolio (T.replace "\"display_name\": \"MarkFlow\"" "\"display_name\": \"   \"" shipped)))
  check "Featured policy must fit the rendered section"
    (isLeft (decodePortfolio (T.replace "\"slots\": 4" "\"slots\": 5" shipped)))
  check "the shipped Featured configuration passes the production decoder" (not (isLeft (decodePortfolio shipped)))
  check "Featured text must meet the public display contract"
    (isLeft (decodePortfolio (T.replace "WYSIWYG Markdown editing for JetBrains IDEs." "成" shipped)) &&
     isLeft (decodePortfolio (T.replace "\"display_name\": \"MarkFlow\"" "\"display_name\": \"See npm.ox0.uk\"" shipped)))
  check "Featured description must respect the configured bound" (isLeft (decodePortfolio longDescription))
  check "Featured name must respect the renderer and policy bound" (isLeft (decodePortfolio longName))
  putStrLn "PASS: GitHub public identity and release evidence checks"
