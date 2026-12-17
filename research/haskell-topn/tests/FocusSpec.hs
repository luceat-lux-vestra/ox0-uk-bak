{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (unless)
import Control.Monad.Trans.Except (runExceptT)
import qualified Data.ByteString as B
import Data.IORef (newIORef, atomicModifyIORef')
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime)
import GitHubEvidence hiding (Release)
import FocusSource
import CurationRank
import PolicyRegex
import qualified Text.JSON as J
import WireJson (decodeWire)
import System.Exit (die)

main :: IO ()
main = do
  policyBlob <- readFile "../../config/curation.json"
  (owner,policy,_,patterns) <- case decodeWire policyBlob of
    J.Ok dataValue -> either (die . show) pure (decodeFocusPolicy dataValue)
    J.Error e -> die e
  let duplicate = T.replace "1315088383" "1198454552" (T.pack policyBlob)
  case decodeWire (T.unpack duplicate) of
    J.Ok v | Left (SourceFailure "duplicate enabled Focus project ID") <- decodeFocusPolicy v -> pure ()
    _ -> die "Focus decoder did not reject duplicate enabled IDs"
  let missingName = T.replace (T.pack (show "oxide-batch")) (T.pack (show ("" :: String))) (T.pack policyBlob)
  case decodeWire (T.unpack missingName) of
    J.Ok v | Left (SourceFailure "invalid Focus repository name") <- decodeFocusPolicy v -> pure ()
    _ -> die "Focus decoder allowed an empty project name"
  let excess = T.unpack (T.replace "\"slots\": 2" "\"slots\": 3" (T.pack policyBlob))
  case decodeWire excess of
    J.Ok v | Left _ <- decodeFocusPolicy v -> pure ()
    _ -> die "Focus policy accepted more cards than the rendered section"
  let excessiveConfirmation = T.unpack (T.replace "\"confirm_days\": 2" "\"confirm_days\": 1001" (T.pack policyBlob))
  case decodeWire excessiveConfirmation of
    J.Ok v | Left _ <- decodeFocusPolicy v -> pure ()
    _ -> die "Focus policy accepted confirmation beyond the observation contract"
  let zeroHalfLife = T.unpack (T.replace "\"half_life_days\": 10" "\"half_life_days\": 0" (T.pack policyBlob))
  case decodeWire zeroHalfLife of
    J.Ok v | Left _ <- decodeFocusPolicy v -> pure ()
    _ -> die "invalid Focus configuration reached collection"
  let ownerName = "sample"
      slug = "sample/engine"
      path = "/repos/" <> slug
      project = Project 10 10 "engine" ProductRole
      today = read "2026-12-16 08:00:00 UTC" :: UTCTime
      check msg yes = unless yes (die msg)
      f k = either die pure $ maybe (Left k) Right (M.lookup k patterns)
      metadata = "{\"id\":10,\"full_name\":\"sample/engine\",\"private\":false,\"visibility\":\"public\",\"fork\":false,\"archived\":false,\"default_branch\":\"main\"}"
      sha = "0123456789abcdef0123456789abcdef01234567" :: B.ByteString
      activePr state =
        "{\"id\":20,\"number\":1,\"base\":{\"ref\":\"main\",\"sha\":\"" <> sha <>
        "\",\"repo\":{\"id\":10}},\"head\":{\"ref\":\"fix/something\",\"sha\":\"" <> sha <>
        "\"},\"user\":{\"login\":\"sample\"},\"merged\":true,\"draft\":false,\"state\":\"closed\",\"created_at\":\"2026-12-14T00:00:00Z\",\"merged_at\":\"2026-12-15T00:00:00Z\",\"title\":\"fix: behavior\",\"changed_files\":1,\"updated_at\":\"" <> state <> "\"}"
      one = "{\"total_count\":1,\"incomplete_results\":false,\"items\":[{\"id\":101,\"number\":1,\"pull_request\":{},\"repository_url\":\"https://api.github.com/repos/sample/engine\"}]}"
      none = "{\"total_count\":0,\"incomplete_results\":false,\"items\":[]}"
  check "Focus policy validation preserves integer wire syntax"
    (case decodeWire (T.unpack (T.replace "slots\": 2" "slots\": 2.0" (T.pack policyBlob))) of
      J.Ok altered -> case decodeFocusPolicy altered of Left _ -> True; Right _ -> False
      _ -> False)
  check "policy owner not parsed" (owner == "luceat-lux-vestra")
  let with key action = f key >>= \pattern -> withPattern pattern action >>= either die pure
  with "noise_title" $ \noise -> with "proof_title" $ \proof -> with "proof_noise_title" $ \noiseProof ->
    with "product_path" $ \productRule -> with "proof_path" $ \testPath -> with "excluded_path" $ \excluded ->
      with "support_path" $ \support -> do
        -- The actual configured expressions must preserve classification precedence.
        let rule i t = do x <- i t; either die pure x
            pureRules = Rules (rule noise) (rule proof) (rule noiseProof) (rule productRule)
                         (rule testPath) (rule excluded) (rule support)
        direct <- classify pureRules ProductRole "fix: behavior" ["src/core/engine.rs"]
        noiseChange <- classify pureRules ProductRole "ci(workflow): runner" ["src/core/engine.rs"]
        proofChange <- classify pureRules ProductRole "test: proof" ["src/tests/proof.rs"]
        check "classification diverged" ([direct,noiseChange,proofChange] == [Just Merged,Nothing,Just Proof])
  let rules = Rules (const (pure False)) (const (pure True)) (const (pure False))
                (\pathName -> pure (pathName == "src/core.rs")) (const (pure False)) (const (pure False)) (const (pure False))
      exercise alter oversized = do
        detailCounter <- newIORef (0 :: Int)
        let respond x = pure (Right (HttpReply 200 x))
            client route args
              | route == path = respond metadata
              | route == "/search/issues" = respond (if maybe False ("is:merged" `contains`) (lookup "q" args) then one else none)
              | route == path <> "/compare/" <> TE.decodeUtf8 sha <> "..." <> TE.decodeUtf8 sha =
                  respond (B.concat ["{",jsonKey "base_commit",":{",jsonKey "sha",":",jsonKey sha,"},",
                    jsonKey "files",":[{",jsonKey "filename",":",jsonKey "src/core.rs","}]}"])
              | route == path <> "/pulls/1" = do
                  n <- atomicModifyIORef' detailCounter (\i -> (i+1,i))
                  let row = activePr (if n > 0 then "2026-12-16T00:00:00Z" else "2026-12-15T00:00:00Z")
                      changedRow = TE.encodeUtf8 . T.replace "fix: behavior" "fix: renamed" . TE.decodeUtf8 $ row
                  let large = TE.encodeUtf8 . T.replace "\"changed_files\":1" "\"changed_files\":301" . TE.decodeUtf8
                  respond (if oversized then large row else if alter && n > 0 then changedRow else row)
              | route == path <> "/releases" = respond "[]"
              | otherwise = die ("unexpected Focus request " <> show route)
        collectFocus client rules ownerName policy [project] today
      jsonKey b = B.concat [B.singleton 34,b,B.singleton 34]
      contains needle haystack = any (starts needle) (suffixes haystack)
      starts a b = take (length a) b == a
      suffixes [] = [[]]
      suffixes s@(_:rest) = s:suffixes rest
  invalid <- collectFocus (\_ _ -> die "malformed product catalogue made GitHub requests")
    rules ownerName policy [project{projectFamily=11}] today
  check "an unanchored product family was silently accepted"
    (invalid == Left (SourceFailure "Focus product must anchor its own repository family"))
  normal <- exercise False False >>= either (die . show) pure
  check "timestamp-only provider updates do not invalidate classification" (eligible normal == S.singleton 10 && map eventKind (observed normal) == [Merged])
  oversized <- exercise False True >>= either (die . show) pure
  check "oversized candidate must not disable Focus" (eligible oversized == S.singleton 10 && null (observed oversized) && skippedOversized oversized == 1)
  changed <- exercise True False
  check "must fail closed on changed PR evidence" (changed == Left (SourceFailure "PR revision changed during file collection"))
  -- A failed classification cannot turn into a positive.
  reject <- runExceptT (classify rules ProductRole "fix: behavior" ["docs/policy.md"])
  check "docs-only PR unexpectedly admitted" (reject == Right Nothing)
  putStrLn "PASS: Focus config, classification, source admission and exact revision checks"
