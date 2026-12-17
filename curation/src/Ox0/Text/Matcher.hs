{-# LANGUAGE OverloadedStrings #-}
-- | Pure-Haskell linear-time deterministic classifier.
--
-- Replaces C FFI @Pcre2.hsc@ completely:
--   * Strictly O(n) single-pass token, word-boundary, and path-segment matching.
--   * Zero backtracking and zero ReDoS attack surface by construction.
module Ox0.Text.Matcher
  ( PathClass (..)
  , ImpactSignalKey (..)
  , classifyPath
  , isNoiseTitle
  , isProofTitle
  , detectImpactSignals
  , hasWordPhrase
  ) where

import Data.Char (isAlphaNum, isDigit)
import Data.Text (Text)
import qualified Data.Text as T

data PathClass
  = PathProduct
  | PathProof
  | PathSupport
  | PathExcluded
  | PathOther
  deriving (Eq, Show)

data ImpactSignalKey
  = SigReproduction
  | SigExpectedActual
  | SigTechnicalAnalysis
  | SigEnvironment
  | SigEmpirical
  | SigCodeBlock
  | SigMeasurement
  deriving (Eq, Ord, Show)

-- | Deterministic path classifier based on explicit segment prefixes/names.
classifyPath :: Text -> PathClass
classifyPath rawPath
  | isExcludedPath segments fileName = PathExcluded
  | isProofPath segments fileName    = PathProof
  | isProductPath segments           = PathProduct
  | isSupportPath segments           = PathSupport
  | otherwise                        = PathOther
  where
    normalized = T.replace "\\" "/" rawPath
    segments   = filter (not . T.null) (T.splitOn "/" normalized)
    fileName   = if null segments then "" else last segments

isExcludedPath :: [Text] -> Text -> Bool
isExcludedPath segs file =
  case segs of
    (firstSeg:_) | firstSeg `elem` [".github", "docs", "scripts", "tools"] -> True
    _ ->
      any (`elem` ["build", "target", "node_modules", "dist-newstyle"]) segs
        || file `elem`
             [ "AGENTS.md"
             , "README.md"
             , "Cargo.lock"
             , "package-lock.json"
             , "pnpm-lock.yaml"
             , "gradle.lockfile"
             , "build.gradle"
             , "build.gradle.kts"
             , "Cargo.toml"
             , "package.json"
             ]

isProofPath :: [Text] -> Text -> Bool
isProofPath segs file =
  any (`elem` ["test", "tests", "integrationTest", "testFixtures", "e2e", "benchmark", "benchmarks", "proof", "fixtures", "src-proof"]) segs
    || ("test_" `T.isPrefixOf` file && ".py" `T.isSuffixOf` file)
    || ("_test.py" `T.isSuffixOf` file)
    || ("Spec.hs" `T.isSuffixOf` file)

isProductPath :: [Text] -> Bool
isProductPath segs =
  any (`elem` ["src", "app", "apps", "Sources", "sources", "lib", "engine", "runtime", "extension", "extensions", "protocol"]) segs

isSupportPath :: [Text] -> Bool
isSupportPath segs =
  any (`elem` ["workload", "workloads", "scenario", "scenarios"]) segs

isNoiseTitle :: Text -> Bool
isNoiseTitle t =
  any (`hasWordPrefix` t)
    [ "bump", "chore", "ci", "dependabot", "docs", "format", "lint", "typo", "workflow" ]

isProofTitle :: Text -> Bool
isProofTitle t =
  any (`hasWordPrefix` t)
    [ "bench", "benchmark", "proof", "pwtp", "liquid", "verify", "verification", "workload", "test" ]

-- | Linear-time detection of evidence quality signals in an upstream issue/PR body.
detectImpactSignals :: Text -> [ImpactSignalKey]
detectImpactSignals body =
  concat
    [ [SigReproduction      | any (`hasWordPhrase` body) ["steps to reproduce", "step to reproduce", "reproduction", "reproducer", "reproducible"]]
    , [SigExpectedActual    | hasExpectedActual body]
    , [SigTechnicalAnalysis | any (`hasWordPhrase` body) ["root cause", "source path", "source paths", "stack trace", "call stack", "lifecycle", "race condition", "memory leak"]]
    , [SigEnvironment       | any (`hasWordPhrase` body) ["environment", "version", "versions", "platform", "tested revision"]]
    , [SigEmpirical         | any (`hasWordPhrase` body) ["benchmark", "measurement", "measured", "experiment", "comparison"]]
    , [SigCodeBlock         | "```" `T.isInfixOf` body]
    , [SigMeasurement       | hasNumericMeasurement body]
    ]

-- | Case-insensitive whole-word phrase check in O(n) without regex backtracking.
hasWordPhrase :: Text -> Text -> Bool
hasWordPhrase phrase haystack =
  let needle = tokenize phrase
      tokens = tokenize haystack
  in not (null needle) && isSublist needle tokens

hasWordPrefix :: Text -> Text -> Bool
hasWordPrefix pref haystack =
  let p = T.toLower pref
  in any (p `T.isPrefixOf`) (tokenize haystack)

hasExpectedActual :: Text -> Bool
hasExpectedActual body =
  let tokens = tokenize body
  in "expected" `elem` tokens && "actual" `elem` tokens

-- | Detects concrete quantitative units such as "24ms", "38%", "412 MiB", "1.5 GB".
hasNumericMeasurement :: Text -> Bool
hasNumericMeasurement txt = go (tokenizeWithPercent txt)
  where
    units = ["mib", "gib", "mb", "gb", "ms", "us", "ns", "%"]
    go [] = False
    go (tok:rest)
      | endsWithNumberAndUnit tok = True
      | isPureNumber tok =
          case rest of
            (u:_) | u `elem` units -> True
            _ -> go rest
      | otherwise = go rest

    endsWithNumberAndUnit tok =
      let (digits, suffix) = T.span (\c -> isDigit c || c == '.') tok
      in not (T.null digits) && any isDigit (T.unpack digits) && suffix `elem` units

    isPureNumber tok =
      not (T.null tok)
        && T.all (\c -> isDigit c || c == '.') tok
        && T.any isDigit tok

tokenize :: Text -> [Text]
tokenize =
  filter (not . T.null)
    . T.split (not . isAlphaNum)
    . T.toLower

tokenizeWithPercent :: Text -> [Text]
tokenizeWithPercent =
  filter (not . T.null)
    . T.split (\c -> not (isAlphaNum c || c == '.' || c == '%'))
    . T.toLower

isSublist :: Eq a => [a] -> [a] -> Bool
isSublist needle = go
  where
    go [] = False
    go xs@(_:rest)
      | needle `startsWith` xs = True
      | otherwise              = go rest

    startsWith [] _          = True
    startsWith _ []          = False
    startsWith (a:as) (b:bs) = a == b && startsWith as bs
