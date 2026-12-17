{-# LANGUAGE OverloadedStrings #-}
-- | Thin CLI entrypoint for the ox0-curation PwTP engine.
module Main (main) where

import Data.Aeson (encode)
import qualified Data.ByteString.Lazy.Char8 as BLC
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Ox0.Net.Http (liveHttpsTransport)
import Ox0.Pipeline
  ( runCheckPolicy
  , runCurateAndStage
  , runValidateSiteDir
  , runVerifyLive
  )
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

usage :: String
usage = unlines
  [ "Usage: ox0-curation <command>"
  , "  check-policy <policy.json>"
  , "  validate-site <policy.json> <site-dir>"
  , "  curate <policy.json> <template.html> <styles.css> <stage-dir>"
  , "  verify-live <policy.json> <staged-dir>"
  ]

failWith :: String -> IO a
failWith msg = hPutStrLn stderr ("FAIL: " <> msg) >> exitFailure

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["check-policy", policyPath] -> do
      res <- runCheckPolicy policyPath
      case res of
        Left err     -> failWith err
        Right digest -> putStrLn ("PASS: policy sha256=" <> T.unpack digest)

    ["validate-site", policyPath, siteDir] -> do
      res <- runValidateSiteDir policyPath siteDir
      case res of
        Left err       -> failWith err
        Right manifest -> BLC.putStrLn (encode manifest)

    ["curate", policyPath, tmplPath, cssPath, stageDir] -> do
      transport <- liveHttpsTransport
      mTokenStr <- lookupEnv "GITHUB_TOKEN"
      let mToken = fmap (TE.encodeUtf8 . T.pack) mTokenStr
      res <- runCurateAndStage policyPath tmplPath cssPath stageDir transport mToken
      case res of
        Left err      -> failWith err
        Right receipt -> BLC.putStrLn (encode receipt)

    ["verify-live", policyPath, stagedDir] -> do
      transport <- liveHttpsTransport
      res <- runVerifyLive policyPath stagedDir transport
      case res of
        Left err -> failWith err
        Right () -> putStrLn "PASS: live 4-file byte verification"

    _ -> failWith usage
