{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Data.Text as T
import Ox0.Net.Http (newTlsTransport)
import Ox0.Pipeline (runCheckPolicy)
import Ox0.Policy (loadPolicy, polRuntime)
import Ox0.Site.Contract (validateAndStage)
import Ox0.Site.Verify (verifyManifestFile)
import System.Environment (getArgs)
import System.Exit (die)
import Text.Read (readMaybe)

usage :: String
usage = unlines
  [ "usage: ox0-curation <command> [args]"
  , "  check-policy POLICY.json"
  , "  validate-site ROOT [--stage NEW_DIR]"
  , "  verify-live POLICY.json MANIFEST.json SECONDS"
  , "  candidate ROOT DESTINATION [--state STATE.json]"
  , "  refresh-pages ROOT DESTINATION STATE.json"
  ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["check-policy", policyPath] -> do
      (digest, pol) <- loadPolicy policyPath >>= either die pure
      runCheckPolicy pol >>= either die pure
      putStrLn ("PASS: policy verified (" <> T.unpack digest <> ")")
    ["validate-site", root] ->
      validateAndStage root Nothing >>= either die (const (putStrLn "PASS: public site contract"))
    ["validate-site", root, "--stage", dst] ->
      validateAndStage root (Just dst) >>= either die (const (putStrLn "PASS: public site contract"))
    ["verify-live", policyPath, manifestPath, secsStr] -> do
      (_, pol) <- loadPolicy policyPath >>= either die pure
      secs <- maybe (die "invalid verification budget") pure (readMaybe secsStr)
      transport <- newTlsTransport
      verifyManifestFile (polRuntime pol) transport manifestPath secs
    _ -> die usage
