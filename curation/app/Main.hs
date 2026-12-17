{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Data.Text as T
import Ox0.Pipeline (runCheckPolicy)
import Ox0.Policy (loadPolicy)
import System.Environment (getArgs)
import System.Exit (die)

usage :: String
usage = unlines
  [ "usage: ox0-curation <command> [args]"
  , "  check-policy POLICY.json"
  , "  validate-site ROOT [--stage NEW_DIR]"
  , "  candidate ROOT DESTINATION [--state STATE.json]"
  , "  refresh-pages ROOT DESTINATION STATE.json"
  , "  verify-live MANIFEST.json SECONDS"
  ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["check-policy", policyPath] -> do
      (digest, pol) <- loadPolicy policyPath >>= either die pure
      runCheckPolicy pol >>= either die pure
      putStrLn ("PASS: policy verified (" <> T.unpack digest <> ")")
    _ -> die usage
