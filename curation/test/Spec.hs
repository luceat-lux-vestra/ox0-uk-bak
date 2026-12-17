{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (unless)
import qualified Data.ByteString as BS
import Ox0.Core.BoundedSelection (takeDistinctBy)
import Ox0.Core.Rank (Mode (..), PublicationDecision (..), publicationDecision)
import Ox0.Policy (decodePolicyBytes)
import System.Exit (die)

assert :: String -> Bool -> IO ()
assert label ok = unless ok (die ("FAIL: " <> label))

main :: IO ()
main = do
  -- 1. BoundedSelection contract
  let items = [("a", "u1"), ("a", "u2"), ("b", "u2"), ("c", "u3"), ("d", "u4")] :: [(String, String)]
      picked = takeDistinctBy fst snd 3 items
  assert "takeDistinctBy bounds length and deduplicates source/url" (picked == [("a", "u1"), ("b", "u2"), ("c", "u3")])

  -- 2. PublicationDecision contract
  assert "Retained never deploys" (publicationDecision Retained False == PublicationDecision False False)
  assert "Fresh deploys when live differs" (publicationDecision Fresh False == PublicationDecision True True)
  assert "Fresh skips deploy when live matches" (publicationDecision Fresh True == PublicationDecision False True)

  -- 3. Policy unknown-key rejection
  let badJson = BS.pack (map (fromIntegral . fromEnum) ("{\"schema\":2,\"unknown_key\":1}" :: String))
  case decodePolicyBytes badJson of
    Left _  -> pure ()
    Right _ -> die "FAIL: unknown policy keys must be rejected"

  putStrLn "PASS: ox0-curation core spec"
