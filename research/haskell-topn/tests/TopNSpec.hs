module Main (main) where
import BoundedSelection (takeDistinctBy)
import Control.Monad (forM_, unless)
import Data.List (permutations, sortOn)
import Data.Ord (Down(..))
import qualified Data.Set as Set
import System.Exit (die)
import TopN

reference :: Integer -> [Candidate] -> [Candidate]
reference n rows = take (fromInteger n) (foldl keep [] sorted)
  where
    sorted = sortOn (\r -> (Down (timeRank r), sourceRank r, urlRank r)) rows
    keep chosen r
      | any (\c -> sourceRank c == sourceRank r || urlRank c == urlRank r) chosen = chosen
      | otherwise = chosen <> [r]

main :: IO ()
main = do
  let sample = [Candidate 1 0 0 2, Candidate 2 1 0 3, Candidate 3 1 1 3, Candidate 4 1 1 1]
      ties = [Candidate 5 0 0 2, Candidate 6 0 0 2]
      next x = (1664525*x + 1013904223) `mod` (4294967296 :: Integer)
      vectors = [ [Candidate key (a `mod` 6) (b `mod` 3) (c `mod` 5) |
         (key,(a,b,c)) <- zip [1..(i `mod` 24)] (triples (drop 1 (iterate next (909+i))))] | i <- [0..127] ]
      triples (a:b:c:rest) = (a,b,c) : triples rest
      triples _ = []
      distinct = [Candidate i i i i | i <- [1..4]]
      cases = ([] : permutations sample) <> permutations distinct <> permutations ties <> vectors
  forM_ [(rows,n) | rows <- cases, n <- [0,1,2,3,4,20]] $ \(rows,n) -> do
    let result = topN n rows
    unless (result == reference n rows &&
            toInteger (length result) <= n &&
            Set.fromList result `Set.isSubsetOf` Set.fromList rows)
      (die "TopN disagreed with the stable ranking oracle")
    let sorted = sortOn (\r -> (Down (timeRank r), sourceRank r, urlRank r)) rows
        liveResult = takeDistinctBy sourceRank urlRank (fromInteger n) sorted
    unless (liveResult == reference n rows)
      (die "Production selector disagreed with the stable ranking oracle")
  putStrLn ("PASS: " <> show (length cases * 6) <> " fixture Top-N and production selection cases")
