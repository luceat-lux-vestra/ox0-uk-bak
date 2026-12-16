{-# OPTIONS_GHC -Wno-unused-top-binds #-}
module TopN (Candidate (..), topN) where

-- The Haskell input layer maps timestamps, source names and canonical URLs to
-- order-preserving ranks, leaving the full original records with the caller.
-- The proof below concerns all fields of these normalized candidates.
import qualified Data.Set as Set

data Candidate = Candidate
  { candidateId :: !Integer
  , timeRank :: !Integer
  , sourceRank :: !Integer
  , urlRank :: !Integer
  } deriving (Eq, Ord, Read, Show)

-- A logical measure over lists, not a set allocated by the running program.
{-@ measure members @-}
members :: [Candidate] -> Set.Set Candidate
members [] = Set.empty
members (x:xs) = Set.singleton x `Set.union` members xs

first :: Candidate -> Candidate -> Bool
first x y =
  case compare (timeRank y) (timeRank x) of
    EQ -> (sourceRank x, urlRank x) <= (sourceRank y, urlRank y)
    order -> order == LT

{-@ insertRanked :: x:Candidate -> ys:[Candidate]
      -> {v:[Candidate] | members v = Set_cup (Set_sng x) (members ys)} / [len ys] @-}
insertRanked :: Candidate -> [Candidate] -> [Candidate]
insertRanked x [] = [x]
insertRanked x ys@(y:rest)
  | first x y = x : ys
  | otherwise = y : insertRanked x rest

{-@ rank :: xs:[Candidate] -> {v:[Candidate] | members v = members xs} / [len xs] @-}
rank :: [Candidate] -> [Candidate]
rank [] = []
rank (x:xs) = insertRanked x (rank xs)

{-@ topN :: n:{v:Integer | 0 <= v} -> xs:[Candidate]
      -> {v:[Candidate] | len v <= n && Set_sub (members v) (members xs)} @-}
topN :: Integer -> [Candidate] -> [Candidate]
topN n xs = select n [] [] (rank xs)

{-@ select :: n:{v:Integer | 0 <= v} -> [Integer] -> [Integer] -> xs:[Candidate]
      -> {v:[Candidate] | len v <= n && Set_sub (members v) (members xs)} / [len xs] @-}
select :: Integer -> [Integer] -> [Integer] -> [Candidate] -> [Candidate]
select n usedSources usedUrls xs
  | n <= 0 = []
  | otherwise = case xs of
      [] -> []
      x:rest
        | sourceRank x `elem` usedSources || urlRank x `elem` usedUrls ->
            select n usedSources usedUrls rest
        | otherwise ->
            x : select (n - 1) (sourceRank x : usedSources) (urlRank x : usedUrls) rest
