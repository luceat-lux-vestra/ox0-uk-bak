module BoundedSelection (takeDistinctBy) where

import qualified Data.Set as Set

-- Keep input order, rejecting any later row that shares at least one key
-- with an accepted row. The proof covers the size cap, not key uniqueness.
{-@ takeDistinctBy :: (Ord source, Ord url)
      => (a -> source) -> (a -> url) -> n:{v:Int | 0 <= v} -> xs:[a]
      -> {v:[a] | len v <= n} @-}
takeDistinctBy :: (Ord source, Ord url) => (a -> source) -> (a -> url) -> Int -> [a] -> [a]
takeDistinctBy sourceKey urlKey n = choose sourceKey urlKey Set.empty Set.empty n

{-@ choose :: (Ord source, Ord url)
      => (a -> source) -> (a -> url) -> Set.Set source -> Set.Set url
      -> n:{v:Int | 0 <= v} -> xs:[a] -> {v:[a] | len v <= n} / [len xs] @-}
choose :: (Ord source, Ord url)
       => (a -> source) -> (a -> url) -> Set.Set source -> Set.Set url -> Int -> [a] -> [a]
choose _ _ _ _ n _ | n <= 0 = []
choose _ _ _ _ _ [] = []
choose sourceKey urlKey used urls n (x:xs)
  | sourceKey x `Set.member` used || urlKey x `Set.member` urls =
      choose sourceKey urlKey used urls n xs
  | otherwise =
      x : choose sourceKey urlKey (Set.insert (sourceKey x) used) (Set.insert (urlKey x) urls) (n - 1) xs
