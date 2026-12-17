{-# LANGUAGE NoImplicitPrelude #-}
-- | LiquidHaskell-verified deterministic Top-N selection core.
--
-- Proved properties:
--   1. Cardinality bound:  @len v <= n@
--   2. Subset soundness:   @Set_sub (itemSet v) (itemSet xs)@
--   3. Descending order:   @isDesc v@ (transitive total preorder on score/source/url)
--   4. Key uniqueness:     @uniqueKeys v@ (no duplicate sourceKey or urlKey)
module Ox0.Proof.Selection
  ( SelectItem (..)
  , beats
  , itemSet
  , sourceKeys
  , urlKeys
  , allBeats
  , isDesc
  , uniqueKeys
  , insertDesc
  , sortDesc
  , pickDistinct
  , selectTopDistinct
  ) where

import Prelude (Bool (..), Eq (..), Integer, Ord (..), (&&), (||), (-), not)
import qualified Data.Set as Set

data SelectItem = SelectItem
  { siId        :: !Integer
  , siScore     :: !Integer
  , siSourceKey :: !Integer
  , siUrlKey    :: !Integer
  } deriving (Eq, Ord)

{-@ measure itemSet @-}
itemSet :: [SelectItem] -> Set.Set SelectItem
itemSet []     = Set.empty
itemSet (x:xs) = Set.singleton x `Set.union` itemSet xs

{-@ measure sourceKeys @-}
sourceKeys :: [SelectItem] -> Set.Set Integer
sourceKeys []     = Set.empty
sourceKeys (x:xs) = Set.singleton (siSourceKey x) `Set.union` sourceKeys xs

{-@ measure urlKeys @-}
urlKeys :: [SelectItem] -> Set.Set Integer
urlKeys []     = Set.empty
urlKeys (x:xs) = Set.singleton (siUrlKey x) `Set.union` urlKeys xs

-- | Total deterministic ranking order:
-- higher score first; ties broken by ascending sourceKey, then ascending urlKey.
{-@ reflect beats @-}
beats :: SelectItem -> SelectItem -> Bool
beats x y =
  siScore x > siScore y
    || (siScore x == siScore y && siSourceKey x < siSourceKey y)
    || (siScore x == siScore y && siSourceKey x == siSourceKey y && siUrlKey x <= siUrlKey y)

{-@ reflect allBeats @-}
allBeats :: SelectItem -> [SelectItem] -> Bool
allBeats _ []     = True
allBeats x (y:ys) = beats x y && allBeats x ys

{-@ reflect isDesc @-}
isDesc :: [SelectItem] -> Bool
isDesc []     = True
isDesc (x:xs) = allBeats x xs && isDesc xs

{-@ reflect uniqueKeys @-}
uniqueKeys :: [SelectItem] -> Bool
uniqueKeys []     = True
uniqueKeys (x:xs) =
  not (Set.member (siSourceKey x) (sourceKeys xs))
    && not (Set.member (siUrlKey x) (urlKeys xs))
    && uniqueKeys xs

{-@ lemmaAllBeatsTrans :: x:SelectItem -> y:{SelectItem | beats x y}
      -> ys:{[SelectItem] | allBeats y ys}
      -> {v:() | allBeats x ys} / [len ys] @-}
lemmaAllBeatsTrans :: SelectItem -> SelectItem -> [SelectItem] -> ()
lemmaAllBeatsTrans _ _ []     = ()
lemmaAllBeatsTrans x y (_:ys) = lemmaAllBeatsTrans x y ys

{-@ lemmaInsertAllBeats :: z:SelectItem -> x:{SelectItem | beats z x}
      -> ys:{[SelectItem] | allBeats z ys && isDesc ys}
      -> {v:() | allBeats z (insertDesc x ys)} / [len ys] @-}
lemmaInsertAllBeats :: SelectItem -> SelectItem -> [SelectItem] -> ()
lemmaInsertAllBeats _ _ []     = ()
lemmaInsertAllBeats z x (y:ys)
  | beats x y = ()
  | otherwise = lemmaInsertAllBeats z x ys

{-@ reflect insertDesc @-}
{-@ insertDesc :: x:SelectItem -> ys:{[SelectItem] | isDesc ys}
      -> {v:[SelectItem] | itemSet v = Set_cup (Set_sng x) (itemSet ys) && isDesc v}
      / [len ys] @-}
insertDesc :: SelectItem -> [SelectItem] -> [SelectItem]
insertDesc x [] = [x]
insertDesc x (y:ys)
  | beats x y =
      let _ = lemmaAllBeatsTrans x y ys
      in x : y : ys
  | otherwise =
      let _ = lemmaInsertAllBeats y x ys
      in y : insertDesc x ys

{-@ sortDesc :: xs:[SelectItem]
      -> {v:[SelectItem] | itemSet v = itemSet xs && isDesc v} / [len xs] @-}
sortDesc :: [SelectItem] -> [SelectItem]
sortDesc []     = []
sortDesc (x:xs) = insertDesc x (sortDesc xs)

{-@ lemmaPickPreservesAllBeats :: z:SelectItem -> n:Nat
      -> usedS:Set.Set Integer -> usedU:Set.Set Integer
      -> xs:{[SelectItem] | isDesc xs && allBeats z xs}
      -> {v:() | allBeats z (pickDistinct n usedS usedU xs)} / [len xs] @-}
lemmaPickPreservesAllBeats
  :: SelectItem -> Integer -> Set.Set Integer -> Set.Set Integer -> [SelectItem] -> ()
lemmaPickPreservesAllBeats _ _ _ _ [] = ()
lemmaPickPreservesAllBeats z n usedS usedU (x:xs)
  | n <= 0 = ()
  | Set.member (siSourceKey x) usedS || Set.member (siUrlKey x) usedU =
      lemmaPickPreservesAllBeats z n usedS usedU xs
  | otherwise =
      lemmaPickPreservesAllBeats
        z
        (n - 1)
        (Set.insert (siSourceKey x) usedS)
        (Set.insert (siUrlKey x) usedU)
        xs

{-@ reflect pickDistinct @-}
{-@ pickDistinct :: n:Nat -> usedS:Set.Set Integer -> usedU:Set.Set Integer
      -> xs:{[SelectItem] | isDesc xs}
      -> {v:[SelectItem] | len v <= n
                        && Set_sub (itemSet v) (itemSet xs)
                        && isDesc v
                        && uniqueKeys v
                        && Set_emp (Set_cap (sourceKeys v) usedS)
                        && Set_emp (Set_cap (urlKeys v) usedU)}
      / [len xs] @-}
pickDistinct
  :: Integer -> Set.Set Integer -> Set.Set Integer -> [SelectItem] -> [SelectItem]
pickDistinct _ _ _ [] = []
pickDistinct n usedS usedU (x:xs)
  | n <= 0 = []
  | Set.member (siSourceKey x) usedS || Set.member (siUrlKey x) usedU =
      pickDistinct n usedS usedU xs
  | otherwise =
      let usedS' = Set.insert (siSourceKey x) usedS
          usedU' = Set.insert (siUrlKey x) usedU
          _      = lemmaPickPreservesAllBeats x (n - 1) usedS' usedU' xs
      in x : pickDistinct (n - 1) usedS' usedU' xs

-- | Top-N deterministic selection with proved cardinality, subset, descending order,
-- and dual-key uniqueness invariants.
{-@ selectTopDistinct :: n:Nat -> xs:[SelectItem]
      -> {v:[SelectItem] | len v <= n
                        && Set_sub (itemSet v) (itemSet xs)
                        && isDesc v
                        && uniqueKeys v} @-}
selectTopDistinct :: Integer -> [SelectItem] -> [SelectItem]
selectTopDistinct n xs = pickDistinct n Set.empty Set.empty (sortDesc xs)
