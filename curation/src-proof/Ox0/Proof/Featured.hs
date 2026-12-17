{-# LANGUAGE NoImplicitPrelude #-}
-- | LiquidHaskell-verified Featured portfolio scoring and bounded selection.
--
-- Proved properties:
--   1. Adoption band is strictly bounded: @0 <= band <= maxBand@.
--   2. Every selected project satisfies @frScore >= fpMinScore@.
--   3. Selected count never exceeds @fpSlots@.
--   4. Output is deterministically ordered descending by score (then ascending ID).
module Ox0.Proof.Featured
  ( FeaturedPolicy (..)
  , ProductMetrics (..)
  , FeaturedResult (..)
  , adoptionBand
  , evalFeatured
  , allMinScore
  , isDescFeatured
  , selectFeatured
  ) where

import Prelude
  ( Bool (..)
  , Eq (..)
  , Integer
  , Maybe (..)
  , Ord (..)
  , (&&)
  , (||)
  , (+)
  , (-)
  , (*)
  , not
  )

data FeaturedPolicy = FeaturedPolicy
  { fpSlots          :: !Integer
  , fpMinScore       :: !Integer
  , fpDocumentedPts  :: !Integer
  , fpStablePts      :: !Integer
  , fpAdoptionPts    :: !Integer
  , fpMaxBand        :: !Integer
  , fpStarThresholds :: ![Integer]
  , fpDownThresholds :: ![Integer]
  } deriving (Eq)

{-@ data FeaturedPolicy = FeaturedPolicy
      { fpSlots          :: Nat
      , fpMinScore       :: Nat
      , fpDocumentedPts  :: Nat
      , fpStablePts      :: Nat
      , fpAdoptionPts    :: Nat
      , fpMaxBand        :: Nat
      , fpStarThresholds :: [Nat]
      , fpDownThresholds :: [Nat]
      } @-}

data ProductMetrics = ProductMetrics
  { pmId            :: !Integer
  , pmEligible      :: !Bool
  , pmDocumented    :: !Bool
  , pmStableRelease :: !Bool
  , pmMarketplace   :: !Bool
  , pmStars         :: !Integer
  , pmDownloads     :: !Integer
  } deriving (Eq)

{-@ data ProductMetrics = ProductMetrics
      { pmId            :: {v:Integer | v > 0}
      , pmEligible      :: Bool
      , pmDocumented    :: Bool
      , pmStableRelease :: Bool
      , pmMarketplace   :: Bool
      , pmStars         :: Nat
      , pmDownloads     :: Nat
      } @-}

data FeaturedResult = FeaturedResult
  { frProduct      :: !ProductMetrics
  , frScore        :: !Integer
  , frAdoptionBand :: !Integer
  } deriving (Eq)

{-@ data FeaturedResult = FeaturedResult
      { frProduct      :: ProductMetrics
      , frScore        :: Nat
      , frAdoptionBand :: Nat
      } @-}

{-@ countReached :: val:Nat -> ts:[Nat] -> Nat / [len ts] @-}
countReached :: Integer -> [Integer] -> Integer
countReached _ [] = 0
countReached val (t:ts)
  | val >= t  = 1 + countReached val ts
  | otherwise = countReached val ts

{-@ adoptionBand :: maxBand:Nat -> val:Nat -> ts:[Nat] -> {v:Nat | v <= maxBand} @-}
adoptionBand :: Integer -> Integer -> [Integer] -> Integer
adoptionBand maxBand val ts =
  let raw = countReached val ts
  in if raw > maxBand then maxBand else raw

{-@ evalFeatured :: pol:FeaturedPolicy -> pm:ProductMetrics
      -> Maybe {v:FeaturedResult | frScore v >= fpMinScore pol && frAdoptionBand v <= fpMaxBand pol} @-}
evalFeatured :: FeaturedPolicy -> ProductMetrics -> Maybe FeaturedResult
evalFeatured pol pm
  | not (pmEligible pm) = Nothing
  | not (pmDocumented pm && (pmStableRelease pm || pmMarketplace pm)) = Nothing
  | otherwise =
      let sBand   = adoptionBand (fpMaxBand pol) (pmStars pm) (fpStarThresholds pol)
          dBand   = adoptionBand (fpMaxBand pol) (pmDownloads pm) (fpDownThresholds pol)
          band    = if sBand >= dBand then sBand else dBand
          score   = fpDocumentedPts pol + fpStablePts pol + band * fpAdoptionPts pol
      in if score < fpMinScore pol
           then Nothing
           else Just (FeaturedResult pm score band)

{-@ reflect featuredBeats @-}
featuredBeats :: FeaturedResult -> FeaturedResult -> Bool
featuredBeats a b =
  frScore a > frScore b
    || (frScore a == frScore b && pmId (frProduct a) <= pmId (frProduct b))

{-@ reflect allFeaturedBeats @-}
allFeaturedBeats :: FeaturedResult -> [FeaturedResult] -> Bool
allFeaturedBeats _ []     = True
allFeaturedBeats x (y:ys) = featuredBeats x y && allFeaturedBeats x ys

{-@ reflect isDescFeatured @-}
isDescFeatured :: [FeaturedResult] -> Bool
isDescFeatured []     = True
isDescFeatured (x:xs) = allFeaturedBeats x xs && isDescFeatured xs

{-@ reflect allMinScore @-}
allMinScore :: Integer -> [FeaturedResult] -> Bool
allMinScore _ []     = True
allMinScore m (x:xs) = frScore x >= m && allMinScore m xs

{-@ lemmaFeaturedTrans :: x:FeaturedResult -> y:{FeaturedResult | featuredBeats x y}
      -> ys:{[FeaturedResult] | allFeaturedBeats y ys}
      -> {v:() | allFeaturedBeats x ys} / [len ys] @-}
lemmaFeaturedTrans :: FeaturedResult -> FeaturedResult -> [FeaturedResult] -> ()
lemmaFeaturedTrans _ _ []     = ()
lemmaFeaturedTrans x y (_:ys) = lemmaFeaturedTrans x y ys

{-@ lemmaInsertFeaturedBeats :: z:FeaturedResult -> x:{FeaturedResult | featuredBeats z x}
      -> ys:{[FeaturedResult] | allFeaturedBeats z ys && isDescFeatured ys}
      -> {v:() | allFeaturedBeats z (insertFeatured x ys)} / [len ys] @-}
lemmaInsertFeaturedBeats :: FeaturedResult -> FeaturedResult -> [FeaturedResult] -> ()
lemmaInsertFeaturedBeats _ _ []     = ()
lemmaInsertFeaturedBeats z x (y:ys)
  | featuredBeats x y = ()
  | otherwise         = lemmaInsertFeaturedBeats z x ys

{-@ reflect insertFeatured @-}
{-@ insertFeatured :: x:FeaturedResult -> ys:{[FeaturedResult] | isDescFeatured ys}
      -> {v:[FeaturedResult] | isDescFeatured v} / [len ys] @-}
insertFeatured :: FeaturedResult -> [FeaturedResult] -> [FeaturedResult]
insertFeatured x [] = [x]
insertFeatured x (y:ys)
  | featuredBeats x y =
      let _ = lemmaFeaturedTrans x y ys
      in x : y : ys
  | otherwise =
      let _ = lemmaInsertFeaturedBeats y x ys
      in y : insertFeatured x ys

{-@ lemmaInsertMinScore :: m:Nat -> x:{FeaturedResult | frScore x >= m}
      -> ys:{[FeaturedResult] | isDescFeatured ys && allMinScore m ys}
      -> {v:() | allMinScore m (insertFeatured x ys)} / [len ys] @-}
lemmaInsertMinScore :: Integer -> FeaturedResult -> [FeaturedResult] -> ()
lemmaInsertMinScore _ _ [] = ()
lemmaInsertMinScore m x (y:ys)
  | featuredBeats x y = ()
  | otherwise         = lemmaInsertMinScore m x ys

{-@ evalAndSort :: pol:FeaturedPolicy -> rows:[ProductMetrics]
      -> {v:[FeaturedResult] | allMinScore (fpMinScore pol) v && isDescFeatured v}
      / [len rows] @-}
evalAndSort :: FeaturedPolicy -> [ProductMetrics] -> [FeaturedResult]
evalAndSort _ [] = []
evalAndSort pol (pm:rest) =
  let sortedRest = evalAndSort pol rest
  in case evalFeatured pol pm of
       Nothing -> sortedRest
       Just r  ->
         let _ = lemmaInsertMinScore (fpMinScore pol) r sortedRest
         in insertFeatured r sortedRest

{-@ takeBounded :: n:Nat -> m:Nat
      -> xs:{[FeaturedResult] | allMinScore m xs && isDescFeatured xs}
      -> {v:[FeaturedResult] | len v <= n && allMinScore m v && isDescFeatured v}
      / [len xs] @-}
takeBounded :: Integer -> Integer -> [FeaturedResult] -> [FeaturedResult]
takeBounded _ _ [] = []
takeBounded n m (x:xs)
  | n <= 0    = []
  | otherwise =
      let tailRes = takeBounded (n - 1) m xs
          _       = lemmaAllBeatsSubset x (n - 1) m xs
      in x : tailRes

{-@ lemmaAllBeatsSubset :: z:FeaturedResult -> n:Nat -> m:Nat
      -> xs:{[FeaturedResult] | allMinScore m xs && isDescFeatured xs && allFeaturedBeats z xs}
      -> {v:() | allFeaturedBeats z (takeBounded n m xs)} / [len xs] @-}
lemmaAllBeatsSubset :: FeaturedResult -> Integer -> Integer -> [FeaturedResult] -> ()
lemmaAllBeatsSubset _ _ _ [] = ()
lemmaAllBeatsSubset z n m (_:xs)
  | n <= 0    = ()
  | otherwise = lemmaAllBeatsSubset z (n - 1) m xs

-- | Deterministically evaluate, threshold-filter, rank, and cap Featured projects.
{-@ selectFeatured :: pol:FeaturedPolicy -> rows:[ProductMetrics]
      -> {v:[FeaturedResult] | len v <= fpSlots pol
                            && allMinScore (fpMinScore pol) v
                            && isDescFeatured v} @-}
selectFeatured :: FeaturedPolicy -> [ProductMetrics] -> [FeaturedResult]
selectFeatured pol rows =
  takeBounded (fpSlots pol) (fpMinScore pol) (evalAndSort pol rows)
