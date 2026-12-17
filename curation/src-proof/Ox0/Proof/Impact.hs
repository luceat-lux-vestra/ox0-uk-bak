{-# LANGUAGE NoImplicitPrelude #-}
-- | LiquidHaskell-verified Open-Source Impact selection.
--
-- Proved properties:
--   1. Outcomes bounded by @ipOutcomeSlots@, reports bounded by @ipReportSlots@.
--   2. Every selected report satisfies @icScore >= ipMinScore@.
--   3. When @ipExcludeNotPlanned@ is True, zero @NotPlanned@ reports are selected.
--   4. Outcomes and reports are strictly disjoint in both repository key and URL key.
--   5. Both lists contain strictly unique repositories and URLs.
module Ox0.Proof.Impact
  ( ImpactKind (..)
  , StateReason (..)
  , ImpactPolicy (..)
  , ImpactItem (..)
  , ImpactSelection (..)
  , impactRepos
  , impactUrls
  , uniqueImpact
  , allReportEligible
  , selectImpact
  ) where

import Prelude
  ( Bool (..)
  , Eq (..)
  , Integer
  , Ord (..)
  , (&&)
  , (||)
  , (-)
  , not
  )
import qualified Data.Set as Set

data ImpactKind = KindReport | KindOutcome
  deriving (Eq)

data StateReason = ReasonCompleted | ReasonOpen | ReasonNotPlanned
  deriving (Eq)

data ImpactPolicy = ImpactPolicy
  { ipOutcomeSlots      :: !Integer
  , ipReportSlots       :: !Integer
  , ipMinScore          :: !Integer
  , ipExcludeNotPlanned :: !Bool
  } deriving (Eq)

{-@ data ImpactPolicy = ImpactPolicy
      { ipOutcomeSlots      :: Nat
      , ipReportSlots       :: Nat
      , ipMinScore          :: Nat
      , ipExcludeNotPlanned :: Bool
      } @-}

data ImpactItem = ImpactItem
  { icKind        :: !ImpactKind
  , icStateReason :: !StateReason
  , icRepoKey     :: !Integer
  , icUrlKey      :: !Integer
  , icScore       :: !Integer
  , icTimeRank    :: !Integer
  } deriving (Eq)

{-@ data ImpactItem = ImpactItem
      { icKind        :: ImpactKind
      , icStateReason :: StateReason
      , icRepoKey     :: Integer
      , icUrlKey      :: Integer
      , icScore       :: Nat
      , icTimeRank    :: Integer
      } @-}

data ImpactSelection = ImpactSelection
  { isOutcomes :: ![ImpactItem]
  , isReports  :: ![ImpactItem]
  } deriving (Eq)

{-@ measure impactRepos @-}
impactRepos :: [ImpactItem] -> Set.Set Integer
impactRepos []     = Set.empty
impactRepos (x:xs) = Set.singleton (icRepoKey x) `Set.union` impactRepos xs

{-@ measure impactUrls @-}
impactUrls :: [ImpactItem] -> Set.Set Integer
impactUrls []     = Set.empty
impactUrls (x:xs) = Set.singleton (icUrlKey x) `Set.union` impactUrls xs

{-@ reflect uniqueImpact @-}
uniqueImpact :: [ImpactItem] -> Bool
uniqueImpact []     = True
uniqueImpact (x:xs) =
  not (Set.member (icRepoKey x) (impactRepos xs))
    && not (Set.member (icUrlKey x) (impactUrls xs))
    && uniqueImpact xs

{-@ reflect reportEligible @-}
reportEligible :: ImpactPolicy -> ImpactItem -> Bool
reportEligible pol item =
  icKind item == KindReport
    && icScore item >= ipMinScore pol
    && (not (ipExcludeNotPlanned pol) || icStateReason item /= ReasonNotPlanned)

{-@ reflect allReportEligible @-}
allReportEligible :: ImpactPolicy -> [ImpactItem] -> Bool
allReportEligible _ []     = True
allReportEligible pol (x:xs) = reportEligible pol x && allReportEligible pol xs

{-@ reflect impactBeats @-}
impactBeats :: ImpactItem -> ImpactItem -> Bool
impactBeats a b =
  icScore a > icScore b
    || (icScore a == icScore b && icTimeRank a > icTimeRank b)
    || (icScore a == icScore b && icTimeRank a == icTimeRank b && icUrlKey a <= icUrlKey b)

{-@ insertImpact :: ImpactItem -> xs:[ImpactItem] -> [ImpactItem] / [len xs] @-}
insertImpact :: ImpactItem -> [ImpactItem] -> [ImpactItem]
insertImpact x [] = [x]
insertImpact x (y:ys)
  | impactBeats x y = x : y : ys
  | otherwise       = y : insertImpact x ys

{-@ sortImpact :: xs:[ImpactItem] -> [ImpactItem] / [len xs] @-}
sortImpact :: [ImpactItem] -> [ImpactItem]
sortImpact []     = []
sortImpact (x:xs) = insertImpact x (sortImpact xs)

{-@ filterOutcomes :: xs:[ImpactItem] -> [ImpactItem] / [len xs] @-}
filterOutcomes :: [ImpactItem] -> [ImpactItem]
filterOutcomes [] = []
filterOutcomes (x:xs)
  | icKind x == KindOutcome = x : filterOutcomes xs
  | otherwise               = filterOutcomes xs

{-@ filterReports :: pol:ImpactPolicy -> xs:[ImpactItem]
      -> {v:[ImpactItem] | allReportEligible pol v} / [len xs] @-}
filterReports :: ImpactPolicy -> [ImpactItem] -> [ImpactItem]
filterReports _ [] = []
filterReports pol (x:xs)
  | reportEligible pol x = x : filterReports pol xs
  | otherwise            = filterReports pol xs

{-@ insertEligibleReport :: pol:ImpactPolicy
      -> x:{ImpactItem | reportEligible pol x}
      -> ys:{[ImpactItem] | allReportEligible pol ys}
      -> {v:[ImpactItem] | allReportEligible pol v} / [len ys] @-}
insertEligibleReport :: ImpactPolicy -> ImpactItem -> [ImpactItem] -> [ImpactItem]
insertEligibleReport _ x [] = [x]
insertEligibleReport pol x (y:ys)
  | impactBeats x y = x : y : ys
  | otherwise       = y : insertEligibleReport pol x ys

{-@ sortEligibleReports :: pol:ImpactPolicy
      -> xs:{[ImpactItem] | allReportEligible pol xs}
      -> {v:[ImpactItem] | allReportEligible pol v} / [len xs] @-}
sortEligibleReports :: ImpactPolicy -> [ImpactItem] -> [ImpactItem]
sortEligibleReports _ []     = []
sortEligibleReports pol (x:xs) = insertEligibleReport pol x (sortEligibleReports pol xs)

{-@ pickImpact :: n:Nat -> usedR:Set.Set Integer -> usedU:Set.Set Integer
      -> xs:[ImpactItem]
      -> {v:[ImpactItem] | len v <= n
                        && uniqueImpact v
                        && Set_emp (Set_cap (impactRepos v) usedR)
                        && Set_emp (Set_cap (impactUrls v) usedU)}
      / [len xs] @-}
pickImpact :: Integer -> Set.Set Integer -> Set.Set Integer -> [ImpactItem] -> [ImpactItem]
pickImpact _ _ _ [] = []
pickImpact n usedR usedU (x:xs)
  | n <= 0 = []
  | Set.member (icRepoKey x) usedR || Set.member (icUrlKey x) usedU =
      pickImpact n usedR usedU xs
  | otherwise =
      x : pickImpact
            (n - 1)
            (Set.insert (icRepoKey x) usedR)
            (Set.insert (icUrlKey x) usedU)
            xs

{-@ pickEligibleReports :: pol:ImpactPolicy -> n:Nat
      -> usedR:Set.Set Integer -> usedU:Set.Set Integer
      -> xs:{[ImpactItem] | allReportEligible pol xs}
      -> {v:[ImpactItem] | len v <= n
                        && uniqueImpact v
                        && allReportEligible pol v
                        && Set_emp (Set_cap (impactRepos v) usedR)
                        && Set_emp (Set_cap (impactUrls v) usedU)}
      / [len xs] @-}
pickEligibleReports
  :: ImpactPolicy
  -> Integer
  -> Set.Set Integer
  -> Set.Set Integer
  -> [ImpactItem]
  -> [ImpactItem]
pickEligibleReports _ _ _ _ [] = []
pickEligibleReports pol n usedR usedU (x:xs)
  | n <= 0 = []
  | Set.member (icRepoKey x) usedR || Set.member (icUrlKey x) usedU =
      pickEligibleReports pol n usedR usedU xs
  | otherwise =
      x : pickEligibleReports
            pol
            (n - 1)
            (Set.insert (icRepoKey x) usedR)
            (Set.insert (icUrlKey x) usedU)
            xs

-- | Select bounded, unique, mutually disjoint Outcomes and Reports.
{-@ selectImpact :: pol:ImpactPolicy -> xs:[ImpactItem]
      -> {v:ImpactSelection |
            len (isOutcomes v) <= ipOutcomeSlots pol
         && len (isReports v) <= ipReportSlots pol
         && uniqueImpact (isOutcomes v)
         && uniqueImpact (isReports v)
         && allReportEligible pol (isReports v)
         && Set_emp (Set_cap (impactRepos (isOutcomes v)) (impactRepos (isReports v)))
         && Set_emp (Set_cap (impactUrls (isOutcomes v)) (impactUrls (isReports v)))} @-}
selectImpact :: ImpactPolicy -> [ImpactItem] -> ImpactSelection
selectImpact pol xs =
  let outcomes =
        pickImpact (ipOutcomeSlots pol) Set.empty Set.empty (sortImpact (filterOutcomes xs))
      reports =
        pickEligibleReports
          pol
          (ipReportSlots pol)
          (impactRepos outcomes)
          (impactUrls outcomes)
          (sortEligibleReports pol (filterReports pol xs))
  in ImpactSelection outcomes reports
