{-# LANGUAGE OverloadedStrings #-}
-- | Pure deterministic ranking and publication decision logic.
-- All limits and weights come from 'Ox0.Policy'; zero hardcoded card caps.
module Ox0.Core.Rank
  ( Family
  , Channel (..)
  , ActivityEvent (..)
  , FocusRow (..)
  , Challenge (..)
  , FocusSelection (..)
  , focusRank
  , focusSelect
  , ProductMetrics (..)
  , FeaturedCandidate (..)
  , featuredRank
  , ContributionKind (..)
  , Contribution (..)
  , impactRank
  , Mode (..)
  , PublicationDecision (..)
  , publicationDecision
  ) where

import Control.Monad (foldM, unless)
import Data.List (foldl', sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, UTCTime (..), addUTCTime, diffDays)
import GHC.Float (log1p)
import Ox0.Policy

type Family = Integer

data Channel = PrChannel | ReleaseChannel
  deriving (Eq, Ord, Show)

data ActivityEvent = ActivityEvent
  { evRepo    :: !Integer
  , evFamily  :: !Family
  , evChannel :: !Channel
  , evNumber  :: !Integer
  , evKind    :: !EventKind
  , evAt      :: !UTCTime
  , evUrl     :: !Text
  } deriving (Eq, Show)

data FocusRow = FocusRow
  { frFamily    :: !Family
  , frScore     :: !Double
  , frCompleted :: !Int
  , frActiveDay :: !Int
  , frEvidence  :: ![ActivityEvent]
  } deriving (Eq, Show)

data Challenge = Challenge
  { chChallenger :: !Family
  , chIncumbent  :: !Family
  , chCount      :: !Int
  } deriving (Eq, Show)

data FocusSelection = FocusSelection
  { selFamilies       :: ![Family]
  , selChallenge      :: !(Maybe Challenge)
  , selObservationDay :: !(Maybe Day)
  } deriving (Eq, Show)

require :: Bool -> String -> Either String ()
require ok msg = unless ok (Left msg)

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)

focusRank
  :: FocusPolicy
  -> Map.Map Integer Family
  -> Set.Set Family
  -> [ActivityEvent]
  -> UTCTime
  -> Either String [FocusRow]
focusRank fp admitted eligible events now = do
  require
    (eligible `Set.isSubsetOf` Map.keysSet admitted
      && all (\n -> Map.lookup n admitted == Just n) (Set.toList eligible))
    "invalid eligible family"
  (_, groups) <- foldM add (Map.empty, Map.empty) events
  let rows = sortOn (\r -> (Down (frScore r), frFamily r)) (mapMaybe score (Map.toAscList groups))
  require (all (finite . frScore) rows) "non-finite focus score"
  pure rows
  where
    toSecs d = fromIntegral d * 86400
    since = addUTCTime (negate (toSecs (focusLookbackDays fp))) now

    add (seen, groups) e = do
      let key = (evRepo e, evChannel e, evNumber e)
          expectedCh = if evKind e == Release then ReleaseChannel else PrChannel
      require
        (Map.lookup (evRepo e) admitted == Just (evFamily e)
          && evNumber e > 0
          && evChannel e == expectedCh)
        "invalid activity evidence"
      case Map.lookup key seen of
        Just old -> require (old == e) "conflicting activity identity" >> pure (seen, groups)
        Nothing ->
          pure
            ( Map.insert key e seen
            , if evFamily e `Set.member` eligible && since <= evAt e && evAt e <= now
                then Map.insertWith (++) (evFamily e) [e] groups
                else groups
            )

    score (fam, rows) = do
      let completed = filter ((/= Open) . evKind) rows
      latest <- listToMaybe (sortOn (Down . evAt) completed)
      if length completed < focusCompletedMin fp
          || addUTCTime (toSecs (focusRecentDays fp)) (evAt latest) < now
        then Nothing
        else do
          let opens = sortOn (Down . (\e -> (evAt e, evRepo e, evNumber e))) (filter ((== Open) . evKind) rows)
              accepted = completed <> take (focusOpenLimit fp) opens
              days = Set.fromList (map (utctDay . evAt) completed)
              daily = Map.fromListWith (+)
                [ (utctDay (evAt e), Map.findWithDefault 0 (evKind e) (focusWeights fp))
                | e <- accepted
                ]
              decay day = 2 ** (-(fromIntegral (diffDays (utctDay now) day)) / focusHalfLifeDays fp)
              total =
                sum [log1p (min (focusDailyCap fp) pts) * decay d | (d, pts) <- Map.toAscList daily]
                  + focusActiveDayWeight fp * sum (map decay (Set.toAscList days))
              evidence = sortOn (Down . (\e -> (evAt e, evRepo e, evChannel e, evNumber e))) accepted
          pure (FocusRow fam total (length completed) (Set.size days) evidence)

focusSelect
  :: FocusPolicy
  -> [FocusRow]
  -> Day
  -> Maybe FocusSelection
  -> Either String FocusSelection
focusSelect fp ranked today mPrev = do
  let prev = fromMaybe (FocusSelection [] Nothing Nothing) mPrev
      kept = selFamilies prev
      scores = Map.fromList [(frFamily r, frScore r) | r <- ranked]
      scoreOf n = Map.findWithDefault 0 n scores
      order = map frFamily ranked
  require
    (all (> 0) kept
      && Set.size (Set.fromList kept) == length kept
      && length kept <= focusSlots fp
      && maybe True (<= today) (selObservationDay prev))
    "invalid previous selection"
  case selChallenge prev of
    Nothing -> pure ()
    Just c ->
      require
        (length kept == focusSlots fp
          && chChallenger c > 0
          && chChallenger c `notElem` kept
          && chIncumbent c `elem` kept
          && chCount c > 0
          && chCount c < focusConfirmDays fp
          && selObservationDay prev /= Nothing)
        "invalid challenge state"
  require
    (length ranked == Map.size scores
      && all (\r -> frFamily r > 0 && finite (frScore r) && frScore r >= 0) ranked)
    "invalid focus candidates"
  let surviving = filter (`Map.member` scores) kept
      fill acc n
        | length acc < focusSlots fp && n `notElem` acc = acc <> [n]
        | otherwise = acc
      picked = foldl' fill surviving order
      (finalSel, pending) =
        case ( listToMaybe (filter (`notElem` picked) order)
             , listToMaybe (sortOn (\n -> (scoreOf n, Down n)) picked)
             ) of
          (Just c, Just weak)
            | length picked == focusSlots fp
            , scoreOf c > scoreOf weak * (1 + focusSwitchMargin fp) ->
                let cnt = case selChallenge prev of
                      Just oldC
                        | Set.fromList picked == Set.fromList kept
                        , chChallenger oldC == c
                        , chIncumbent oldC == weak ->
                            chCount oldC + fromEnum (selObservationDay prev /= Just today)
                      _ -> 1
                in if cnt >= focusConfirmDays fp
                     then (filter (/= weak) picked <> [c], Nothing)
                     else (picked, Just (Challenge c weak cnt))
          _ -> (picked, Nothing)
  pure (FocusSelection (sortOn (\n -> (Down (scoreOf n), n)) finalSel) pending (Just today))

data ProductMetrics = ProductMetrics
  { pmId            :: !Integer
  , pmDocumented    :: !Bool
  , pmStableRelease :: !Bool
  , pmMarketplace   :: !Bool
  , pmStars         :: !(Maybe Integer)
  , pmDownloads     :: !(Maybe Integer)
  } deriving (Eq, Show)

data FeaturedCandidate = FeaturedCandidate
  { fcProduct :: !ProductMetrics
  , fcScore   :: !Integer
  , fcReasons :: ![Text]
  } deriving (Eq, Show)

featuredRank :: PortfolioPolicy -> Set.Set Family -> [ProductMetrics] -> [FeaturedCandidate]
featuredRank pf focusSet = take (pfSlots pf) . sortOn sortKey . mapMaybe eval
  where
    sortKey x = (Down (fcScore x), pmId (fcProduct x) `Set.member` focusSet, pmId (fcProduct x))
    eval row
      | not (pmDocumented row && (pmStableRelease row || pmMarketplace row)) = Nothing
      | otherwise =
          let band ts n = if n < 0 then Nothing else Just (length (filter (<= n) ts))
              signals = mapMaybe id
                [ pmStars row >>= band (pfStarThresholds pf)
                , pmDownloads row >>= band (mpDownloadThresholds (pfMarketplace pf))
                ]
              adopted = min (pfMaxAdoptionBand pf) (maximum (0 : signals))
              why =
                ["reviewable documentation", "stable distribution"]
                  <> if null signals then ["adoption unverified"] else ["public adoption signal" | adopted > 0]
              pts = pfDocumentedPts pf + pfStableReleasePts pf + fromIntegral adopted * pfAdoptionPts pf
          in if pts < pfMinScore pf then Nothing else Just (FeaturedCandidate row pts why)

data ContributionKind = Report | UpstreamFix | MergedPr
  deriving (Eq, Show)

data Contribution = Contribution
  { cKind      :: !ContributionKind
  , cRepo      :: !Text
  , cUrl       :: !Text
  , cScore     :: !Integer
  , cCreatedAt :: !UTCTime
  , cOutcomeAt :: !(Maybe UTCTime)
  } deriving (Eq, Show)

impactRank :: ImpactPolicy -> [Contribution] -> [Contribution]
impactRank ip input = resolved <> freshReports
  where
    prior = sortOn (\r -> (Down (cOutcomeAt r), Down (cScore r), cUrl r))
      [r | r <- input, cKind r /= Report, cOutcomeAt r /= Nothing]
    unresolved = sortOn (\r -> (Down (cScore r), Down (cCreatedAt r), cUrl r))
      [r | r <- input, cKind r == Report, cScore r >= impMinScore ip]
    repoKey = T.toCaseFold . cRepo
    pick _ _ n _ | n <= 0 = []
    pick _ _ _ [] = []
    pick repos urls n (r:rs)
      | repoKey r `Set.member` repos || cUrl r `Set.member` urls = pick repos urls n rs
      | otherwise = r : pick (Set.insert (repoKey r) repos) (Set.insert (cUrl r) urls) (n - 1) rs
    resolved = pick Set.empty Set.empty (impOutcomeSlots ip) prior
    freshReports =
      pick (Set.fromList (map repoKey resolved)) (Set.fromList (map cUrl resolved)) (impReportSlots ip) unresolved

data Mode = Fresh | Degraded | Retained | SafeShell
  deriving (Eq, Show)

data PublicationDecision = PublicationDecision
  { pdDeploy :: !Bool
  , pdFresh  :: !Bool
  } deriving (Eq, Show)

publicationDecision :: Mode -> Bool -> PublicationDecision
publicationDecision mode exactLiveMatch =
  PublicationDecision (mode /= Retained && not exactLiveMatch) (mode == Fresh)
