{-# LANGUAGE OverloadedStrings #-}
module CurationRank
  ( Family, Kind(..), Channel(..), Event(..), FocusPolicy(..), FocusRow(..)
  , Challenge(..), Selection(..), focusRank, focusSelect, validateFocus
  , FeaturedPolicy(..), Product(..), Featured(..), featuredRank
  , ContributionKind(..), Contribution(..), impactRank
  , focusCardLimit, featuredCardLimit, notableCardLimit, captionLimit, confirmationDayLimit
  , Mode(..), PublicationDecision(..), publicationDecision
  ) where

import Control.Monad (foldM, unless)
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Ord (Down(..))
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, UTCTime(..), addUTCTime, diffDays)
import GHC.Float (log1p)

focusCardLimit, featuredCardLimit, notableCardLimit, captionLimit :: Int
focusCardLimit = 2
featuredCardLimit = 4
notableCardLimit = 4
captionLimit = 240

confirmationDayLimit :: Int
confirmationDayLimit = 1000

type Family = Integer

data Kind = Merged | Proof | Release | Open deriving (Eq, Ord, Show)
data Channel = Pr | Releases deriving (Eq, Ord, Show)
data Event = Event
  { eventRepo :: Integer, eventFamily :: Family, eventChannel :: Channel
  , eventNumber :: Integer, eventKind :: Kind, eventAt :: UTCTime, eventUrl :: Text }
  deriving (Eq, Show)
data FocusPolicy = FocusPolicy
  { focusSlots :: Int, lookbackDays :: Int, halfLifeDays :: Double, recentDays :: Int
  , completedMinimum :: Int, dailyCap :: Double, activeDayWeight :: Double
  , openLimit :: Int, eventWeights :: M.Map Kind Double, switchMargin :: Double
  , confirmationDays :: Int } deriving (Eq, Show)
data FocusRow = FocusRow
  { focusFamily :: Family, focusScore :: Double, completedCount :: Int
  , activeDays :: Int, focusEvidence :: [Event] } deriving (Eq, Show)
data Challenge = Challenge { challenger :: Family, incumbent :: Family, challengeCount :: Int } deriving (Eq, Show)
data Selection = Selection { selected :: [Family], challenge :: Maybe Challenge, observationDay :: Maybe Day } deriving (Eq,Show)

require :: Bool -> String -> Either String ()
require pass reason = unless pass (Left reason)

finite :: Double -> Bool
finite n = not (isNaN n || isInfinite n)

validateFocus :: FocusPolicy -> Either String ()
validateFocus f = do
  require (focusSlots f > 0 && lookbackDays f > 0 && recentDays f > 0 &&
    completedMinimum f > 0 && openLimit f >= 0 && confirmationDays f > 0 &&
    confirmationDays f <= confirmationDayLimit) "invalid focus limits"
  require (halfLifeDays f > 0 && dailyCap f > 0 && activeDayWeight f >= 0 && switchMargin f >= 0 &&
    all finite (halfLifeDays f:dailyCap f:activeDayWeight f:switchMargin f:M.elems (eventWeights f)) &&
    all (>= 0) (M.elems (eventWeights f)) && M.keysSet (eventWeights f) == S.fromList [Merged,Proof,Release,Open]) "invalid focus scoring policy"

focusRank :: FocusPolicy -> M.Map Integer Family -> S.Set Family -> [Event] -> UTCTime -> Either String [FocusRow]
focusRank f admitted eligible events now = do
  validateFocus f
  require (eligible `S.isSubsetOf` M.keysSet admitted &&
    all (\n -> M.lookup n admitted == Just n) (S.toList eligible)) "invalid eligible family"
  (_, groups) <- foldM add (M.empty,M.empty) events
  let rows = sortOn (\r -> (Down (focusScore r),focusFamily r)) (mapMaybe score (M.toAscList groups))
  require (all (finite . focusScore) rows) "non-finite focus score"
  pure rows
  where
    seconds days = fromIntegral days * 86400
    since = addUTCTime (negate (seconds (lookbackDays f))) now
    add (seen,groups) e = do
      let key = (eventRepo e,eventChannel e,eventNumber e)
      require (M.lookup (eventRepo e) admitted == Just (eventFamily e) && eventNumber e > 0 &&
        eventChannel e == (if eventKind e == Release then Releases else Pr)) "invalid activity evidence"
      case M.lookup key seen of
        Just old -> require (old == e) "conflicting activity identity" >> pure (seen,groups)
        Nothing -> pure (M.insert key e seen,
          if eventFamily e `S.member` eligible && since <= eventAt e && eventAt e <= now
          then M.insertWith (++) (eventFamily e) [e] groups else groups)
    score (family, rows) = do
      let completed = filter ((/= Open) . eventKind) rows
      latest <- listToMaybe (sortOn (Down . eventAt) completed)
      if length completed < completedMinimum f || addUTCTime (seconds (recentDays f)) (eventAt latest) < now
        then Nothing else do
          let opens = sortOn (Down . (\e -> (eventAt e,eventRepo e,eventNumber e))) (filter ((== Open) . eventKind) rows)
              accepted = completed <> take (openLimit f) opens
              days = S.fromList (map (utctDay . eventAt) completed)
              daily = M.fromListWith (+) [(utctDay (eventAt e),M.findWithDefault 0 (eventKind e) (eventWeights f))|e<-accepted]
              decay day = 2 ** (-(fromIntegral (diffDays (utctDay now) day)) / halfLifeDays f)
              total = sum [log1p (min (dailyCap f) points) * decay day | (day,points) <- M.toAscList daily] +
                activeDayWeight f * sum (map decay (S.toAscList days))
              evidence = sortOn (Down . (\e -> (eventAt e,eventRepo e,eventChannel e,eventNumber e))) accepted
          pure (FocusRow family total (length completed) (S.size days) evidence)

focusSelect :: FocusPolicy -> [FocusRow] -> Day -> Maybe Selection -> Either String Selection
focusSelect f ranked today oldValue = do
  validateFocus f
  let old = maybe (Selection [] Nothing Nothing) id oldValue
      kept = selected old
      scores = M.fromList [(focusFamily r,focusScore r)|r<-ranked]
      score n = M.findWithDefault 0 n scores
      order = map focusFamily ranked
  require (all (>0) kept && S.size (S.fromList kept) == length kept && length kept <= focusSlots f &&
    maybe True (<=today) (observationDay old)) "invalid previous selection"
  case challenge old of
    Nothing -> pure ()
    Just c -> require (length kept == focusSlots f && challenger c > 0 && challenger c `notElem` kept &&
      incumbent c `elem` kept && challengeCount c > 0 && challengeCount c < confirmationDays f &&
      observationDay old /= Nothing) "invalid challenge state"
  require (length ranked == M.size scores && all (\r -> focusFamily r > 0 && finite (focusScore r) &&
    focusScore r >= 0) ranked) "invalid focus candidates"
  let surviving = filter (`M.member` scores) kept
      fill acc n | length acc < focusSlots f && n `notElem` acc = acc <> [n]
                    | otherwise = acc
      picked = foldl' fill surviving order
      stay = (picked,Nothing)
      (final,pending) = case (listToMaybe (filter (`notElem` picked) order),
                          listToMaybe (sortOn (\n -> (score n,Down n)) picked)) of
        (Just c,Just weak) | length picked == focusSlots f &&
          score c > score weak * (1+switchMargin f) ->
            let count = case challenge old of
                  Just prev | S.fromList picked == S.fromList kept && challenger prev == c &&
                    incumbent prev == weak -> challengeCount prev + fromEnum (observationDay old /= Just today)
                  _ -> 1
            in if count >= confirmationDays f then (filter (/= weak) picked <> [c],Nothing)
               else (picked,Just (Challenge c weak count))
        _ -> stay
  pure (Selection (sortOn (\n -> (Down (score n),n)) final) pending (Just today))

data FeaturedPolicy = FeaturedPolicy
  { featuredSlots :: Int, minimumScore :: Integer, documentationPoints :: Integer, stablePoints :: Integer
  , adoptionPoints :: Integer, maximumAdoptionBand :: Int, starThresholds :: [Integer], downloadThresholds :: [Integer] }
  deriving (Eq, Show)
data Product = Product
  { productId :: Integer, documented :: Bool, stableRelease :: Bool, marketplace :: Bool
  , stars :: Maybe Integer, downloads :: Maybe Integer } deriving (Eq, Show)
data Featured = Featured { featuredProduct :: Product, featuredScore :: Integer, featuredReasons :: [Text] }
  deriving (Eq, Show)

featuredRank :: FeaturedPolicy -> S.Set Family -> [Product] -> [Featured]
featuredRank p focus = take (featuredSlots p) . sortOn key . mapMaybe rank
  where
    key x = (Down (featuredScore x),productId (featuredProduct x) `S.member` focus,productId (featuredProduct x))
    rank row
      | not (documented row && (stableRelease row || marketplace row)) = Nothing
      | otherwise =
          let band thresholds n = if n < 0 then Nothing else Just (length (filter (<=n) thresholds))
              signals = mapMaybe id [stars row >>= band (starThresholds p), downloads row >>= band (downloadThresholds p)]
              adopted = min (maximumAdoptionBand p) (maximum (0:signals))
              why = ["reviewable documentation","stable distribution"] <>
                if null signals then ["adoption unverified"] else ["public adoption signal" | adopted > 0]
              points = documentationPoints p + stablePoints p + fromIntegral adopted * adoptionPoints p
          in if points < minimumScore p then Nothing else Just (Featured row points why)

data ContributionKind = Report | UpstreamFix | MergedPr deriving (Eq,Show)
data Contribution = Contribution
  { contributionKind :: ContributionKind, contributionRepo :: Text, contributionUrl :: Text
  , evidenceScore :: Integer, createdAt :: UTCTime, outcomeAt :: Maybe UTCTime }
  deriving (Eq,Show)

impactRank :: Int -> Int -> Integer -> [Contribution] -> [Contribution]
impactRank outcomes reports minimumEvidence input = resolved <> freshReports
  where
    prior = sortOn (\row -> (Down (outcomeAt row),Down (evidenceScore row),contributionUrl row))
      [row | row <- input, contributionKind row /= Report, outcomeAt row /= Nothing]
    unresolved = sortOn (\row -> (Down (evidenceScore row),Down (createdAt row),contributionUrl row))
      [row | row <- input, contributionKind row == Report, evidenceScore row >= minimumEvidence]
    repoKey = T.toCaseFold . contributionRepo
    pick _ _ n _ | n <= 0 = []
    pick _ _ _ [] = []
    pick repos urls n (row:rest)
      | repoKey row `S.member` repos || contributionUrl row `S.member` urls = pick repos urls n rest
      | otherwise = row : pick (S.insert (repoKey row) repos) (S.insert (contributionUrl row) urls) (n-1) rest
    resolved = pick S.empty S.empty outcomes prior
    freshReports = pick (S.fromList (map repoKey resolved)) (S.fromList (map contributionUrl resolved)) reports unresolved

data Mode = Fresh | Degraded | Retained | SafeShell deriving (Eq,Show)
data PublicationDecision = PublicationDecision { deploy :: Bool, fresh :: Bool } deriving (Eq,Show)

-- A byte match is meaningful only after validation against the trusted expected
-- manifest. The caller owns content staging, revalidation, deadlines and I/O.
publicationDecision :: Mode -> Bool -> PublicationDecision
publicationDecision mode exactLiveMatch =
  PublicationDecision (mode /= Retained && not exactLiveMatch) (mode == Fresh)
