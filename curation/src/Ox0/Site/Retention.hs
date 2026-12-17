module Ox0.Site.Retention
  ( retentionDecision
  ) where

import Data.Time (UTCTime, diffUTCTime)
import Ox0.Policy (RuntimeLimits (..))

-- | Conservative retention gate driven by 'rtRetainMaxAgeHours'.
retentionDecision
  :: RuntimeLimits
  -> IO UTCTime
  -> IO Bool
  -> Bool         -- ^ visibility failure?
  -> Bool         -- ^ sources degraded?
  -> UTCTime      -- ^ previous observation timestamp
  -> IO Bool      -- ^ live bytes match before revalidation?
  -> IO Bool      -- ^ revalidation passed?
  -> IO Bool      -- ^ live bytes still match after revalidation?
  -> IO Bool
retentionDecision rt clock withinDeadline visibilityProblem sourcesDegraded observedAt liveBefore revalidate liveAfter
  | visibilityProblem || not sourcesDegraded = pure False
  | otherwise = do
      ok0 <- fresh
      if not ok0 then pure False else do
        m1 <- liveBefore
        if not m1 then pure False else do
          okRev <- revalidate
          if not okRev then pure False else do
            m2 <- liveAfter
            if not m2 then pure False else fresh
  where
    maxAge = fromIntegral (rtRetainMaxAgeHours rt) * 3600
    fresh = do
      inTime <- withinDeadline
      now <- clock
      let age = diffUTCTime now observedAt
      pure (inTime && age >= 0 && age <= maxAge)
