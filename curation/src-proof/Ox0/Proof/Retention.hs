{-# LANGUAGE NoImplicitPrelude #-}
-- | LiquidHaskell-verified Fail-Closed Retention and Publication Decision Core.
--
-- Decouples retention & deployment safety logic from IO so Z3 mechanically proves:
--   1. Any visibility problem forces retention to False (fail-closed).
--   2. Negative clock skew or age exceeding @maxAgeSec@ forces retention to False.
--   3. Failing any TOCTOU guard (before, revalidate, after, or deadline) forces False.
--   4. Retained mode or exact live match never triggers redundant deployment.
module Ox0.Proof.Retention
  ( RunMode (..)
  , RetentionInput (..)
  , PublicationDecision (..)
  , retentionSafe
  , decideRetention
  , decidePublication
  , lemmaVisibilityFailureBlocksRetention
  , lemmaExpiredAgeBlocksRetention
  , lemmaToctouFailureBlocksRetention
  , lemmaRetainedNeverDeploys
  ) where

import Prelude (Bool (..), Eq (..), Integer, Ord (..), (&&), (||), not)

data RunMode = ModeFresh | ModeDegraded | ModeRetained | ModeSafeShell
  deriving (Eq)

data RetentionInput = RetentionInput
  { riVisibilityFailure :: !Bool
  , riSourcesDegraded   :: !Bool
  , riWithinDeadline    :: !Bool
  , riAgeSeconds        :: !Integer
  , riMaxAgeSeconds     :: !Integer
  , riLiveMatchBefore   :: !Bool
  , riRevalidated       :: !Bool
  , riLiveMatchAfter    :: !Bool
  } deriving (Eq)

{-@ data RetentionInput = RetentionInput
      { riVisibilityFailure :: Bool
      , riSourcesDegraded   :: Bool
      , riWithinDeadline    :: Bool
      , riAgeSeconds        :: Integer
      , riMaxAgeSeconds     :: Nat
      , riLiveMatchBefore   :: Bool
      , riRevalidated       :: Bool
      , riLiveMatchAfter    :: Bool
      } @-}

data PublicationDecision = PublicationDecision
  { pdDeploy :: !Bool
  , pdFresh  :: !Bool
  } deriving (Eq)

{-@ reflect retentionSafe @-}
retentionSafe :: RetentionInput -> Bool
retentionSafe r =
  not (riVisibilityFailure r)
    && riSourcesDegraded r
    && riWithinDeadline r
    && riAgeSeconds r >= 0
    && riAgeSeconds r <= riMaxAgeSeconds r
    && riLiveMatchBefore r
    && riRevalidated r
    && riLiveMatchAfter r

-- | Pure fail-closed retention verdict: returns True if and only if every safety
-- precondition holds simultaneously.
{-@ reflect decideRetention @-}
{-@ decideRetention :: r:RetentionInput -> {v:Bool | v <=> retentionSafe r} @-}
decideRetention :: RetentionInput -> Bool
decideRetention r
  | riVisibilityFailure r      = False
  | not (riSourcesDegraded r)  = False
  | not (riWithinDeadline r)   = False
  | riAgeSeconds r < 0         = False
  | riAgeSeconds r > riMaxAgeSeconds r = False
  | not (riLiveMatchBefore r)  = False
  | not (riRevalidated r)      = False
  | not (riLiveMatchAfter r)   = False
  | otherwise                  = True

{-@ reflect decidePublication @-}
{-@ decidePublication :: mode:RunMode -> exactLiveMatch:Bool
      -> {v:PublicationDecision |
            (mode == ModeRetained => not (pdDeploy v))
         && (exactLiveMatch => not (pdDeploy v))
         && (pdFresh v <=> mode == ModeFresh)} @-}
decidePublication :: RunMode -> Bool -> PublicationDecision
decidePublication mode exactLiveMatch =
  PublicationDecision
    { pdDeploy = mode /= ModeRetained && not exactLiveMatch
    , pdFresh  = mode == ModeFresh
    }

-- | Theorem 1: A public visibility failure unconditionally forbids retention.
{-@ lemmaVisibilityFailureBlocksRetention
      :: r:{RetentionInput | riVisibilityFailure r}
      -> {v:() | not (decideRetention r)} @-}
lemmaVisibilityFailureBlocksRetention :: RetentionInput -> ()
lemmaVisibilityFailureBlocksRetention _ = ()

-- | Theorem 2: Clock skew (< 0) or expired observation (> maxAgeSeconds) forbids retention.
{-@ lemmaExpiredAgeBlocksRetention
      :: r:{RetentionInput | riAgeSeconds r < 0 || riAgeSeconds r > riMaxAgeSeconds r}
      -> {v:() | not (decideRetention r)} @-}
lemmaExpiredAgeBlocksRetention :: RetentionInput -> ()
lemmaExpiredAgeBlocksRetention _ = ()

-- | Theorem 3: Any TOCTOU live-bytes or revalidation mismatch forbids retention.
{-@ lemmaToctouFailureBlocksRetention
      :: r:{RetentionInput | not (riLiveMatchBefore r) || not (riRevalidated r) || not (riLiveMatchAfter r)}
      -> {v:() | not (decideRetention r)} @-}
lemmaToctouFailureBlocksRetention :: RetentionInput -> ()
lemmaToctouFailureBlocksRetention _ = ()

-- | Theorem 4: Retained mode never deploys a replacement site.
{-@ lemmaRetainedNeverDeploys :: exactMatch:Bool
      -> {v:() | not (pdDeploy (decidePublication ModeRetained exactMatch))} @-}
lemmaRetainedNeverDeploys :: Bool -> ()
lemmaRetainedNeverDeploys _ = ()
