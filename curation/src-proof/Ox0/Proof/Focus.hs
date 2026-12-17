{-# LANGUAGE NoImplicitPrelude #-}
-- | LiquidHaskell-verified fixed-point Focus scoring & hysteresis state machine.
--
-- Eliminates IEEE-754 Double arithmetic from the trusted core by expressing
-- scores in integer milli-points (mp) and switch margins in basis points (bps).
-- Encodes valid challenge states directly in refinement types so illegal
-- hysteresis states are unrepresentable at compile time.
module Ox0.Proof.Focus
  ( PosId
  , Bps
  , FocusCandidate (..)
  , Challenge (..)
  , FocusState (..)
  , familySet
  , distinctFamilies
  , applyDailyCap
  , decayMilliPoints
  , beatsWithMargin
  , validChallenge
  , advanceFocus
  ) where

import Prelude
  ( Bool (..)
  , Eq (..)
  , Integer
  , Maybe (..)
  , Ord (..)
  , (&&)
  , (+)
  , (-)
  , (*)
  , div
  , not
  )
import qualified Data.Set as Set

{-@ type PosId  = {v:Integer | v > 0} @-}
{-@ type PosInt = {v:Integer | v > 0} @-}
{-@ type Bps    = {v:Integer | 0 <= v && v <= 10000} @-}

type PosId = Integer
type Bps   = Integer

data FocusCandidate = FocusCandidate
  { fcFamily  :: !PosId
  , fcScoreMp :: !Integer
  } deriving (Eq, Ord)

{-@ data FocusCandidate = FocusCandidate
      { fcFamily  :: PosId
      , fcScoreMp :: Nat
      } @-}

data Challenge = Challenge
  { chChallenger :: !PosId
  , chIncumbent  :: !PosId
  , chCount      :: !Integer
  } deriving (Eq, Ord)

{-@ data Challenge = Challenge
      { chChallenger :: PosId
      , chIncumbent  :: {v:PosId | v /= chChallenger}
      , chCount      :: PosInt
      } @-}

data FocusState = FocusState
  { fsSelected  :: ![PosId]
  , fsChallenge :: !(Maybe Challenge)
  } deriving (Eq)

{-@ measure familySet @-}
familySet :: [PosId] -> Set.Set PosId
familySet []     = Set.empty
familySet (x:xs) = Set.singleton x `Set.union` familySet xs

{-@ reflect distinctFamilies @-}
distinctFamilies :: [PosId] -> Bool
distinctFamilies []     = True
distinctFamilies (x:xs) =
  not (Set.member x (familySet xs)) && distinctFamilies xs

{-@ reflect validChallenge @-}
validChallenge :: Integer -> Integer -> [PosId] -> Maybe Challenge -> Bool
validChallenge _ _ _ Nothing = True
validChallenge slots confirmDays sel (Just c) =
  lenList sel == slots
    && not (Set.member (chChallenger c) (familySet sel))
    && Set.member (chIncumbent c) (familySet sel)
    && chCount c >= 1
    && chCount c < confirmDays

{-@ reflect lenList @-}
{-@ lenList :: xs:[a] -> {v:Nat | v == len xs} / [len xs] @-}
lenList :: [a] -> Integer
lenList []     = 0
lenList (_:xs) = 1 + lenList xs

-- | Enforce daily milli-point cap: output is non-negative and bounded by both cap and raw.
{-@ applyDailyCap :: cap:Nat -> raw:Nat -> {v:Nat | v <= cap && v <= raw} @-}
applyDailyCap :: Integer -> Integer -> Integer
applyDailyCap cap raw
  | raw <= cap = raw
  | otherwise  = cap

-- | Exact integer half-life decay in milli-points.
-- Each full half-life halves the score; bounded monotonically in @[0, points]@.
{-@ decayMilliPoints :: points:Nat -> ageDays:Nat -> halfLifeDays:PosInt
      -> {v:Nat | v <= points} / [ageDays] @-}
decayMilliPoints :: Integer -> Integer -> Integer -> Integer
decayMilliPoints points ageDays halfLifeDays
  | points == 0 = 0
  | ageDays < halfLifeDays =
      -- Linear decay within the first half-life window: from 100% down to 50%
      let dropNum = points * ageDays
          dropDen = 2 * halfLifeDays
          decayed = points - (dropNum `div` dropDen)
      in if decayed < 0 then 0 else if decayed > points then points else decayed
  | otherwise =
      decayMilliPoints (points `div` 2) (ageDays - halfLifeDays) halfLifeDays

-- | Exact fixed-point hysteresis threshold check (no floating-point rounding drift).
{-@ reflect beatsWithMargin @-}
{-@ beatsWithMargin :: challengerMp:Nat -> incumbentMp:Nat -> marginBps:Bps -> Bool @-}
beatsWithMargin :: Integer -> Integer -> Bps -> Bool
beatsWithMargin challengerMp incumbentMp marginBps =
  challengerMp * 10000 > incumbentMp * (10000 + marginBps)

{-@ filterMembers :: keep:Set.Set PosId -> xs:{[PosId] | distinctFamilies xs}
      -> {v:[PosId] | len v <= len xs && distinctFamilies v && Set_sub (familySet v) (familySet xs)}
      / [len xs] @-}
filterMembers :: Set.Set PosId -> [PosId] -> [PosId]
filterMembers _ [] = []
filterMembers keep (x:xs)
  | Set.member x keep = x : filterMembers keep xs
  | otherwise         = filterMembers keep xs

{-@ candidateSet :: [FocusCandidate] -> Set.Set PosId @-}
{-@ measure candidateSet @-}
candidateSet :: [FocusCandidate] -> Set.Set PosId
candidateSet []     = Set.empty
candidateSet (c:cs) = Set.singleton (fcFamily c) `Set.union` candidateSet cs

{-@ fillSlots :: slots:PosInt
      -> acc:{[PosId] | len acc <= slots && distinctFamilies acc}
      -> cs:[FocusCandidate]
      -> {v:[PosId] | len v <= slots && distinctFamilies v}
      / [len cs] @-}
fillSlots :: Integer -> [PosId] -> [FocusCandidate] -> [PosId]
fillSlots _ acc [] = acc
fillSlots slots acc (c:cs)
  | lenList acc >= slots = acc
  | Set.member (fcFamily c) (familySet acc) = fillSlots slots acc cs
  | otherwise = fillSlots slots (fcFamily c : acc) cs

{-@ firstOutside :: sel:Set.Set PosId -> cs:[FocusCandidate]
      -> Maybe {c:FocusCandidate | not (Set_mem (fcFamily c) sel)} / [len cs] @-}
firstOutside :: Set.Set PosId -> [FocusCandidate] -> Maybe FocusCandidate
firstOutside _ [] = Nothing
firstOutside sel (c:cs)
  | Set.member (fcFamily c) sel = firstOutside sel cs
  | otherwise                   = Just c

{-@ lookupScore :: PosId -> cs:[FocusCandidate] -> Nat / [len cs] @-}
lookupScore :: PosId -> [FocusCandidate] -> Integer
lookupScore _ [] = 0
lookupScore fid (c:cs)
  | fcFamily c == fid = fcScoreMp c
  | otherwise         = lookupScore fid cs

{-@ weakestSelected :: xs:{[PosId] | len xs > 0} -> cs:[FocusCandidate]
      -> {v:PosId | Set_mem v (familySet xs)} / [len xs] @-}
weakestSelected :: [PosId] -> [FocusCandidate] -> PosId
weakestSelected [x] _ = x
weakestSelected (x:xs) cs =
  let w = weakestSelected xs cs
  in if lookupScore x cs < lookupScore w cs then x else w

{-@ replaceId :: old:PosId -> new:{PosId | not (Set_mem new (familySet xs))}
      -> xs:{[PosId] | distinctFamilies xs}
      -> {v:[PosId] | len v == len xs && distinctFamilies v && Set_sub (familySet v) (Set_cup (Set_sng new) (familySet xs))}
      / [len xs] @-}
replaceId :: PosId -> PosId -> [PosId] -> [PosId]
replaceId _ _ [] = []
replaceId old new (x:xs)
  | x == old  = new : xs
  | otherwise = x : replaceId old new xs

-- | Advance the Focus selection state by one observation tick.
-- Proves:
--   1. Selected family count never exceeds @slots@.
--   2. Selected families are strictly distinct (zero duplicate cards).
--   3. Resulting pending challenge (if any) always satisfies @validChallenge@.
{-@ advanceFocus :: slots:PosInt
      -> confirmDays:PosInt
      -> marginBps:Bps
      -> sameDay:Bool
      -> prevSel:{[PosId] | len prevSel <= slots && distinctFamilies prevSel}
      -> prevChallenge:Maybe Challenge
      -> ranked:[FocusCandidate]
      -> {v:FocusState | len (fsSelected v) <= slots
                      && distinctFamilies (fsSelected v)
                      && validChallenge slots confirmDays (fsSelected v) (fsChallenge v)} @-}
advanceFocus
  :: Integer
  -> Integer
  -> Bps
  -> Bool
  -> [PosId]
  -> Maybe Challenge
  -> [FocusCandidate]
  -> FocusState
advanceFocus slots confirmDays marginBps sameDay prevSel prevChallenge ranked =
  let surviving = filterMembers (candidateSet ranked) prevSel
      picked    = fillSlots slots surviving ranked
  in case picked of
       [] -> FocusState [] Nothing
       (p0:ps) ->
         if lenList picked /= slots
           then FocusState picked Nothing
           else
             case firstOutside (familySet picked) ranked of
               Nothing -> FocusState picked Nothing
               Just challenger ->
                 let weak      = weakestSelected (p0:ps) ranked
                     weakScore = lookupScore weak ranked
                     chalId    = fcFamily challenger
                 in if not (beatsWithMargin (fcScoreMp challenger) weakScore marginBps)
                      then FocusState picked Nothing
                      else
                        let nextCount =
                              case prevChallenge of
                                Just oldC
                                  | chChallenger oldC == chalId && chIncumbent oldC == weak ->
                                      if sameDay then chCount oldC else chCount oldC + 1
                                _ -> 1
                        in if nextCount >= confirmDays
                             then FocusState (replaceId weak chalId picked) Nothing
                             else FocusState picked (Just (Challenge chalId weak nextCount))
