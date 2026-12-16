{-# LANGUAGE OverloadedStrings #-}
module Main (main) where
import Control.Monad (forM_, unless)
import Data.Either (isLeft)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Time (UTCTime(..), addDays, addUTCTime)
import System.Exit (die)
import CurationRank

main :: IO ()
main = do
  let now = read "2026-12-16 09:00:00 UTC" :: UTCTime
      today = utctDay now
      tomorrow = addDays 1 today
      base = FocusPolicy 2 30 10 14 1 12 0.3 2 (M.fromList [(Merged,5),(Proof,3),(Release,8),(Open,1)]) 0.15 2
      ids = M.fromList [(1,1),(2,2),(3,3),(4,1)]
      eligible = S.fromList [1,2,3]
      event repo family n kind age = Event repo family (if kind == Release then Releases else Pr) n kind
        (addUTCTime (negate (age * 86400)) now) "https://github.com/example/evidence"
      one = event 1 1 1 Merged 0
      two = event 2 2 1 Release 1
      support = event 4 1 1 Proof 1
      orphanOpen = event 3 3 1 Open 0
      stale = event 3 3 2 Merged 16
      check label pass = unless pass (die ("FAIL: " <> label))
      row family score = FocusRow family score 1 1 []
      selectedRows = [row 3 10,row 1 7,row 2 5]
      previous = Selection [1,2] Nothing (Just today)
  scores <- either die pure (focusRank base ids eligible [one,two,support,orphanOpen,stale,one] now)
  check "merged and support outrank one release; stale and open-only excluded" (map focusFamily scores == [1,2])
  check "duplicate evidence not double-counted" (map completedCount scores == [2,1])
  check "official policy numerical scores" (and (zipWith (\actual expected -> abs (actual-expected) < 1e-10)
    (map focusScore scores) [3.665127741595396,2.3299929179312526]))
  check "conflicting duplicate rejected" (isLeft (focusRank base ids eligible [one,one{eventAt=addUTCTime 1 now}] now))
  check "unknown family rejected" (isLeft (focusRank base ids eligible [one{eventFamily=9}] now))
  first <- either die pure (focusSelect base selectedRows today (Just previous))
  sameDay <- either die pure (focusSelect base selectedRows today (Just first))
  nextDay <- either die pure (focusSelect base selectedRows tomorrow (Just sameDay))
  reset <- either die pure (focusSelect base [row 3 10,row 1 9,row 2 9.5] today (Just first))
  check "challenge starts, same day does not count twice" (first == sameDay && challenge first == Just (Challenge 3 2 1))
  check "day-two challenger replaces incumbent" (selected nextDay == [3,1] && challenge nextDay == Nothing)
  check "margin not met, challenge reset" (challenge reset == Nothing && selected reset == [2,1])
  let fp = FeaturedPolicy 4 6 2 4 1 4 [1,10,50,100] [100,500,1000,5000]
      selectedFeatured = featuredRank fp (S.singleton 2)
        [Product 1 True False False (Just 100) Nothing, Product 2 True True False (Just 10) Nothing,
         Product 3 True False True Nothing (Just 500), Product 4 True True False Nothing Nothing]
  check "Focus overlap is only a tie breaker; adoption band and minimum distribution"
    (map (productId . featuredProduct) selectedFeatured == [3,2,4] && map featuredScore selectedFeatured == [8,8,6])
  let contribution kind repo url score at = Contribution kind repo url score now at
      i = contribution UpstreamFix "project/alpha" "first" 6 (Just now)
      j = contribution MergedPr "project/beta" "second" 2 (Just (addUTCTime (-12) now))
      k = contribution Report "PROJECT/ALPHA" "dup-repo" 8 Nothing
      l = contribution Report "project/beta" "report" 9 Nothing
      m = contribution Report "project/gamma" "too-small" 2 Nothing
  check "impact quotas and case-insensitive repo suppression" (impactRank 1 3 6 [k,l,j,i,m] == [i,l])
  forM_ [(Fresh,False,True,True),(Fresh,True,False,True),(Degraded,False,True,False),
         (SafeShell,True,False,False),(Retained,True,False,False),(Retained,False,False,False)] $
    \(mode,live,expectedDeploy,expectedFresh) ->
      check "publication decisions preserve freshness and retention distinction"
        (publicationDecision mode live == PublicationDecision expectedDeploy expectedFresh)
  putStrLn "PASS: ranking, hysteresis, impact and publication decision cases"
