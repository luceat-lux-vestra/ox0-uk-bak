{-# LANGUAGE OverloadedStrings #-}
-- | Unit & contract verification test suite for ox0-curation (Layer 1 + Layer 2).
module Main (main) where

import Control.Monad (unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Ox0.Codec.StrictXml (parseFeedEntries, parseSitemapUrls)
import Ox0.Policy (decodePolicyBytes, loadPolicy, toProofFeaturedPolicy, toProofImpactPolicy, Policy (..))
import Ox0.Proof.Featured
  ( FeaturedResult (..)
  , ProductMetrics (..)
  , adoptionBand
  , selectFeatured
  )
import Ox0.Proof.Focus
  ( Challenge (..)
  , FocusCandidate (..)
  , FocusState (..)
  , advanceFocus
  , applyDailyCap
  , beatsWithMargin
  , decayMilliPoints
  )
import Ox0.Proof.Impact
  ( ImpactItem (..)
  , ImpactKind (..)
  , ImpactSelection (..)
  , StateReason (..)
  , selectImpact
  )
import Ox0.Proof.Retention
  ( PublicationDecision (..)
  , RetentionInput (..)
  , RunMode (..)
  , decidePublication
  , decideRetention
  )
import Ox0.Proof.Selection (SelectItem (..), isDesc, selectTopDistinct, uniqueKeys)
import Ox0.Site.Contract (PublicArtifactSet (..), validatePublicSite)
import Ox0.Site.Staging (loadPublicArtifacts)
import Ox0.Text.Matcher
  ( ImpactSignalKey (..)
  , PathClass (..)
  , classifyPath
  , detectImpactSignals
  )
import System.Exit (exitFailure)

assert :: String -> Bool -> IO ()
assert label ok =
  unless ok $ do
    putStrLn ("FAIL: " <> label)
    exitFailure

main :: IO ()
main = do
  putStrLn "Running ox0-curation PwTP & contract test suite..."

  -- 1. Proof.Selection tests
  let items =
        [ SelectItem 1 100 10 1001
        , SelectItem 2 250 20 1002
        , SelectItem 3 250 20 1003 -- duplicate sourceKey 20
        , SelectItem 4 180 30 1004
        ]
      chosen = selectTopDistinct 2 items
  assert "selectTopDistinct bounds count to 2" (length chosen == 2)
  assert "selectTopDistinct preserves descending order" (isDesc chosen)
  assert "selectTopDistinct enforces unique source/url keys" (uniqueKeys chosen)
  assert "selectTopDistinct picks highest distinct items" (map siId chosen == [2, 4])

  -- 2. Proof.Focus fixed-point & hysteresis tests
  assert "applyDailyCap enforces cap" (applyDailyCap 6000 9500 == 6000)
  assert "decayMilliPoints halves at half-life" (decayMilliPoints 4000 21 21 == 2000)
  assert "beatsWithMargin respects 1500 bps (15%)" (beatsWithMargin 1151 1000 1500)
  assert "beatsWithMargin rejects below 1500 bps" (not (beatsWithMargin 1150 1000 1500))

  let rankedFocus =
        [ FocusCandidate 30 5000
        , FocusCandidate 10 4000
        , FocusCandidate 20 3000
        ]
      st1 = advanceFocus 2 3 1500 False [10, 20] Nothing rankedFocus
  assert "advanceFocus opens challenge on day 1 without swapping early"
    (fsSelected st1 == [10, 20] && fsChallenge st1 == Just (Challenge 30 20 1))
  let st2 = advanceFocus 2 3 1500 False (fsSelected st1) (fsChallenge st1) rankedFocus
      st3 = advanceFocus 2 3 1500 False (fsSelected st2) (fsChallenge st2) rankedFocus
  assert "advanceFocus commits swap on confirm day 3"
    (30 `elem` fsSelected st3 && not (20 `elem` fsSelected st3) && fsChallenge st3 == Nothing)

  -- 3. Proof.Featured tests
  assert "adoptionBand caps at maxBand" (adoptionBand 4 99999 [100, 500, 1000, 5000] == 4)
  ePol <- loadPolicy "../config/curation.json"
  pol <- case ePol of
    Left err     -> putStrLn ("FAIL: loadPolicy: " <> err) >> exitFailure
    Right (_, p) -> pure p

  let featPol = toProofFeaturedPolicy (polPortfolio pol)
      prods =
        [ ProductMetrics 1 True True True False 25 0
        , ProductMetrics 2 True True True True  1  1420
        , ProductMetrics 3 False True True False 500 5000 -- ineligible
        ]
      featRes = selectFeatured featPol prods
  assert "selectFeatured excludes ineligible rows" (all (\r -> pmId (frProduct r) /= 3) featRes)
  assert "selectFeatured orders higher score first" (map (pmId . frProduct) featRes == [2, 1])

  -- 4. Proof.Impact disjointness & not_planned policy tests
  let impPol = toProofImpactPolicy (polImpact pol)
      impItems =
        [ ImpactItem KindOutcome ReasonCompleted 10 100 9 20261201
        , ImpactItem KindReport  ReasonCompleted 10 101 12 20261202 -- same repo as outcome
        , ImpactItem KindReport  ReasonNotPlanned 20 102 12 20261203 -- excluded by policy
        , ImpactItem KindReport  ReasonCompleted 30 103 8 20261204
        ]
      impSel = selectImpact impPol impItems
  assert "selectImpact picks 1 outcome" (length (isOutcomes impSel) == 1)
  assert "selectImpact excludes overlapping repo & not_planned report"
    (map icRepoKey (isReports impSel) == [30])

  -- 5. Proof.Retention fail-closed tests
  let healthy = RetentionInput False True True 3600 (48 * 3600) True True True
  assert "decideRetention allows safe retention" (decideRetention healthy)
  assert "decideRetention fails closed on visibility failure"
    (not (decideRetention healthy { riVisibilityFailure = True }))
  assert "decideRetention fails closed on expired age"
    (not (decideRetention healthy { riAgeSeconds = 48 * 3600 + 1 }))
  assert "decideRetention fails closed on TOCTOU mismatch"
    (not (decideRetention healthy { riLiveMatchAfter = False }))
  assert "decidePublication never deploys in ModeRetained"
    (not (pdDeploy (decidePublication ModeRetained False)))

  -- 6. StrictJson closed-key policy rejection
  rawPol <- BS.readFile "../config/curation.json"
  let mutatedPol = BS.init rawPol <> ", \"unknown_drift_key\": true}"
  assert "decodePolicyBytes fails closed on unknown key"
    (case decodePolicyBytes mutatedPol of Left _ -> True; Right _ -> False)

  -- 7. Pure-Haskell StrictXml XXE rejection & RSS parsing
  let xxeXml = "<?xml version=\"1.0\"?><!DOCTYPE foo [<!ENTITY xxe \"leak\">]><urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\"><url><loc>https://ox0.uk/</loc></url></urlset>"
  assert "parseSitemapUrls rejects DTD/ENTITY XXE"
    (case parseSitemapUrls 65536 10 xxeXml of Left _ -> True; Right _ -> False)
  let rssXml = "<rss><channel><item><title>Structured Concurrency</title><link>https://ek.ox0.uk/concepts/structured-concurrency</link><pubDate>2026-12-14</pubDate></item></channel></rss>"
  assert "parseFeedEntries parses valid RSS item"
    (case parseFeedEntries 65536 10 rssXml of Right [_] -> True; _ -> False)

  -- 8. Pure-Haskell Linear Matcher tests
  assert "classifyPath identifies proof paths" (classifyPath "curation/src-proof/Ox0/Proof/Focus.hs" == PathProof)
  assert "classifyPath identifies excluded paths" (classifyPath ".github/workflows/pages.yml" == PathExcluded)
  let sigs = detectImpactSignals "Steps to reproduce: expected 12ms actual 48ms root cause stack trace ```code```"
  assert "detectImpactSignals finds reproduction + expected/actual + measurement"
    (SigReproduction `elem` sigs && SigExpectedActual `elem` sigs && SigMeasurement `elem` sigs)

  -- 9. Public 4-File Site Contract validation on actual site/ directory + negative checks
  eArt <- loadPublicArtifacts "../site"
  art <- case eArt of
    Left err -> putStrLn ("FAIL: loadPublicArtifacts ../site: " <> err) >> exitFailure
    Right a  -> pure a
  assert "validatePublicSite passes canonical site/ 4-file bundle"
    (case validatePublicSite pol art of Right () -> True; Left _ -> False)

  let leakedArt = art { pasIndexHtml = pasIndexHtml art <> BSC.pack "<!-- stats%2Eox0%2Euk -->" }
  assert "validatePublicSite rejects URL-encoded forbidden ops host"
    (case validatePublicSite pol leakedArt of Left _ -> True; Right () -> False)

  let scriptArt = art { pasIndexHtml = pasIndexHtml art <> BSC.pack "<script>alert(1)</script>" }
  assert "validatePublicSite rejects <script> in Zero-JS public output"
    (case validatePublicSite pol scriptArt of Left _ -> True; Right () -> False)

  putStrLn "PASS: all ox0-curation PwTP & contract tests passed."
