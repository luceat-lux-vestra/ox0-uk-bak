{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (unless)
import Data.Either (isLeft)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.Time (UTCTime)
import GitHubEvidence
import ImpactSource
import CurationRank (Contribution(..), ContributionKind(..))
import qualified Text.JSON as J
import System.Exit (die)
import WireJson (decodeWire)

objectOf :: String -> Object
objectOf s = case J.decodeStrict s of
  J.Ok raw -> either (error . show) id (asObject raw)
  J.Error reason -> error reason

main :: IO ()
main = do
  let whenNow = read "2026-12-16 08:00:00 UTC" :: UTCTime
      p = ImpactPolicy 3 1 180 220 6 240 []
      issue = objectOf "{\"number\":43,\"state\":\"closed\",\"state_reason\":\"completed\",\"created_at\":\"2026-12-10T00:00:00Z\",\"closed_at\":\"2026-12-14T00:00:01Z\"}"
      positive = objectOf "{\"nameWithOwner\":\"sample/upstream\",\"isPrivate\":false,\"visibility\":\"PUBLIC\",\"issue\":{\"number\":43,\"url\":\"https://github.com/sample/upstream/issues/43\",\"createdAt\":\"2026-12-10T00:00:00Z\",\"closedAt\":\"2026-12-14T00:00:01Z\",\"state\":\"CLOSED\",\"stateReason\":\"COMPLETED\",\"timelineItems\":{\"nodes\":[{\"__typename\":\"ClosedEvent\",\"createdAt\":\"2026-12-14T00:00:02Z\",\"closer\":{\"__typename\":\"PullRequest\",\"number\":78,\"url\":\"https://github.com/sample/upstream/pull/78\",\"createdAt\":\"2026-12-11T00:00:00Z\",\"merged\":true,\"mergedAt\":\"2026-12-14T00:00:00Z\",\"repository\":{\"nameWithOwner\":\"sample/upstream\",\"isPrivate\":false,\"visibility\":\"PUBLIC\"},\"mergeCommit\":{\"oid\":\"0123456789abcdef0123456789abcdef01234567\"}}}]}}}"
      edit path key replacement row = case path of
        [] -> M.insert key replacement row
        x:xs -> M.adjust (\v -> case v of
          J.JSObject o -> J.JSObject (J.toJSObject (M.toAscList (edit xs key replacement (M.fromList (J.fromJSObject o)))))
          _ -> v) x row
      provide dataRow slug num =
        if slug == "sample/upstream" && num == 43 then pure (Right dataRow) else die "unexpected closure binding"
      verify s b = unless b (die s)
  config <- T.pack <$> readFile "../../config/curation.json"
  let decode t = case decodeWire (T.unpack t) of
        J.Ok v -> decodeImpactPolicy v
        J.Error e -> Left (SourceFailure e)
  verify "shipped Notable policy no longer fits" (not (isLeft (decode config)))
  verify "negative Notable recency must fail policy decoding"
    (isLeft (decode (T.replace (T.pack (show "recent_fix_days") <> ": 180")
       (T.pack (show "recent_fix_days") <> ": -1") config)))
  verify "Notable slots must fit the rendered section" (isLeft (decode (T.replace "\"report_slots\": 3" "\"report_slots\": 4" config)))
  verify "Notable slots must use integer syntax" (isLeft (decode (T.replace "\"report_slots\": 3" "\"report_slots\": 3.0" config)))
  verify "Notable title exceeds public caption bound" (isLeft (decode (T.replace "\"max_title_chars\": 240" "\"max_title_chars\": 241" config)))
  fixed <- verifiedFix (provide positive) p whenNow "sample/upstream" issue
  verify "provider-authoritative closure not recognized" (fmap (fmap fixUrl) fixed == Right (Just "https://github.com/sample/upstream/pull/78"))
  let privateChange=M.insert "isPrivate" (J.JSBool True) positive
  rejected <- verifiedFix (provide privateChange) p whenNow "sample/upstream" issue
  verify "private closure source not rejected" (case rejected of Left (VisibilityFailure _) -> True; _ -> False)
  closedChange <- verifiedFix (provide (edit ["issue"] "state" (J.showJSON ("OPEN"::String)) positive)) p whenNow "sample/upstream" issue
  verify "closed-to-open race was accepted" (isLeft closedChange)
  empty <- verifiedFix (provide (edit ["issue","timelineItems"] "nodes" (J.JSArray []) positive)) p whenNow "sample/upstream" issue
  verify "no event must mean no authenticated fix" (empty == Right Nothing)
  unrelated <- verifiedFix (\_ _ -> die "reopened issue should not request a closer") p whenNow "sample/upstream"
    (M.insert "state" (J.showJSON ("open"::String)) issue)
  verify "open issue acquired a verified fix" (unrelated == Right Nothing)
  let slug = "sample/upstream"
      row = ImpactCard (Contribution Report slug "https://github.com/sample/upstream/issues/78"
              2 whenNow Nothing) 78 "Example report" [] Nothing 22
      available _ _ = pure (Right (HttpReply 200
        "{\"id\":22,\"full_name\":\"sample/upstream\",\"private\":false,\"visibility\":\"public\",\"fork\":false,\"archived\":false,\"default_branch\":\"main\"}"))
      withdrawn _ _ = pure (Right (HttpReply 404 ""))
  let updatedSearch route params
        | route == "/search/issues" =
            if maybe False (T.isInfixOf "is:issue" . T.pack) (lookup "q" params)
            then pure (Right (HttpReply 200 "{\"total_count\":1,\"incomplete_results\":false,\"items\":[{\"id\":391,\"repository_url\":\"https://api.github.com/repos/sample/upstream\",\"number\":43,\"user\":{\"login\":\"tester\"},\"state\":\"open\",\"updated_at\":\"2026-12-14T00:00:02Z\"}]}"))
            else pure (Right (HttpReply 200 "{\"total_count\":0,\"incomplete_results\":false,\"items\":[]}"))
        | route == "/repos/sample/upstream" = available route params
        | route == "/repos/sample/upstream/issues/43" = pure (Right (HttpReply 200 "{\"number\":43,\"html_url\":\"https://github.com/sample/upstream/issues/43\",\"user\":{\"login\":\"tester\"},\"state\":\"closed\",\"state_reason\":\"completed\",\"created_at\":\"2026-12-10T00:00:00Z\",\"closed_at\":\"2026-12-14T00:00:01Z\",\"title\":\"Sample fix\"}"))
        | otherwise = die "unexpected updated-search request"
  repaired <- collectImpact updatedSearch (provide positive) (\_ _ -> pure (Right False)) p "tester" whenNow
  verify "recent update is a detail-read hint, not positive outcome evidence by itself"
    (case repaired of Right [card] -> fix card == Just (VerifiedFix "https://github.com/sample/upstream/pull/78" (read "2026-12-14 00:00:00 UTC")); _ -> False)
  eligible <- recheckImpactRepositories available [row]
  declined <- recheckImpactRepositories withdrawn [row]
  verify "unchanged public repository passes final Notable eligibility" (eligible == Right ())
  verify "unavailable repository cannot pass final Notable eligibility"
    (case declined of Left (VisibilityFailure _) -> True; _ -> False)
  putStrLn "PASS: provider-confirmed upstream fix, state change and visibility checks"
