{-# LANGUAGE OverloadedStrings #-}
module Pipeline (candidate, candidateWithState, refreshPages) where

import Control.Monad (when, forM_, unless)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (getCurrentTime, utctDay)
import GHC.Clock (getMonotonicTimeNSec)
import System.Exit (die)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Timeout (timeout)
import qualified Text.JSON as J
import BlogCatalogue
import CurationRank
import qualified FeaturedSource as Feature
import FocusCli (focusObservation,readBoundPolicy)
import FocusSource (Project(..), Snapshot(..),decodeFocusPolicy)
import qualified GitHubEvidence as Git
import ImpactSource
import Observation
import PolicyRegex
import PublicArtifact
import PublicVerify (verifyLive)
import SiteContract (readUtf8Template)
import Retention (retentionDecision, rebuildRetained)
import qualified Publications as Publication

candidate :: FilePath -> FilePath -> IO ()
candidate root destination = candidateWithState root destination Nothing

candidateWithState :: FilePath -> FilePath -> Maybe FilePath -> IO ()
candidateWithState root destination statePath =
  runCandidate root destination statePath >>= putStrLn . J.encode . receiptJson

data Receipt = Receipt Mode [Text] Render (M.Map FilePath Text)

manifestJson :: M.Map FilePath Text -> J.JSValue
manifestJson files = J.makeObj [(name,J.showJSON (T.unpack digest)) | (name,digest)<-M.toAscList files]

receiptJson :: Receipt -> J.JSValue
receiptJson (Receipt mode partial sections files) =
  J.makeObj [("mode",J.showJSON (show mode)),("publish_ready",J.showJSON False),
    ("unavailable_origins",J.showJSON (map T.unpack partial)),
    ("cards",J.makeObj [("focus",J.showJSON (length (focusCards sections))),("featured",J.showJSON (length (featureCards sections))),
      ("latest",J.showJSON (length (latestCards sections))),("notable",J.showJSON (length (notableCards sections)))]),
    ("manifest",manifestJson files)]

-- This command authorizes no deployment by itself. Only the guarded Pages
-- job consumes these outputs. Production network writes stay in GitHub's
-- Pages action, never in the curation executable.
refreshPages :: FilePath -> FilePath -> FilePath -> IO ()
refreshPages root publicDir state = do
  ref <- lookupEnv "GITHUB_REF"
  event <- lookupEnv "GITHUB_EVENT_NAME"
  runner <- lookupEnv "GITHUB_ACTIONS"
  output <- lookupEnv "GITHUB_OUTPUT"
  unless (runner == Just "true" && ref == Just "refs/heads/main" &&
    event `elem` [Just "push",Just "schedule",Just "workflow_dispatch"] &&
    not (any (`elem` ("\r\n"::String)) publicDir)) (die "refresh-pages is restricted to the current main Pages workflow")
  ghOutput <- maybe (die "missing GitHub workflow output path") pure output
  result <- timeout (25*60*1000000) (runCandidate root publicDir (Just state))
  receipt@(Receipt mode _ _ files) <- maybe (die "Pages refresh budget exhausted") pure result
  doesMatch <- if mode == Retained then pure True else verifyLive 20 files
  let decision = publicationDecision mode doesMatch
      flag x = if x then "true" else "false"
  appendFile ghOutput (unlines ["deploy="<>flag (deploy decision),"fresh="<>flag (fresh decision),
    "mode="<>show mode, "public_path="<>publicDir,"manifest="<>J.encode (manifestJson files)])
  putStrLn (J.encode (receiptJson receipt))

-- These are implementation limits, not tunable knobs. Refuse policy drift
-- rather than accept a value the publisher will silently ignore.
validateFixedRuntimeLimits :: J.JSValue -> Either String ()
validateFixedRuntimeLimits input = do
  root <- either (Left . show) Right (Git.asObject input)
  advanced <- obj root "advanced"
  publications <- obj advanced "publications"
  sources <- case M.lookup "sources" publications of
    Just (J.JSArray rows) -> traverse (either (Left . show) Right . Git.asObject) rows
    _ -> Left "missing publication source list"
  writing <- case filter ((== Just "Writing") . Git.value . M.lookup "name") sources of
    [row] -> pure row
    _ -> Left "expected one Writing source"
  writingCatalogue <- obj writing "locale_catalogue"
  snapshotLimits <- obj root "snapshot"
  publicationLimits <- obj root "publication"
  let fixed parent key value = unless (Git.number (M.lookup key parent) == Just value)
        (Left ("unsupported fixed curation limit: " <> key))
  fixed publications "max_items" 3
  fixed writingCatalogue "id" 1359376622
  fixed writingCatalogue "max_entries" 1000
  let fixedText key value = unless (Git.value (M.lookup key writingCatalogue) == Just value)
        (Left ("unsupported Writing catalogue value: " <> key))
  fixedText "repo" "ox0-blog"
  fixedText "directory" "posts"
  fixedText "manifest" "article.json"
  fixed snapshotLimits "state_max_age_days" 7
  fixed publicationLimits "retain_max_age_hours" 48
  fixed publicationLimits "max_state_bytes" 262144
  where
    obj parent key = maybe (Left ("missing curation policy section: " <> key))
      (either (Left . show) Right . Git.asObject) (M.lookup key parent)

runCandidate :: FilePath -> FilePath -> Maybe FilePath -> IO Receipt
runCandidate root destination statePath = do
  now <- getCurrentTime
  let policyPath = root </> "config" </> "curation.json"
  (bound,policy) <- readBoundPolicy policyPath
  either die pure (validateFixedRuntimeLimits policy)
  pinned <- traverse (distinctState root destination) statePath
  old <- maybe (pure Nothing) (\p -> readObservation p bound now) pinned
  (owner,portfolio,page,marketBytes,projects) <- either (die . show) pure (Feature.decodeFeaturedPolicy policy)
  (focusOwner,_,_,focusPatterns) <- either (die . show) pure (decodeFocusPolicy policy)
  (impactOwner,impact) <- either (die . show) pure (decodeImpactPolicy policy)
  unless (owner == impactOwner && owner == focusOwner) (die "policy owner mismatch")
  -- Policy failures are fatal, unlike runtime evidence-source outages.
  forM_ (S.toList (S.fromList (M.elems focusPatterns <> [pat | (_,pat,_) <- signals impact]))) $ \pat ->
    withPattern pat (const (pure ())) >>= either (die . ("invalid curation policy regex: " <>)) pure
  source <- Git.publicClient
  closure <- Git.publicClosureClient
  focusResult <- bounded "Focus" (focusObservation source policy now)
  let catalogued = catalogue <$> focusResult
      focusRanked = focusResult >>= rankFocus now (selection <$> old)
      focused = S.fromList . selected . fst <$> focusRanked
  featuredResult <- bounded "Featured" (Feature.collectFeatured source (Publication.fetchMarketplace marketBytes) portfolio page marketBytes
                      owner projects (either (const S.empty) id focused) now)
  contributionsResult <- bounded "Notable" (withMatchers (signals impact) M.empty (\regex ->
                           collectImpact source closure regex impact owner now))
  let blogCheck = do
        match <- timeout (90*1000000) (collectLocales source (Catalogue (owner<>"/ox0-blog") 1359376622 "posts" "article.json" 1000))
        pure (case match of
          Nothing -> Left "Blog catalogue deadline exceeded"
          Just p -> either (Left . show) Right p)
  latest <- Publication.collectAuthority blogCheck
  finalEligibility <- bounded "Final project visibility" $ do
    known <- recheckProjects source owner
      (either (const Nothing) Just focusResult) (either (const S.empty) id focused)
      (either (const []) id featuredResult)
    case known of
      Left why -> pure (Left why)
      Right () -> recheckImpactRepositories source (either (const []) id contributionsResult)
  let failList = [("FOCUS", either Just (const Nothing) focusRanked),
                  ("FEATURED",either Just (const Nothing) featuredResult),("NOTABLE",either Just (const Nothing) contributionsResult)]
      fatal = either (const True) (const False) finalEligibility || or [isVisibility e | (_,Just e)<-failList]
      partial = Publication.unavailableOrigins latest
      absent = S.fromList ([k | (k,Just _)<-failList] <> ["LATEST"|length partial==3])
      focusPartial = either (const 0) (\(_,_,snapshot) -> skippedOversized snapshot) focusResult
      mode | fatal || S.size absent == 4 = SafeShell
           | S.null absent && null partial && focusPartial == 0 = Fresh
           | otherwise = Degraded
      catalog = either (const M.empty) id catalogued
      fullFocus = either (const []) (focusLinks owner projects catalog) focusRanked
      fullFeatured = either (const []) (map (featureCard owner)) featuredResult
      fullLatest = map updateCard (Publication.accepted latest)
      fullNotable = either (const []) (map impactCard) contributionsResult
      sections | fatal = Render [] [] [] [] (S.fromList ["FOCUS","FEATURED","NOTABLE","LATEST"]) []
               | otherwise = Render fullFocus fullFeatured fullLatest fullNotable absent partial
  forM_ failList (\(section,e) -> maybe (pure ()) (\reason -> hPutStrLn stderr (T.unpack section <> ": " <> show reason)) e)
  either (hPutStrLn stderr . ("FINAL VISIBILITY: " <>) . show) pure finalEligibility
  unless (null partial) (hPutStrLn stderr ("Publication origins unavailable: " <> show partial))
  when (focusPartial > 0) (hPutStrLn stderr ("Focus partial; oversized revision comparisons omitted: " <> show focusPartial))
  template <- readUtf8Template (root </> "templates" </> "index.html")
  retained <- case old of
    Just previous | mode == Degraded -> do
      started <- getMonotonicTimeNSec
      result <- timeout (60*1000000) $ retentionDecision getCurrentTime
        ((<started+60*1000000000) <$> getMonotonicTimeNSec)
        fatal True
        (rebuildRetained root template)
        (verifyLive 20)
        (revalidateRetained source owner policy (selection previous) sections partial) previous
      pure (result == Just True)
    _ -> pure False
  (publishedSections,files) <- case (retained,old) of
    (True,Just previous) -> do
      snapshot <- maybe (die "retained public snapshot missing") pure (previousCards previous)
      html <- either die pure (render template snapshot)
      rebuilt <- renderedManifest root html
      unless (rebuilt == managedFiles previous) (die "retained public snapshot changed")
      finished <- stageRenderedChecked root destination html (Just rebuilt) (const (pure (pure (),pure ())))
      pure (snapshot,finished)
    _ -> do
      html <- either die pure (render template sections)
      finished <- stageRenderedChecked root destination html Nothing $ \stagedFiles ->
        case (mode,pinned,focusRanked) of
          (Fresh,Just p,Right (picked,_)) ->
            prepareObservation p (Observation bound now picked stagedFiles (Just sections))
          _ -> pure (pure (),pure ())
      pure (sections,finished)
  pure (Receipt (if retained then Retained else mode) partial publishedSections files)
  where
    isVisibility (Git.VisibilityFailure _) = True
    isVisibility _ = False
    bounded what action = do
      v <- timeout (360 * 1000000) action
      pure (maybe (Left (Git.SourceFailure (what <> " evidence deadline exceeded"))) id v)
    catalogue (_,projects,_) = M.fromList [(projectId p,projectSlug p)|p<-projects]
    rankFocus now previous (settings,projects,snapshot) = do
      let ids = M.fromList [(projectId p,projectFamily p)|p<-projects]
      rows <- mapError (focusRank settings ids (eligible snapshot) (observed snapshot) now)
      choice <- mapError (focusSelect settings rows (utctDay now) previous)
      pure (choice,M.fromList [(focusFamily z,z)|z<-rows])
    mapError = either (Left . Git.SourceFailure) Right

-- Retained content must agree with currently trusted cards from the three
-- independently healthy sections. Focus can be retained during an ordinary
-- evidence outage only if every represented family still maps to the saved
-- public catalogue and every selected family's repositories are rechecked.
revalidateRetained :: Git.Client -> Text -> J.JSValue -> Selection -> Render -> [Text] -> Render -> IO Bool
revalidateRetained source owner policy picked current partial prior
  | not (null partial) || not (unavailable current `S.isSubsetOf` S.singleton "FOCUS") = pure False
  | any (\access -> access prior /= access current) [featureCards,latestCards,notableCards] = pure False
  | "FOCUS" `S.notMember` unavailable current && focusCards prior /= focusCards current = pure False
  | otherwise = case decodeFocusPolicy policy of
      Right (checkedOwner,_,projects,_) | owner == checkedOwner -> do
        let selectedIds = S.fromList (selected picked)
            members = filter ((`S.member` selectedIds) . projectFamily) projects
            exactTargets = S.fromList ["https://github.com/" <> owner <> "/" <> projectSlug p |
              p<-members,projectId p `S.member` selectedIds]
            shownTargets = S.fromList (map target (focusCards prior))
            represented = length (focusCards prior) == S.size selectedIds && exactTargets == shownTargets
        if not represented then pure False else do
          verdict <- runExceptT $ forM_ members $ \p -> do
            latest <- ExceptT (Git.repository source (owner<>"/"<>projectSlug p) (Just (projectId p)))
            unless (not (Git.forked latest || Git.archived latest))
              (throwE (Git.VisibilityFailure "retained project no longer eligible"))
          pure (verdict == Right ())
      _ -> pure False

recheckProjects :: Git.Client -> Text -> Maybe (FocusPolicy,[Project],Snapshot) -> S.Set Family ->
  [Feature.FeaturedRow] -> IO (Either Git.Failure ())
recheckProjects client owner current active portfolio = runExceptT $ do
  case current of
    Just (_,projects,snapshot) -> forM_ projects $ \projectRow ->
      if projectFamily projectRow `S.notMember` active then pure () else
        case lookup (projectId projectRow) (observations snapshot) of
          Nothing -> throwE (Git.VisibilityFailure "selected Focus repository not observed")
          Just old -> do
            new <- check (owner <> "/" <> projectSlug projectRow) (projectId projectRow)
            unless ((Git.forked old,Git.archived old,Git.defaultBranch old) ==
                    (Git.forked new,Git.archived new,Git.defaultBranch new))
              (throwE (Git.VisibilityFailure "selected Focus family eligibility changed"))
    Nothing -> pure ()
  forM_ portfolio $ \row -> do
    let p = Feature.project row
    latest <- check (owner <> "/" <> Feature.repositorySlug p) (Feature.featuredId p)
    unless (not (Git.forked latest || Git.archived latest) && Git.defaultBranch latest == Feature.evidenceBranch row)
      (throwE (Git.VisibilityFailure "selected Featured repository no longer eligible or branch changed"))
  where
    check slug ident = ExceptT (Git.repository client slug (Just ident))

focusLinks :: Text -> [Feature.FeaturedProject] -> M.Map Family Text -> (Selection,M.Map Family FocusRow) -> [Card]
focusLinks owner projects slugs (picked,rows) =
  [Card (M.findWithDefault slug key names) (M.findWithDefault "" key descriptions)
         "Current Focus" ("https://github.com/" <> owner <> "/" <> slug) (FocusCounts (completedCount row) (activeDays row)) |
    key<-selected picked, Just row<-[M.lookup key rows],Just slug<-[M.lookup key slugs]]
  where
    names = M.fromList [(Feature.featuredId p,Feature.displayName p)|p<-projects]
    descriptions = M.fromList [(Feature.featuredId p,Feature.description p)|p<-projects]

featureCard :: Text -> Feature.FeaturedRow -> Card
featureCard owner r = let p=Feature.project r in
  Card (Feature.displayName p) (Feature.description p) "Featured" ("https://github.com/" <> owner <> "/" <> Feature.repositorySlug p)
    (DistributionChannels (["GitHub Release"|Feature.latestRelease r /= Nothing] <> ["JetBrains Marketplace"|Feature.distribution r /= Nothing]))

updateCard :: Publication.Update -> Card
updateCard x =
  let notes = ["Article in Korean"|T.takeWhile (/='-') (Publication.metadataLanguage x) == "ko"] <>
        maybe [] (\d -> [T.pack (show (utctDay d))]) (Publication.publishedAt x)
  in Card (Publication.headline x) "" (Publication.label (Publication.origin x)) (Publication.articleUrl x)
       (ArticleDetails (T.intercalate " · " notes))

impactCard :: ImpactCard -> Card
impactCard x =
  let r=contribution x
      tag = case contributionKind r of Report -> "Technical report"; UpstreamFix -> "Verified upstream fix"; MergedPr -> "Merged contribution"
  in Card (contributionTitle x) "" (tag <> " · " <> contributionRepo r) (contributionUrl r)
       (ContributionDetails (T.pack (show (utctDay (maybe (createdAt r) id (outcomeAt r))))) (fixUrl <$> fix x))

withMatchers :: [(Text,Text,Integer)] -> M.Map Text (Text -> IO (Either String Bool)) ->
  ((Text -> Text -> IO (Either String Bool)) -> IO (Either Git.Failure a)) -> IO (Either Git.Failure a)
withMatchers [] table action = action (\p body -> maybe (pure (Left "unregistered impact rule")) (\f -> f body) (M.lookup p table))
withMatchers ((_,pat,_):xs) table action = do
  result <- withPattern pat (\match -> withMatchers xs (M.insert pat match table) action)
  pure (either (Left . Git.SourceFailure) id result)
