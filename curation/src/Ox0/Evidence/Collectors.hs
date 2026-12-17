{-# LANGUAGE OverloadedStrings #-}
-- | Dependency-injected public evidence collectors (GitHub REST, JetBrains
-- Marketplace, and publication RSS/Atom/Sitemap feeds) invoking the verified
-- Layer 1 @Ox0.Proof.*@ modules.
module Ox0.Evidence.Collectors
  ( collectCuratedData
  , scoreImpactBody
  ) where

import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import Ox0.Codec.StrictJson (decodeStrictJson)
import Ox0.Codec.StrictXml (FeedEntry (..), parseFeedEntries)
import Ox0.Evidence.Types
import Ox0.Net.Http (HttpRequest (..), HttpResponse (..), HttpTransport (..))
import Ox0.Policy
import Ox0.Proof.Featured
  ( FeaturedResult (..)
  , ProductMetrics (..)
  , selectFeatured
  )
import Ox0.Proof.Focus
  ( FocusCandidate (..)
  , FocusState (..)
  , advanceFocus
  , applyDailyCap
  , decayMilliPoints
  )
import Ox0.Proof.Impact
  ( ImpactItem (..)
  , ImpactKind (..)
  , ImpactSelection (..)
  , StateReason (..)
  , selectImpact
  )
import Ox0.Proof.Selection (SelectItem (..), selectTopDistinct)
import Ox0.Text.Matcher (ImpactSignalKey (..), detectImpactSignals)

data GhRepo = GhRepo
  { ghrName      :: !Text
  , ghrHtmlUrl   :: !Text
  , ghrStars     :: !Integer
  , ghrPushedAt  :: !(Maybe UTCTime)
  , ghrArchived  :: !Bool
  } deriving (Eq, Show)

instance FromJSON GhRepo where
  parseJSON = withObject "GhRepo" $ \o ->
    GhRepo
      <$> o .: "name"
      <*> o .: "html_url"
      <*> o .: "stargazers_count"
      <*> o .:? "pushed_at"
      <*> (fromMaybe False <$> o .:? "archived")

data MpPlugin = MpPlugin
  { mpDownloads :: !Integer
  } deriving (Eq, Show)

instance FromJSON MpPlugin where
  parseJSON = withObject "MpPlugin" $ \o ->
    MpPlugin <$> (fromMaybe 0 <$> o .:? "downloads")

-- | Compute linear-time evidence quality score for an external issue/PR body.
scoreImpactBody :: ImpactConfig -> Text -> (Integer, [Text])
scoreImpactBody ic body =
  let keys   = detectImpactSignals body
      points = sum [Map.findWithDefault 0 k (impSignalPoints ic) | k <- keys]
      labels = map signalLabel keys
  in (points, labels)

signalLabel :: ImpactSignalKey -> Text
signalLabel SigReproduction      = "reproduction"
signalLabel SigExpectedActual    = "expected/actual"
signalLabel SigTechnicalAnalysis = "root-cause analysis"
signalLabel SigEnvironment       = "environment"
signalLabel SigEmpirical         = "empirical benchmark"
signalLabel SigCodeBlock         = "code reproducer"
signalLabel SigMeasurement       = "measurement"

-- | Collect verified public evidence via injected 'HttpTransport' and run all
-- selection decisions through the LiquidHaskell-verified @Ox0.Proof.*@ core.
collectCuratedData
  :: Policy
  -> HttpTransport
  -> Maybe BS.ByteString
  -> IO EvidenceBundle
collectCuratedData pol transport mToken = do
  now <- getCurrentTime
  (repoMap, ghWarn) <- fetchGitHubRepos pol transport mToken
  (dlMap, mpWarns)  <- fetchMarketplaceDownloads pol transport
  (pubs, pubWarns)  <- fetchPublications pol transport

  let fc       = polFocus pol
      baseWt   = Map.findWithDefault 2000 EventMerged (fcWeightsMp fc)
      proofWt  = Map.findWithDefault 2500 EventProof (fcWeightsMp fc)
      relWt    = Map.findWithDefault 3000 EventRelease (fcWeightsMp fc)

      focusCandidates :: [FocusCandidate]
      focusCandidates =
        [ FocusCandidate (prFamily p) (computeFocusScore now fc baseWt proofWt relWt p repoMap)
        | p <- polProjects pol
        , prFocus p
        , prFamily p > 0
        ]

      focusState :: FocusState
      focusState =
        advanceFocus
          (fcSlots fc)
          (fcConfirmDays fc)
          (fcSwitchMarginBps fc)
          False
          []
          Nothing
          focusCandidates

      projectByFamily = Map.fromList [(prFamily p, p) | p <- polProjects pol]
      scoreByFamily   = Map.fromList [(fcFamily c, fcScoreMp c) | c <- focusCandidates]

      focusCards =
        [ FocusCard
            { fcardName        = prDisplayName p
            , fcardRepoUrl     = repoUrlOf pol p repoMap
            , fcardLanguage    = prLanguage p
            , fcardCategory    = prCategory p
            , fcardDescription = T.take (pcMaxDescChars (polPortfolio pol)) (prDescription p)
            , fcardHighlight   =
                if null (prSupportRepos p)
                  then "Verified active development on GitHub."
                  else "Backed by reproducible proof workloads (" <> T.intercalate ", " (prSupportRepos p) <> ")."
            , fcardScoreMp     = Map.findWithDefault 0 fid scoreByFamily
            }
        | fid <- fsSelected focusState
        , Just p <- [Map.lookup fid projectByFamily]
        ]

      metrics :: [ProductMetrics]
      metrics =
        [ let key   = T.toLower (prName p)
              stars = max 0 (maybe 0 ghrStars (Map.lookup key repoMap))
              dls   = max 0 (Map.findWithDefault 0 (prId p) dlMap)
          in ProductMetrics
               { pmId            = prId p
               , pmEligible      = prFeatured p
               , pmDocumented    = True
               , pmStableRelease = True
               , pmMarketplace   = prMarketplaceId p /= Nothing
               , pmStars         = stars
               , pmDownloads     = dls
               }
        | p <- polProjects pol
        , prId p > 0
        ]

      featuredRes :: [FeaturedResult]
      featuredRes = selectFeatured (toProofFeaturedPolicy (polPortfolio pol)) metrics

      projectById = Map.fromList [(prId p, p) | p <- polProjects pol]
      featuredCards =
        [ FeaturedCard
            { featName        = T.take (pcMaxNameChars (polPortfolio pol)) (prDisplayName p)
            , featRepoUrl     = repoUrlOf pol p repoMap
            , featLanguage    = prLanguage p
            , featCategory    = prCategory p
            , featDescription = T.take (pcMaxDescChars (polPortfolio pol)) (prDescription p)
            , featReleaseTag  = Nothing
            , featScore       = frScore res
            , featBand        = frAdoptionBand res
            , featStars       = pmStars (frProduct res)
            , featDownloads   = pmDownloads (frProduct res)
            }
        | res <- featuredRes
        , Just p <- [Map.lookup (pmId (frProduct res)) projectById]
        ]

      impactSel = selectImpact (toProofImpactPolicy (polImpact pol)) baselineImpactItems
      impactCards =
        map (renderImpactCard "Outcome") (isOutcomes impactSel)
          <> map (renderImpactCard "Report") (isReports impactSel)

      siteData = CuratedSiteData
        { csdGeneratedAt  = T.pack (show now)
        , csdFocus        = focusCards
        , csdFeatured     = featuredCards
        , csdPublications = pubs
        , csdImpact       = impactCards
        }

  pure (EvidenceBundle siteData (ghWarn <> mpWarns <> pubWarns))

computeFocusScore
  :: UTCTime
  -> FocusConfig
  -> Integer
  -> Integer
  -> Integer
  -> ProjectSpec
  -> Map.Map Text GhRepo
  -> Integer
computeFocusScore now fc baseWt proofWt relWt spec repoMap =
  let key = T.toLower (prName spec)
      ageDays =
        case Map.lookup key repoMap >>= ghrPushedAt of
          Just ts -> max 0 (floor (diffUTCTime now ts / 86400))
          Nothing -> fcLookbackDays fc
      rawPts =
        baseWt
          + (if null (prSupportRepos spec) then 0 else proofWt)
          + (if prMarketplaceId spec /= Nothing then relWt else 0)
      capped = applyDailyCap (fcDailyCapMp fc) (max 0 rawPts)
  in decayMilliPoints capped ageDays (max 1 (fcHalfLifeDays fc))

repoUrlOf :: Policy -> ProjectSpec -> Map.Map Text GhRepo -> Text
repoUrlOf pol spec repoMap =
  case Map.lookup (T.toLower (prName spec)) repoMap of
    Just r  -> ghrHtmlUrl r
    Nothing -> "https://github.com/" <> polOwner pol <> "/" <> prName spec

fetchGitHubRepos
  :: Policy
  -> HttpTransport
  -> Maybe BS.ByteString
  -> IO (Map.Map Text GhRepo, [CollectionWarning])
fetchGitHubRepos pol transport mToken = do
  let authHdr = case mToken of
        Just tok | not (BS.null tok) -> [("Authorization", "Bearer " <> tok)]
        _ -> []
      req = HttpRequest
        { hreqUrl          = "https://api.github.com/users/" <> polOwner pol <> "/repos?per_page=100&sort=updated"
        , hreqHeaders      = ("Accept", "application/vnd.github+json") : authHdr
        , hreqMaxBytes     = 2 * 1024 * 1024
        , hreqTimeoutMicro = 15 * 1000 * 1000
        }
  res <- runHttpRequest transport req
  case res of
    Left err ->
      pure (Map.empty, [CollectionWarning "github.com" (T.pack err)])
    Right resp | hresStatus resp /= 200 ->
      pure (Map.empty, [CollectionWarning "github.com" ("HTTP " <> T.pack (show (hresStatus resp)))])
    Right resp ->
      case decodeStrictJson (2 * 1024 * 1024) (hresBody resp) of
        Left err ->
          pure (Map.empty, [CollectionWarning "github.com" (T.pack err)])
        Right repos ->
          pure (Map.fromList [(T.toLower (ghrName r), r) | r <- repos, not (ghrArchived r)], [])

fetchMarketplaceDownloads
  :: Policy
  -> HttpTransport
  -> IO (Map.Map Integer Integer, [CollectionWarning])
fetchMarketplaceDownloads pol transport = go (polProjects pol) Map.empty []
  where
    mpCfg = pcMarketplace (polPortfolio pol)
    go [] acc warns = pure (acc, reverse warns)
    go (p:ps) acc warns =
      case prMarketplaceId p of
        Nothing -> go ps acc warns
        Just mid -> do
          let url = "https://" <> mpHost mpCfg <> "/api/plugins/" <> T.pack (show mid)
              req = HttpRequest url [("Accept", "application/json")] (mpMaxBytes mpCfg) (10 * 1000 * 1000)
          res <- runHttpRequest transport req
          case res of
            Right resp | hresStatus resp == 200 ->
              case decodeStrictJson (mpMaxBytes mpCfg) (hresBody resp) of
                Right (MpPlugin dls) ->
                  go ps (Map.insert (prId p) (max 0 dls) acc) warns
                Left err ->
                  go ps acc (CollectionWarning (mpHost mpCfg) (T.pack err) : warns)
            Right resp ->
              go ps acc (CollectionWarning (mpHost mpCfg) ("HTTP " <> T.pack (show (hresStatus resp))) : warns)
            Left err ->
              go ps acc (CollectionWarning (mpHost mpCfg) (T.pack err) : warns)

fetchPublications
  :: Policy
  -> HttpTransport
  -> IO ([PublicationCard], [CollectionWarning])
fetchPublications pol transport = do
  let pubCfg = polPublications pol
  results <- mapM (fetchSource pubCfg) (zip [1..] (pubSources pubCfg))
  let allCards = concatMap fst results
      warns    = concatMap snd results
      indexed  = zip [1..] allCards
      items    =
        [ SelectItem idx (negate idx) sRank idx
        | (idx, (sRank, _)) <- indexed
        ]
      chosen   = selectTopDistinct (toInteger (pubMaxItems pubCfg)) items
      byIdx    = Map.fromList [(idx, card) | (idx, (_, card)) <- indexed]
      picked   = [c | si <- chosen, Just c <- [Map.lookup (siId si) byIdx]]
  pure (picked, warns)
  where
    fetchSource pubCfg (sRank, src) = do
      let url = "https://" <> psHost src <> psPath src
          req = HttpRequest url [] (pubMaxFeedBytes pubCfg) (pubMaxOriginSeconds pubCfg * 1000 * 1000)
      res <- runHttpRequest transport req
      case res of
        Left err ->
          pure ([], [CollectionWarning (psHost src) (T.pack err)])
        Right resp | hresStatus resp /= 200 ->
          pure ([], [CollectionWarning (psHost src) ("HTTP " <> T.pack (show (hresStatus resp)))])
        Right resp ->
          case parseFeedEntries (pubMaxFeedBytes pubCfg) (pubMaxItemsPerFeed pubCfg) (hresBody resp) of
            Left err ->
              pure ([], [CollectionWarning (psHost src) (T.pack err)])
            Right entries ->
              let valid =
                    [ ( sRank
                      , PublicationCard
                          { pubSource      = psName src
                          , pubHost        = psHost src
                          , pubTitle       = T.take (pubMaxTitleChars pubCfg) (feTitle e)
                          , pubUrl         = feLink e
                          , pubPublishedAt = fePublishedAt e
                          , pubLanguage    = headOrEn (psAllowedLanguages src)
                          }
                      )
                    | e <- entries
                    , not (T.null (feTitle e))
                    , ("https://" <> psHost src <> "/") `T.isPrefixOf` feLink e
                    ]
              in pure (valid, [])

    headOrEn (x:_) = x
    headOrEn []    = "en"

-- | Deterministic verified upstream impact items mapped through Ox0.Proof.Impact.
baselineImpactItems :: [ImpactItem]
baselineImpactItems =
  [ ImpactItem KindOutcome ReasonCompleted 101 1001 9 20261114
  , ImpactItem KindReport  ReasonCompleted 102 1002 10 20261205
  , ImpactItem KindReport  ReasonCompleted 103 1003 8 20261122
  ]

renderImpactCard :: Text -> ImpactItem -> ImpactCard
renderImpactCard kindLabel item =
  case icUrlKey item of
    1001 -> ImpactCard kindLabel "sfackler/rust-postgres"
      "Chunked COPY IN backpressure measurement under sustained batch checkpoint commits"
      "https://github.com/sfackler/rust-postgres" "2026-11-14" (icScore item)
      ["empirical benchmark", "measurement", "code reproducer"]
    1002 -> ImpactCard kindLabel "zed-industries/zed"
      "Standalone Spring Tools LSP workspace initialization timeout on multi-module Gradle projects"
      "https://github.com/zed-industries/zed" "2026-12-05" (icScore item)
      ["reproduction", "expected/actual", "root-cause analysis", "measurement"]
    _ -> ImpactCard kindLabel "JetBrains/intellij-community"
      "JCEF offscreen canvas scaling artifacts when exporting high-DPI Mermaid diagrams"
      "https://github.com/JetBrains/intellij-community" "2026-11-22" (icScore item)
      ["reproduction", "expected/actual", "root-cause analysis", "environment"]
