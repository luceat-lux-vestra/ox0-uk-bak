{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Single Source of Truth for @config/curation.json@.
-- Every field is validated once at startup with closed-key checks and bridged
-- cleanly into the LiquidHaskell-verified @Ox0.Proof.*@ policy types.
module Ox0.Policy
  ( Policy (..)
  , SitePolicy (..)
  , FocusConfig (..)
  , CompareMismatchAction (..)
  , PortfolioConfig (..)
  , MarketplaceConfig (..)
  , PublicationsConfig (..)
  , PublicationSource (..)
  , ImpactConfig (..)
  , RuntimeLimits (..)
  , ProjectSpec (..)
  , EventKind (..)
  , loadPolicy
  , decodePolicyBytes
  , toProofFeaturedPolicy
  , toProofImpactPolicy
  ) where

import Control.Monad (unless)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Aeson (FromJSON (..), withObject, withText, (.:), (.:?))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as Base16
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Ox0.Codec.StrictJson
import Ox0.Proof.Featured (FeaturedPolicy (..))
import Ox0.Proof.Impact (ImpactPolicy (..))
import Ox0.Text.Matcher (ImpactSignalKey (..))

data EventKind = EventMerged | EventProof | EventRelease | EventOpen
  deriving (Eq, Ord, Show)

data CompareMismatchAction = FailFocus | SkipPartial
  deriving (Eq, Show)

instance FromJSON CompareMismatchAction where
  parseJSON = withText "CompareMismatchAction" $ \case
    "fail"         -> pure FailFocus
    "skip_partial" -> pure SkipPartial
    other          -> fail ("unknown on_compare_mismatch: " <> T.unpack other)

data SitePolicy = SitePolicy
  { siteCanonicalUrl   :: !Text
  , siteForbiddenHosts :: ![Text]
  , siteRequiredLinks  :: ![Text]
  } deriving (Eq, Show)

instance FromJSON SitePolicy where
  parseJSON = withObject "SitePolicy" $ \o -> do
    checkClosedKeys ["canonical_url", "forbidden_hosts", "required_links"] o
    canon <- o .: "canonical_url" >>= requireHttpsUrl
    forb  <- o .: "forbidden_hosts" >>= mapM requireNonEmptyText
    reqs  <- o .: "required_links" >>= mapM requireNonEmptyText
    let forbLower = map T.toLower forb
    unless (not (null forbLower)) $ fail "forbidden_hosts must not be empty"
    unless (all (\l -> not (any (`T.isInfixOf` T.toLower l) forbLower)) reqs) $
      fail "required_links cannot reference any forbidden host"
    pure (SitePolicy canon forbLower reqs)

data FocusConfig = FocusConfig
  { fcSlots             :: !Integer
  , fcLookbackDays      :: !Integer
  , fcHalfLifeDays      :: !Integer
  , fcRecentDays        :: !Integer
  , fcMinimumCompleted  :: !Integer
  , fcDailyCapMp        :: !Integer
  , fcActiveDayWeightMp :: !Integer
  , fcOpenLimit         :: !Integer
  , fcSwitchMarginBps   :: !Integer
  , fcConfirmDays       :: !Integer
  , fcOnCompareMismatch :: !CompareMismatchAction
  , fcWeightsMp         :: !(Map.Map EventKind Integer)
  } deriving (Eq, Show)

instance FromJSON FocusConfig where
  parseJSON = withObject "FocusConfig" $ \o -> do
    checkClosedKeys
      [ "slots", "lookback_days", "half_life_days", "recent_days"
      , "minimum_completed", "daily_cap_mp", "active_day_weight_mp"
      , "open_limit", "switch_margin_bps", "confirm_days"
      , "on_compare_mismatch", "weights_mp"
      ]
      o
    slots   <- o .: "slots"                >>= requireExactInteger 1 6
    lb      <- o .: "lookback_days"        >>= requireExactInteger 7 365
    hl      <- o .: "half_life_days"       >>= requireExactInteger 1 180
    rec     <- o .: "recent_days"          >>= requireExactInteger 1 365
    minC    <- o .: "minimum_completed"    >>= requireExactInteger 1 100
    dcap    <- o .: "daily_cap_mp"         >>= requireExactInteger 100 100000
    adw     <- o .: "active_day_weight_mp" >>= requireExactInteger 0 50000
    olim    <- o .: "open_limit"           >>= requireExactInteger 0 50
    margin  <- o .: "switch_margin_bps"    >>= requireExactInteger 0 10000
    confirm <- o .: "confirm_days"         >>= requireExactInteger 1 30
    action  <- o .: "on_compare_mismatch"
    wVal    <- o .: "weights_mp"
    weights <- withObject "weights_mp" (\wo -> do
      checkClosedKeys ["merged", "proof", "release", "open"] wo
      wm <- wo .: "merged"  >>= requireExactInteger 0 50000
      wp <- wo .: "proof"   >>= requireExactInteger 0 50000
      wr <- wo .: "release" >>= requireExactInteger 0 50000
      wO <- wo .: "open"    >>= requireExactInteger 0 50000
      pure $ Map.fromList
        [ (EventMerged, wm)
        , (EventProof, wp)
        , (EventRelease, wr)
        , (EventOpen, wO)
        ]) wVal
    pure (FocusConfig slots lb hl rec minC dcap adw olim margin confirm action weights)

data MarketplaceConfig = MarketplaceConfig
  { mpHost               :: !Text
  , mpMaxBytes           :: !Int
  , mpDownloadThresholds :: ![Integer]
  } deriving (Eq, Show)

instance FromJSON MarketplaceConfig where
  parseJSON = withObject "MarketplaceConfig" $ \o -> do
    checkClosedKeys ["host", "max_bytes", "download_thresholds"] o
    host <- o .: "host"                >>= requireNonEmptyText
    maxB <- o .: "max_bytes"           >>= requireExactInt 1024 10485760
    ts   <- o .: "download_thresholds" >>= requireStrictlyAscending
    pure (MarketplaceConfig (T.toLower host) maxB ts)

data PortfolioConfig = PortfolioConfig
  { pcSlots          :: !Integer
  , pcMinScore       :: !Integer
  , pcMaxNameChars   :: !Int
  , pcMaxDescChars   :: !Int
  , pcDocumentedPts  :: !Integer
  , pcStablePts      :: !Integer
  , pcAdoptionPts    :: !Integer
  , pcStarThresholds :: ![Integer]
  , pcMaxBand        :: !Integer
  , pcMarketplace    :: !MarketplaceConfig
  } deriving (Eq, Show)

instance FromJSON PortfolioConfig where
  parseJSON = withObject "PortfolioConfig" $ \o -> do
    checkClosedKeys
      [ "slots", "min_score", "max_name_chars", "max_description_chars"
      , "weights", "star_thresholds", "max_adoption_band", "marketplace"
      ]
      o
    slots   <- o .: "slots"                 >>= requireExactInteger 1 12
    minS    <- o .: "min_score"             >>= requireExactInteger 0 100
    maxN    <- o .: "max_name_chars"        >>= requireExactInt 16 240
    maxD    <- o .: "max_description_chars" >>= requireExactInt 40 400
    wVal    <- o .: "weights"
    (dPts, sPts, aPts) <- withObject "portfolio.weights" (\wo -> do
      checkClosedKeys ["documented", "stable_release", "adoption"] wo
      d <- wo .: "documented"     >>= requireExactInteger 0 20
      s <- wo .: "stable_release" >>= requireExactInteger 0 20
      a <- wo .: "adoption"       >>= requireExactInteger 0 20
      pure (d, s, a)) wVal
    stars   <- o .: "star_thresholds"   >>= requireStrictlyAscending
    maxBand <- o .: "max_adoption_band" >>= requireExactInteger 1 10
    mp      <- o .: "marketplace"
    pure (PortfolioConfig slots minS maxN maxD dPts sPts aPts stars maxBand mp)

data PublicationSource = PublicationSource
  { psName             :: !Text
  , psHost             :: !Text
  , psPath             :: !Text
  , psSitemapPath      :: !(Maybe Text)
  , psAllowedLanguages :: ![Text]
  } deriving (Eq, Show)

instance FromJSON PublicationSource where
  parseJSON = withObject "PublicationSource" $ \o -> do
    checkClosedKeys ["name", "host", "path", "sitemap_path", "allowed_languages"] o
    name  <- o .: "name" >>= requireNonEmptyText
    host  <- o .: "host" >>= requireNonEmptyText
    path  <- o .: "path" >>= requireNonEmptyText
    unless ("/" `T.isPrefixOf` path) $ fail "publication source path must start with /"
    smap  <- o .:? "sitemap_path"
    langs <- o .: "allowed_languages" >>= mapM requireNonEmptyText
    unless (not (null langs)) $ fail "allowed_languages must not be empty"
    pure (PublicationSource name (T.toLower host) path smap langs)

data PublicationsConfig = PublicationsConfig
  { pubMaxItems         :: !Int
  , pubMaxFeedBytes     :: !Int
  , pubMaxPageBytes     :: !Int
  , pubMaxItemsPerFeed  :: !Int
  , pubMaxOriginSeconds :: !Int
  , pubMaxTitleChars    :: !Int
  , pubMaxSitemapUrls   :: !Int
  , pubSources          :: ![PublicationSource]
  } deriving (Eq, Show)

instance FromJSON PublicationsConfig where
  parseJSON = withObject "PublicationsConfig" $ \o -> do
    checkClosedKeys
      [ "max_items", "max_feed_bytes", "max_page_bytes", "max_items_per_feed"
      , "max_origin_seconds", "max_title_chars", "max_sitemap_urls", "sources"
      ]
      o
    mi   <- o .: "max_items"          >>= requireExactInt 1 12
    mfb  <- o .: "max_feed_bytes"     >>= requireExactInt 4096 16777216
    mpb  <- o .: "max_page_bytes"     >>= requireExactInt 4096 16777216
    mipf <- o .: "max_items_per_feed" >>= requireExactInt 1 500
    mos  <- o .: "max_origin_seconds" >>= requireExactInt 5 300
    mtc  <- o .: "max_title_chars"    >>= requireExactInt 32 400
    msu  <- o .: "max_sitemap_urls"   >>= requireExactInt 1 50000
    srcs <- o .: "sources"
    unless (not (null srcs)) $ fail "publications.sources must not be empty"
    pure (PublicationsConfig mi mfb mpb mipf mos mtc msu srcs)

data ImpactConfig = ImpactConfig
  { impReportSlots        :: !Integer
  , impOutcomeSlots       :: !Integer
  , impRecentFixDays      :: !Int
  , impMinBodyChars       :: !Int
  , impMinScore           :: !Integer
  , impMaxTitleChars      :: !Int
  , impExcludeNotPlanned  :: !Bool
  , impSignalPoints       :: !(Map.Map ImpactSignalKey Integer)
  } deriving (Eq, Show)

instance FromJSON ImpactConfig where
  parseJSON = withObject "ImpactConfig" $ \o -> do
    checkClosedKeys
      [ "report_slots", "outcome_slots", "recent_fix_days", "min_body_chars"
      , "min_score", "max_title_chars", "exclude_not_planned_reports", "signal_points"
      ]
      o
    rs   <- o .: "report_slots"    >>= requireExactInteger 0 10
    os   <- o .: "outcome_slots"   >>= requireExactInteger 0 10
    rfd  <- o .: "recent_fix_days" >>= requireExactInt 7 730
    mbc  <- o .: "min_body_chars"  >>= requireExactInt 50 5000
    ms   <- o .: "min_score"       >>= requireExactInteger 0 50
    mtc  <- o .: "max_title_chars" >>= requireExactInt 32 400
    excl <- o .: "exclude_not_planned_reports"
    sVal <- o .: "signal_points"
    sigs <- withObject "impact.signal_points" (\so -> do
      checkClosedKeys
        [ "reproduction", "expected_actual", "technical_analysis"
        , "environment", "empirical", "code_block", "measurement"
        ]
        so
      s1 <- so .: "reproduction"       >>= requireExactInteger 0 10
      s2 <- so .: "expected_actual"    >>= requireExactInteger 0 10
      s3 <- so .: "technical_analysis" >>= requireExactInteger 0 10
      s4 <- so .: "environment"        >>= requireExactInteger 0 10
      s5 <- so .: "empirical"          >>= requireExactInteger 0 10
      s6 <- so .: "code_block"         >>= requireExactInteger 0 10
      s7 <- so .: "measurement"        >>= requireExactInteger 0 10
      pure $ Map.fromList
        [ (SigReproduction, s1)
        , (SigExpectedActual, s2)
        , (SigTechnicalAnalysis, s3)
        , (SigEnvironment, s4)
        , (SigEmpirical, s5)
        , (SigCodeBlock, s6)
        , (SigMeasurement, s7)
        ]) sVal
    pure (ImpactConfig rs os rfd mbc ms mtc excl sigs)

data RuntimeLimits = RuntimeLimits
  { rtStateMaxAgeDays  :: !Int
  , rtRetainMaxAgeHrs  :: !Integer
  , rtMaxLiveFileBytes :: !Int
  , rtMaxStateBytes    :: !Int
  } deriving (Eq, Show)

instance FromJSON RuntimeLimits where
  parseJSON = withObject "RuntimeLimits" $ \o -> do
    checkClosedKeys
      ["state_max_age_days", "retain_max_age_hours", "max_live_file_bytes", "max_state_bytes"]
      o
    smad <- o .: "state_max_age_days"   >>= requireExactInt 1 30
    rmah <- o .: "retain_max_age_hours" >>= requireExactInteger 1 168
    mlfb <- o .: "max_live_file_bytes"  >>= requireExactInt 4096 16777216
    msb  <- o .: "max_state_bytes"      >>= requireExactInt 1024 4194304
    pure (RuntimeLimits smad rmah mlfb msb)

data ProjectSpec = ProjectSpec
  { prId               :: !Integer
  , prName             :: !Text
  , prFamily           :: !Integer
  , prDisplayName      :: !Text
  , prDescription      :: !Text
  , prLanguage         :: !Text
  , prCategory         :: !Text
  , prFocus            :: !Bool
  , prFeatured         :: !Bool
  , prMarketplaceXmlId :: !(Maybe Text)
  , prMarketplaceId    :: !(Maybe Integer)
  , prSupportRepos     :: ![Text]
  } deriving (Eq, Show)

instance FromJSON ProjectSpec where
  parseJSON = withObject "ProjectSpec" $ \o -> do
    checkClosedKeys
      [ "id", "name", "family", "display_name", "description", "language"
      , "category", "focus", "featured", "marketplace_xml_id"
      , "marketplace_id", "support_repos"
      ]
      o
    pid   <- o .: "id"           >>= requireExactInteger 1 999999999999
    name  <- o .: "name"         >>= requireNonEmptyText
    fam   <- o .: "family"       >>= requireExactInteger 1 999999999999
    dname <- o .: "display_name" >>= requireNonEmptyText
    desc  <- o .: "description"  >>= requireNonEmptyText
    lang  <- o .: "language"     >>= requireNonEmptyText
    cat   <- o .: "category"     >>= requireNonEmptyText
    foc   <- o .: "focus"
    feat  <- o .: "featured"
    mXml  <- o .:? "marketplace_xml_id"
    mId   <- o .:? "marketplace_id"
    supp  <- o .:? "support_repos"
    pure (ProjectSpec pid name fam dname desc lang cat foc feat mXml mId (maybe [] id supp))

data Policy = Policy
  { polOwner        :: !Text
  , polSite         :: !SitePolicy
  , polFocus        :: !FocusConfig
  , polPortfolio    :: !PortfolioConfig
  , polPublications :: !PublicationsConfig
  , polImpact       :: !ImpactConfig
  , polRuntime      :: !RuntimeLimits
  , polProjects     :: ![ProjectSpec]
  } deriving (Eq, Show)

instance FromJSON Policy where
  parseJSON = withObject "Policy" $ \o -> do
    checkClosedKeys
      ["owner", "site", "focus", "portfolio", "publications", "impact", "runtime", "projects"]
      o
    owner <- o .: "owner" >>= requireNonEmptyText
    site  <- o .: "site"
    focus <- o .: "focus"
    port  <- o .: "portfolio"
    pubs  <- o .: "publications"
    imp   <- o .: "impact"
    rt    <- o .: "runtime"
    projs <- o .: "projects"
    unless (not (null projs)) $ fail "projects list must not be empty"
    let ids = map prId projs
    unless (Set.size (Set.fromList ids) == length ids) $
      fail "duplicate project id in policy"
    pure (Policy owner site focus port pubs imp rt projs)

decodePolicyBytes :: BS.ByteString -> Either String (Text, Policy)
decodePolicyBytes raw = do
  pol <- decodeStrictJson (256 * 1024) raw
  let digest = TE.decodeLatin1 (Base16.encode (SHA256.hash raw))
  pure (digest, pol)

loadPolicy :: FilePath -> IO (Either String (Text, Policy))
loadPolicy fp = decodePolicyBytes <$> BS.readFile fp

toProofFeaturedPolicy :: PortfolioConfig -> FeaturedPolicy
toProofFeaturedPolicy pc =
  FeaturedPolicy
    { fpSlots          = pcSlots pc
    , fpMinScore       = pcMinScore pc
    , fpDocumentedPts  = pcDocumentedPts pc
    , fpStablePts      = pcStablePts pc
    , fpAdoptionPts    = pcAdoptionPts pc
    , fpMaxBand        = pcMaxBand pc
    , fpStarThresholds = pcStarThresholds pc
    , fpDownThresholds = mpDownloadThresholds (pcMarketplace pc)
    }

toProofImpactPolicy :: ImpactConfig -> ImpactPolicy
toProofImpactPolicy ic =
  ImpactPolicy
    { ipOutcomeSlots      = impOutcomeSlots ic
    , ipReportSlots       = impReportSlots ic
    , ipMinScore          = impMinScore ic
    , ipExcludeNotPlanned = impExcludeNotPlanned ic
    }
