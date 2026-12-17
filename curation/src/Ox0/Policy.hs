{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Single Source of Truth for config/curation.json.
-- Every field in the JSON schema is parsed into a strongly typed record and
-- validated once at startup. Unknown keys are rejected so policy cannot drift
-- silently from runtime behavior.
module Ox0.Policy
  ( Policy (..)
  , FocusPolicy (..)
  , CompareMismatchAction (..)
  , ClassificationPatterns (..)
  , ProjectSpec (..)
  , ProjectRole (..)
  , MarketplaceBinding (..)
  , PortfolioPolicy (..)
  , MarketplacePolicy (..)
  , PublicationsPolicy (..)
  , PublicationSource (..)
  , DateAuthority (..)
  , UrlAuthority (..)
  , LocaleCatalogue (..)
  , ImpactPolicy (..)
  , ImpactSignal (..)
  , RuntimeLimits (..)
  , EventKind (..)
  , loadPolicy
  , decodePolicyBytes
  ) where

import Control.Monad (unless, when)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Aeson (FromJSON (..), Value (..), withObject, withText, (.:), (.:?))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as Base16
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Ox0.Codec.StrictJson
import System.IO (IOMode (ReadMode), withBinaryFile)

data EventKind = Merged | Proof | Release | Open
  deriving (Eq, Ord, Show)

data CompareMismatchAction = FailFocus | SkipPartial
  deriving (Eq, Show)

instance FromJSON CompareMismatchAction where
  parseJSON = withText "CompareMismatchAction" $ \case
    "fail"         -> pure FailFocus
    "skip_partial" -> pure SkipPartial
    other          -> fail ("unknown on_compare_mismatch: " <> T.unpack other)

data FocusPolicy = FocusPolicy
  { focusSlots             :: !Int
  , focusLookbackDays      :: !Int
  , focusHalfLifeDays      :: !Double
  , focusRecentDays        :: !Int
  , focusCompletedMin      :: !Int
  , focusDailyCap          :: !Double
  , focusActiveDayWeight   :: !Double
  , focusOpenLimit         :: !Int
  , focusWeights           :: !(Map.Map EventKind Double)
  , focusSwitchMargin      :: !Double
  , focusConfirmDays       :: !Int
  , focusMaxCompareFiles   :: !Int
  , focusOnCompareMismatch :: !CompareMismatchAction
  } deriving (Eq, Show)

instance FromJSON FocusPolicy where
  parseJSON = withObject "FocusPolicy" $ \o -> do
    checkClosedKeys
      [ "slots", "lookback_days", "half_life_days", "recent_days"
      , "minimum_completed", "daily_cap", "active_day_weight", "open_limit"
      , "weights", "switch_margin", "confirm_days", "max_compare_files"
      , "on_compare_mismatch"
      ] o
    slots   <- o .: "slots"             >>= requireExactInt 1 10
    lb      <- o .: "lookback_days"     >>= requireExactInt 1 365
    hl      <- o .: "half_life_days"    >>= requireFiniteDouble
    rec     <- o .: "recent_days"       >>= requireExactInt 1 365
    minC    <- o .: "minimum_completed" >>= requireExactInt 1 100
    dcap    <- o .: "daily_cap"         >>= requireFiniteDouble
    adw     <- o .: "active_day_weight" >>= requireFiniteDouble
    olim    <- o .: "open_limit"        >>= requireExactInt 0 100
    margin  <- o .: "switch_margin"     >>= requireFiniteDouble
    confirm <- o .: "confirm_days"      >>= requireExactInt 1 1000
    maxCmp  <- o .: "max_compare_files" >>= requireExactInt 1 300
    onMis   <- o .: "on_compare_mismatch"
    wObj    <- o .: "weights"
    weights <- withObject "FocusWeights" parseWeights wObj
    unless (hl > 0 && dcap > 0 && adw >= 0 && margin >= 0) $
      fail "focus scoring parameters must be positive/non-negative"
    pure FocusPolicy
      { focusSlots = slots
      , focusLookbackDays = lb
      , focusHalfLifeDays = hl
      , focusRecentDays = rec
      , focusCompletedMin = minC
      , focusDailyCap = dcap
      , focusActiveDayWeight = adw
      , focusOpenLimit = olim
      , focusWeights = weights
      , focusSwitchMargin = margin
      , focusConfirmDays = confirm
      , focusMaxCompareFiles = maxCmp
      , focusOnCompareMismatch = onMis
      }
    where
      parseWeights wo = do
        checkClosedKeys ["merged", "proof", "release", "open"] wo
        m <- wo .: "merged"  >>= requireFiniteDouble
        p <- wo .: "proof"   >>= requireFiniteDouble
        r <- wo .: "release" >>= requireFiniteDouble
        o <- wo .: "open"    >>= requireFiniteDouble
        unless (all (>= 0) [m, p, r, o]) (fail "negative focus event weight")
        pure (Map.fromList [(Merged, m), (Proof, p), (Release, r), (Open, o)])

data ClassificationPatterns = ClassificationPatterns
  { patNoiseTitle      :: !Text
  , patProofTitle      :: !Text
  , patProofNoiseTitle :: !Text
  , patProductPath     :: !Text
  , patProofPath       :: !Text
  , patExcludedPath    :: !Text
  , patSupportPath     :: !Text
  } deriving (Eq, Show)

instance FromJSON ClassificationPatterns where
  parseJSON = withObject "ClassificationPatterns" $ \o -> do
    checkClosedKeys
      [ "noise_title", "proof_title", "proof_noise_title"
      , "product_path", "proof_path", "excluded_path", "support_path"
      ] o
    ClassificationPatterns
      <$> (o .: "noise_title"       >>= requireNonEmptyText 4096)
      <*> (o .: "proof_title"       >>= requireNonEmptyText 4096)
      <*> (o .: "proof_noise_title" >>= requireNonEmptyText 4096)
      <*> (o .: "product_path"      >>= requireNonEmptyText 4096)
      <*> (o .: "proof_path"        >>= requireNonEmptyText 4096)
      <*> (o .: "excluded_path"     >>= requireNonEmptyText 4096)
      <*> (o .: "support_path"      >>= requireNonEmptyText 4096)

data ProjectRole = ProductRole | SupportRole
  deriving (Eq, Show)

instance FromJSON ProjectRole where
  parseJSON = withText "ProjectRole" $ \case
    "product" -> pure ProductRole
    "support" -> pure SupportRole
    other     -> fail ("unknown project role: " <> T.unpack other)

data MarketplaceBinding = MarketplaceBinding
  { marketXmlId :: !Text
  , marketId    :: !Integer
  } deriving (Eq, Show)

data ProjectSpec = ProjectSpec
  { projId          :: !Integer
  , projName        :: !Text
  , projFamily      :: !Integer
  , projRole        :: !ProjectRole
  , projFocus       :: !Bool
  , projFeatured    :: !Bool
  , projDisplayName :: !Text
  , projDescription :: !Text
  , projMarketplace :: !(Maybe MarketplaceBinding)
  } deriving (Eq, Show)

instance FromJSON ProjectSpec where
  parseJSON = withObject "ProjectSpec" $ \o -> do
    checkClosedKeys
      [ "id", "name", "family", "role", "focus", "featured"
      , "display_name", "description", "marketplace_xml_id", "marketplace_id"
      ] o
    pid    <- o .: "id"     >>= requireExactInteger
    pname  <- o .: "name"   >>= requireNonEmptyText 100
    pfam   <- o .: "family" >>= requireExactInteger
    prole  <- o .: "role"
    pfocus <- o .: "focus"
    pfeat  <- o .: "featured"
    dname  <- o .: "display_name" >>= requireNonEmptyText 240
    desc   <- o .: "description"  >>= requireNonEmptyText 480
    mXml   <- o .:? "marketplace_xml_id"
    mId    <- o .:? "marketplace_id"
    when (pid <= 0 || pfam <= 0) (fail "project id/family must be positive")
    when (prole == ProductRole && pid /= pfam)
      (fail "product repository must anchor its own family")
    market <- case (mXml, mId) of
      (Nothing, Nothing) -> pure Nothing
      (Just xmlVal, Just idVal) -> do
        x <- requireNonEmptyText 200 xmlVal
        i <- requireExactInteger idVal
        when (i <= 0) (fail "marketplace_id must be positive")
        pure (Just (MarketplaceBinding x i))
      _ -> fail "marketplace_xml_id and marketplace_id must appear together"
    pure ProjectSpec
      { projId = pid
      , projName = pname
      , projFamily = pfam
      , projRole = prole
      , projFocus = pfocus
      , projFeatured = pfeat
      , projDisplayName = dname
      , projDescription = desc
      , projMarketplace = market
      }

data MarketplacePolicy = MarketplacePolicy
  { mpHost               :: !Text
  , mpMaxBytes           :: !Int
  , mpUpdatesPageSize    :: !Int
  , mpDownloadThresholds :: ![Integer]
  } deriving (Eq, Show)

instance FromJSON MarketplacePolicy where
  parseJSON = withObject "MarketplacePolicy" $ \o -> do
    checkClosedKeys ["host", "max_bytes", "updates_page_size", "download_thresholds"] o
    host <- o .: "host"              >>= requireNonEmptyText 253
    maxB <- o .: "max_bytes"         >>= requireExactInt 1 1048576
    page <- o .: "updates_page_size" >>= requireExactInt 1 100
    dls  <- o .: "download_thresholds" >>= traverse requireExactInteger
    unless (all (>= 0) dls) (fail "negative download threshold")
    pure (MarketplacePolicy host maxB page dls)

data PortfolioPolicy = PortfolioPolicy
  { pfMaxNameChars      :: !Int
  , pfMaxDescChars      :: !Int
  , pfSlots             :: !Int
  , pfMinScore          :: !Integer
  , pfDocumentedPts     :: !Integer
  , pfStableReleasePts  :: !Integer
  , pfAdoptionPts       :: !Integer
  , pfStarThresholds    :: ![Integer]
  , pfMaxAdoptionBand   :: !Int
  , pfMarketplace       :: !MarketplacePolicy
  } deriving (Eq, Show)

instance FromJSON PortfolioPolicy where
  parseJSON = withObject "PortfolioPolicy" $ \o -> do
    checkClosedKeys
      [ "max_name_chars", "max_description_chars", "slots", "min_score"
      , "weights", "star_thresholds", "max_adoption_band", "marketplace"
      ] o
    maxN  <- o .: "max_name_chars"        >>= requireExactInt 1 240
    maxD  <- o .: "max_description_chars" >>= requireExactInt 1 480
    slots <- o .: "slots"                 >>= requireExactInt 1 10
    minS  <- o .: "min_score"             >>= requireExactInteger
    stars <- o .: "star_thresholds"       >>= traverse requireExactInteger
    band  <- o .: "max_adoption_band"     >>= requireExactInt 1 20
    mp    <- o .: "marketplace"
    wVal  <- o .: "weights"
    (docW, relW, adW) <- withObject "PortfolioWeights" (\wo -> do
      checkClosedKeys ["documented", "stable_release", "adoption"] wo
      (,,) <$> (wo .: "documented"     >>= requireExactInteger)
           <*> (wo .: "stable_release" >>= requireExactInteger)
           <*> (wo .: "adoption"       >>= requireExactInteger)) wVal
    unless (all (>= 0) stars) (fail "negative star threshold")
    pure (PortfolioPolicy maxN maxD slots minS docW relW adW stars band mp)

data DateAuthority = FeedDate | PageOrFeedOrder
  deriving (Eq, Show)

instance FromJSON DateAuthority where
  parseJSON = withText "DateAuthority" $ \case
    "feed"               -> pure FeedDate
    "page_or_feed_order" -> pure PageOrFeedOrder
    other                -> fail ("unknown date_authority: " <> T.unpack other)

data UrlAuthority = CanonicalOnly | CanonicalOrOgSitemap
  deriving (Eq, Show)

instance FromJSON UrlAuthority where
  parseJSON = withText "UrlAuthority" $ \case
    "canonical"               -> pure CanonicalOnly
    "canonical_or_og_sitemap" -> pure CanonicalOrOgSitemap
    other                     -> fail ("unknown url_authority: " <> T.unpack other)

data LocaleCatalogue = LocaleCatalogue
  { catRepo       :: !Text
  , catId         :: !Integer
  , catDirectory  :: !Text
  , catManifest   :: !Text
  , catMaxEntries :: !Int
  } deriving (Eq, Show)

instance FromJSON LocaleCatalogue where
  parseJSON = withObject "LocaleCatalogue" $ \o -> do
    checkClosedKeys ["repo", "id", "directory", "manifest", "max_entries"] o
    repo <- o .: "repo"        >>= requireNonEmptyText 100
    cid  <- o .: "id"          >>= requireExactInteger
    dir  <- o .: "directory"   >>= requireNonEmptyText 100
    man  <- o .: "manifest"    >>= requireNonEmptyText 100
    maxE <- o .: "max_entries" >>= requireExactInt 2 1000
    when (cid <= 0) (fail "locale_catalogue.id must be positive")
    pure (LocaleCatalogue repo cid dir man maxE)

data PublicationSource = PublicationSource
  { srcName             :: !Text
  , srcHost             :: !Text
  , srcFeedPath         :: !Text
  , srcDateAuthority    :: !DateAuthority
  , srcAllowedLanguages :: ![Text]
  , srcUrlAuthority     :: !UrlAuthority
  , srcSitemapPath      :: !(Maybe Text)
  , srcLocaleCatalogue  :: !(Maybe LocaleCatalogue)
  } deriving (Eq, Show)

instance FromJSON PublicationSource where
  parseJSON = withObject "PublicationSource" $ \o -> do
    checkClosedKeys
      [ "name", "host", "path", "date_authority", "allowed_languages"
      , "url_authority", "sitemap_path", "locale_catalogue"
      ] o
    name  <- o .: "name" >>= requireNonEmptyText 64
    host  <- o .: "host" >>= requireNonEmptyText 253
    fpath <- o .: "path" >>= requireNonEmptyText 256
    dAuth <- o .: "date_authority"
    langs <- o .: "allowed_languages"
    uAuth <- o .: "url_authority"
    smap  <- o .:? "sitemap_path"
    cat   <- o .:? "locale_catalogue"
    when (null langs) (fail "allowed_languages cannot be empty")
    when (uAuth == CanonicalOrOgSitemap && smap == Nothing)
      (fail "sitemap_path required for canonical_or_og_sitemap")
    pure (PublicationSource name host fpath dAuth langs uAuth smap cat)

data PublicationsPolicy = PublicationsPolicy
  { pubMaxItems         :: !Int
  , pubMaxFeedBytes     :: !Int
  , pubMaxPageBytes     :: !Int
  , pubMaxItemsPerFeed  :: !Int
  , pubMaxOriginSeconds :: !Int
  , pubMaxTitleChars    :: !Int
  , pubMaxSitemapUrls   :: !Int
  , pubSources          :: ![PublicationSource]
  } deriving (Eq, Show)

instance FromJSON PublicationsPolicy where
  parseJSON = withObject "PublicationsPolicy" $ \o -> do
    checkClosedKeys
      [ "max_items", "max_feed_bytes", "max_page_bytes", "max_items_per_feed"
      , "max_origin_seconds", "max_title_chars", "max_sitemap_urls", "sources"
      ] o
    PublicationsPolicy
      <$> (o .: "max_items"          >>= requireExactInt 1 10)
      <*> (o .: "max_feed_bytes"     >>= requireExactInt 1024 16777216)
      <*> (o .: "max_page_bytes"     >>= requireExactInt 1024 16777216)
      <*> (o .: "max_items_per_feed" >>= requireExactInt 1 500)
      <*> (o .: "max_origin_seconds" >>= requireExactInt 5 300)
      <*> (o .: "max_title_chars"    >>= requireExactInt 16 240)
      <*> (o .: "max_sitemap_urls"   >>= requireExactInt 1 50000)
      <*> (o .: "sources")

data ImpactSignal = ImpactSignal
  { sigName    :: !Text
  , sigPattern :: !Text
  , sigPoints  :: !Integer
  } deriving (Eq, Show)

data ImpactPolicy = ImpactPolicy
  { impReportSlots              :: !Int
  , impOutcomeSlots             :: !Int
  , impRecentFixDays            :: !Integer
  , impMinBodyChars             :: !Int
  , impMinScore                 :: !Integer
  , impMaxTitleChars            :: !Int
  , impExcludeNotPlannedReports :: !Bool
  , impSignals                  :: ![ImpactSignal]
  } deriving (Eq, Show)

instance FromJSON ImpactPolicy where
  parseJSON = withObject "ImpactPolicy" $ \o -> do
    checkClosedKeys
      [ "report_slots", "outcome_slots", "recent_fix_days", "min_body_chars"
      , "min_score", "max_title_chars", "exclude_not_planned_reports", "signals"
      ] o
    rSlots <- o .: "report_slots"                >>= requireExactInt 0 10
    oSlots <- o .: "outcome_slots"               >>= requireExactInt 0 10
    fixD   <- o .: "recent_fix_days"             >>= requireExactInteger
    minB   <- o .: "min_body_chars"              >>= requireExactInt 0 100000
    minS   <- o .: "min_score"                   >>= requireExactInteger
    maxT   <- o .: "max_title_chars"             >>= requireExactInt 16 240
    exNP   <- o .: "exclude_not_planned_reports"
    sigObj <- o .: "signals"
    sigs   <- withObject "ImpactSignals" parseSignals sigObj
    when (rSlots + oSlots <= 0 || fixD < 0) (fail "invalid impact limits")
    pure (ImpactPolicy rSlots oSlots fixD minB minS maxT exNP sigs)
    where
      parseSignals so =
        traverse (\(k, v) -> withObject "Signal" (\entry -> do
          checkClosedKeys ["pattern", "points"] entry
          ImpactSignal (Key.toText k)
            <$> (entry .: "pattern" >>= requireNonEmptyText 4096)
            <*> (entry .: "points"  >>= requireExactInteger)) v)
          (KM.toList so)

data RuntimeLimits = RuntimeLimits
  { rtStateMaxAgeDays      :: !Int
  , rtRetainMaxAgeHours    :: !Int
  , rtMaxLiveFileBytes     :: !Int
  , rtMaxStateBytes        :: !Int
  , rtConfirmationDayLimit :: !Int
  } deriving (Eq, Show)

instance FromJSON RuntimeLimits where
  parseJSON = withObject "RuntimeLimits" $ \o -> do
    checkClosedKeys
      [ "state_max_age_days", "retain_max_age_hours", "max_live_file_bytes"
      , "max_state_bytes", "confirmation_day_limit"
      ] o
    RuntimeLimits
      <$> (o .: "state_max_age_days"     >>= requireExactInt 1 30)
      <*> (o .: "retain_max_age_hours"   >>= requireExactInt 1 168)
      <*> (o .: "max_live_file_bytes"    >>= requireExactInt 4096 16777216)
      <*> (o .: "max_state_bytes"        >>= requireExactInt 4096 1048576)
      <*> (o .: "confirmation_day_limit" >>= requireExactInt 1 10000)

data Policy = Policy
  { polSchema         :: !Int
  , polOwner          :: !Text
  , polFocus          :: !FocusPolicy
  , polClassification :: !ClassificationPatterns
  , polProjects       :: ![ProjectSpec]
  , polPortfolio      :: !PortfolioPolicy
  , polPublications   :: !PublicationsPolicy
  , polImpact         :: !ImpactPolicy
  , polRuntime        :: !RuntimeLimits
  } deriving (Eq, Show)

instance FromJSON Policy where
  parseJSON = withObject "Policy" $ \o -> do
    checkClosedKeys
      [ "schema", "owner", "focus", "classification", "projects"
      , "portfolio", "publications", "impact", "runtime"
      ] o
    sch  <- o .: "schema" >>= requireExactInt 2 2
    own  <- o .: "owner"  >>= requireNonEmptyText 39
    foc  <- o .: "focus"
    cls  <- o .: "classification"
    proj <- o .: "projects"
    pf   <- o .: "portfolio"
    pub  <- o .: "publications"
    imp  <- o .: "impact"
    rt   <- o .: "runtime"
    let ids = map projId proj
    unless (length ids == Set.size (Set.fromList ids)) $
      fail "duplicate project id in policy"
    when (focusConfirmDays foc > rtConfirmationDayLimit rt) $
      fail "focus.confirm_days exceeds runtime.confirmation_day_limit"
    pure (Policy sch own foc cls proj pf pub imp rt)

-- | Decode policy bytes and compute the canonical SHA-256 digest that binds
-- saved observation state to this exact policy revision.
decodePolicyBytes :: BS.ByteString -> Either String (Text, Policy)
decodePolicyBytes raw = do
  pol <- decodeStrictBounded 262144 32 raw
  let digest = TE.decodeLatin1 (Base16.encode (SHA256.hash raw))
  pure (digest, pol)

loadPolicy :: FilePath -> IO (Either String (Text, Policy))
loadPolicy path = withBinaryFile path ReadMode $ \h -> do
  raw <- BS.hGet h 262145
  if BS.length raw > 262144
    then pure (Left "policy file exceeds 256 KiB")
    else pure (decodePolicyBytes raw)
