{-# LANGUAGE OverloadedStrings #-}
-- | Collected public evidence structures passed from Layer 2 collectors into
-- the LiquidHaskell-verified Layer 1 proof-core.
module Ox0.Evidence.Types
  ( FocusCard (..)
  , FeaturedCard (..)
  , PublicationCard (..)
  , ImpactCard (..)
  , CuratedSiteData (..)
  , EvidenceBundle (..)
  , CollectionWarning (..)
  ) where

import Data.Text (Text)

data FocusCard = FocusCard
  { fcardName        :: !Text
  , fcardRepoUrl     :: !Text
  , fcardLanguage    :: !Text
  , fcardCategory    :: !Text
  , fcardDescription :: !Text
  , fcardHighlight   :: !Text
  , fcardScoreMp     :: !Integer
  } deriving (Eq, Show)

data FeaturedCard = FeaturedCard
  { featName        :: !Text
  , featRepoUrl     :: !Text
  , featLanguage    :: !Text
  , featCategory    :: !Text
  , featDescription :: !Text
  , featReleaseTag  :: !(Maybe Text)
  , featScore       :: !Integer
  , featBand        :: !Integer
  , featStars       :: !Integer
  , featDownloads   :: !Integer
  } deriving (Eq, Show)

data PublicationCard = PublicationCard
  { pubSource      :: !Text
  , pubHost        :: !Text
  , pubTitle       :: !Text
  , pubUrl         :: !Text
  , pubPublishedAt :: !Text
  , pubLanguage    :: !Text
  } deriving (Eq, Show)

data ImpactCard = ImpactCard
  { impKindLabel :: !Text
  , impRepo      :: !Text
  , impTitle     :: !Text
  , impUrl       :: !Text
  , impDate      :: !Text
  , impScore     :: !Integer
  , impSignals   :: ![Text]
  } deriving (Eq, Show)

data CuratedSiteData = CuratedSiteData
  { csdGeneratedAt  :: !Text
  , csdFocus        :: ![FocusCard]
  , csdFeatured     :: ![FeaturedCard]
  , csdPublications :: ![PublicationCard]
  , csdImpact       :: ![ImpactCard]
  } deriving (Eq, Show)

data CollectionWarning = CollectionWarning
  { cwOrigin :: !Text
  , cwReason :: !Text
  } deriving (Eq, Show)

data EvidenceBundle = EvidenceBundle
  { ebSiteData :: !CuratedSiteData
  , ebWarnings :: ![CollectionWarning]
  } deriving (Eq, Show)
