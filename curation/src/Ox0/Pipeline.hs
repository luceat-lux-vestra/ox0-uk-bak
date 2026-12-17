{-# LANGUAGE OverloadedStrings #-}
-- | Dependency-injected pipeline orchestration entrypoint.
module Ox0.Pipeline
  ( PipelineEnv (..)
  , Receipt (..)
  , runCheckPolicy
  ) where

import Data.Aeson (ToJSON (..), object, (.=))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Ox0.Core.Rank (Mode (..))
import Ox0.FFI.Pcre2 (withPattern)
import Ox0.Net.Http (HttpTransport)
import Ox0.Policy

data PipelineEnv = PipelineEnv
  { envPolicyDigest :: !Text
  , envPolicy       :: !Policy
  , envTransport    :: !HttpTransport
  }

data Receipt = Receipt
  { rcMode               :: !Mode
  , rcPolicyDigest       :: !Text
  , rcUnavailableOrigins :: ![Text]
  , rcManifest           :: !(Map.Map FilePath Text)
  } deriving (Eq, Show)

instance ToJSON Receipt where
  toJSON r = object
    [ "mode"                .= show (rcMode r)
    , "policy_sha256"       .= rcPolicyDigest r
    , "unavailable_origins" .= rcUnavailableOrigins r
    , "manifest"            .= rcManifest r
    ]

-- | Compile-check every regex in 'Policy' upfront so policy defects fail before
-- any network I/O is attempted.
runCheckPolicy :: Policy -> IO (Either String ())
runCheckPolicy pol = go allPatterns
  where
    cls = polClassification pol
    allPatterns =
      [ patNoiseTitle cls
      , patProofTitle cls
      , patProofNoiseTitle cls
      , patProductPath cls
      , patProofPath cls
      , patExcludedPath cls
      , patSupportPath cls
      ] <> map sigPattern (impSignals (polImpact pol))

    go [] = pure (Right ())
    go (p:ps) = do
      res <- withPattern p (const (pure ()))
      case res of
        Left err -> pure (Left ("invalid policy regex: " <> err))
        Right () -> go ps
