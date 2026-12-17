{-# LANGUAGE OverloadedStrings #-}
-- | Policy-bound observation state persistence.
-- Uses 'Policy' limits directly (zero hardcoded slot/card counts).
module Ox0.Site.Observation
  ( Observation (..)
  , readObservation
  , writeObservation
  ) where

import Control.Exception (IOException, bracketOnError, try)
import Control.Monad (unless)
import Data.Aeson (FromJSON (..), ToJSON (..), encode, object, withObject, (.:), (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time (Day, UTCTime (..), diffUTCTime)
import Ox0.Codec.StrictJson
import Ox0.Core.Rank (Challenge (..), FocusSelection (..))
import Ox0.Policy
import System.Directory (removeFile, renameFile)
import System.FilePath (takeDirectory)
import System.IO (IOMode (ReadMode), hClose, openBinaryTempFile, withBinaryFile)
import System.IO.Error (catchIOError)

data Observation = Observation
  { obsSchema       :: !Int
  , obsPolicySha256 :: !Text
  , obsObservedAt   :: !UTCTime
  , obsSelection    :: !FocusSelection
  , obsFiles        :: !(Map.Map FilePath Text)
  } deriving (Eq, Show)

instance ToJSON Challenge where
  toJSON c = object
    [ "challenger" .= chChallenger c
    , "incumbent"  .= chIncumbent c
    , "count"      .= chCount c
    ]

instance FromJSON Challenge where
  parseJSON = withObject "Challenge" $ \o -> do
    checkClosedKeys ["challenger", "incumbent", "count"] o
    Challenge
      <$> (o .: "challenger" >>= requireExactInteger)
      <*> (o .: "incumbent"  >>= requireExactInteger)
      <*> (o .: "count"      >>= requireExactInt 1 10000)

instance ToJSON Observation where
  toJSON o = object
    [ "schema"        .= obsSchema o
    , "policy_sha256" .= obsPolicySha256 o
    , "as_of"         .= obsObservedAt o
    , "files"         .= obsFiles o
    , "selection"     .= object
        [ "selected"  .= selFamilies (obsSelection o)
        , "date"      .= selObservationDay (obsSelection o)
        , "challenge" .= selChallenge (obsSelection o)
        ]
    ]

instance FromJSON Observation where
  parseJSON = withObject "Observation" $ \o -> do
    checkClosedKeys ["schema", "policy_sha256", "as_of", "files", "selection"] o
    sch   <- o .: "schema"        >>= requireExactInt 4 4
    sha   <- o .: "policy_sha256" >>= requireNonEmptyText 64
    at    <- o .: "as_of"
    files <- o .: "files"
    selO  <- o .: "selection"
    sel   <- withObject "Selection" (\so -> do
      checkClosedKeys ["selected", "date", "challenge"] so
      fams <- so .: "selected" >>= traverse requireExactInteger
      day  <- so .: "date" :: _ (Maybe Day)
      ch   <- so .: "challenge"
      pure (FocusSelection fams ch day)) selO
    pure (Observation sch sha at sel files)

-- | Read and validate an observation against the active 'Policy' limits.
readObservation :: Policy -> Text -> UTCTime -> FilePath -> IO (Maybe Observation)
readObservation pol expectedDigest now path = do
  let rt = polRuntime pol
      fp = polFocus pol
  eObs <- try $ withBinaryFile path ReadMode $ \h -> do
    raw <- BS.hGet h (rtMaxStateBytes rt + 1)
    pure (decodeStrictBounded (rtMaxStateBytes rt) 16 raw)
  pure $ case eObs :: Either IOException (Either String Observation) of
    Right (Right obs)
      | obsPolicySha256 obs == expectedDigest
      , obsObservedAt obs <= now
      , diffUTCTime now (obsObservedAt obs) <= fromIntegral (rtStateMaxAgeDays rt) * 86400
      , let chosen = selFamilies (obsSelection obs)
      , length chosen <= focusSlots fp
      , length chosen == Set.size (Set.fromList chosen)
      , all (> 0) chosen
      -> Just obs
    _ -> Nothing

writeObservation :: Policy -> FilePath -> Observation -> IO ()
writeObservation pol path obs = do
  let bytes = LBS.toStrict (encode obs)
      limit = rtMaxStateBytes (polRuntime pol)
  unless (BS.length bytes <= limit) (ioError (userError "observation exceeds max_state_bytes"))
  bracketOnError (openBinaryTempFile (takeDirectory path) ".ox0-obs") clean $ \(tmp, h) -> do
    BS.hPut h bytes
    hClose h
    renameFile tmp path
  where
    clean (tmp, h) = do
      catchIOError (hClose h) (const (pure ()))
      catchIOError (removeFile tmp) (const (pure ()))
