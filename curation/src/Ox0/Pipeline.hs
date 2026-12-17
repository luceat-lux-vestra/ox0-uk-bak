{-# LANGUAGE OverloadedStrings #-}
-- | End-to-end dependency-injected curation, rendering, contract validation,
-- and live post-deploy verification pipeline.
module Ox0.Pipeline
  ( Receipt (..)
  , runCheckPolicy
  , runValidateSiteDir
  , runCurateAndStage
  , runVerifyLive
  ) where

import Data.Aeson (ToJSON (..), object, (.=))
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Ox0.Evidence.Collectors (collectCuratedData)
import Ox0.Evidence.Types (CollectionWarning (..), EvidenceBundle (..))
import Ox0.Net.Http (HttpRequest (..), HttpResponse (..), HttpTransport (..))
import Ox0.Policy
import Ox0.Proof.Retention (PublicationDecision (..), RunMode (..), decidePublication)
import Ox0.Site.Contract (ContractError (..), PublicArtifactSet (..), validatePublicSite)
import Ox0.Site.Render (renderPublicSite)
import Ox0.Site.Staging
  ( computeManifest
  , loadPublicArtifacts
  , publicFileNames
  , stagePublicArtifacts
  )

data Receipt = Receipt
  { rcMode         :: !Text
  , rcDeploy       :: !Bool
  , rcPolicySha256 :: !Text
  , rcWarnings     :: ![Text]
  , rcManifest     :: !(Map.Map FilePath Text)
  } deriving (Eq, Show)

instance ToJSON Receipt where
  toJSON r = object
    [ "mode"          .= rcMode r
    , "deploy"        .= rcDeploy r
    , "policy_sha256" .= rcPolicySha256 r
    , "warnings"      .= rcWarnings r
    , "manifest"      .= rcManifest r
    ]

runCheckPolicy :: FilePath -> IO (Either String Text)
runCheckPolicy policyPath = do
  ePol <- loadPolicy policyPath
  pure (fmap fst ePol)

runValidateSiteDir :: FilePath -> FilePath -> IO (Either String (Map.Map FilePath Text))
runValidateSiteDir policyPath siteDir = do
  ePol <- loadPolicy policyPath
  case ePol of
    Left err -> pure (Left err)
    Right (_, pol) -> do
      eArt <- loadPublicArtifacts siteDir
      case eArt of
        Left err -> pure (Left err)
        Right art ->
          case validatePublicSite pol art of
            Left (ContractError msg) -> pure (Left (T.unpack msg))
            Right ()                 -> pure (Right (computeManifest art))

runCurateAndStage
  :: FilePath
  -> FilePath
  -> FilePath
  -> FilePath
  -> HttpTransport
  -> Maybe BS.ByteString
  -> IO (Either String Receipt)
runCurateAndStage policyPath templatePath cssPath stageDir transport mToken = do
  ePol <- loadPolicy policyPath
  case ePol of
    Left err -> pure (Left err)
    Right (digest, pol) -> do
      tmplRaw  <- BS.readFile templatePath
      cssBytes <- BS.readFile cssPath
      case TE.decodeUtf8' tmplRaw of
        Left err -> pure (Left ("invalid UTF-8 in template: " <> show err))
        Right tmplTxt -> do
          bundle <- collectCuratedData pol transport mToken
          case renderPublicSite pol tmplTxt cssBytes (ebSiteData bundle) of
            Left err -> pure (Left err)
            Right art ->
              case validatePublicSite pol art of
                Left (ContractError msg) ->
                  pure (Left ("rendered site failed contract check: " <> T.unpack msg))
                Right () -> do
                  eMan <- stagePublicArtifacts stageDir art
                  case eMan of
                    Left err -> pure (Left err)
                    Right manifest -> do
                      let mode = if null (ebWarnings bundle) then ModeFresh else ModeDegraded
                          dec  = decidePublication mode False
                      pure $ Right Receipt
                        { rcMode         = if mode == ModeFresh then "fresh" else "degraded"
                        , rcDeploy       = pdDeploy dec
                        , rcPolicySha256 = digest
                        , rcWarnings     = [cwOrigin w <> ": " <> cwReason w | w <- ebWarnings bundle]
                        , rcManifest     = manifest
                        }

-- | Verify all 4 live files served at @canonical_url@ match the staged artifact bytes.
runVerifyLive :: FilePath -> FilePath -> HttpTransport -> IO (Either String ())
runVerifyLive policyPath stagedDir transport = do
  ePol <- loadPolicy policyPath
  case ePol of
    Left err -> pure (Left err)
    Right (_, pol) -> do
      eArt <- loadPublicArtifacts stagedDir
      case eArt of
        Left err -> pure (Left err)
        Right art -> do
          let base = siteCanonicalUrl (polSite pol)
              maxB = rtMaxLiveFileBytes (polRuntime pol)
              expected =
                [ ("index.html",  base,                    pasIndexHtml art)
                , ("styles.css",  base <> "styles.css",    pasStylesCss art)
                , ("robots.txt",  base <> "robots.txt",    pasRobotsTxt art)
                , ("sitemap.xml", base <> "sitemap.xml",   pasSitemapXml art)
                ]
          go maxB expected
  where
    go _ [] = pure (Right ())
    go maxB ((name, url, wantBytes):rest) = do
      res <- runHttpRequest transport (HttpRequest url [] maxB (15 * 1000 * 1000))
      case res of
        Left err -> pure (Left ("live fetch failed for " <> name <> ": " <> err))
        Right resp | hresStatus resp /= 200 ->
          pure (Left ("live HTTP " <> show (hresStatus resp) <> " for " <> name))
        Right resp | hresBody resp /= wantBytes ->
          pure (Left ("live byte mismatch for " <> name <> " (" <> show (length publicFileNames) <> "-file contract)"))
        Right _ -> go maxB rest
