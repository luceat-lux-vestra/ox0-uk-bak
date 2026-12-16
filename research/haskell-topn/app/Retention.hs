module Retention (retentionDecision, rebuildRetained) where

import Control.Exception (IOException, try)

import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import Data.Time (UTCTime, diffUTCTime)
import Observation
import PublicArtifact

-- Retention is never a publish operation. A previous snapshot is usable only
-- after its exact bytes have been independently demonstrated on the canonical
-- site, its cards separately revalidated, and the bytes demonstrated again.
-- Source failure alone grants no permission to trust stale state.
retentionDecision :: IO UTCTime -> IO Bool -> Bool -> Bool ->
  (Render -> IO (M.Map FilePath Text)) ->
  (M.Map FilePath Text -> IO Bool) ->
  (Render -> IO Bool) ->
  Observation -> IO Bool
retentionDecision clock withinDeadline visibilityProblem sourcesDegraded rebuild live revalidate old
  | visibilityProblem || not sourcesDegraded = pure False
  | otherwise = case previousCards old of
      Nothing -> pure False
      Just snapshot
        | not (S.null (unavailable snapshot)) || not (null (partialPublications snapshot)) || not (validateManifest (managedFiles old)) -> pure False
        | otherwise -> do
            fresh <- current
            if not fresh then pure False else do
              reconstructed <- rebuild snapshot
              if reconstructed /= managedFiles old then pure False else do
                matches <- live reconstructed
                if not matches then pure False else do
                  audited <- revalidate snapshot
                  if not audited then pure False else do
                    confirmed <- live reconstructed
                    if not confirmed then pure False else current
  where
    current = do
      beforeDeadline <- withinDeadline
      now <- clock
      let age = diffUTCTime now (observedAt old)
      pure (beforeDeadline && age >= 0 && age <= 48*3600)

-- Invalid or superseded cached render input only disqualifies retention.
-- Compute the current degraded artifact independently of this cache.
rebuildRetained :: FilePath -> Text -> Render -> IO (M.Map FilePath Text)
rebuildRetained root template snapshot = case render template snapshot of
  Left _ -> pure M.empty
  Right html -> do
    result <- try (renderedManifest root html) :: IO (Either IOException (M.Map FilePath Text))
    pure (either (const M.empty) id result)
