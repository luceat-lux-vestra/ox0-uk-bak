{-# LANGUAGE OverloadedStrings #-}
module FocusSource
  ( Project(..), Role(..), Rules(..), Snapshot(..), classify, collectFocus
  , decodeFocusPolicy
  ) where

import Control.Monad (forM, forM_, unless)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT(..), except, runExceptT, throwE)
import qualified Data.ByteString as B
import Data.Maybe (catMaybes, isNothing)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Ratio (denominator)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Time (UTCTime, addUTCTime, utctDay)
import qualified Text.JSON as J
import CurationRank
import GitHubEvidence hiding (Release)

data Role = ProductRole | SupportRole deriving (Eq,Show)
data Project = Project { projectId :: Integer, projectFamily :: Family, projectSlug :: Text, projectRole :: Role } deriving (Eq,Show)
data Rules m = Rules { noiseTitle, proofTitle, proofNoise, productPath, proofPath, excludePath, supportPath :: Text -> m Bool }
data Snapshot = Snapshot { eligible :: S.Set Family, observed :: [Event], observations :: [(Integer,Repo)], skippedOversized :: Int } deriving (Eq,Show)
type R = ExceptT Failure IO

classify :: Monad m => Rules m -> Role -> Text -> [Text] -> m (Maybe Kind)
classify rules role title paths = do
  noise <- noiseTitle rules title
  if noise then pure Nothing else do
    useful <- filterM' (fmap not . excludePath rules) paths
    tests <- filterM' (proofPath rules) useful
    productChange <- if role /= ProductRole then pure False else
      or <$> traverse (productPath rules) (filter (`notElem` tests) useful)
    if productChange then pure (Just Merged) else do
      supportChange <- if role /= SupportRole then pure False else or <$> traverse (supportPath rules) useful
      titleProof <- proofTitle rules title
      titleNoise <- proofNoise rules title
      pure (if (not (null tests) || supportChange) && titleProof && not titleNoise then Just Proof else Nothing)
  where
    filterM' f xs = do
      flags <- mapM f xs
      pure [x | (x, True) <- zip xs flags]

data SearchMode = MergedResult | OpenResult deriving (Eq,Show)

need :: Bool -> String -> R ()
need yes reason = except (required yes reason)

fieldText :: Object -> String -> Either Failure Text
fieldText row key = maybe (Left (SourceFailure ("missing or invalid " <> key))) pure (value (M.lookup key row))

fieldNumber :: Object -> String -> Either Failure Integer
fieldNumber row key = maybe (Left (SourceFailure ("missing or invalid " <> key))) pure (number (M.lookup key row))

fieldObject :: Object -> String -> Either Failure Object
fieldObject row key = maybe (Left (SourceFailure ("missing object " <> key))) asObject (M.lookup key row)

fieldUtc :: Object -> String -> Either Failure UTCTime
fieldUtc row key = fieldText row key >>= utc

-- Capture exactly the revision, identity and classification fields read by
-- the decision. Unrelated commentary does not invalidate the observation.
prRevision :: Object -> Either Failure ([(Text,Text)],(Integer,Integer,Integer),Text,[Maybe J.JSValue])
prRevision row = do
  sides <- traverse revision ["head","base"]
  (p,n,r) <- prIdentity row
  login <- prAuthor row
  let fields = ["state","merged","draft","created_at","merged_at","title","changed_files"]
  pure (sides,(p,n,r),login,map (`M.lookup` row) fields)
  where
    revision key = do
      ref <- fieldObject row key
      sha <- fieldText ref "sha"
      name <- fieldText ref "ref"
      required (T.length sha == 40 && T.all (`elem` ("0123456789abcdef"::String)) sha && refValid name)
        "invalid PR revision"
      pure (sha,name)

prIdentity :: Object -> Either Failure (Integer,Integer,Integer)
prIdentity row = do
  rid <- fieldNumber row "id"
  n <- fieldNumber row "number"
  base <- fieldObject row "base" >>= (`fieldObject` "repo")
  repositoryKey <- fieldNumber base "id"
  required (all (>0) [rid,n,repositoryKey]) "PR identity mismatch"
  pure (rid,n,repositoryKey)

prAuthor :: Object -> Either Failure Text
prAuthor x = T.toCaseFold <$> (fieldObject x "user" >>= (`fieldText` "login"))

-- A family is identified by its renderable product repository; support repos
-- may contribute to that family, but cannot stand in for the product.
productAnchored :: Project -> Bool
productAnchored p = projectRole p /= ProductRole || projectId p == projectFamily p

collectFocus :: Client -> Rules R -> Text -> FocusPolicy -> [Project] -> UTCTime -> IO (Either Failure Snapshot)
collectFocus client rules owner policy projects now = runExceptT $ do
  need (not (T.null owner) && S.size (S.fromList (map projectId projects)) == length projects) "invalid focus catalogue"
  need (all productAnchored projects) "Focus product must anchor its own repository family"
  initial <- forM projects (\p -> do x <- meta p; pure (p,x))
  let families = S.fromList [projectId p | (p,x)<-initial, projectRole p == ProductRole, usable x]
  entries <- fmap concat $ forM initial $ \(p,x) ->
    if not (usable x) || projectFamily p `S.notMember` families then pure []
    else recheckOnError p x (eventsFor p x)
  forM_ initial $ \(p,before) -> verifySame p before
  pure (Snapshot families (catMaybes entries) [(projectId p,r) | (p,r)<-initial] (length (filter isNothing entries)))
  where
    usable r = not (forked r || archived r)
    meta p = ExceptT (repository client (owner <> "/" <> projectSlug p) (Just (projectId p)))
    verifySame p before = do
      after <- meta p
      unless ((forked before,archived before,defaultBranch before) ==
              (forked after,archived after,defaultBranch after))
        (throwE (VisibilityFailure "repository eligibility changed during Focus collection"))
    recheckOnError p before action = do
      observation <- liftIO (runExceptT action)
      case observation of
        Right x -> pure x
        Left e@(VisibilityFailure _) -> throwE e
        Left e -> verifySame p before >> throwE e
    start = addUTCTime (negate (fromIntegral (lookbackDays policy) * 86400)) now
    eventsFor project repo = do
      let context = "repo:" <> fullName repo <> " is:pr is:public author:" <> owner <> " "
          day = T.pack (show (utctDay start))
      merged <- ExceptT (querySearch client (context <> "is:merged merged:>=" <> day))
      opened <- ExceptT (querySearch client (context <> "is:open created:>=" <> day))
      let inputs = [(MergedResult,i) | i<-merged] <> [(OpenResult,i) | i<-opened]
      numbers <- except (traverse (\(_,o) -> fieldNumber o "number") inputs)
      need (all (>0) numbers && S.size (S.fromList numbers) == length numbers) "duplicate or invalid PR candidate"
      prEvents <- concat <$> traverse (\((mode,item),num) -> prEvent project repo mode item num) (zip inputs numbers)
      releases <- if projectRole project /= ProductRole then pure [] else ExceptT (stableReleases client repo)
      releaseEvents <- forM (filter (inWindow . releaseAt) releases) $ \row -> do
        tag <- maybe (throwE (SourceFailure "missing release tag")) pure (releaseTag row)
        need (refValid tag) "invalid release tag"
        pure (Event (projectId project) (projectFamily project) Releases (releaseId row) Release
                 (releaseAt row) ("https://github.com/" <> fullName repo <> "/releases/tag/" <> urlComponent tag))
      pure (prEvents <> map Just releaseEvents)
    inWindow t = start <= t && t <= now
    prEvent project repo mode item n = do
      let slug = fullName repo
          pr = "/repos/" <> slug <> "/pulls/" <> T.pack (show n)
      need (M.member "pull_request" item &&
        fmap T.toCaseFold (value (M.lookup "repository_url" item)) ==
          Just (T.toCaseFold ("https://api.github.com/repos/" <> slug))) "search candidate repository mismatch"
      row <- ExceptT (objectGet client pr [])
      (id1,n1,r1) <- except (prIdentity row)
      who <- except (prAuthor row)
      need (id1 > 0 && n1 == n && r1 == projectId project && who == T.toCaseFold owner) "PR identity mismatch"
      merged <- except (flag "merged" row)
      status <- except (fieldText row "state")
      created <- except (fieldUtc row "created_at")
      (stamp,draft) <- case mode of
        MergedResult -> do
          finished <- except (fieldUtc row "merged_at")
          need (merged && status == "closed" && created <= finished) "PR state changed"
          pure (finished,False)
        OpenResult -> do
          need (not merged && status == "open" && M.lookup "merged_at" row == Just J.JSNull) "PR state changed"
          isDraft <- except (flag "draft" row)
          pure (created,isDraft)
      base <- except (fieldObject row "base" >>= (`fieldText` "ref"))
      need (refValid base) "invalid PR base ref"
      if not (inWindow stamp) || base /= defaultBranch repo || draft then pure [] else do
        title <- except (fieldText row "title")
        noise <- noiseTitle rules title
        if noise then pure [] else do
          count <- except (fieldNumber row "changed_files")
          -- The comparison file set is available only on its first page,
          -- capped at 300. The mutable PR-files endpoint is not evidence.
          need (count >= 0) "invalid PR comparison file count"
          if count > 300 then pure [Nothing] else do
            before <- except (prRevision row)
            (headSha,baseSha) <- case before of
              ([(headRevision,_),(baseRevision,_)],_,_,_) -> pure (headRevision,baseRevision)
              _ -> throwE (SourceFailure "missing PR comparison revision")
            comparison <- ExceptT (objectGet client ("/repos/" <> slug <> "/compare/" <> baseSha <> "..." <> headSha)
                            [("per_page","1")])
            compareBase <- except (fieldObject comparison "base_commit" >>= (`fieldText` "sha"))
            need (compareBase == baseSha) "unexpected comparison base"
            files <- case M.lookup "files" comparison of
              Just (J.JSArray xs) | toInteger (length xs) == count -> except (traverse asObject xs)
              _ -> throwE (SourceFailure "incomplete PR revision comparison")
            after <- ExceptT (objectGet client pr []) >>= except . prRevision
            need (before == after) "PR revision changed during file collection"
            paths <- except (traverse (`fieldText` "filename") files)
            need (all (not . T.null) paths && S.size (S.fromList paths) == length paths) "invalid PR file list"
            kind <- classify rules (projectRole project) title paths
            pure [Just (Event (projectId project) (projectFamily project) Pr n
              (if mode == OpenResult then Open else k) stamp ("https://github.com/" <> slug <> "/pull/" <> T.pack (show n))) | Just k <- [kind]]

urlComponent :: Text -> Text
urlComponent = T.pack . concatMap encode . B.unpack . T.encodeUtf8
  where
    encode w | w >= 65 && w <= 90 || w >= 97 && w <= 122 || w >= 48 && w <= 57 || w `elem` [45,46,95,126] = [toEnum (fromIntegral w)]
             | otherwise = ['%', digit (w `div` 16), digit (w `mod` 16)]
    digit n = toEnum (fromIntegral n + if n < 10 then 48 else 55)

-- Parse the existing policy's subset, including the reviewed regexes rather
-- than recreating its heuristics as hard-coded Haskell strings.
decodeFocusPolicy :: J.JSValue -> Either Failure (Text,FocusPolicy,[Project],M.Map String Text)
decodeFocusPolicy input = do
  o <- asObject input
  schema <- fieldNumber o "schema"
  required (schema==1) "unsupported policy schema"
  owner <- fieldText o "owner"
  required (validSlug (owner <> "/sample")) "invalid Focus owner"
  fo <- fieldObject o "focus"
  weights <- fieldObject fo "weights"
  weighted <- traverse (\(key,k) -> (,) k <$> scalar weights key) [("merged",Merged),("open",Open),("proof",Proof),("release",Release)]
  f <- FocusPolicy <$> int fo "slots" <*> int fo "lookback_days" <*> scalar fo "half_life_days"
    <*> int fo "recent_days" <*> int fo "minimum_completed" <*> scalar fo "daily_cap"
    <*> scalar fo "active_day_weight" <*> int fo "open_limit" <*> pure (M.fromList weighted)
    <*> scalar fo "switch_margin" <*> int fo "confirm_days"
  required (focusSlots f > 0 && focusSlots f <= focusCardLimit) "invalid Focus card slots"
  either (Left . SourceFailure) pure (validateFocus f)
  entries <- case M.lookup "projects" o of
    Just (J.JSArray xs) | length xs <= 100 -> traverse asObject xs
    _ -> Left (SourceFailure "invalid project catalogue")
  projects <- fmap concat $ forM entries $ \e -> do
    enabled <- flag "focus" e
    if not enabled then pure [] else do
      kind <- fieldText e "role" >>= \r -> case r of
        "product" -> pure ProductRole
        "support" -> pure SupportRole
        _ -> Left (SourceFailure "unknown repository role")
      row <- Project <$> fieldNumber e "id" <*> fieldNumber e "family" <*> fieldText e "name" <*> pure kind
      required (projectId row > 0 && projectFamily row > 0) "invalid catalogue ID"
      required (validSlug (owner <> "/" <> projectSlug row)) "invalid Focus repository name"
      required (productAnchored row) "Focus product must anchor its own repository family"
      pure [row]
  required (S.size (S.fromList (map projectId projects)) == length projects) "duplicate enabled Focus project ID"
  patterns <- fieldObject o "classification"
  rules <- traverse (\k -> (,) k <$> fieldText patterns k)
    ["noise_title","proof_title","proof_noise_title","product_path","proof_path","excluded_path","support_path"]
  pure (owner,f,projects,M.fromList rules)
  where
    int o key = do
      n <- fieldNumber o key
      required (n >= 0 && n <= 100000) "invalid policy integer"
      pure (fromInteger n)
    scalar o key = case M.lookup key o of
      Just (J.JSRational _ x) | denominator x > 0 ->
        let d = fromRational x in if isNaN d || isInfinite d then Left (SourceFailure "unbounded policy number") else Right d
      _ -> Left (SourceFailure "missing policy number")
