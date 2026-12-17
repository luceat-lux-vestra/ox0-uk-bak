{-# LANGUAGE OverloadedStrings #-}
module ImpactSource (ImpactCard(..), ImpactPolicy(..), VerifiedFix(..), collectImpact, recheckImpactRepositories, verifiedFix, decodeImpactPolicy) where

import Control.Monad (foldM, forM_, unless, when)
import Control.Monad.Trans.Except (ExceptT(..), except, runExceptT, throwE)
import Data.Char (GeneralCategory(Format),generalCategory,isAlpha,isControl)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, addUTCTime)
import qualified Text.JSON as J
import CurationRank
import GitHubEvidence hiding (Release)
import SiteContract (allowedDisplay, allowedPublicDisplay)

data ImpactPolicy = ImpactPolicy
  { reportSlots :: Int, outcomeSlots :: Int, recentFixDays :: Integer, minBodyChars :: Int
  , minEvidence :: Integer, maxTitleChars :: Int, signals :: [(Text,Text,Integer)] } deriving (Eq,Show)
data VerifiedFix = VerifiedFix { fixUrl :: Text, fixAt :: UTCTime } deriving (Eq,Show)
data ImpactCard = ImpactCard
  { contribution :: Contribution, issueNumber :: Integer, contributionTitle :: Text
  , evidence :: [Text], fix :: Maybe VerifiedFix, impactRepositoryId :: Integer } deriving (Eq,Show)

field :: Object -> String -> Either Failure Text
field o k = maybe (Left (SourceFailure ("missing or invalid " <> k))) pure (value (M.lookup k o))

integer :: Object -> String -> Either Failure Integer
integer o k = maybe (Left (SourceFailure ("missing or invalid " <> k))) pure (number (M.lookup k o))

nested :: Object -> String -> Either Failure Object
nested o k = maybe (Left (SourceFailure ("missing object " <> k))) asObject (M.lookup k o)

recent :: ImpactPolicy -> UTCTime -> UTCTime -> Bool
recent p now stamp = stamp <= now && addUTCTime (fromInteger (recentFixDays p * 86400)) stamp >= now

urlMatches :: Text -> Text -> Text -> Bool
urlMatches slug suffix raw = case T.stripPrefix "https://github.com/" raw >>= T.stripSuffix suffix of
  Just s -> T.toCaseFold s == T.toCaseFold slug
  Nothing -> False

closureRepo :: Object -> Text -> Either Failure ()
closureRepo row slug = when (fmap T.toCaseFold (value (M.lookup "nameWithOwner" row)) /= Just (T.toCaseFold slug) ||
  M.lookup "isPrivate" row /= Just (J.JSBool False) || value (M.lookup "visibility" row) /= Just "PUBLIC")
  (Left (VisibilityFailure "closure repository visibility not confirmed"))

-- Use the provider-reported closer from the latest close/reopen event.
-- A linked issue or a Markdown claim never establishes a verified fix.
verifiedFix :: ClosureClient -> ImpactPolicy -> UTCTime -> Text -> Object -> IO (Either Failure (Maybe VerifiedFix))
verifiedFix client p now slug issue = runExceptT $
  if value (M.lookup "state" issue) /= Just "closed" || value (M.lookup "state_reason" issue) /= Just "completed"
    then pure Nothing else do
      closed <- except (field issue "closed_at" >>= utc)
      if not (recent p now closed) then pure Nothing else do
        numberHere <- except (integer issue "number")
        created <- except (field issue "created_at" >>= utc)
        bundle <- ExceptT (client slug numberHere)
        except (checkClosure numberHere created closed bundle)
  where
    checkClosure n created closed bundle = do
      closureRepo bundle slug
      tracked <- nested bundle "issue"
      got <- integer tracked "number"
      u <- field tracked "url"
      at <- field tracked "createdAt" >>= utc
      required (got == n && urlMatches slug ("/issues/" <> T.pack (show n)) u && at == created) "closure issue identity mismatch"
      state <- field tracked "state"
      reason <- field tracked "stateReason"
      stamp <- field tracked "closedAt" >>= utc
      required (state == "CLOSED" && reason == "COMPLETED" && stamp == closed) "closure changed during collection"
      eventGroup <- nested tracked "timelineItems"
      case M.lookup "nodes" eventGroup of
        Just (J.JSArray []) -> pure Nothing
        Just (J.JSArray [raw]) -> asObject raw >>= checkEvent created closed
        _ -> Left (SourceFailure "invalid closure timeline")
    checkEvent created closed event = do
      typ <- field event "__typename"
      at <- field event "createdAt" >>= utc
      required (typ == "ClosedEvent" && closed <= at) "current closure event not confirmed"
      if at > now then pure Nothing else case M.lookup "closer" event of
        Nothing -> pure Nothing
        Just J.JSNull -> pure Nothing
        Just x -> do
          closer <- asObject x
          typ' <- field closer "__typename"
          if typ' /= "PullRequest" then pure Nothing else checkPr created closed closer
    checkPr created closed pr = do
      repo <- nested pr "repository"
      name <- field repo "nameWithOwner"
      if T.toCaseFold name /= T.toCaseFold slug then pure Nothing else do
        closureRepo repo slug
        n <- integer pr "number"
        u <- field pr "url"
        merged <- flag "merged" pr
        required (n > 0 && urlMatches slug ("/pull/" <> T.pack (show n)) u) "closure PR identity mismatch"
        if not merged then required (M.lookup "mergedAt" pr == Just J.JSNull) "contradictory merge evidence" >> pure Nothing
        else do
          began <- field pr "createdAt" >>= utc
          finished <- field pr "mergedAt" >>= utc
          case M.lookup "mergeCommit" pr of
            Nothing -> pure Nothing
            Just J.JSNull -> pure Nothing
            Just raw -> do
              commit <- asObject raw
              oid <- field commit "oid"
              required (T.length oid == 40 && T.all (`elem` ("0123456789abcdef"::String)) oid) "invalid closure merge commit"
              pure (if began <= finished && created <= finished && finished <= closed && recent p now finished
                    then Just (VerifiedFix ("https://github.com/" <> slug <> "/pull/" <> T.pack (show n)) finished)
                    else Nothing)

collectImpact :: Client -> ClosureClient -> (Text -> Text -> IO (Either String Bool)) ->
  ImpactPolicy -> Text -> UTCTime -> IO (Either Failure [ImpactCard])
collectImpact client closure regex p owner now = runExceptT $ do
  unless (not (T.null owner) && validSlug (owner <> "/sample")) (throwE (SourceFailure "invalid owner"))
  issues <- ExceptT (historySearch client ("author:" <> owner <> " is:issue is:public -user:" <> owner) now)
  pulls <- ExceptT (historySearch client ("author:" <> owner <> " is:pr is:public -user:" <> owner) now)
  (_,repos,cards) <- foldM handleItem (S.empty,M.empty,[]) ([(False,i)|i<-issues] <> [(True,i)|i<-pulls])
  mapM_ verifyRecheck (M.elems repos)
  let selectedRows = impactRank (outcomeSlots p) (reportSlots p) (minEvidence p) (map contribution cards)
      indexed = M.fromList [(contributionUrl (contribution c),c)|c<-cards]
  traverse (\c -> maybe (throwE (SourceFailure "selected card missing evidence")) pure
    (M.lookup (contributionUrl c) indexed)) selectedRows
  where
    login o = T.toCaseFold <$> (nested o "user" >>= (`field` "login"))
    labelText raw =
      let clean = T.unwords (T.words raw)
      in if T.length clean <= maxTitleChars p && allowedDisplay clean && T.any isAlpha clean &&
         not (T.any (\c -> isControl c || generalCategory c == Format || c `elem` ("<>"::String)) clean) &&
         not (any (`T.isInfixOf` T.toCaseFold clean) ["npm.ox0.uk","stats.ox0.uk","syncthing.ox0.uk"])
         then Just clean else Nothing
    metric o = case value (M.lookup "body" o) of
      Just body | T.length body >= minBodyChars p -> do
        hits <- traverse (\(k,pat,points) -> do
          result <- ExceptT (fmap (either (Left . SourceFailure) Right) (regex pat body))
          pure [(k,points)|result]) (signals p)
        let accepted = concat hits
        pure (sum (map snd accepted),map fst accepted)
      _ -> pure (0,[])
    verifyRecheck old = do
      final <- ExceptT (repository client (fullName old) (Just (repositoryId old)))
      when (forked final /= forked old || archived final /= archived old)
        (throwE (VisibilityFailure "upstream eligibility changed"))
    handleItem acc@(seen,repos,cards) (isPr,item) = do
      rawUrl <- except (field item "repository_url")
      slug <- maybe (throwE (SourceFailure "invalid external source host")) pure (T.stripPrefix "https://api.github.com/repos/" rawUrl)
      except (required (validSlug slug) "invalid external repository")
      if not (allowedPublicDisplay slug) || T.toCaseFold (T.takeWhile (/='/') slug) == T.toCaseFold owner then pure acc else do
        n <- except (integer item "number")
        let key = (T.toCaseFold slug,n)
        except (required (n > 0 && key `S.notMember` seen) "duplicate or invalid external thread")
        let found = S.insert key seen
        who <- except (login item)
        except (required (who == T.toCaseFold owner) "external search author mismatch")
        (score,_) <- metric item
        status <- except (field item "state")
        closureRecent <- case status of
          "open" -> pure False
          "closed" -> recent p now <$> except (field item "closed_at" >>= utc)
          _ -> throwE (SourceFailure "invalid external search state")
        -- Search can expose a recent update before it reflects the new state
        -- or closed_at. Use it only to admit detail reads, never as an outcome.
        let recentlyUpdated = case value (M.lookup "updated_at" item) of
              Just raw -> either (const False) (recent p now) (utc raw)
              Nothing -> False
        if score < minEvidence p && not closureRecent && not recentlyUpdated && not (isPr && status == "open") then pure (found,repos,cards) else do
          repo <- maybe (ExceptT (repository client slug Nothing)) pure (M.lookup (T.toCaseFold slug) repos)
          let cache = M.insert (T.toCaseFold slug) repo repos
          if forked repo || archived repo then pure (found,cache,cards) else do
            card <- loadCard (repositoryId repo) slug n isPr
            pure (found,cache,maybe cards (:cards) card)
    loadCard repoId slug n isPr = do
      let path = "/repos/" <> slug <> (if isPr then "/pulls/" else "/issues/") <> T.pack (show n)
          suffix = (if isPr then "/pull/" else "/issues/") <> T.pack (show n)
          url = "https://github.com/" <> slug <> suffix
      row <- ExceptT (objectGet client path [])
      identifier <- except (integer row "number")
      actor <- except (login row)
      raw <- except (field row "html_url")
      state <- except (field row "state")
      except (required (identifier == n && actor == T.toCaseFold owner && urlMatches slug suffix raw &&
        state `elem` ["open","closed"]) "external contribution identity or state mismatch")
      stamp <- except (field row "created_at" >>= utc)
      title <- except (field row "title")
      if stamp > now then pure Nothing else case labelText title of
        Nothing -> pure Nothing
        Just validTitle -> do
          (score,why) <- metric row
          let card kind outcome evidenceFix = ImpactCard (Contribution kind slug url score stamp outcome) n validTitle why evidenceFix repoId
          if isPr then do
            accepted <- except (flag "merged" row)
            if not accepted
              then except (required (M.lookup "merged_at" row == Just J.JSNull) "contradictory external merge evidence") >> pure Nothing
              else do
                date <- except (field row "merged_at" >>= utc)
                except (required (state=="closed") "contradictory external merge state")
                pure (if stamp <= date && recent p now date then Just (card MergedPr (Just date) Nothing) else Nothing)
          else do
            result <- ExceptT (verifiedFix closure p now slug row)
            pure $ case result of
              Just r -> Just (card UpstreamFix (Just (fixAt r)) (Just r))
              Nothing | score >= minEvidence p -> Just (card Report Nothing Nothing)
              _ -> Nothing

recheckImpactRepositories :: Client -> [ImpactCard] -> IO (Either Failure ())
recheckImpactRepositories client cards = runExceptT $ forM_ identities $ \(slug,ident) -> do
  repo <- ExceptT (repository client slug (Just ident))
  when (forked repo || archived repo) (throwE (VisibilityFailure "selected Notable repository no longer eligible"))
  where
    identities = S.toList (S.fromList [(contributionRepo (contribution card),impactRepositoryId card) | card <- cards])

decodeImpactPolicy :: J.JSValue -> Either Failure (Text,ImpactPolicy)
decodeImpactPolicy v = do
  o <- asObject v
  owner <- field o "owner"
  cfg <- nested o "advanced" >>= (`nested` "impact")
  xs <- nested cfg "signals"
  rules <- traverse (\(k,r) -> do
      rule <- asObject r
      (,,) (T.pack k) <$> field rule "pattern" <*> integer rule "points") (M.toAscList xs)
  policy <- ImpactPolicy <$> count cfg "report_slots" <*> count cfg "outcome_slots" <*> integer cfg "recent_fix_days"
    <*> count cfg "min_body_chars" <*> integer cfg "min_score" <*> count cfg "max_title_chars" <*> pure rules
  required (reportSlots policy + outcomeSlots policy <= notableCardLimit) "invalid Notable card slots"
  required (recentFixDays policy >= 0) "invalid Notable recency window"
  required (maxTitleChars policy <= captionLimit) "invalid Notable title limit"
  pure (owner,policy)
  where
    count o k = do n <- integer o k; required (n > 0 && n < 100000) "invalid impact limit"; pure (fromInteger n)
