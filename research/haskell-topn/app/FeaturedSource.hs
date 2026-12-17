{-# LANGUAGE OverloadedStrings #-}
module FeaturedSource
  ( FeaturedProject(..), FeaturedRow(..), Market(..), Marketplace, collectFeatured, decodeFeaturedPolicy, marketplace
  ) where

import Control.Monad (forM, unless, when)
import Control.Monad.Trans.Except (ExceptT(..), except, runExceptT, throwE)
import qualified Data.Map.Strict as M
import qualified Data.ByteString as B
import qualified Data.Text.Encoding as TE
import Data.List (sortOn)
import qualified Data.Set as S
import Data.Ord (Down(..))
import Data.Char (isAsciiLower,isAsciiUpper)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import qualified Text.JSON as J
import CurationRank hiding (marketplace)
import GitHubEvidence hiding (Release)
import WireJson (decodeWire)
import SiteContract (allowedPublicDisplay)

data FeaturedProject = FeaturedProject
  { featuredId :: Integer, repositorySlug :: Text, displayName :: Text, description :: Text
  , plugin :: Maybe (Text,Integer) } deriving (Eq,Show)
data Market = Market
  { version :: Text, updateId :: Integer, published :: UTCTime, downloadsMetric :: Maybe Integer
  , evidenceUrl :: Text } deriving (Eq,Show)
data FeaturedRow = FeaturedRow
  { project :: FeaturedProject, portfolioScore :: Integer, reasons :: [Text]
  , latestRelease :: Maybe UTCTime, distribution :: Maybe Market, evidenceBranch :: Text } deriving (Eq,Show)
type Marketplace = Text -> IO (Either String Text)

get :: String -> Object -> Either Failure Text
get k obj = maybe (Left (SourceFailure ("invalid " <> k))) pure (value (M.lookup k obj))

getN :: String -> Object -> Either Failure Integer
getN k obj = maybe (Left (SourceFailure ("invalid " <> k))) pure (number (M.lookup k obj))

validPart :: Text -> Bool
validPart text = not (T.null text) && text `notElem` [".",".."] && T.all (\c ->
  isAsciiLower c || isAsciiUpper c || c >= '0' && c <= '9' || c `elem` ("._-"::String)) text

marketplace :: Marketplace -> Int -> Int -> UTCTime -> (Text,Integer) -> IO (Either Failure (Maybe Market,Maybe Integer))
marketplace client cap maxBytes now (xmlId,marketId) = runExceptT $ do
  except (required (validPart xmlId && marketId > 0 && cap >= 1 && cap <= 100 && maxBytes >= 1 && maxBytes <= 1048576) "invalid Marketplace policy")
  let metadataPath = "/api/plugins/intellij/" <> xmlId
      updatesPath = "/api/plugins/" <> T.pack (show marketId) <> "/updates?channel=&size=" <> T.pack (show cap)
      readJson path = ExceptT $ do
        r <- client path
        pure $ do
          txt <- either (Left . SourceFailure) Right r
          required (B.length (TE.encodeUtf8 txt) <= maxBytes) "Marketplace response too large"
          case decodeWire (T.unpack txt) of
            J.Ok v -> pure v
            J.Error _ -> Left (SourceFailure "invalid Marketplace JSON")
      metadata v = do
        row <- asObject v
        ident <- getN "id" row
        wireId <- get "xmlId" row
        required (ident == marketId && wireId == xmlId) "Marketplace plugin identity mismatch"
        when (M.lookup "isHidden" row /= Just (J.JSBool False) || M.lookup "isBlocked" row /= Just (J.JSBool False))
          (Left (VisibilityFailure "Marketplace plugin visibility not confirmed"))
        case M.lookup "downloads" row of
          Nothing -> pure Nothing
          Just J.JSNull -> pure Nothing
          x -> case number x of
            Just n | n >= 0 -> pure (Just n)
            _ -> Left (SourceFailure "invalid Marketplace download metric")
  _ <- readJson metadataPath >>= except . metadata
  updates <- readJson updatesPath >>= \v -> case v of
    J.JSArray rows | length rows <= cap -> except (traverse asObject rows)
    _ -> throwE (SourceFailure "invalid Marketplace updates")
  normalized <- except (traverse (classifyUpdate now) updates)
  let ids = map fst normalized
  except (required (S.size (S.fromList ids) == length ids) "duplicate Marketplace update ID")
  count <- readJson metadataPath >>= except . metadata
  let options = sortOn (Down . (\(date,i,v) -> (date,i,v))) [x | (_,Just x)<-normalized]
  pure (case options of
    (date,i,v):_ -> Just (Market v i date count ("https://plugins.jetbrains.com" <> updatesPath))
    [] -> Nothing,count)

classifyUpdate :: UTCTime -> Object -> Either Failure (Integer,Maybe (UTCTime,Integer,Text))
classifyUpdate now row = do
  ident <- getN "id" row
  channel <- get "channel" row
  approved <- flag "approve" row
  listed <- flag "listed" row
  hidden <- flag "hidden" row
  required (ident > 0) "invalid Marketplace update identity"
  if channel /= "" || not approved || not listed || hidden then pure (ident,Nothing) else do
    v <- get "version" row
    stamp <- get "cdate" row
    let asciiDigit c = c >= '0' && c <= '9'
        alnum c = isAsciiUpper c || isAsciiLower c || asciiDigit c
    required (maybe False (alnum . fst) (T.uncons v) && T.length v <= 100 &&
      T.all (\c -> alnum c || c `elem` ("_.+-"::String)) v && not ("-SNAPSHOT" `T.isSuffixOf` T.toUpper v)) "invalid stable version"
    required (T.length stamp == 13 && T.all asciiDigit stamp) "invalid Marketplace timestamp"
    let millis = T.foldl' (\n c -> n * 10 + fromIntegral (fromEnum c - fromEnum '0')) (0::Integer) stamp
        date = posixSecondsToUTCTime (fromIntegral millis / 1000)
    pure (ident,if date <= now then Just (date,ident,v) else Nothing)

collectFeatured :: Client -> Marketplace -> FeaturedPolicy -> Int -> Int -> Text -> [FeaturedProject]
               -> S.Set Family -> UTCTime -> IO (Either Failure [FeaturedRow])
collectFeatured client market cfg marketPage maxBytes owner entries focus now = runExceptT $ do
  let identities = map featuredId entries
  except (required (all (>0) identities && S.size (S.fromList identities) == length entries) "invalid featured catalogue")
  candidates <- fmap concat $ forM entries $ \p -> do
    let slug = owner <> "/" <> repositorySlug p
    repo <- ExceptT (repository client slug (Just (featuredId p)))
    if forked repo || archived repo then pure [] else do
      result <- liftRead (collectRow repo p)
      final <- ExceptT (repository client slug (Just (featuredId p)))
      ensure repo final
      (size,dates,marketData,count) <- except result
      let candidate = Product (featuredId p) (size > 0) (not (null dates)) (marketData /= Nothing)
                        (starCount final) count
      pure [(p,repo,candidate,case sortOn Down dates of x:_ -> Just x; [] -> Nothing,marketData)]
  let selectedRows = featuredRank cfg focus [c | (_,_,c,_,_)<-candidates]
      details = M.fromList [(productId c,(p,r,t,m)) | (p,r,c,t,m)<-candidates]
  forM selectedRows $ \s -> do
    (p,r,stamp,marketData) <- maybe (throwE (SourceFailure "missing selected portfolio evidence")) pure
      (M.lookup (productId (featuredProduct s)) details)
    current <- ExceptT (repository client (fullName r) (Just (repositoryId r)))
    ensure r current
    pure (FeaturedRow p (featuredScore s) (featuredReasons s) stamp marketData (defaultBranch r))
  where
    liftRead r = ExceptT (Right <$> runExceptT r) >>= \v -> case v of
      Left e@(VisibilityFailure _) -> throwE e
      _ -> pure v
    ensure old new = unless (forked old == forked new && archived old == archived new && defaultBranch old == defaultBranch new)
      (throwE (VisibilityFailure "featured repository eligibility changed"))
    collectRow repo p = do
      let path = "/repos/" <> fullName repo <> "/readme"
          args = [("ref",T.unpack (defaultBranch repo))]
      reply <- ExceptT (client path args)
      -- Not found is absence only with the surrounding identity, visibility,
      -- and default-branch recheck. Other statuses and malformed bodies fail.
      bytes <- case reply of
        HttpReply 404 _ -> pure 0
        _ -> ExceptT (objectGet (\_ _ -> pure (Right reply)) path args) >>= except . getN "size"
      except (required (bytes >= 0) "invalid README evidence")
      if bytes == 0 then pure (bytes,[],Nothing,Nothing) else do
        stable <- ExceptT (stableReleases client repo)
        (marketData,count) <- maybe (pure (Nothing,Nothing)) (ExceptT . marketplace market marketPage maxBytes now) (plugin p)
        pure (bytes,[releaseAt r|r<-stable,releaseAt r <= now],marketData,count)

decodeFeaturedPolicy :: J.JSValue -> Either Failure (Text,FeaturedPolicy,Int,Int,[FeaturedProject])
decodeFeaturedPolicy v = do
  o <- asObject v
  owner <- get "owner" o
  f <- nested o "advanced" >>= (`nested` "portfolio")
  weights <- nested f "weights"
  market <- nested f "marketplace"
  marketHost <- get "host" market
  required (marketHost == "plugins.jetbrains.com") "unsupported Marketplace host"
  settings <- FeaturedPolicy <$> bounded f "slots" <*> getN "min_score" f <*> getN "documented" weights
    <*> getN "stable_release" weights <*> getN "adoption" weights <*> bounded f "max_adoption_band"
    <*> nonnegativeList f "star_thresholds" <*> nonnegativeList market "download_thresholds"
  required (featuredSlots settings > 0 && featuredSlots settings <= featuredCardLimit) "invalid Featured card slots"
  page <- bounded market "updates_page_size"
  maxBytes <- textLimit market "max_bytes" 1048576
  nameLimit <- textLimit f "max_name_chars" captionLimit
  descriptionLimit <- textLimit f "max_description_chars" 480
  projects <- case M.lookup "projects" o of
    Just (J.JSArray xs) | length xs <= 100 -> traverse asObject xs
    _ -> Left (SourceFailure "invalid project list")
  found <- fmap concat $ forM projects $ \p -> do
    enabled <- flag "featured" p
    if not enabled then pure [] else do
      identifier <- getN "id" p
      repo <- get "name" p
      name <- get "display_name" p
      about <- get "description" p
      required (not (T.null (T.strip name)) && T.length name <= nameLimit && T.length about <= descriptionLimit &&
        all allowedPublicDisplay [name,about]) "Featured text outside public display contract"
      maybeMarket <- case (M.lookup "marketplace_xml_id" p,M.lookup "marketplace_id" p) of
        (Nothing,Nothing) -> pure Nothing
        _ -> do
          xmlId <- get "marketplace_xml_id" p
          marketId <- getN "marketplace_id" p
          required (validPart xmlId && marketId > 0) "invalid Marketplace project identity"
          pure (Just (xmlId,marketId))
      required (identifier > 0 && validPart repo) "invalid project identity"
      pure [FeaturedProject identifier repo name about maybeMarket]
  required (S.size (S.fromList (map featuredId found)) == length found) "duplicate enabled Featured project ID"
  pure (owner,settings,page,maxBytes,found)
  where
    nested o k = maybe (Left (SourceFailure "missing configuration object")) asObject (M.lookup k o)
    bounded o k = do
      n <- getN k o
      required (n >= 1 && n <= 100) "invalid configuration limit"
      pure (fromInteger n)
    textLimit :: Object -> String -> Int -> Either Failure Int
    textLimit o k maximumLength = do
      n <- getN k o
      required (n >= 1 && n <= fromIntegral maximumLength) "invalid Featured text limit"
      pure (fromInteger n)
    nonnegativeList o k = do
      xs <- case M.lookup k o of
        Just (J.JSArray xs) -> pure xs
        _ -> Left (SourceFailure "missing adoption thresholds")
      forM xs $ \x -> case number (Just x) of
        Just n | n >= 0 -> pure n
        _ -> Left (SourceFailure "invalid adoption threshold")
