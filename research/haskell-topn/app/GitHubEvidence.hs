{-# LANGUAGE OverloadedStrings #-}
module GitHubEvidence
  ( Repo(..), Release(..), Failure(..), HttpReply(..), Client
  , publicClient, repository, stableReleases, refValid
  , Object, objectGet, querySearch, historySearch, pageObjects, asObject, number, value, flag, utc, required
  , ClosureClient, publicClosureClient, validSlug, arrayGet, bearerTextSafe
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, bracketOnError, try)
import Control.Monad (unless, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, ord)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Ratio (denominator,numerator)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Time (Day, UTCTime, addDays, diffDays, fromGregorian, defaultTimeLocale, parseTimeM, utctDay)
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Directory (getTemporaryDirectory, removeFile)
import System.Environment (lookupEnv)
import System.Exit (ExitCode(..))
import System.IO (IOMode(ReadMode), hClose, openBinaryTempFile, withBinaryFile)
import System.Process (readProcessWithExitCode)
import qualified Text.JSON as J
import WireJson (decodeWire)

data Failure = SourceFailure String | VisibilityFailure String | SearchCapacity Int deriving (Eq,Show)
data HttpReply = HttpReply Int B.ByteString deriving (Eq,Show)
type Client = Text -> [(String,String)] -> IO (Either Failure HttpReply)
type ClosureClient = Text -> Integer -> IO (Either Failure Object)
data Repo = Repo
  { repositoryId :: Integer, fullName :: Text, forked :: Bool, archived :: Bool
  , defaultBranch :: Text, starCount :: Maybe Integer } deriving (Eq,Show)
data Release = Release { releaseId :: Integer, releaseAt :: UTCTime, releaseTag :: Maybe Text }
  deriving (Eq, Show)

slugPart :: Text -> Bool
slugPart v = not (T.null v) && v `notElem` [".",".."] && T.all (\c ->
  isAsciiLower c || isAsciiUpper c || c >= '0' && c <= '9' || c `elem` ("_.-"::String)) v

validSlug :: Text -> Bool
validSlug x = case T.splitOn "/" x of
  [owner,name] -> slugPart owner && slugPart name
  _ -> False

refValid :: Text -> Bool
refValid v = not (T.null v) && not ("." `T.isSuffixOf` v) && not (any (`T.isInfixOf` v) ["..","@{"]) &&
  not (T.any (\c -> ord c <= 32 || ord c == 127 || c `elem` ("~^:?*[\\"::String)) v) &&
  all (\p -> not (T.null p || "." `T.isPrefixOf` p || ".lock" `T.isSuffixOf` p)) (T.splitOn "/" v)

-- The credential is sent on stdin and only to GitHub's API origin. This
-- client cannot follow redirects or send a GitHub mutation. Only the
-- separately bound, fixed read-only GraphQL query uses POST.
publicClient :: IO Client
publicClient = do
  token <- lookupEnv "GITHUB_TOKEN"
  pure (fetch token Nothing)

fetch :: Maybe String -> Maybe String -> Client
fetch token body path query
  | not ((body == Nothing && ("/repos/" `T.isPrefixOf` path || "/search/" `T.isPrefixOf` path)) ||
         (body /= Nothing && path == "/graphql" && null query)) ||
      T.any (\c -> ord c <= 32 || ord c >= 127 || c `elem` ("#?\\%"::String)) path ||
      any (`elem` [".",".."]) (T.splitOn "/" path) = pure (Left (SourceFailure "invalid API path"))
  | maybe False (not . bearerTextSafe) token =
      pure (Left (SourceFailure "invalid GitHub credential shape"))
  | otherwise = attempt (0 :: Int) (0 :: Int)
  where
    attempt roundNumber slept = do
      (result,delay) <- fetchOnce
      let waitFor = case delay of
            Just d | d >= 0 -> Just (max 1 d)
            _ -> case result of
              Left (SourceFailure "GitHub HTTPS request failed") -> Just (2 ^ roundNumber)
              Left (SourceFailure "GitHub HTTPS worker failed") -> Just (2 ^ roundNumber)
              _ -> Nothing
      case waitFor of
        Just seconds | roundNumber < 2 && seconds <= 90-slept ->
          threadDelay (seconds*1000000) >> attempt (roundNumber+1) (seconds+slept)
        _ -> pure result
    fetchOnce = do
      temp <- getTemporaryDirectory
      result <- try $ bracket (newTemp temp) removeFile $ \file -> bracket (newTemp temp) removeFile $ \headers -> do
        let maxSize = 16 * 1024 * 1024
            args = ["-q","--config","-","--silent","--show-error","--globoff","--proto","=https",
                    "--connect-timeout","8","--max-time","20","--max-filesize",show maxSize,
                    "--header","Accept: application/vnd.github+json","--header","X-GitHub-Api-Version: 2022-11-28",
                    "--user-agent","ox0-public-curation","--header","Accept-Encoding: identity",
                    "--dump-header",headers,"--output",file,"--write-out","%{http_code}"] <> method <>
                   ["--","https://api.github.com" <> T.unpack path]
            method = case body of
              Nothing -> ["--get"] <> concatMap (\(k,v) -> ["--data-urlencode",k <> "=" <> v]) query
              Just _ -> ["--request","POST","--header","Content-Type: application/json"]
            cfg = maybe "" (\s -> "header = \"Authorization: Bearer " <> s <> "\"\n") token <>
              maybe "" (\json -> "data = \"" <> concatMap escapeConfig json <> "\"\n") body
        (exit, status, _) <- readProcessWithExitCode "curl" args cfg
        case (exit, reads status :: [(Int,String)]) of
          (ExitSuccess,[(code,"")]) | code >= 100 && code <= 599 ->
            withBinaryFile file ReadMode $ \h -> do
              raw <- withBinaryFile headers ReadMode (`B.hGet` 131073)
              timestamp <- round <$> getPOSIXTime
              let pairs = map header (C.lines raw)
                  get key = lookup key pairs >>= decimal
                  exhausted = get "x-ratelimit-remaining" == Just 0
                  wait = case get "retry-after" of
                    Just d | code == 403 || code == 429 -> Just d
                    _ | (code == 403 || code == 429) && exhausted ->
                        fmap (\reset -> max 1 (reset - timestamp + 1)) (get "x-ratelimit-reset")
                      | code == 429 -> Just 60
                      | code `elem` [502,503,504] -> Just 2
                      | otherwise -> Nothing
              bytes <- B.hGet h (maxSize+1)
              pure $ if B.length bytes > maxSize || B.length raw > 131072
                then (Left (SourceFailure "GitHub response exceeds size limit"),Nothing)
                else if any (\(key,val) -> key == "content-range" ||
                         (key == "content-encoding" && C.map lower val /= "identity")) pairs
                  then (Left (SourceFailure "ambiguous GitHub HTTP framing"),Nothing)
                  else (Right (HttpReply code bytes),wait)
          (ExitFailure 63,_) -> pure (Left (SourceFailure "GitHub response exceeds size limit"),Nothing)
          _ -> pure (Left (SourceFailure "GitHub HTTPS request failed"),Nothing)
      pure $ either (const (Left (SourceFailure "GitHub HTTPS worker failed"),Nothing)) id
        (result :: Either IOException (Either Failure HttpReply,Maybe Int))
    lower c | c >= 'A' && c <= 'Z' = toEnum (fromEnum c+32)
            | otherwise = c
    space c = c == ' ' || c == '\t' || c == '\r'
    header raw = let (key,v)=C.break (==':') raw
                 in (C.map lower key, C.dropWhileEnd space (C.dropWhile space (C.drop 1 v)))
    decimal raw = case C.readInt raw of
      Just (n,remainder) | B.null remainder && n >= 0 -> Just n
      _ -> Nothing
    escapeConfig c | c == '\\' || c == '"' = ['\\',c]
                   | otherwise = [c]
    newTemp temp = bracketOnError (openBinaryTempFile temp "ox0-api")
      (\(p,h) -> hClose h >> removeFile p) (\(p,h) -> hClose h >> pure p)

-- Validate safe framing, not a particular GitHub token prefix or vintage.
-- RFC 6750 b64token includes '.', '-' and other non-alphanumeric characters.
bearerTextSafe :: String -> Bool
bearerTextSafe secret =
  let (payload,padding) = span (/= '=') secret
      tokenChar c = isAsciiLower c || isAsciiUpper c || (ord c < 128 && isDigit c) ||
        c `elem` ("-._~+/"::String)
  in not (null payload) && length secret <= 4096 && all tokenChar payload && all (=='=') padding

required :: Bool -> String -> Either Failure ()
required yes msg = unless yes (Left (SourceFailure msg))

data Response = ResponseObject (M.Map String J.JSValue) | ResponseList [J.JSValue]

jsonResponse :: HttpReply -> Either Failure Response
jsonResponse (HttpReply code bytes) = do
  required (code == 200) ("GitHub response status " <> show code)
  text <- either (const (Left (SourceFailure "GitHub response not UTF-8"))) Right (T.decodeUtf8' bytes)
  case decodeWire (T.unpack text) of
    J.Ok (J.JSArray x) -> pure (ResponseList x)
    J.Ok v -> ResponseObject <$> asObject v
    J.Error _ -> Left (SourceFailure "GitHub response is invalid JSON")

asObject :: J.JSValue -> Either Failure (M.Map String J.JSValue)
asObject (J.JSObject x) = do
  let pairs = J.fromJSObject x
      unique = M.fromList pairs
  required (length pairs == M.size unique) "ambiguous GitHub fields"
  pure unique
asObject _ = Left (SourceFailure "expected a GitHub JSON object")

number :: Maybe J.JSValue -> Maybe Integer
number (Just (J.JSRational decimal x)) | not decimal && denominator x == 1 = Just (numerator x)
number _ = Nothing

value :: Maybe J.JSValue -> Maybe Text
value (Just (J.JSString x)) = Just (T.pack (J.fromJSString x))
value _ = Nothing

flag :: String -> M.Map String J.JSValue -> Either Failure Bool
flag key obj = case M.lookup key obj of
  Just (J.JSBool b) -> pure b
  _ -> Left (SourceFailure ("unconfirmed GitHub flag: " <> key))

repository :: Client -> Text -> Maybe Integer -> IO (Either Failure Repo)
repository client slug expect
  | not (validSlug slug) = pure (Left (SourceFailure "invalid GitHub repository slug"))
  | otherwise = do
      raw <- client ("/repos/" <> slug) []
      pure $ do
        reply <- raw
        case reply of
          HttpReply 404 _ -> Left (VisibilityFailure "repository identity not confirmed")
          _ -> pure ()
        row <- jsonResponse reply >>= \r -> case r of
          ResponseObject x -> pure x
          _ -> Left (VisibilityFailure "repository metadata shape changed")
        ident <- maybe (Left (VisibilityFailure "missing repository ID")) pure (number (M.lookup "id" row))
        let name = value (M.lookup "full_name" row)
            vis = value (M.lookup "visibility" row)
            privacy = M.lookup "private" row
            stars = number (M.lookup "stargazers_count" row) >>= \n -> if n < 0 then Nothing else Just n
        when (ident <= 0 || maybe False (/= ident) expect || fmap T.toCaseFold name /= Just (T.toCaseFold slug))
          (Left (VisibilityFailure "repository identity mismatch"))
        when (privacy /= Just (J.JSBool False) || vis /= Just "public")
          (Left (VisibilityFailure "repository not explicitly public"))
        f <- flag "fork" row
        a <- flag "archived" row
        branch <- maybe (Left (SourceFailure "missing default branch")) pure (value (M.lookup "default_branch" row))
        required (refValid branch) "invalid default branch"
        pure (Repo ident slug f a branch stars)

stableReleases :: Client -> Repo -> IO (Either Failure [Release])
stableReleases client repo
  | not (validSlug (fullName repo)) || repositoryId repo <= 0 || forked repo || archived repo =
      pure (Left (VisibilityFailure "release source not eligible"))
  | otherwise = enumerate 1 S.empty []
  where
    path = "/repos/" <> fullName repo <> "/releases"
    enumerate :: Int -> S.Set Integer -> [Release] -> IO (Either Failure [Release])
    enumerate page seen previous
      = do
          raw <- client path [("per_page","100"),("page",show page)]
          case raw >>= jsonResponse >>= parsePage seen of
            Left err -> pure (Left err)
            Right (count,known,admitted)
              | page == 21 && count /= 0 -> pure (Left (SourceFailure "release pagination capacity exceeded"))
              | count < 100 -> do
                  again <- repository client (fullName repo) (Just (repositoryId repo))
                  pure $ do
                    current <- again
                    when (forked current || archived current || defaultBranch current /= defaultBranch repo)
                      (Left (VisibilityFailure "release source eligibility changed"))
                    pure (previous <> admitted)
              | otherwise -> enumerate (page+1) known (previous <> admitted)
    parsePage known r = case r of
      ResponseList rs -> do
        required (length rs <= 100) "release page exceeds requested size"
        triples <- traverse normalize rs
        let ids = map fst triples
            unique = S.fromList ids
        required (S.size unique == length ids && S.null (S.intersection known unique)) "duplicate release identity"
        pure (length rs,S.union known unique,[row | (_,Just row) <- triples])
      _ -> Left (SourceFailure "expected releases array")
    normalize v = do
      o <- asObject v
      i <- maybe (Left (SourceFailure "missing release identity")) pure (number (M.lookup "id" o))
      required (i > 0) "invalid release identity"
      draft <- flag "draft" o
      pre <- flag "prerelease" o
      if draft || pre then pure (i,Nothing) else do
        at <- maybe (Left (SourceFailure "invalid stable release date")) pure
          (value (M.lookup "published_at" o) >>= parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" . T.unpack)
        pure (i,Just (Release i at (value (M.lookup "tag_name" o))))

type Object = M.Map String J.JSValue

objectGet :: Client -> Text -> [(String,String)] -> IO (Either Failure Object)
objectGet client path args = do
  reply <- client path args
  pure $ reply >>= jsonResponse >>= \v -> case v of
    ResponseObject o -> Right o
    _ -> Left (SourceFailure "expected a GitHub object")

pageObjects :: Client -> Text -> Int -> Int -> IO (Either Failure [Object])
pageObjects client path maxPages expected = go 1 0 []
  where
    go page total rows | page > maxPages || expected < 0 = pure (Left (SourceFailure "GitHub list capacity exceeded"))
                       | otherwise = do
        r <- client path [("per_page","100"),("page",show page)]
        case r >>= jsonResponse >>= getPage total of
          Left e -> pure (Left e)
          Right xs
            | length xs < 100 -> if total + length xs == expected then pure (Right (concat (reverse (xs:rows))))
                                 else pure (Left (SourceFailure "incomplete GitHub list"))
            | otherwise -> go (page+1) (total+length xs) (xs:rows)
    getPage total v = case v of
      ResponseList xs -> do
        required (length xs <= 100 && length xs + total <= expected) "GitHub list total changed"
        traverse asObject xs
      _ -> Left (SourceFailure "invalid GitHub list page")

querySearch :: Client -> Text -> IO (Either Failure [Object])
querySearch client q = go (1 :: Int) Nothing 0 S.empty []
  where
    go page prior count ids rows
      | page > 20 = pure (Left (SourceFailure "GitHub search pagination cap"))
      | otherwise = do
          valuePage <- objectGet client "/search/issues" [("q",T.unpack q),("per_page","100"),("page",show page),
                      ("sort","created"),("order","asc")]
          case valuePage >>= inspect prior count ids of
            Left e -> pure (Left e)
            Right (n,distinct,xs) ->
              let accumulated = count + length xs
              in if n == accumulated then pure (Right (concat (reverse (xs:rows))))
                 else go (page+1) (Just n) accumulated distinct (xs:rows)
    inspect prior count ids o = do
      complete <- flag "incomplete_results" o
      required (not complete) "GitHub search returned incomplete results"
      rawTotal <- maybe (Left (SourceFailure "invalid GitHub search total")) pure (number (M.lookup "total_count" o))
      required (rawTotal >= 0 && rawTotal <= 100000000) "invalid GitHub search total"
      when (rawTotal > 1000) (Left (SearchCapacity (fromInteger rawTotal)))
      let total = fromInteger rawTotal
      required (maybe True (== total) prior) "GitHub search total changed"
      items <- case M.lookup "items" o of
        Just (J.JSArray xs) | length xs <= 100 -> traverse asObject xs
        _ -> Left (SourceFailure "invalid GitHub search page")
      newIds <- traverse (\item -> case number (M.lookup "id" item) of
        Just n | n > 0 -> pure n
        _ -> Left (SourceFailure "invalid GitHub search identity")) items
      let incoming = S.fromList newIds
          accumulated = count + length items
      required (S.size incoming == length items && S.null (S.intersection ids incoming)) "duplicate GitHub search identity"
      required (accumulated <= total && (accumulated == total || length items == 100)) "incomplete GitHub search page"
      pure (total,S.union ids incoming,items)

utc :: Text -> Either Failure UTCTime
utc x = maybe (Left (SourceFailure "invalid or unconfirmed UTC timestamp")) Right
  (parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" (T.unpack x))

historySearch :: Client -> Text -> UTCTime -> IO (Either Failure [Object])
historySearch client q now = do
  fuel <- pure (32 :: Int)
  found <- visit fuel Nothing Nothing
  pure $ do
    (rows,_) <- found
    ids <- traverse (\o -> case number (M.lookup "id" o) of
      Just n | n > 0 -> pure n
      _ -> Left (SourceFailure "invalid historical item")) rows
    required (S.size (S.fromList ids) == length ids) "duplicate historical item"
    pure rows
  where
    tomorrow = addDays 1 (utctDay now)
    earliest = fromGregorian 2008 1 1
    query :: Maybe Day -> Maybe Day -> Text
    query lo hi = q <> case (lo,hi) of
      (Just a,Just b) -> " created:" <> T.pack (show a) <> ".." <> T.pack (show (addDays (-1) b))
      (Just a,Nothing) -> " created:>=" <> T.pack (show a)
      (Nothing,Just b) -> " created:<" <> T.pack (show b)
      _ -> ""
    visit fuel lo hi | fuel <= 0 = pure (Left (SourceFailure "historical search query budget exceeded"))
                     | otherwise = do
      res <- querySearch client (query lo hi)
      case res of
        Right rows -> pure $ do
          when (lo /= Nothing || hi /= Nothing) $ mapM_ (checkRange lo hi) rows
          pure (rows,fuel-1)
        Left (SearchCapacity total) -> do
          let l = maybe earliest id lo
              h = maybe tomorrow id hi
              days = diffDays h l
          if days <= 1 then pure (Left (SourceFailure "historical search day exceeds capacity")) else do
            let mid = addDays (days `div` 2) l
            left <- visit (fuel-1) lo (Just mid)
            case left of
              Left e -> pure (Left e)
              Right (ls,leftFuel) -> do
                right <- visit leftFuel (Just mid) hi
                pure $ do
                  (rs,rightFuel) <- right
                  required (length ls + length rs == total) "historical search total changed"
                  pure (ls <> rs,rightFuel)
        Left e -> pure (Left e)
    checkRange lo hi row = do
      raw <- maybe (Left (SourceFailure "historical item timestamp missing")) pure (value (M.lookup "created_at" row))
      day <- utctDay <$> utc raw
      required (maybe True (<=day) lo && maybe True (>day) hi) "historical search returned out-of-range item"

publicClosureClient :: IO ClosureClient
publicClosureClient = do
  token <- lookupEnv "GITHUB_TOKEN"
  pure $ \slug issueNum ->
    case (token,T.splitOn "/" slug) of
      (Just _, [owner,name]) | validSlug slug && issueNum > 0 && issueNum <= 2147483647 -> do
        let payload = J.makeObj
              [("query",J.showJSON closureQuery),
               ("variables",J.makeObj [("owner",J.showJSON (T.unpack owner)),("name",J.showJSON (T.unpack name)),
                                      ("number",J.showJSON issueNum)])]
        raw <- fetch token (Just (J.encode payload)) "/graphql" []
        pure $ do
          reply <- raw
          response <- jsonResponse reply
          envelope <- case response of
            ResponseObject x -> pure x
            _ -> Left (SourceFailure "invalid GraphQL envelope")
          required (maybe True (== J.JSArray []) (M.lookup "errors" envelope)) "incomplete GitHub closure response"
          wrapper <- maybe (Left (SourceFailure "missing GitHub closure data")) asObject (M.lookup "data" envelope)
          case M.lookup "repository" wrapper of
            Just x@(J.JSObject _) -> asObject x
            _ -> Left (VisibilityFailure "closure repository unavailable")
      (Nothing,_) -> pure (Left (SourceFailure "public-read token required for issue closure"))
      _ -> pure (Left (SourceFailure "invalid closure identity"))
  where
    closureQuery = "query IssueClosure($owner:String!,$name:String!,$number:Int!){repository(owner:$owner,name:$name){nameWithOwner isPrivate visibility issue(number:$number){number url createdAt closedAt state stateReason timelineItems(last:1,itemTypes:[CLOSED_EVENT,REOPENED_EVENT]){nodes{__typename ... on ClosedEvent{createdAt closer{__typename ... on PullRequest{number url createdAt merged mergedAt repository{nameWithOwner isPrivate visibility} mergeCommit{oid}}}}}}}}}" :: String

arrayGet :: Client -> Text -> [(String,String)] -> IO (Either Failure [Object])
arrayGet client path args = do
  reply <- client path args
  pure $ reply >>= jsonResponse >>= \v -> case v of
    ResponseList xs -> traverse asObject xs
    _ -> Left (SourceFailure "expected a GitHub array")
