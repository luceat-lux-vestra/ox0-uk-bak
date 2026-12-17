{-# LANGUAGE OverloadedStrings #-}
-- | Bounded, redirect-free HTTPS transport built on http-client-tls.
-- Replaces ad-hoc curl subprocesses and temporary files while enforcing
-- strict byte limits, header validation, and testability via 'HttpTransport'.
module Ox0.Net.Http
  ( MediaKind (..)
  , HttpError (..)
  , HttpRequest (..)
  , HttpResponse (..)
  , HttpTransport (..)
  , newTlsTransport
  ) where

import Control.Exception (SomeException, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.CaseInsensitive as CI
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Client
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types (Header, HeaderName, Status (statusCode))

data MediaKind = MediaHtml | MediaFeed | MediaJson | MediaCss | MediaRobots
  deriving (Eq, Show)

data HttpError
  = TransportError !String
  | NotExpectedMedia !String
  | BodyTooLarge !Int
  deriving (Eq, Show)

data HttpRequest = HttpRequest
  { reqUrl            :: !Text
  , reqMethod         :: !BS.ByteString
  , reqHeaders        :: ![Header]
  , reqBody           :: !(Maybe BS.ByteString)
  , reqMedia          :: !MediaKind
  , reqMaxBytes       :: !Int
  , reqTimeoutMicros  :: !Int
  } deriving (Eq, Show)

data HttpResponse = HttpResponse
  { respStatus  :: !Int
  , respHeaders :: ![Header]
  , respBody    :: !BS.ByteString
  } deriving (Eq, Show)

newtype HttpTransport = HttpTransport
  { runHttp :: HttpRequest -> IO (Either HttpError HttpResponse)
  }

-- | Create a TLS-only, zero-redirect transport with streaming byte caps.
newTlsTransport :: IO HttpTransport
newTlsTransport = do
  mgr <- newManager tlsManagerSettings
  pure (HttpTransport (execute mgr))

execute :: Manager -> HttpRequest -> IO (Either HttpError HttpResponse)
execute mgr req
  | not ("https://" `T.isPrefixOf` reqUrl req) =
      pure (Left (TransportError "only https:// origins are permitted"))
  | otherwise = do
      parsed <- try (parseRequest (T.unpack (reqUrl req))) :: IO (Either SomeException Request)
      case parsed of
        Left _ -> pure (Left (TransportError "invalid request URL"))
        Right baseReq -> do
          let httpReq = baseReq
                { method = reqMethod req
                , redirectCount = 0
                , responseTimeout = responseTimeoutMicro (reqTimeoutMicros req)
                , requestHeaders =
                    ("Accept-Encoding", "identity")
                      : ("User-Agent", "ox0-public-curation")
                      : reqHeaders req
                , requestBody = maybe mempty RequestBodyBS (reqBody req)
                }
          outcome <- try (withResponse httpReq mgr (readBounded req)) :: IO (Either SomeException (Either HttpError HttpResponse))
          pure (either (const (Left (TransportError "HTTPS request failed"))) id outcome)

readBounded :: HttpRequest -> Response BodyReader -> IO (Either HttpError HttpResponse)
readBounded req resp = do
  let code = statusCode (responseStatus resp)
      hdrs = responseHeaders resp
  case validateHeaders (reqMedia req) hdrs of
    Left err -> pure (Left err)
    Right () -> do
      eBytes <- drainUpTo (reqMaxBytes req) (responseBody resp)
      pure $ fmap (\b -> HttpResponse code hdrs b) eBytes

drainUpTo :: Int -> BodyReader -> IO (Either HttpError BS.ByteString)
drainUpTo limit reader = go 0 mempty
  where
    go total acc = do
      chunk <- brRead reader
      if BS.null chunk
        then pure (Right (LBS.toStrict (Builder.toLazyByteString acc)))
        else
          let nextTotal = total + BS.length chunk
          in if nextTotal > limit
               then pure (Left (BodyTooLarge limit))
               else go nextTotal (acc <> Builder.byteString chunk)

validateHeaders :: MediaKind -> [Header] -> Either HttpError ()
validateHeaders media hdrs
  | hasHeader "Content-Range" = Left (TransportError "partial response rejected")
  | media == MediaHtml && hasHeader "Refresh" = Left (TransportError "HTML refresh redirect rejected")
  | any (not . isIdentity) (vals "Content-Encoding") = Left (TransportError "unsupported content encoding")
  | otherwise = Right ()
  where
    hasHeader :: HeaderName -> Bool
    hasHeader name = any ((== name) . fst) hdrs
    vals :: HeaderName -> [BS.ByteString]
    vals name = [v | (k, v) <- hdrs, k == name]
    isIdentity v = C8.map toLowerAscii (stripSpace v) == "identity"
    stripSpace = C8.dropWhileEnd (`elem` (" \t" :: String)) . C8.dropWhile (`elem` (" \t" :: String))
    toLowerAscii c = if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c
