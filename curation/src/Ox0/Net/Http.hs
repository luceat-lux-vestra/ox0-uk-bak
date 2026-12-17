{-# LANGUAGE OverloadedStrings #-}
-- | Pure-Haskell bounded HTTPS client built on @http-client-tls@.
--
-- Security guarantees:
--   * Only @https://@ URLs permitted.
--   * Redirects disabled at protocol level (@redirectCount = 0@).
--   * Streaming chunked read aborts immediately at @maxBytes + 1@.
--   * Rejects @Refresh@, @Content-Range@, and non-identity @Content-Encoding@ headers.
--   * Secrets (e.g. @GITHUB_TOKEN@) remain strictly in-memory request headers.
module Ox0.Net.Http
  ( HttpRequest (..)
  , HttpResponse (..)
  , HttpTransport (..)
  , liveHttpsTransport
  ) where

import Control.Exception (SomeException, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import qualified Data.CaseInsensitive as CI
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Client
  ( BodyReader
  , Manager
  , Request (..)
  , Response
  , brRead
  , parseRequest
  , responseBody
  , responseHeaders
  , responseStatus
  , responseTimeoutMicro
  , withResponse
  )
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types.Status (statusCode)

data HttpRequest = HttpRequest
  { hreqUrl          :: !Text
  , hreqHeaders      :: ![(ByteString, ByteString)]
  , hreqMaxBytes     :: !Int
  , hreqTimeoutMicro :: !Int
  } deriving (Eq, Show)

data HttpResponse = HttpResponse
  { hresStatus  :: !Int
  , hresHeaders :: ![(ByteString, ByteString)]
  , hresBody    :: !ByteString
  } deriving (Eq, Show)

newtype HttpTransport = HttpTransport
  { runHttpRequest :: HttpRequest -> IO (Either String HttpResponse)
  }

liveHttpsTransport :: IO HttpTransport
liveHttpsTransport = do
  mgr <- newTlsManager
  pure (HttpTransport (performRequest mgr))

performRequest :: Manager -> HttpRequest -> IO (Either String HttpResponse)
performRequest mgr hreq
  | not ("https://" `T.isPrefixOf` hreqUrl hreq) =
      pure (Left ("refused non-HTTPS URL: " <> T.unpack (hreqUrl hreq)))
  | otherwise = do
      res <- try (execute mgr hreq) :: IO (Either SomeException (Either String HttpResponse))
      case res of
        Left ex -> pure (Left ("HTTPS transport error: " <> show ex))
        Right r -> pure r

execute :: Manager -> HttpRequest -> IO (Either String HttpResponse)
execute mgr hreq = do
  baseReq <- parseRequest (T.unpack (hreqUrl hreq))
  let req = baseReq
        { redirectCount   = 0
        , responseTimeout = responseTimeoutMicro (hreqTimeoutMicro hreq)
        , requestHeaders  =
            [ ("User-Agent", "ox0-curation/2.0")
            , ("Accept-Encoding", "identity")
            ]
              <> [(CI.mk k, v) | (k, v) <- hreqHeaders hreq]
        }
  withResponse req mgr $ \resp ->
    case validateResponseHeaders resp of
      Left err -> pure (Left err)
      Right hdrs -> do
        eBody <- readBoundedBody (hreqMaxBytes hreq) (responseBody resp)
        case eBody of
          Left err   -> pure (Left err)
          Right body ->
            pure $ Right HttpResponse
              { hresStatus  = statusCode (responseStatus resp)
              , hresHeaders = hdrs
              , hresBody    = body
              }

validateResponseHeaders :: Response BodyReader -> Either String [(ByteString, ByteString)]
validateResponseHeaders resp = do
  let hdrs = [(CI.foldedCase k, v) | (k, v) <- responseHeaders resp]
  case lookup "refresh" hdrs of
    Just _  -> Left "rejected HTTP Refresh header"
    Nothing -> pure ()
  case lookup "content-range" hdrs of
    Just _  -> Left "rejected partial Content-Range response"
    Nothing -> pure ()
  case lookup "content-encoding" hdrs of
    Just enc | T.toLower (T.strip (TE.decodeLatin1 enc)) /= "identity" ->
      Left ("rejected non-identity Content-Encoding: " <> show enc)
    _ -> pure ()
  pure hdrs

readBoundedBody :: Int -> BodyReader -> IO (Either String ByteString)
readBoundedBody maxBytes reader = go 0 mempty
  where
    go total acc = do
      chunk <- brRead reader
      if BS.null chunk
        then pure (Right (BL.toStrict (BB.toLazyByteString acc)))
        else do
          let nextTotal = total + BS.length chunk
          if nextTotal > maxBytes
            then pure (Left ("response body exceeded byte cap of " <> show maxBytes))
            else go nextTotal (acc <> BB.byteString chunk)
