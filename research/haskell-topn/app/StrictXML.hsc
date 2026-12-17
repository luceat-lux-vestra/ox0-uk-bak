{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}
-- Native well-formedness check before projecting the RSS/sitemap tree.
-- Expat is not given an external entity resolver and real DTD declarations
-- stop parsing immediately.
module StrictXML (strictXml) where
#include <expat.h>
import Control.Exception (bracket)
import qualified Data.ByteString as B
import Data.Text (Text)
import qualified Data.Text.Encoding as T
import Foreign (FunPtr, Ptr, freeHaskellFunPtr, nullPtr)
import Foreign.C (CInt(..), CString)

data Parser
type OnDoctype = Ptr () -> CString -> CString -> CString -> CInt -> IO ()

foreign import ccall unsafe "XML_ParserCreate" create :: CString -> IO (Ptr Parser)
foreign import ccall unsafe "XML_ParserFree" release :: Ptr Parser -> IO ()
foreign import ccall unsafe "XML_SetParamEntityParsing" noParameters :: Ptr Parser -> CInt -> IO CInt
foreign import ccall unsafe "XML_SetStartDoctypeDeclHandler" onDoctype :: Ptr Parser -> FunPtr OnDoctype -> IO ()
foreign import ccall unsafe "XML_StopParser" stop :: Ptr Parser -> CInt -> IO CInt
foreign import ccall safe "XML_Parse" parse :: Ptr Parser -> CString -> CInt -> CInt -> IO CInt
foreign import ccall "wrapper" makeHandler :: OnDoctype -> IO (FunPtr OnDoctype)

strictXml :: Text -> IO Bool
strictXml txt = B.useAsCStringLen (T.encodeUtf8 txt) $ \(p,n) ->
  if n > 4194304 then pure False else B.useAsCString (T.encodeUtf8 "UTF-8") $ \encoding ->
    bracket (create encoding) release $ \parser ->
      if parser == nullPtr then pure False else do
        _ <- noParameters parser #{const XML_PARAM_ENTITY_PARSING_NEVER}
        bracket (makeHandler (\_ _ _ _ _ -> stop parser #{const XML_FALSE} >> pure ())) freeHaskellFunPtr $ \fn -> do
          onDoctype parser fn
          status <- parse parser p (fromIntegral n) 1
          pure (status == #{const XML_STATUS_OK})
