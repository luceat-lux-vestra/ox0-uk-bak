{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}
module Ox0.FFI.Expat
  ( isStrictXml
  ) where

#include <expat.h>

import Control.Exception (bracket)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Foreign (FunPtr, Ptr, freeHaskellFunPtr, nullPtr)
import Foreign.C (CInt (..), CString)

data Parser
type OnDoctype = Ptr () -> CString -> CString -> CString -> CInt -> IO ()

foreign import ccall unsafe "XML_ParserCreate" c_create :: CString -> IO (Ptr Parser)
foreign import ccall unsafe "XML_ParserFree" c_free :: Ptr Parser -> IO ()
foreign import ccall unsafe "XML_SetParamEntityParsing" c_noParam :: Ptr Parser -> CInt -> IO CInt
foreign import ccall unsafe "XML_SetStartDoctypeDeclHandler" c_onDoctype :: Ptr Parser -> FunPtr OnDoctype -> IO ()
foreign import ccall unsafe "XML_StopParser" c_stop :: Ptr Parser -> CInt -> IO CInt
foreign import ccall safe "XML_Parse" c_parse :: Ptr Parser -> CString -> CInt -> CInt -> IO CInt
foreign import ccall "wrapper" mkHandler :: OnDoctype -> IO (FunPtr OnDoctype)

isStrictXml :: Int -> Text -> IO Bool
isStrictXml maxBytes txt = BS.useAsCStringLen (TE.encodeUtf8 txt) $ \(p, n) ->
  if n > maxBytes
    then pure False
    else BS.useAsCString (TE.encodeUtf8 "UTF-8") $ \enc ->
      bracket (c_create enc) c_free $ \parser ->
        if parser == nullPtr
          then pure False
          else do
            _ <- c_noParam parser #{const XML_PARAM_ENTITY_PARSING_NEVER}
            bracket (mkHandler (\_ _ _ _ _ -> c_stop parser #{const XML_FALSE} >> pure ())) freeHaskellFunPtr $ \fn -> do
              c_onDoctype parser fn
              status <- c_parse parser p (fromIntegral n) 1
              pure (status == #{const XML_STATUS_OK})
