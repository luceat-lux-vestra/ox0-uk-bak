{-# LANGUAGE ForeignFunctionInterface #-}
module Ox0.FFI.Pcre2
  ( MatchFn
  , withPattern
  ) where

#define PCRE2_CODE_UNIT_WIDTH 8
#include <pcre2.h>

import Control.Exception (bracket)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import Foreign (Ptr, alloca, castPtr, nullPtr)
import Foreign.C (CInt (..), CSize (..), CUInt (..))

data Code
data MatchData
data MatchContext
type MatchFn = Text -> IO (Either String Bool)

foreign import ccall unsafe "pcre2_compile_8"
  c_compile :: Ptr Word8 -> CSize -> CUInt -> Ptr CInt -> Ptr CSize -> Ptr () -> IO (Ptr Code)
foreign import ccall unsafe "pcre2_code_free_8"
  c_freeCode :: Ptr Code -> IO ()
foreign import ccall unsafe "pcre2_match_data_create_from_pattern_8"
  c_openMatch :: Ptr Code -> Ptr () -> IO (Ptr MatchData)
foreign import ccall unsafe "pcre2_match_data_free_8"
  c_closeMatch :: Ptr MatchData -> IO ()
foreign import ccall unsafe "pcre2_match_context_create_8"
  c_openCtx :: Ptr () -> IO (Ptr MatchContext)
foreign import ccall unsafe "pcre2_match_context_free_8"
  c_closeCtx :: Ptr MatchContext -> IO ()
foreign import ccall unsafe "pcre2_set_match_limit_8"
  c_matchLimit :: Ptr MatchContext -> CUInt -> IO CInt
foreign import ccall unsafe "pcre2_set_depth_limit_8"
  c_depthLimit :: Ptr MatchContext -> CUInt -> IO CInt
foreign import ccall safe "pcre2_match_8"
  c_match :: Ptr Code -> Ptr Word8 -> CSize -> CSize -> CUInt -> Ptr MatchData -> Ptr MatchContext -> IO CInt

withPattern :: Text -> (MatchFn -> IO a) -> IO (Either String a)
withPattern pat use = BS.useAsCStringLen (TE.encodeUtf8 pat) $ \(str, len) ->
  if len > 4096
    then pure (Left "policy regex exceeds 4096-byte limit")
    else alloca $ \err -> alloca $ \off ->
      bracket
        (c_compile (castPtr str) (fromIntegral len)
          (#{const PCRE2_CASELESS} + #{const PCRE2_UCP} + #{const PCRE2_UTF})
          err off nullPtr)
        c_freeCode $ \code ->
          if code == nullPtr
            then pure (Left "invalid policy regex")
            else bracket (c_openMatch code nullPtr) c_closeMatch $ \md ->
              bracket (c_openCtx nullPtr) c_closeCtx $ \ctx ->
                if md == nullPtr || ctx == nullPtr
                  then pure (Left "PCRE2 allocation failed")
                  else do
                    a <- c_matchLimit ctx 1000000
                    b <- c_depthLimit ctx 1000
                    if a /= 0 || b /= 0
                      then pure (Left "failed to set PCRE2 resource limits")
                      else Right <$> use (runMatch code md ctx)

runMatch :: Ptr Code -> Ptr MatchData -> Ptr MatchContext -> MatchFn
runMatch code md ctx text = BS.useAsCStringLen (TE.encodeUtf8 text) $ \(str, len) -> do
  n <- c_match code (castPtr str) (fromIntegral len) 0 0 md ctx
  pure $
    if n >= 0 then Right True
    else if n == #{const PCRE2_ERROR_NOMATCH} then Right False
    else Left "policy regex exceeded resource limits"
