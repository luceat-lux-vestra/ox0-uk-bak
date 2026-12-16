{-# LANGUAGE ForeignFunctionInterface #-}
-- Small ownership wrapper for the existing policy's PCRE-compatible patterns.
module PolicyRegex (withPattern) where
#define PCRE2_CODE_UNIT_WIDTH 8
#include <pcre2.h>
import Control.Exception (bracket)
import qualified Data.ByteString as B
import Data.Text (Text)
import qualified Data.Text.Encoding as T
import Foreign (Ptr, alloca, castPtr, nullPtr)
import Foreign.C (CInt(..), CSize(..), CUInt(..))
import Data.Word (Word8)

data Code
data MatchData
data MatchContext
type Match = Text -> IO (Either String Bool)

foreign import ccall unsafe "pcre2_compile_8"
  compile :: Ptr Word8 -> CSize -> CUInt -> Ptr CInt -> Ptr CSize -> Ptr () -> IO (Ptr Code)
foreign import ccall unsafe "pcre2_code_free_8"
  freeCode :: Ptr Code -> IO ()
foreign import ccall unsafe "pcre2_match_data_create_from_pattern_8"
  openMatch :: Ptr Code -> Ptr () -> IO (Ptr MatchData)
foreign import ccall unsafe "pcre2_match_data_free_8"
  closeMatch :: Ptr MatchData -> IO ()
foreign import ccall unsafe "pcre2_match_context_create_8"
  openContext :: Ptr () -> IO (Ptr MatchContext)
foreign import ccall unsafe "pcre2_match_context_free_8"
  closeContext :: Ptr MatchContext -> IO ()
foreign import ccall unsafe "pcre2_set_match_limit_8"
  matchLimit :: Ptr MatchContext -> CUInt -> IO CInt
foreign import ccall unsafe "pcre2_set_depth_limit_8"
  depthLimit :: Ptr MatchContext -> CUInt -> IO CInt
foreign import ccall safe "pcre2_match_8"
  perform :: Ptr Code -> Ptr Word8 -> CSize -> CSize -> CUInt -> Ptr MatchData -> Ptr MatchContext -> IO CInt

withPattern :: Text -> (Match -> IO a) -> IO (Either String a)
withPattern pattern use = B.useAsCStringLen (T.encodeUtf8 pattern) $ \(str,len) ->
  if len > 4096 then pure (Left "policy pattern exceeds limit") else
    alloca $ \err -> alloca $ \off ->
      bracket (compile (castPtr str) (fromIntegral len)
        (#{const PCRE2_CASELESS} + #{const PCRE2_UCP} + #{const PCRE2_UTF}) err off nullPtr) freeCode $ \code ->
        if code == nullPtr then pure (Left "invalid policy regex") else
          bracket (openMatch code nullPtr) closeMatch $ \result ->
            bracket (openContext nullPtr) closeContext $ \context ->
              if result == nullPtr || context == nullPtr then pure (Left "regex allocation failed") else do
                a <- matchLimit context 1000000
                b <- depthLimit context 1000
                if a /= 0 || b /= 0 then pure (Left "invalid regex resource limits")
                else Right <$> use (matches code result context)

matches :: Ptr Code -> Ptr MatchData -> Ptr MatchContext -> Match
matches code result context text = B.useAsCStringLen (T.encodeUtf8 text) $ \(str,len) -> do
  n <- perform code (castPtr str) (fromIntegral len) 0 0 result context
  pure $ if n >= 0 then Right True else if n == (#{const PCRE2_ERROR_NOMATCH}) then Right False
    else Left "policy regex exceeded resource limits or failed"
