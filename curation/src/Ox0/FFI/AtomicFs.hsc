{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}
-- | Atomic no-replace directory commit using native OS header constants.
module Ox0.FFI.AtomicFs
  ( commitNoReplace
  ) where

#if defined(linux_HOST_OS)
#define _GNU_SOURCE
#include <fcntl.h>
#include <stdio.h>
import Foreign.C (CInt (..), CString, CUInt (..), throwErrnoIfMinus1_)
import System.Posix.ByteString.FilePath (withFilePath)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

foreign import ccall unsafe "renameat2"
  c_renameat2 :: CInt -> CString -> CInt -> CString -> CUInt -> IO CInt

commitNoReplace :: FilePath -> FilePath -> IO ()
commitNoReplace from to =
  withFilePath (TE.encodeUtf8 (T.pack from)) $ \a ->
    withFilePath (TE.encodeUtf8 (T.pack to)) $ \b ->
      throwErrnoIfMinus1_ "commitNoReplace(renameat2)" $
        c_renameat2 (#{const AT_FDCWD}) a (#{const AT_FDCWD}) b (#{const RENAME_NOREPLACE})

#elif defined(darwin_HOST_OS)
#include <stdio.h>
import Foreign.C (CInt (..), CString, CUInt (..), throwErrnoIfMinus1_)
import System.Posix.ByteString.FilePath (withFilePath)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

foreign import ccall unsafe "renamex_np"
  c_renamex_np :: CString -> CString -> CUInt -> IO CInt

commitNoReplace :: FilePath -> FilePath -> IO ()
commitNoReplace from to =
  withFilePath (TE.encodeUtf8 (T.pack from)) $ \a ->
    withFilePath (TE.encodeUtf8 (T.pack to)) $ \b ->
      throwErrnoIfMinus1_ "commitNoReplace(renamex_np)" $
        c_renamex_np a b (#{const RENAME_EXCL})

#else
commitNoReplace :: FilePath -> FilePath -> IO ()
commitNoReplace _ _ = ioError (userError "atomic no-replace commit unavailable on this OS")
#endif
