{-# LANGUAGE OverloadedStrings #-}
module Main (main) where
import Control.Exception (IOException,bracket,try)
import Control.Monad (unless)
import qualified Data.Map.Strict as M
import Data.Time (UTCTime(..),addUTCTime)
import CurationRank (Selection(..),Challenge(..))
import Observation
import SiteContract (publicFiles)
import System.Directory (createDirectory,getTemporaryDirectory,removeDirectoryRecursive,removeFile)
import System.Exit (die)
import System.FilePath ((</>))
import System.IO (openBinaryTempFile,hClose)

main :: IO ()
main = do
  dir <- getTemporaryDirectory
  bracket (do (p,h) <- openBinaryTempFile dir "ox0-state-tests"
              hClose h
              let work = p<>".d"
              createDirectory work
              removeFile p
              pure work) removeDirectoryRecursive $ \root -> do
    let check message ok = unless ok (die message)
        now = read "2026-12-16 08:00:00 UTC" :: UTCTime
        path = root </> "state"
        out = root </> "artifact"
        picked = Selection [1,2] (Just (Challenge 3 2 1)) (Just (utctDay now))
        files = M.fromList [(k,"0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef")|k<-publicFiles]
        state = Observation "bound-current-policy" now picked files
    distinct <- distinctState out path
    check "sibling state unexpectedly rejected" (distinct == path)
    overlap <- try (distinctState out (out </> "state"))
    check "state path inside artifact allowed" (case (overlap :: Either IOException FilePath) of Left _ -> True; _ -> False)
    writeObservation path state
    actual <- readObservation path "bound-current-policy" now
    check "current observation or hysteresis lost" (actual == Just state)
    changed <- readObservation path "other-policy" now
    check "old policy accepted" (changed == Nothing)
    future <- readObservation path "bound-current-policy" (addUTCTime (-1) now)
    check "future observation accepted" (future == Nothing)
    old <- readObservation path "bound-current-policy" (addUTCTime (8*86400) now)
    check "expired observation accepted" (old == Nothing)
    putStrLn "PASS: native state binding, atomic update and observation-age checks"
