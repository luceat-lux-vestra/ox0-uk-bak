{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Exception (IOException,bracket,try)
import Control.Monad (unless)
import qualified Data.ByteString as B
import Data.IORef (newIORef,readIORef,modifyIORef',atomicModifyIORef')
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.IO as T
import PublicArtifact
import PublicVerify (liveMatches,retryLiveUntil)
import SiteContract (publicFiles,validateAndStage)
import System.Directory (createDirectory, doesPathExist, getTemporaryDirectory, removeDirectoryRecursive,removeFile)
import System.Exit (die)
import System.FilePath ((</>))
import System.IO (hClose,openBinaryTempFile)

main :: IO ()
main = do
  temp <- getTemporaryDirectory
  bracket (do (marker,h) <- openBinaryTempFile temp "ox0-artifact"
              hClose h
              let dir = marker <> ".d"
              createDirectory dir
              removeFile marker
              pure dir) removeDirectoryRecursive $ \scratch -> do
    template <- T.readFile "../../templates/index.html"
    let card = Card "An example & its evidence" "Measured behavior" "Research" "https://r2a.ox0.uk/article?a=1&b=2" Basic
        bundle = Render [card] [card] [card] [card] S.empty []
        verify message ok = unless ok (die message)
        output = scratch </> "out"
    html <- either die pure (render template bundle)
    verify "HTML dropped curation sections or escaping" (T.count "An example &amp; its evidence" html == 4 &&
      T.count "article?a=1&amp;b=2" html == 4 && not ("<!-- CURATION:" `T.isInfixOf` html))
    verify "authored templates require the separate stylesheet artifact"
      (case render (T.replace "</head>" "<style>p { color: navy; }</style></head>" template) bundle of
        Left _ -> True; _ -> False)
    curated <- either die pure (render template (Render
          [card{presentation=FocusCounts 2 1}]
          [card{presentation=DistributionChannels ["GitHub Release","JetBrains Marketplace"]}]
          [card{presentation=ArticleDetails "Article in Korean · 2026-12-14"}]
          [card{presentation=ContributionDetails "2026-12-14" (Just "https://github.com/sample/upstream/pull/788")}]
          S.empty ["Writing"]))
    verify "focused card class, verified metadata, and partial source notice were preserved"
      (all (`T.isInfixOf` curated) ["class=\"feature-card\"","2 completed activities","1 active day","JetBrains Marketplace",
        "Article in Korean","View upstream fix","Updates temporarily unavailable: Writing."])
    verify "non-provider fix URL accepted"
      (case render template bundle{notableCards=[card{presentation=ContributionDetails "2026-12-14" (Just "https://example.invalid/fake")}]} of
        Left _ -> True; _ -> False)
    verify "template slots in inert wrapper accepted" (case render (T.replace "<!-- CURATION:LATEST -->" "<template><!-- CURATION:LATEST --></template>" template) bundle of
      Left _ -> True; _ -> False)
    let longName = "Verified upstream fix · " <> T.replicate 39 "o" <> "/" <> T.replicate 100 "r"
    verify "valid long Notable repository name prevents release"
      (case render template bundle{notableCards=[card{label=longName}]} of
        Right result -> longName `T.isInfixOf` result; _ -> False)
    let hasFailed (Left _) = True; hasFailed _ = False
    same <- try (stageRenderedChecked "../.." output html (Just M.empty) (const (pure (pure (),pure ()))))
    absentAfterMismatch <- not <$> doesPathExist output
    verify "manifest mismatch must not install output" (hasFailed (same :: Either IOException (M.Map FilePath T.Text)) && absentAfterMismatch)
    saveFailed <- try (stageRenderedChecked "../.." output html Nothing (const (pure (ioError (userError "observation commit failed"),pure ()))))
    absentAfterStateError <- not <$> doesPathExist output
    verify "observation commit failure must not strand output" (hasFailed (saveFailed :: Either IOException (M.Map FilePath T.Text)) && absentAfterStateError)
    manifest <- stageRendered "../.." output html
    verify "invalid manifest" (validateManifest manifest && M.keysSet manifest == S.fromList publicFiles)
    contract <- validateAndStage output Nothing
    verify "invalid committed public bytes" (contract == Right ())
    alternate <- either die pure (render template bundle{focusCards=[card{caption="Different valid candidate"}]})
    duplicate <- try (stageRendered "../.." output alternate)
    unchanged <- artifactManifest output
    verify "failed replacement changed previously installed files" (unchanged == manifest)
    verify "no-replace commit overwritten" (case (duplicate :: Either IOException (M.Map FilePath T.Text)) of Left _ -> True; _ -> False)
    mismatch <- liveMatches (pure 0) (\_ _ -> pure (Just (B.pack [1,2]))) 100000000 manifest
    verify "unrelated public bytes matched" (not mismatch)
    matched <- liveMatches (pure 0) (\name _ -> Just <$> B.readFile (output </> name)) 100000000 manifest
    verify "exact public bytes did not match" matched
    clock <- newIORef (0 :: Integer)
    requests <- newIORef (0 :: Int)
    let tick = 10 * 1000000000
        lateFetch name _ = do
          modifyIORef' requests (+1)
          modifyIORef' clock (+tick)
          Just <$> B.readFile (output </> name)
    late <- liveMatches (readIORef clock) lateFetch tick manifest
    total <- readIORef requests
    verify "late matching response was not rejected exactly once" (not late && total == 1)
    tiny <- liveMatches (pure 0) (\_ _ -> die "sub-millisecond request started") 999999 manifest
    verify "sub-millisecond interval accepted" (not tiny)
    clockReads <- newIORef (0 :: Int)
    let finalClock = atomicModifyIORef' clockReads (\n -> (n+1,if n <= 2*length publicFiles then 0 else tick))
    atDeadline <- retryLiveUntil finalClock (die "late match retried")
      (\name _ -> Just <$> B.readFile (output </> name)) tick manifest
    verify "retry accepted a match after its final clock reached the deadline" (not atDeadline)
    let
        runPropagation mismatchRounds deadline = do
          elapsed <- newIORef 0
          requested <- newIORef (0 :: Int)
          let sleep = modifyIORef' elapsed (+tick)
              fetch name _ = do
                modifyIORef' requested (+1)
                roundClock <- readIORef elapsed
                if roundClock < mismatchRounds * tick
                  then pure (Just (B.pack [1,2]))
                  else Just <$> B.readFile (output </> name)
          ok <- retryLiveUntil (readIORef elapsed) sleep fetch deadline manifest
          (,,) ok <$> readIORef elapsed <*> readIORef requested
    afterFiveStale <- runPropagation 5 (48*tick)
    verify "five stale responses exhausted an eight-minute deadline"
      (afterFiveStale == (True,5*tick,5+length publicFiles))
    stillStale <- runPropagation 6 (6*tick)
    verify "persistent stale reads were accepted or retried past deadline"
      (stillStale == (False,5*tick,6))
    putStrLn "PASS: native renderer, exact four files, atomic no-replace, public hash deadlines"
