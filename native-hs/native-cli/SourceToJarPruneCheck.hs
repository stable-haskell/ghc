-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | TEST ONLY, SOURCE-ONLY/UNRUN: two real pruned SourceToJar calls.
-- Args: INSTALL_HOME C_SUPERVISOR SHA256SUM PRUNE_CLASSPATH SOURCE_HS
-- FRESH_OWNED_DIR. Classpath entries and paths must be absolute/caller-bound.
-- PRUNE_CLASSPATH is the existing platform-separated PruneTools classpath. The outer
-- runner must bind the actual installation, Java/pruner/classpath/tool/source
-- bytes and enforce its existing sandbox, CPU/RSS/process/log/wall limits.
-- SOURCE_HS is a small caller-bound regular fixture, not arbitrary bulk input.
-- Pruning classes may be a separately qualified candidate; the installed
-- compiler still owns source compilation/assembly. No tools are built here.
-- INSTALL_HOME must supply its real metadata-planner executable and exact
-- metadata-planner.sha256 record; no helper override or fallback is accepted.
--
-- Uses only public SourceToJar/PruneStage APIs and DriverBinding.shaProvider.
-- Provider observation retains the existing assembler's out.jar, native export
-- and plan, and filtered pruned.jar before owned cleanup, for INDEPENDENT Python
-- parity and copied-JAR runtime checks outside this helper. A receipt digest is
-- not that parity proof. Success requires all five actual native-stage captures.
-- JarPrune exposes rendered text, so the negative leg checks its typed outer
-- constructor and exact public stage prefix/token, not a hidden inner value.
module Main (main) where

import Capture (DrainOutcome (..))
import Control.Monad (unless)
import qualified Data.ByteString as BS
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (intercalate, isPrefixOf, isSuffixOf)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import DriverBinding (bindSchemaFile, shaProvider, supervisorTerminal)
import GHC.Clock (getMonotonicTime)
import InstalledResources
  ( DiscoveredResources (..), InstalledLayout (..), JavaBinding (..)
  , PlannerResource (..), discoverInstalledResources, discoverPlannerResource )
import Jstg.Json (JVal (..), parseJson)
import Pipeline (defaultMaxJstgBytes)
import ProcAdapter (ProcOutcome (..))
import PruneStage
  ( NativePruneEvidence (..), NativePrunePhase (..), NativePruneStep (..)
  , PruneTools (..), PrunedStage (..) )
import SourceToJar
  ( JarFailure (..), JarRequest (..), JarSuccess (..)
  , runSourceToJarPrunedAnnounced )
import SupervisedCapture (CaptureCaps (..), CapturedOutcome (..))
import System.Directory
  ( canonicalizePath, copyFile, createDirectory, doesDirectoryExist, doesFileExist
  , getFileSize, listDirectory )
import System.Environment (getArgs)
import System.FilePath
  ( (</>), isAbsolute, searchPathSeparator, splitSearchPath, takeDirectory, takeFileName )
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.Timeout (timeout)

assert :: String -> Bool -> IO ()
assert label ok = unless ok (ioError (userError label))

require :: Show e => Either e a -> IO a
require = either (ioError . userError . show) return

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of
    [home, supervisor, sha, classpath, fixture, owned] -> do
      let entries = splitSearchPath classpath
      assert "all caller paths/classpath entries must be absolute"
        (not (null entries) && all isAbsolute ([home, supervisor, sha, fixture, owned] ++ entries))
      check home supervisor sha entries fixture owned
    _ -> ioError (userError "expected HOME SUPERVISOR SHA256SUM PRUNE_CLASSPATH SOURCE_HS FRESH_OWNED_DIR")

check :: FilePath -> FilePath -> FilePath -> [FilePath] -> FilePath -> FilePath -> IO ()
check home supervisor sha classpath fixture ownedSpelling = do
  createDirectory ownedSpelling -- Existing caller data is never reused or removed.
  owned <- canonicalizePath ownedSpelling
  resources <- discoverInstalledResources (Just home) >>= require
  writeFile (owned </> "initial-discovery-obligations.txt") (show (pendingChecks resources) ++ "\n")
  let layout = discoveredLayout resources
      digest = shaProvider supervisor sha 10 5
      schemaPath = validatorSchema layout
  javaSpelling <- case discoveredJava resources of
    RecordedJava path -> return path
    AmbientJava path -> return path
    SearchPathJava -> ioError (userError "actual Java executable must be caller-bound")
  java <- canonicalizePath javaSpelling
  planner <- discoverPlannerResource (Just digest) resources >>= require
  schema <- bindSchemaFile 1048576 schemaPath digest schemaPath >>= require
  let sourceDir = owned </> "source with spaces"
      outputDir = owned </> "output with spaces"
      source = sourceDir </> "Main.hs"
      output = outputDir </> "Pruned app.jar"
      unowned = output ++ ".stage"
      sentinel = unowned </> "user-owned.bin"
      sentinelBytes = BS.pack [0,117,115,101,114,255,10]
      tools = PruneTools java classpath
      injected = "SourceToJarPruneCheck: deliberate staged-digest refusal"
  mapM_ createDirectory [sourceDir, outputDir, unowned]
  BS.writeFile sentinel sentinelBytes
  fixtureBytes <- BS.readFile fixture
  copyFile fixture source
  writeFile (owned </> "caller-bindings.txt") (show (tools, planner, home, supervisor, sha, fixture) ++ "\n")
  phaseLines <- newIORef ([] :: [String])
  seen <- newIORef ([] :: [FilePath])
  let announce line = modifyIORef' phaseLines (line :) >> putStrLn line
      provider label refuse path = do
        modifyIORef' seen (path :)
        if takeFileName path == "pruned.jar"
          then do
            let stage = takeDirectory path
            assert "observed actual nonempty staged filter output" . (> 0) =<< getFileSize path
            assert "filter stage is output-adjacent and exclusively owned"
              (takeDirectory stage == outputDir && stage /= unowned)
            -- Existing reference assembly spelling, also exposed in jsAssembleArgv.
            copyFile (stage </> "out.jar") (owned </> (label ++ "-assembled.jar"))
            copyFile (stage </> "metadata-export.json") (owned </> (label ++ "-export.json"))
            copyFile (stage </> "metadata-plan.json") (owned </> (label ++ "-plan.json"))
            copyFile path (owned </> (label ++ "-filtered.jar"))
            if refuse then return (Left injected) else digest path
          else digest path
      request provider' = JarRequest
        { jrHome = Just home, jrDigestProvider = Just provider'
        , jrSchema = schema, jrMaxJstgBytes = defaultMaxJstgBytes
        , jrSupervisor = supervisor, jrTimeoutSecs = 120, jrCpuSecs = 60
        , jrCaps = CaptureCaps 1048576 4194304 1048576 4194304
        , jrSource = source, jrSourceDisplay = source, jrDriverCwd = takeDirectory source, jrOutput = output, jrOpt = "-O1", jrPrune = True, jrFrontendChecks = [], jrSaveMainJstg = Nothing, jrCompileOnly = False, jrExtraSources = [], jrFrontendArgs = [], jrOutputDir = Nothing, jrHidir = Nothing, jrOdir = Nothing, jrHiedir = Nothing, jrOutputExplicit = False }
      clean = do
        entries <- listDirectory outputDir
        assert "no owned stage or atomic temporary survives"
          (length entries == 2 && all (`elem` entries) [takeFileName output, takeFileName unowned])
        actual <- BS.readFile sentinel
        assert "unowned stage bytes preserved" (actual == sentinelBytes)
        sentinelEntries <- listDirectory unowned
        assert "unowned stage entries preserved" (sentinelEntries == ["user-owned.bin"])
        actualSource <- BS.readFile source
        actualFixture <- BS.readFile fixture
        assert "source and original fixture preserved" (actualSource == fixtureBytes && actualFixture == fixtureBytes)
      run label refuse = do
        writeIORef phaseLines []
        writeIORef seen []
        start <- getMonotonicTime
        result <- timeout (300 * 1000000)
          (runSourceToJarPrunedAnnounced announce tools 135 (request (provider label refuse)))
        outcome <- maybe (ioError (userError (label ++ ": exceeded 300 seconds"))) return result
        end <- getMonotonicTime
        linesSeen <- reverse <$> readIORef phaseLines
        pathsSeen <- reverse <$> readIORef seen
        writeFile (owned </> (label ++ "-outcome.txt")) (show outcome ++ "\n")
        writeFile (owned </> (label ++ "-observations.txt"))
          (show (linesSeen, pathsSeen, end - start) ++ "\n")
        assert "exact two frozen phase announcements"
          (linesSeen == ["Compiling Main.hs", "Linking Pruned app.jar"])
        assert "provider reached one actual filtered stage"
          (length (filter ((== "pruned.jar") . takeFileName) pathsSeen) == 1)
        return outcome
  assert "fresh final output absent" . not =<< doesFileExist output
  successful <- run "success" False >>= require
  let (receipt, pruned) = successful
  size <- getFileSize output
  assert "published receipt sizes and output" (jsOutput receipt == output && jsBytes receipt == size && size > 0 && jsJstgBytes receipt > 0)
  exportHash <- digest (owned </> "success-export.json") >>= require
  planHash <- digest (owned </> "success-plan.json") >>= require
  assert "installed native planner, transport digests and all five actual stages"
    (nativeReceiptMatches tools planner exportHash planHash pruned)
  finalHash <- digest output >>= require
  originalHash <- digest (owned </> "success-assembled.jar") >>= require
  filteredHash <- digest (owned </> "success-filtered.jar") >>= require
  assert "receipt binds retained original and final filtered bytes"
    (originalHash == psOriginalSha256 pruned && finalHash == psPrunedSha256 pruned && finalHash == filteredHash)
  assert "public receipt stage removed" . not =<< doesDirectoryExist (takeDirectory (psStagedJar pruned))
  writeFile (owned </> "published-sha256.txt") (finalHash ++ "\n")
  copyFile output (owned </> "published-pruned.jar")
  previous <- BS.readFile output
  clean
  refused <- run "refused-rebuild" True
  case refused of
    Left (JarPrune reason) -> assert "correct public staged-digest refusal"
      (("native prune refused: " ++ injected ++ "\n") `isPrefixOf` reason)
    _ -> ioError (userError ("expected JarPrune staged-digest refusal: " ++ show refused))
  after <- BS.readFile output
  afterHash <- digest output >>= require
  assert "failed rebuild preserves final bytes and SHA" (after == previous && afterHash == finalHash)
  clean
  plannerAfter <- discoverPlannerResource (Just digest) resources >>= require
  assert "installed planner executable and SHA record preserved" (plannerAfter == planner)
  putStrLn "PASS actual native-planner pruned publication + staged-digest failed rebuild; Python parity/copied runtime remain REQUIRED"

nativeReceiptMatches :: PruneTools -> PlannerResource -> String -> String -> PrunedStage -> Bool
nativeReceiptMatches tools planner exportHash planHash pruned = case psNativeEvidence pruned of
  Nothing -> False -- The old two-call Java route cannot satisfy this check.
  Just evidence ->
    npePlanner evidence == Just (plannerExecutable planner, plannerExpectedSha256 planner)
      && npeExport evidence == Just (exportedPath, exportHash)
      && npePlan evidence == Just (planPath, planHash)
      && case npeSteps evidence of
        [original, exported, planned, applied, validated] ->
          let steps = [original, exported, planned, applied, validated]
          in map npsPhase steps ==
               [NativeOriginalValidation, NativeExport, NativePlanning, NativeApply, NativeStagedValidation]
            && map npsArgv steps == expectedArgvs
            && all wrapped steps
            && all (completeCapture . npsOutcome) steps
            && all ((== Just BS.empty) . stdoutBytes . npsOutcome) [exported, planned, applied]
            && validatedAs originalPath (psOriginalSha256 pruned) original
            && validatedAs (psStagedJar pruned) (psPrunedSha256 pruned) validated
            && psValidateArgv pruned == npsArgv original
            && psValidateActualArgv pruned == npsActualArgv original
            && Just (psAttestOutcome pruned) == npsOutcome original
            && psPruneArgv pruned == npsArgv applied
            && psPruneActualArgv pruned == npsActualArgv applied
            && Just (psPruneOutcome pruned) == npsOutcome applied
        _ -> False
  where
    stage = takeDirectory (psStagedJar pruned)
    originalPath = stage </> "out.jar"
    exportedPath = stage </> "metadata-export.json"
    planPath = stage </> "metadata-plan.json"
    java args = ptJava tools :
      ["-Xmx1g", "-XX:ActiveProcessorCount=4", "-Djava.io.tmpdir=" ++ stage,
       "-cp", intercalate [searchPathSeparator] (ptClasspath tools)] ++ args
    expectedArgvs =
      [ java ["ghcjvm.rts.PrePruneValidate", "--jar", originalPath]
      , java ["ghcjvm.compiler.prune.MetadataArchive", "export", "--program", originalPath,
          "--validated-sha256", psOriginalSha256 pruned, "--out", exportedPath]
      , [plannerExecutable planner, "+RTS", "-M384m", "-N1", "-RTS",
          "--export", exportedPath, "--out", planPath]
      , java ["ghcjvm.compiler.prune.MetadataArchive", "apply", "--program", originalPath,
          "--validated-sha256", psOriginalSha256 pruned, "--plan", planPath,
          "--out", psStagedJar pruned]
      , java ["ghcjvm.rts.PrePruneValidate", "--jar", psStagedJar pruned]
      ]
    wrapped step = case npsActualArgv step of
      Just actual -> take 2 actual == ["/usr/bin/env", "-i"]
        && "/usr/bin/sandbox-exec" `elem` actual && npsArgv step `isSuffixOf` actual
      Nothing -> False

completeCapture :: Maybe CapturedOutcome -> Bool
completeCapture Nothing = False
completeCapture (Just captured) = coProc captured == ProcOk
  && all drained [coStdout captured, coStderr captured]
  && case coStderr captured of
    Right bytes -> BS.pack (doKept bytes) == Encoding.encodeUtf8 (Text.pack supervisorTerminal)
    Left _ -> False
  where
    drained (Right bytes) = doEOF bytes && not (doCapped bytes) && not (doHitDrainBound bytes)
    drained (Left _) = False

stdoutBytes :: Maybe CapturedOutcome -> Maybe BS.ByteString
stdoutBytes Nothing = Nothing
stdoutBytes (Just captured) = case coStdout captured of
  Right bytes -> Just (BS.pack (doKept bytes))
  Left _ -> Nothing

validatedAs :: FilePath -> String -> NativePruneStep -> Bool
validatedAs target expected step = case stdoutBytes (npsOutcome step) of
  Nothing -> False
  Just bytes -> case Encoding.decodeUtf8' bytes of
    Left _ -> False
    Right text -> case parseJson (Text.unpack text) of
      Right (JObj fields) ->
        [value | ("validated", value) <- fields] == [JBool True]
          && [value | ("jar", value) <- fields] == [JStr target]
          && [value | ("sha256", value) <- fields] == [JStr expected]
      _ -> False
