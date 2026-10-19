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
--
-- Uses only public SourceToJar/PruneStage APIs and DriverBinding.shaProvider.
-- Provider observation retains the existing assembler's out.jar and filtered
-- pruned.jar before owned cleanup, for INDEPENDENT Python parity and copied-JAR
-- runtime checks outside this helper. A receipt digest is not that parity proof.
-- JarPrune exposes rendered text, so the negative leg checks its typed outer
-- constructor and exact public stage prefix/token, not a hidden inner value.
module Main (main) where

import Control.Monad (unless)
import qualified Data.ByteString as BS
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf)
import DriverBinding (bindSchemaFile, shaProvider)
import GHC.Clock (getMonotonicTime)
import InstalledResources
  ( DiscoveredResources (..), InstalledLayout (..), JavaBinding (..)
  , discoverInstalledResources )
import Pipeline (defaultMaxJstgBytes)
import ProcAdapter (ProcOutcome (..))
import PruneStage (PruneTools (..), PrunedStage (..))
import SourceToJar
  ( JarFailure (..), JarRequest (..), JarSuccess (..)
  , runSourceToJarPrunedAnnounced )
import SupervisedCapture (CaptureCaps (..), CapturedOutcome (..))
import System.Directory
  ( canonicalizePath, copyFile, createDirectory, doesDirectoryExist, doesFileExist
  , getFileSize, listDirectory )
import System.Environment (getArgs)
import System.FilePath ((</>), isAbsolute, splitSearchPath, takeDirectory, takeFileName)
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
  java <- case discoveredJava resources of
    RecordedJava path -> return path
    AmbientJava path -> return path
    SearchPathJava -> ioError (userError "actual Java executable must be caller-bound")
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
  writeFile (owned </> "caller-bindings.txt") (show (tools, home, supervisor, sha, fixture) ++ "\n")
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
            copyFile path (owned </> (label ++ "-filtered.jar"))
            if refuse then return (Left injected) else digest path
          else digest path
      request provider' = JarRequest
        { jrHome = Just home, jrDigestProvider = Just provider'
        , jrSchema = schema, jrMaxJstgBytes = defaultMaxJstgBytes
        , jrSupervisor = supervisor, jrTimeoutSecs = 120, jrCpuSecs = 60
        , jrCaps = CaptureCaps 1048576 4194304 1048576 4194304
        , jrSource = source, jrOutput = output, jrOpt = "-O1", jrPrune = True, jrFrontendChecks = [], jrSaveMainJstg = Nothing }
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
  assert "actual attestation and Java filter succeeded"
    (coProc (psAttestOutcome pruned) == ProcOk && coProc (psPruneOutcome pruned) == ProcOk)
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
      (("prune staged digest refused: " ++ injected) `isPrefixOf` reason)
    _ -> ioError (userError ("expected JarPrune staged-digest refusal: " ++ show refused))
  after <- BS.readFile output
  afterHash <- digest output >>= require
  assert "failed rebuild preserves final bytes and SHA" (after == previous && afterHash == finalHash)
  clean
  putStrLn "PASS actual pruned publication + staged-digest failed rebuild; Python parity/copied runtime remain REQUIRED"
