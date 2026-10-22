-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Real-tool component acceptance, not a second source/archive pipeline.
-- Args (absolute, externally hash-bound): JAVA COMPILER_JAR RTS_JAR BCPROV_JAR
-- SUPERVISOR SHA256SUM ORIGINAL_NATIVE_JAR FRESH_OWNED_DIR.
--
-- The input must be an actual native-driver-produced assembled executable JAR.
-- Reuses runPruneStage and DriverBinding.shaProvider without substitution.
-- Retains raw captures, receipts and stage/pruned.jar for the unchanged Python
-- oracle and a separate copied standalone-JAR launch. No parity/runtime claim
-- follows from this check alone. Caller binds tools, input and environment,
-- provides owned TMPDIR, supervises resource limits, and cleans the owned root
-- AFTER external comparisons. This check deletes nothing, on any outcome.
--
-- Build -threaded -Wall -Werror with the existing six boot packages and -i for
-- prune-stage, proc-adapter, installed-resources, native-driver, jstg-input,
-- jstg-reader and jstg-validate. Source delivery: compilation/execution UNRUN.
module Main (main) where

import Capture (CaptureFailure (..), DrainOutcome (..))
import Control.Exception (IOException, catch)
import Control.Monad (unless)
import qualified Data.ByteString as BS
import Data.List (intercalate, isPrefixOf)
import DriverBinding (shaProvider)
import PruneStage
import SupervisedCapture (CaptureCaps (..), CapturedOutcome (..))
import System.Directory (canonicalizePath, createDirectory, listDirectory)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitWith, ExitCode (..))
import System.FilePath ((</>), isAbsolute, searchPathSeparator)
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (getFileStatus, getSymbolicLinkStatus, isRegularFile)

assert :: String -> Bool -> IO ()
assert label ok = unless ok (ioError (userError label))

-- Preserve the bounded raw prefix even on drain failure; status/cap/EOF details
-- stay in the full typed outcome receipt. Display uses the same raw bytes,
-- rather than turning Java diagnostics into decimal Word8 lists.
persistCapture :: FilePath -> String -> CapturedOutcome -> IO ()
persistCapture root name captured = do
  BS.writeFile (root </> (name ++ ".stdout.bin")) (BS.pack (kept (coStdout captured)))
  BS.writeFile (root </> (name ++ ".stderr.bin")) (BS.pack (kept (coStderr captured)))
  writeFile (root </> (name ++ ".capture.txt")) (show captured ++ "\n")
  where
    kept (Left failure) = doKept (cfPartial failure)
    kept (Right bytes) = doKept bytes

failureEvidence :: FilePath -> PruneFailure -> IO ()
failureEvidence root failure = case failure of
  PruneUsage why -> hPutStrLn stderr why
  PruneNative evidence why -> do
    hPutStrLn stderr why
    writeFile (root </> "native-prune.failure.txt") (show evidence ++ "\n")
    mapM_ (\step -> maybe (pure ()) (save (show (npsPhase step))) (npsOutcome step)) (npeSteps evidence)
  PruneAttestation _ maybeCaptured why -> do
    hPutStrLn stderr why
    maybe (pure ()) (save "validate") maybeCaptured
  PruneFilter _ validated _ maybeCaptured why -> do
    hPutStrLn stderr why
    save "validate" validated
    maybe (pure ()) (save "filter") maybeCaptured
  PruneStagedDigest _ validated _ filtered why -> do
    hPutStrLn stderr why
    save "validate" validated
    save "filter" filtered
  where
    save name captured = do
      persistCapture root name captured
      hPutStrLn stderr ("--- " ++ name ++ " stderr (raw) ---")
      BS.readFile (root </> (name ++ ".stderr.bin")) >>= BS.hPut stderr
      hPutStrLn stderr ("\n--- " ++ name ++ " stdout (raw) ---")
      BS.readFile (root </> (name ++ ".stdout.bin")) >>= BS.hPut stderr

check :: [FilePath] -> IO ()
check args@[java, compiler, rts, bcprov, supervisor, shaTool, original, owned] = do
  assert "all caller-bound arguments must be absolute and NUL-free"
    (all (\path -> isAbsolute path && '\0' `notElem` path) args)
  -- Fail before acquiring any output for a missing/non-file tool or input.
  mapM_ (\path -> getFileStatus path >>= assert ("not a regular input: " ++ path) . isRegularFile)
    [java, compiler, rts, bcprov, supervisor, shaTool, original]
  createDirectory owned -- exclusive: an existing directory is never adopted
  root <- canonicalizePath owned
  let stage = root </> "stage"
      tools = PruneTools java [compiler, rts, bcprov]
      provider = shaProvider supervisor shaTool 10 5
      digest label path = do
        observed <- provider path
        writeFile (root </> (label ++ ".digest.txt")) (show (path, observed) ++ "\n")
        either (ioError . userError) pure observed
  createDirectory stage
  source <- canonicalizePath original
  before <- digest "original-before" source
  let request = PruneRequest tools supervisor source stage 60 60 70
        (CaptureCaps 1048576 4194304 1048576 4194304) provider
  result <- runPruneStage Nothing request
  writeFile (root </> "outcome.txt") (show result ++ "\n")
  checkSnapshots root stage "after-first-call"
  receipt <- case result of
    Left failure -> do
      failureEvidence root failure
      refusedHash <- digest "original-after-refusal" source
      assert "refusal preserves original bytes" (refusedHash == before)
      ioError (userError "real prune stage refused; evidence retained")
    Right value -> pure value
  persistCapture root "validate" (psAttestOutcome receipt)
  persistCapture root "filter" (psPruneOutcome receipt)
  let output = stage </> "pruned.jar"
  status <- getSymbolicLinkStatus output
  assert "real output must be a regular file" (isRegularFile status)
  outputHash <- digest "pruned-before-repeat" output
  after <- digest "original-after" source
  let common = [java, "-Xmx1g", "-XX:ActiveProcessorCount=4",
        "-Djava.io.tmpdir=" ++ stage, "-cp",
        intercalate [searchPathSeparator] [compiler, rts, bcprov]]
  assert "original bytes unchanged and exact original SHA attested"
    (before == after && psOriginalSha256 receipt == before)
  assert "receipt identifies actual staged output and its recomputed digest"
    (psStagedJar receipt == output && psPrunedSha256 receipt == outputHash)
  assert "exact validation argv/source binding"
    (psValidateArgv receipt == common ++ ["ghcjvm.rts.PrePruneValidate", "--jar", source])
  assert "exact filter argv/attestation binding"
    (psPruneArgv receipt == common ++ ["ghcjvm.compiler.prune.Pruner", "--program", source,
      "--out", output, "--validated-sha256", before])
  repeated <- runPruneStage Nothing request
  checkSnapshots root stage "after-repeat-refusal"
  writeFile (root </> "repeat-outcome.txt") (show repeated ++ "\n")
  assert "existing output refuses before another transform"
    (case repeated of Left (PruneUsage _) -> True; _ -> False)
  repeatedHash <- digest "pruned-after-repeat" output
  repeatedOriginal <- digest "original-after-repeat" source
  assert "existing-output refusal preserves both files"
    (repeatedHash == outputHash && repeatedOriginal == before)
  writeFile (root </> "original.sha256") (before ++ "\n")
  writeFile (root </> "pruned.sha256") (outputHash ++ "\n")
  putStrLn "prune-stage-java:ok"
check _ = do
  hPutStrLn stderr "usage: PruneStageJavaCheck JAVA COMPILER_JAR RTS_JAR BCPROV_JAR SUPERVISOR SHA256SUM ORIGINAL_NATIVE_JAR FRESH_OWNED_DIR"
  exitWith (ExitFailure 2)

main :: IO ()
main = (getArgs >>= check) `catch` failed
  where
    -- Only synchronous IO failures are displayed here. Genuine async exceptions
    -- propagate, including through the adapter's owned-child cleanup.
    failed :: IOException -> IO ()
    failed why = hPutStrLn stderr ("prune-stage-java: " ++ show why) >> exitFailure

checkSnapshots :: FilePath -> FilePath -> String -> IO ()
checkSnapshots root stage label = do
  entries <- listDirectory stage
  writeFile (root </> (label ++ ".stage-entries.txt")) (show entries ++ "\n")
  assert "validation snapshot temporary files were removed"
    (all (not . isPrefixOf "ghcjvm-prune-validate-") entries)
