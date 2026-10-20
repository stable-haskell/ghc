-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused consumer-contract controls for the supervised boot validator.
--
-- Pure legs pin the strict UTF-8 decoder, the exact line gate, the
-- snapshot-path restoration, the both-stream completeness gate, the
-- launch preflight, and the sandbox plan/argv composition (env prefix
-- outermost on both version and validation shapes, Darwin fail-closed
-- branches); IO legs round-trip one snapshot through a staging
-- directory (byte equality, symlink refusal, cleanup removal). Timed
-- ownership legs invoke 'runBootValidationTimed' but every one throws
-- or refuses before any tool launch, so no tool is spawned and no
-- fixture digest oracle is invented here. The pure legs cover the new
-- branches; no current leg invokes 'runToolArgs' or reaches a child
-- through the untimed entry. Fresh execution shape/native/JAR is
-- UNRUN.
--
-- Strict pinned GHC -Wall -Werror, base + directory + filepath + unix
-- (same consumer set as native-jar-check-build), with -i
-- boot-validator-cli, -i boot-validator-sandbox, -i proc-adapter,
-- and -i native-pipeline. This module is NOT in the
-- base-only validator-CLI contract check closure.
module Main (main) where

import BootValidatorCli (CliContract, DocVerdict (..), pinnedContract)
import BootValidatorLaunch
  ( LaunchSpec (..)
  , buildLaunchArgv
  , buildVersionArgv
  , validateLaunchSpec
  )
import BootValidatorRun
  ( RunInput (..)
  , RunRefusal (..)
  , applyPostEvidence
  , decodeUtf8
  , exactOutputLines
  , interpretValidation
  , interpretVersion
  , requireStream
  , restoreSnapshotPaths
  , runBootValidationTimed
  , sandboxPlan
  , sandboxedArgv
  , supervisorAdapterSecs
  )
import BootValidatorSnapshot
  ( SnapshotRefusal (..)
  , cleanupSnapshots
  , exclusiveWriteBytes
  , lockStageForChild
  , readBounded
  , restoreStageWritable
  , snapshotDocuments
  )
import Capture (CaptureFailure (..), DrainOutcome (..))
import Control.Exception
  ( AsyncException (UserInterrupt)
  , SomeException
  , bracket
  , catch
  , fromException
  , throwIO
  , toException
  , try
  )
import Data.Bits ((.&.))
import Data.Either (isLeft)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Word (Word8)
import PipelineTiming
  ( Phase (..)
  , Timing
  , TimingEvent (..)
  , TimingExit (..)
  , noTiming
  , timingWithClock
  )
import SupervisedCapture (CaptureCaps (..))
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , getTemporaryDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (createSymbolicLink, fileMode, getFileStatus, isRegularFile, setFileMode)
import System.Posix.Resource
  ( Resource (..)
  , ResourceLimit (..)
  , ResourceLimits (..)
  , getResourceLimit
  , setResourceLimit
  )
import System.Posix.Signals (Handler (..), installHandler, sigXFSZ)

check :: String -> Bool -> IO Bool
check label ok = do
  hPutStrLn stderr ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

-- | Pinned contract for interpreter legs (same engine/schema the CLI
-- contract check pins; no execution involved).
contractOf :: CliContract
contractOf = pinnedContract "java" 60000

-- | Absolute tool bindings for the sandbox argv legs (the wrapper
-- requires the first tool argument absolute; the env prefix is not).
toolSpec :: LaunchSpec
toolSpec = LaunchSpec "/x/java" "512m" ["/c.jar"]

-- | The exact env -i prefix the consumer places outermost.
envPrefix :: [String]
envPrefix = ["-i", "LC_ALL=C", "PATH=/usr/bin:/bin"]

-- | Independent transcription of the pinned --version line (mirrors
-- the contract check's transcription, not process output).
versionLine :: String
versionLine = "ghcjvm-validator-cli 1.0.0 contract schema=jstg-v2.schema.json@28acda00391db9e195c5201fa640b32a423f1b4690c31374768de2cac6cffb11 engine=ghcjvm.validator/1.0.0"

completeDrain :: [Word8] -> DrainOutcome
completeDrain kept = DrainOutcome
  { doKept = kept
  , doTotal = length kept
  , doCapped = False
  , doDrained = 0
  , doEOF = True
  , doHitDrainBound = False
  }

-- | Fresh private (0700) staging subdir per IO leg: legs never share
-- state, so one leg's files cannot satisfy or pollute another's.
freshStage :: FilePath -> String -> IO FilePath
freshStage base name = do
  let stage = base </> name
  removeDirectoryRecursive stage `catchIO` return ()
  createDirectoryIfMissing True stage
  setFileMode stage 0o700
  return stage

main :: IO ()
main = do
  tmp <- getTemporaryDirectory
  let base = tmp </> "boot-validator-run-check"
  removeDirectoryRecursive base `catchIO` return ()
  createDirectoryIfMissing True base
  results <- sequence
    [ check "utf8 accepts pure ascii" $
        decodeUtf8 [0x48, 0x69] == Right "Hi"
    , check "utf8 accepts 2-byte sequence" $
        decodeUtf8 [0xC3, 0xA9] == Right "\233"
    , check "utf8 accepts 3-byte sequence" $
        decodeUtf8 [0xE2, 0x82, 0xAC] == Right "\8364"
    , check "utf8 accepts max codepoint" $
        decodeUtf8 [0xF4, 0x8F, 0xBF, 0xBF] == Right "\1114111"
    , check "utf8 refuses overlong C0" $
        isLeft (decodeUtf8 [0xC0, 0xAF])
    , check "utf8 refuses surrogate ED" $
        isLeft (decodeUtf8 [0xED, 0xA0, 0x80])
    , check "utf8 refuses truncated tail" $
        isLeft (decodeUtf8 [0xE2, 0x82])
    , check "utf8 refuses past U+10FFFF" $
        isLeft (decodeUtf8 [0xF4, 0x90, 0x80, 0x80])
    , check "utf8 refuses overlong E0" $
        isLeft (decodeUtf8 [0xE0, 0x80, 0x80])
    , check "utf8 accepts E0 lower edge" $
        decodeUtf8 [0xE0, 0xA0, 0x80] == Right "\2048"
    , check "utf8 refuses overlong F0" $
        isLeft (decodeUtf8 [0xF0, 0x80, 0x80, 0x80])
    , check "utf8 accepts F0 lower edge" $
        decodeUtf8 [0xF0, 0x90, 0x80, 0x80] == Right "\65536"
    , check "utf8 accepts pre-surrogate ED" $
        decodeUtf8 [0xED, 0x9F, 0xBF] == Right "\55295"
    , check "utf8 refuses truncated 4-byte tail" $
        isLeft (decodeUtf8 [0xF4, 0x8F, 0xBF])
    , check "lines accept normal trailing newline" $
        exactOutputLines "VALID\ta\n" == Right ["VALID\ta"]
    , check "lines refuse extra trailing blank" $
        exactOutputLines "VALID\ta\n\n" /= Right ["VALID\ta"]
    , check "lines refuse interior blank" $
        exactOutputLines "VALID\ta\n\nVALID\tb\n" /= Right ["VALID\ta", "VALID\tb"]
    , check "lines accept empty output" $
        exactOutputLines "" == Right []
    , check "restore maps snapshot to caller" $
        restoreSnapshotPaths [("/caller/a.json", "/stage/0-a.json", "e")]
          [DocValid "/stage/0-a.json"]
          == Right [DocValid "/caller/a.json"]
    , check "restore maps refusal row" $
        restoreSnapshotPaths [("/caller/a.json", "/stage/0-a.json", "e")]
          [DocRefused "/stage/0-a.json" "V1.1" "#" "depth"]
          == Right [DocRefused "/caller/a.json" "V1.1" "#" "depth"]
    , check "restore refuses unstaged path" $
        restoreSnapshotPaths [("/caller/a.json", "/stage/0-a.json", "e")]
          [DocValid "/elsewhere/b.json"]
          /= Right [DocValid "/elsewhere/b.json"]
    , check "stream accepts complete drain" $
        requireStream "stdout" (Right (completeDrain [65])) == Right [65]
    , check "stream refuses capture failure" $
        requireStream "stdout"
          (Left (CaptureFailure (completeDrain []) "boom"))
          /= Right []
    , check "stream refuses missing EOF" $
        requireStream "stdout"
          (Right ((completeDrain [65]) { doEOF = False }))
          /= Right [65]
    , check "stream refuses drain bound" $
        requireStream "stdout"
          (Right ((completeDrain [65]) { doHitDrainBound = True }))
          /= Right [65]
    , check "stream refuses lost tail" $
        requireStream "stdout"
          (Right ((completeDrain [65]) { doCapped = True, doDrained = 3, doTotal = 4 }))
          /= Right [65]
    , check "launch preflight gates empty java" $
        validateLaunchSpec (LaunchSpec "" "512m" ["/c.jar"]) /= Right ()
    , check "launch preflight gates empty heap" $
        validateLaunchSpec (LaunchSpec "java" "" ["/c.jar"]) /= Right ()
    , check "launch preflight gates empty classpath" $
        validateLaunchSpec (LaunchSpec "java" "512m" []) /= Right ()
    , check "launch preflight accepts bound entries" $
        validateLaunchSpec (LaunchSpec "java" "512m" ["/c.jar"]) == Right ()
    , check "sandbox keeps env prefix outer on version argv" $
        sandboxedArgv envPrefix "/p/policy.sb" (buildVersionArgv toolSpec)
          == Right (envPrefix
            ++ ["/usr/bin/sandbox-exec", "-f", "/p/policy.sb", "/x/java", "-Xmx512m", "-cp", "/c.jar", "ghcjvm.compiler.driver.ValidatorCli", "--version"])
    , check "sandbox keeps env prefix outer on validation argv" $
        case buildLaunchArgv toolSpec contractOf ["/stage/0-a.json"] of
          Left _ -> False
          Right toolArgs -> sandboxedArgv envPrefix "/p/policy.sb" toolArgs
            == Right (envPrefix
              ++ ["/usr/bin/sandbox-exec", "-f", "/p/policy.sb", "/x/java", "-Xmx512m", "-cp", "/c.jar", "ghcjvm.compiler.driver.ValidatorCli", "--deadline-ms", "60000", "/stage/0-a.json"])
    , check "sandboxed argv refuses non-absolute tool" $
        sandboxedArgv envPrefix "/p/policy.sb" ["java", "--version"]
          == Left (RunPolicy "tool argv must start with an absolute executable and contain bounded, nonempty, NUL-free arguments")
    , check "sandbox plan refuses missing policy on darwin" $
        sandboxPlan "darwin" Nothing "/stage"
          == Left (RunPolicy "a Darwin run requires a bound validator policy directory")
    , check "sandbox plan runs direct off darwin" $
        sandboxPlan "linux" Nothing "/stage" == Right Nothing
    , check "sandbox plan refuses bound policy off darwin" $
        sandboxPlan "linux" (Just "/pol") "/stage"
          == Left (RunPolicy "a bound validator policy requires Darwin sandbox-exec")
    , check "sandbox plan refuses policy inside stage" $
        sandboxPlan "darwin" (Just "/stage") "/stage"
          == Left (RunPolicy "policy directory must be outside the snapshot stage")
    , check "sandbox plan admits outside policy on darwin" $
        sandboxPlan "darwin" (Just "/pol") "/stage" == Right (Just "/pol")
    , check "adapter bound adds the cancel grace" $
        supervisorAdapterSecs 600 == Right 605
    , check "adapter bound admits the graced cap edge" $
        supervisorAdapterSecs 3595 == Right 3600
    , check "adapter bound refuses zero timeout" $
        isLeft (supervisorAdapterSecs 0)
    , check "adapter bound refuses NaN timeout" $
        isLeft (supervisorAdapterSecs (0 / 0))
    , check "adapter bound refuses past the cap" $
        isLeft (supervisorAdapterSecs 3600)
    , check "post evidence preserves refusal when intact" $
        applyPostEvidence (Right ()) (Left (RunExecutor "boom")) == (Left (RunExecutor "boom") :: Either RunRefusal ())
    , check "post evidence dominates refusal on break" $
        applyPostEvidence (Left (RunDigest "/s" "mutated")) (Left (RunExecutor "boom"))
          == (Left (RunDigest "/s" "mutated") :: Either RunRefusal ())
    , check "post evidence blocks false success on break" $
        applyPostEvidence (Left (RunDigest "/s" "mutated")) (Right ()) /= Right ()
    , check "post evidence passes success through" $
        applyPostEvidence (Right ()) (Right ()) == (Right () :: Either RunRefusal ())
    , check "version pin accepts exact line" $
        interpretVersion contractOf (0, versionLine ++ "\n", "") == Right ()
    , check "version pin refuses two lines" $
        interpretVersion contractOf (0, versionLine ++ "\nEXTRA\n", "") /= Right ()
    , check "version pin refuses nonzero exit" $
        interpretVersion contractOf (1, versionLine ++ "\n", "") /= Right ()
    , check "validation settles exact coverage" $
        interpretValidation contractOf [("/c/a.json", "/stage/0-e.json", "e")]
          (0, "VALID\t/stage/0-e.json\n", "") == Right ()
    , check "validation refuses unstaged verdict path" $
        interpretValidation contractOf [("/c/a.json", "/stage/0-e.json", "e")]
          (0, "VALID\t/elsewhere.json\n", "") /= Right ()
    ]
  ioResults <- sequence
    [ freshStage base "roundtrip" >>= checkSnapshotRoundTrip
    , freshStage base "symlink" >>= checkSnapshotSymlink
    , freshStage base "partial" >>= checkSnapshotPartialCleanup
    , freshStage base "existing" >>= checkSnapshotExistingDest
    , freshStage base "symlink-dest" >>= checkSnapshotSymlinkDest
    , freshStage base "nonempty" >>= checkSnapshotNonEmptyStage
    , checkSnapshotSymlinkStage base
    , freshStage base "writer-fresh" >>= checkWriterFresh
    , freshStage base "writer-existing" >>= checkWriterExisting
    , freshStage base "writer-symlink" >>= checkWriterSymlink
    , freshStage base "lock" >>= checkStageLockDeniesWrites
    , freshStage base "midwrite" >>= checkMidWriteFailureCleansUp
    , freshStage base "timed-end-async" >>= checkTimedSnapshotEndAsyncCleansUp
    , freshStage base "timed-end-sync" >>= checkTimedSnapshotEndSyncDiagnosticIgnored
    , freshStage base "timed-gates" >>= checkTimedGatesPreserved
    , freshStage base "timed-refusal" >>= checkTimedSnapshotRefusalClosesInterval
    ]
  removeDirectoryRecursive base `catchIO` return ()
  if and (results ++ ioResults) then return () else exitFailure

catchIO :: IO () -> IO () -> IO ()
catchIO action handler = action `catch` handleIO
  where
    handleIO :: IOError -> IO ()
    handleIO _ = handler

testDigest :: String
testDigest = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"

-- | Each leg uses a FRESH private stage, so source files live OUTSIDE
-- the stage (a source inside the stage would break the empty-stage
-- precondition); only the leg's own snapshots may appear in it.
checkSnapshotRoundTrip :: FilePath -> IO Bool
checkSnapshotRoundTrip stage = do
  let source = stage </> ".." </> "roundtrip-source.json"
  writeFile source "{\"valid\":true}\n"
  staged <- snapshotDocuments stage [(source, testDigest)]
  case staged of
    Left (SnapshotRefusal reason) -> check ("snapshot roundtrip stages: " ++ reason) False
    Right [(caller, snap, _)] -> do
      content <- readFile snap
      expected <- readFile source
      -- Force both lazy reads BEFORE cleanup removes the files:
      -- 'if' on the Bool result evaluates the full comparison now.
      let same = caller == source && content == expected
      if same
        then do
          cleanupSnapshots [snap]
          gone <- not <$> doesFileExist snap
          check "snapshot roundtrip byte-equal, caller-kept, cleaned" gone
        else check "snapshot roundtrip byte-equal, caller-kept, cleaned" False
    Right _ -> check "snapshot roundtrip keeps order" False

checkSnapshotSymlink :: FilePath -> IO Bool
checkSnapshotSymlink stage = do
  let source = stage </> ".." </> "symlink-target.json"
      link = stage </> ".." </> "link.json"
  writeFile source "{}\n"
  removeFile link `catchIO` return ()
  createSymbolicLink source link
  staged <- snapshotDocuments stage [(link, "abcd")]
  removeFile link `catchIO` return ()
  case staged of
    Left (SnapshotRefusal _) -> check "snapshot refuses symlink" True
    Right _ -> check "snapshot refuses symlink" False

-- | A later document fails AFTER the first snapshot was written: the
-- earlier copy must be removed, not left behind.
checkSnapshotPartialCleanup :: FilePath -> IO Bool
checkSnapshotPartialCleanup stage = do
  let source = stage </> ".." </> "partial-source.json"
      firstSnap = stage </> "doc-0-0123456789abcdef.jstg"
  writeFile source "{}\n"
  staged <- snapshotDocuments stage [(source, testDigest), (stage </> "missing.json", testDigest)]
  case staged of
    Left (SnapshotRefusal _) -> do
      gone <- not <$> doesFileExist firstSnap
      check "partial staging cleans earlier snapshots" gone
    Right _ -> check "partial staging cleans earlier snapshots" False

-- | A pre-existing regular file at the snapshot destination must
-- refuse AND stay byte-identical (exclusive create, never truncate).
checkSnapshotExistingDest :: FilePath -> IO Bool
checkSnapshotExistingDest stage = do
  let source = stage </> ".." </> "existing-source.json"
      dest = stage </> "doc-0-0123456789abcdef.jstg"
  writeFile source "{}\n"
  writeFile dest "STALE-MARKER"
  staged <- snapshotDocuments stage [(source, testDigest)]
  intact <- readFile dest
  let kept = intact == "STALE-MARKER"
  case staged of
    Left (SnapshotRefusal _) -> check "existing destination refuses and stays intact" kept
    Right _ -> check "existing destination refuses and stays intact" False

-- | A pre-existing symlink at the snapshot destination must refuse
-- (exclusive create never follows it).
checkSnapshotSymlinkDest :: FilePath -> IO Bool
checkSnapshotSymlinkDest stage = do
  let source = stage </> ".." </> "symlink-dest-source.json"
      target = stage </> ".." </> "symlink-dest-target.json"
      dest = stage </> "doc-0-0123456789abcdef.jstg"
  writeFile source "{}\n"
  writeFile target "TARGET"
  removeFile dest `catchIO` return ()
  createSymbolicLink target dest
  staged <- snapshotDocuments stage [(source, testDigest)]
  case staged of
    Left (SnapshotRefusal _) -> check "symlink destination refuses" True
    Right _ -> check "symlink destination refuses" False

-- | A non-empty stage refuses: staging destinations are deterministic,
-- so leftovers from an earlier run must never be silently reused.
checkSnapshotNonEmptyStage :: FilePath -> IO Bool
checkSnapshotNonEmptyStage stage = do
  let source = stage </> ".." </> "nonempty-source.json"
  writeFile source "{}\n"
  writeFile (stage </> "leftover.jstg") "LEFTOVER"
  staged <- snapshotDocuments stage [(source, testDigest)]
  case staged of
    Left (SnapshotRefusal _) -> check "non-empty stage refuses" True
    Right _ -> check "non-empty stage refuses" False

-- | A symlink STAGE refuses: the supplied path is lstatted before any
-- canonicalization, so resolving it to its target is not an option.
checkSnapshotSymlinkStage :: FilePath -> IO Bool
checkSnapshotSymlinkStage base = do
  real <- freshStage base "symlink-stage-real"
  let source = base </> "symlink-stage-source.json"
      link = base </> "symlink-stage-link"
  writeFile source "{}\n"
  removeFile link `catchIO` return ()
  createSymbolicLink real link
  staged <- snapshotDocuments link [(source, testDigest)]
  removeFile link `catchIO` return ()
  case staged of
    Left (SnapshotRefusal _) -> check "symlink stage refuses before canonicalization" True
    Right _ -> check "symlink stage refuses before canonicalization" False

-- | Direct exclusive-writer seam: a fresh destination round-trips
-- byte-identical at mode 0400.
checkWriterFresh :: FilePath -> IO Bool
checkWriterFresh stage = do
  let dest = stage </> "fresh.jstg"
      bytes = [0, 1, 200, 255]
  written <- exclusiveWriteBytes dest bytes (return ())
  case written of
    Left reason -> check ("exclusive writer round-trips fresh file: " ++ reason) False
    Right () -> do
      st <- getFileStatus dest
      content <- readBounded dest
      check "exclusive writer round-trips fresh file" $
        content == Right bytes
          && isRegularFile st
          && fileMode st .&. 0o7777 == 0o400

-- | Direct exclusive-writer seam: a pre-existing file refuses and stays
-- byte-identical (never followed or truncated).
checkWriterExisting :: FilePath -> IO Bool
checkWriterExisting stage = do
  let dest = stage </> "existing.jstg"
  writeFile dest "STALE-MARKER"
  written <- exclusiveWriteBytes dest [1, 2, 3] (return ())
  intact <- readFile dest
  let kept = intact == "STALE-MARKER"
  case written of
    Left _ -> check "exclusive writer refuses existing file" kept
    Right _ -> check "exclusive writer refuses existing file" False

-- | Direct exclusive-writer seam: a pre-existing symlink refuses.
checkWriterSymlink :: FilePath -> IO Bool
checkWriterSymlink stage = do
  let target = stage </> ".." </> "writer-symlink-target.json"
      dest = stage </> "link.jstg"
  writeFile target "TARGET"
  removeFile dest `catchIO` return ()
  createSymbolicLink target dest
  written <- exclusiveWriteBytes dest [1, 2, 3] (return ())
  case written of
    Left _ -> check "exclusive writer refuses symlink" True
    Right _ -> check "exclusive writer refuses symlink" False

-- | Locked stage denies writes from a writer that never chmods while
-- the snapshot stays byte-identical; restore reopens cleanup. This
-- exercises the tripwire mechanism only: a chmod-capable same-uid
-- child is outside what modes can prove (see the Snapshot header).
-- This leg assumes a non-root runner.
checkStageLockDeniesWrites :: FilePath -> IO Bool
checkStageLockDeniesWrites stage = do
  let source = stage </> ".." </> "lock-source.json"
  writeFile source "{}\n"
  staged <- snapshotDocuments stage [(source, testDigest)]
  case staged of
    Left (SnapshotRefusal reason) -> check ("lock setup stages: " ++ reason) False
    Right [(_, snap, _)] -> do
      lockResult <- lockStageForChild stage
      case lockResult of
        Left (SnapshotRefusal reason) -> check ("lock engages: " ++ reason) False
        Right () -> do
          writeRefused <- refused (writeFile snap "MUTATE")
          createRefused <- refused (writeFile (stage </> "child-new.jstg") "NEW")
          content <- readFile snap
          expected <- readFile source
          restoreResult <- restoreStageWritable stage
          let same = content == expected
          if same
            then do
              cleanupSnapshots [snap]
              check "locked stage denies writes, snapshot identical" $
                writeRefused && createRefused && restoreResult == Right ()
            else check "locked stage denies writes, snapshot identical" False
    Right _ -> check "lock setup stages" False
  where
    refused action = (action >> return False) `catch` handleRefused
    handleRefused :: IOError -> IO Bool
    handleRefused _ = return True

-- | Forced failure AFTER the exclusive create: with a tiny file-size
-- limit the destination is created, then the write fails. The
-- registered path must still be removed -- this discriminates the
-- create-tracked cleanup, not the complete-snapshot path.
checkMidWriteFailureCleansUp :: FilePath -> IO Bool
checkMidWriteFailureCleansUp stage = do
  let source = stage </> ".." </> "midwrite-source.json"
      dest = stage </> "doc-0-0123456789abcdef.jstg"
  writeFile source (replicate 4096 'x' ++ "\n")
  staged <- withTinyFileLimit (snapshotDocuments stage [(source, testDigest)])
  case staged of
    Left (SnapshotRefusal _) -> do
      gone <- not <$> doesFileExist dest
      check "mid-write failure leaves no snapshot" gone
    Right _ -> check "mid-write failure leaves no snapshot" False

-- | Caller-bound run input for timed-ownership legs: the launch and
-- deadline gates pass and the docs are tiny and owned, but no tool
-- ever runs because every leg below throws or refuses first.
testRunInput :: FilePath -> [(FilePath, String)] -> RunInput
testRunInput stage docs = RunInput
  { riLaunch = toolSpec
  , riContract = contractOf
  , riSupervisor = "/supervisor"
  , riEnvTool = "/usr/bin/env"
  , riPathVar = "/usr/bin:/bin"
  , riTimeoutSecs = 120
  , riCpuSecs = 60
  , riAdapterSecs = 125
  , riCaps = CaptureCaps 4096 4096 4096 4096
  , riStageDir = stage
  , riDocs = docs
  , riDigest = const (return (Left "unused"))
  , riPolicyDir = Nothing
  }

-- | Observation that throws the given exception on the snapshot END
-- and records every other event. The throw precedes every tool
-- launch, so no child runs.
snapshotEndThrow :: IORef [TimingEvent] -> SomeException -> Timing
snapshotEndThrow timingEvents exc = timingWithClock (return 0) $ \event ->
  case event of
    TimingEnd BootValidatorSnapshot _ _ _ -> throwIO exc
    _ -> modifyIORef' timingEvents (event :)

-- | Fault injection for the fixed handoff: genuine async on the
-- snapshot END must propagate unwrapped while the owned snapshots
-- created just before it are removed.
checkTimedSnapshotEndAsyncCleansUp :: FilePath -> IO Bool
checkTimedSnapshotEndAsyncCleansUp stage = do
  let source = stage </> ".." </> "endasync-source.json"
  writeFile source "{}\n"
  timingEvents <- newIORef []
  outcome <- try (runBootValidationTimed
    (snapshotEndThrow timingEvents (toException UserInterrupt))
    (testRunInput stage [(source, testDigest)]))
  events <- readIORef timingEvents
  snapGone <- not <$> doesFileExist (stage </> "doc-0-0123456789abcdef.jstg")
  let observed = case outcome of
        Left e -> fromException e == Just UserInterrupt
        Right _ -> False
  -- The four inner snapshot stages now record inside the outer
  -- interval (read, write, re-read, compare, all Returned at the
  -- fixed zero clock), in reverse record order ahead of the outer
  -- BEGIN; the outer END still throws and stays unrecorded. The
  -- UserInterrupt propagation and owned-snapshot removal below are
  -- the essential assertions and MUST stay.
  check "timed snapshot END async cancels with owned snapshots removed" $
    observed && events ==
      [ TimingEnd BootSnapshotCompare 0 0 Returned
      , TimingBegin BootSnapshotCompare 0
      , TimingEnd BootSnapshotReread 0 0 Returned
      , TimingBegin BootSnapshotReread 0
      , TimingEnd BootSnapshotWrite 0 0 Returned
      , TimingBegin BootSnapshotWrite 0
      , TimingEnd BootSnapshotRead 0 0 Returned
      , TimingBegin BootSnapshotRead 0
      , TimingBegin BootValidatorSnapshot 0
      ] && snapGone

-- | Same window, synchronous diagnostic: 'diagnostic' swallows it, so
-- the original product verdict is preserved and the sink fault never
-- becomes the outcome. A non-empty stage refuses before any tool
-- launch, so no child runs either way.
checkTimedSnapshotEndSyncDiagnosticIgnored :: FilePath -> IO Bool
checkTimedSnapshotEndSyncDiagnosticIgnored stage = do
  let source = stage </> ".." </> "endsync-source.json"
      decoy = stage </> "decoy.jstg"
  writeFile source "{}\n"
  writeFile decoy "decoy\n"
  timingEvents <- newIORef []
  outcome <- runBootValidationTimed
    (snapshotEndThrow timingEvents (toException (ExitFailure 7)))
    (testRunInput stage [(source, testDigest)])
  events <- readIORef timingEvents
  decoyKept <- doesFileExist decoy
  check "timed snapshot END sync diagnostic ignored, refusal verdict preserved" $
    outcome == Left (RunSnapshot ("staging directory is not empty, refused: " ++ stage))
      && events == [TimingBegin BootValidatorSnapshot 0]
      && decoyKept

-- | Pure gates keep their exact refusals under both entries and run
-- no phase: timing changes nothing before the snapshot action.
checkTimedGatesPreserved :: FilePath -> IO Bool
checkTimedGatesPreserved stage = do
  timingEvents <- newIORef []
  let benign = timingWithClock (return 0) (\event -> modifyIORef' timingEvents (event :))
  emptyDocs <- runBootValidationTimed benign (testRunInput stage [])
  events <- readIORef timingEvents
  badLaunch <- runBootValidationTimed noTiming
    ((testRunInput stage []) { riLaunch = LaunchSpec "" "512m" ["/c.jar"] })
  check "timed entry preserves pure gates without running phases" $
    emptyDocs == Left (RunContract "at least one document is required")
      && events == []
      && badLaunch == Left (RunContract "launch bindings invalid: java binary path must be nonempty")

-- | Snapshot refusal still closes a Returned interval and stages
-- nothing: the timing wraps only the attempt, never the refusal.
checkTimedSnapshotRefusalClosesInterval :: FilePath -> IO Bool
checkTimedSnapshotRefusalClosesInterval stage = do
  let source = stage </> ".." </> "refused-source.json"
      decoy = stage </> "decoy.jstg"
  writeFile source "{}\n"
  writeFile decoy "decoy\n"
  timingEvents <- newIORef []
  let benign = timingWithClock (return 0) (\event -> modifyIORef' timingEvents (event :))
  outcome <- runBootValidationTimed benign (testRunInput stage [(source, testDigest)])
  events <- readIORef timingEvents
  snapGone <- not <$> doesFileExist (stage </> "doc-0-0123456789abcdef.jstg")
  decoyKept <- doesFileExist decoy
  check "timed snapshot refusal closes interval and stages nothing" $
    outcome == Left (RunSnapshot ("staging directory is not empty, refused: " ++ stage))
      && events == [TimingEnd BootValidatorSnapshot 0 0 Returned, TimingBegin BootValidatorSnapshot 0]
      && snapGone
      && decoyKept

-- | Run an action with a 512-byte file-size limit (SIGXFSZ ignored):
-- regular-file writes past the limit fail instead of growing the
-- file. Limits and signal disposition are restored afterwards.
-- Names verified against the pinned unix-2.8.8.0 source
-- (type Signal = CInt; unguarded ResourceFileSize).
withTinyFileLimit :: IO a -> IO a
withTinyFileLimit = bracket acquire release . const
  where
    acquire = do
      oldHandler <- installHandler sigXFSZ Ignore Nothing
      oldLimits <- getResourceLimit ResourceFileSize
      setResourceLimit ResourceFileSize (ResourceLimits (ResourceLimit 512) (hardLimit oldLimits))
      return (oldHandler, oldLimits)
    release (oldHandler, oldLimits) = do
      setResourceLimit ResourceFileSize oldLimits
      _ <- installHandler sigXFSZ oldHandler Nothing
      return ()
