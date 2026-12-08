-- SPDX-License-Identifier: Apache-2.0
-- | Narrow bounded checks for 'SupervisedCapture' (base + unix only).
--
-- Four modes:
--
-- * No arguments: refusal-path checks only. Every vector must spawn
--   nothing (a bad supervisor path, bad caps, or a bad adapter
--   bound refuses before any fork). Exit non-zero on any unexpected
--   verdict.
-- * @--diagnose-abandon TRACE_DIR@: one-shot abandon diagnostic,
--   DEFAULT OFF. Runs the burst/abandon/repeat shape while writing
--   bounded @abandon-parent.txt@ \/ @fixture-child.txt@ traces
--   (monotonic timestamps, completion verdict, full repeat
--   outcome) under the caller-owned fresh empty TRACE_DIR
--   (refused when trace files already exist). Prints an explicit
--   DIAGNOSTIC summary; exit 0 reports completion only, never
--   acceptance.
-- * @--live-machinery@: pipe\/drain\/cancel machinery probes using
--   ONLY the check binary itself as a self-child burst fixture
--   (exact frozen argv, fixed literal line, no external tools).
--   These prove fork, two-stream concurrent drain, bound
--   truncation with an exact prefix, deadline cancel, and async
--   abandonment -- but they are NOT supervisor-protocol
--   qualification (the fixture matches the frozen argv shape yet
--   never implements supervisor semantics; its deaths map to
--   kills\/refusals, never 'ProcOk').
-- * @--live-supervisor SUP@: real-supervisor probes. SUP must be
--   the built C supervisor; the tool fixtures are fixed absolute
--   paths with fixed argv (@\/bin\/echo@, and a fixed @\/bin\/sh@
--   script with no untrusted fields). The controller must run this
--   mode with stdin at EOF (e.g. @<\/dev\/null@): the DEVNULL
--   positive proves the owned control-stdin pipe (not ambient
--   stdin) feeds the child.
--
-- Toolchain: pinned GHC 9.14, @ghc --make -Wall -Werror -threaded@,
-- deps base + unix only.
module Main (main) where

import Capture (CaptureFailure (..), DrainOutcome (..))
import Control.Concurrent (MVar, forkIO, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay, tryTakeMVar)
import Control.Exception (AsyncException (ThreadKilled), SomeException, catch, finally, fromException, try)
import Data.Char (ord)
import Data.List (isPrefixOf)
import Data.Word (Word8)
import GHC.Clock (getMonotonicTime)
import ProcAdapter
  ( ProcOutcome (..)
  , SupervisedRequest (..)
  , buildSupervisorArgv
  )
import SupervisedCapture
  ( CaptureCaps (..)
  , CapturedOutcome (..)
  , runCaptured
  , runCapturedIn
  )
import System.Environment (getArgs, getExecutablePath, lookupEnv, setEnv, unsetEnv)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStr, hPutStrLn, hSetBuffering, stderr, stdout)
import System.IO.Error (isDoesNotExistError, isResourceVanishedError)
import System.Posix.Directory (getWorkingDirectory, removeDirectory)
import System.Posix.Files (getSymbolicLinkStatus, setFileMode)
import System.Posix.Process (getProcessID)
import System.Posix.Signals (Handler (Ignore), getSignalMask, inSignalSet, installHandler, sigPIPE, sigTERM)
import System.Posix.Temp (mkdtemp)

-- | A well-formed request shape with a relative supervisor path: the
-- only defect is the path, so refusal must name it and spawn
-- nothing.
baseRequest :: SupervisedRequest
baseRequest =
  SupervisedRequest
    { srSupervisor = "relative/supervisor"
    , srTool = "/bin/echo"
    , srToolArgs = ["hi"]
    , srTimeoutSecs = 5
    , srCpuSecs = 0
    , srAdapterSecs = 30
    }

-- | Absolute-supervisor request: identical to 'baseRequest' except
-- the supervisor path is absolute, so a refusal can only come from
-- the child-directory validation -- the relative supervisor can
-- never mask a cwd test.
absRequest :: SupervisedRequest
absRequest = baseRequest { srSupervisor = "/usr/bin/true" }

-- | Well-formed caps: small enough to be refusal-exempt on their own.
goodCaps :: CaptureCaps
goodCaps = CaptureCaps 1024 4096 1024 4096

-- | True when the outcome refused without spawning: process refusal
-- plus both drains 'Left' carrying a reason (no bytes fabricated).
isCleanRefusal :: CapturedOutcome -> Bool
isCleanRefusal out = case (coProc out, coStdout out, coStderr out) of
  (ProcRefused _, Left (CaptureFailure _ r1), Left (CaptureFailure _ r2)) ->
    not (null r1) && not (null r2)
  _ -> False

-- | True when a drain carried every consumed byte to EOF with no
-- cap or bound truncation: uncapped, bound unhit, and the kept
-- byte count exactly the consumed count. EOF itself is asserted
-- at each use site.
drainComplete :: DrainOutcome -> Bool
drainComplete d = not (doCapped d) && not (doHitDrainBound d) && length (doKept d) == doTotal d

-- | Total last-byte probe (Nothing on empty; never 'last').
-- Note [Total Last Byte]: byte drains may legitimately be empty, so
-- every trailing-newline assertion goes through this helper instead
-- of the partial 'last'.
lastByteMay :: [Word8] -> Maybe Word8
lastByteMay [] = Nothing
lastByteMay [b] = Just b
lastByteMay (_ : bs) = lastByteMay bs

-- | True when a clean refusal names the working-directory seam on
-- both drains (not a generic denial from another validator).
refusalIsCwd :: CapturedOutcome -> Bool
refusalIsCwd out = case (coStdout out, coStderr out) of
  (Left (CaptureFailure _ r1), Left (CaptureFailure _ r2)) ->
    "supervised-capture refused: working directory" `isPrefixOf` r1
      && "supervised-capture refused: working directory" `isPrefixOf` r2
  _ -> False

check :: String -> IO Bool -> IO Bool
check name action = do
  ok <- action
  if ok then return True else hPutStrLn stderr ("FAIL: " ++ name) >> return False

-- | Relative supervisor path refuses before any fork.
relativeSupervisor :: IO Bool
relativeSupervisor = do
  out <- runCaptured baseRequest goodCaps
  return (isCleanRefusal out)

-- | Zero cap refuses before any fork.
zeroCap :: IO Bool
zeroCap = do
  out <- runCaptured baseRequest goodCaps {capStdout = 0}
  return (isCleanRefusal out)

-- | Over-max drain bound refuses before any fork.
hugeDrain :: IO Bool
hugeDrain = do
  out <- runCaptured baseRequest goodCaps {drainStderr = maxBound}
  return (isCleanRefusal out)

-- | Sub-second adapter bound refuses before any fork (whole-second
-- granularity keeps poll accounting exact).
subSecondAdapter :: IO Bool
subSecondAdapter = do
  out <- runCaptured baseRequest {srAdapterSecs = 0.5} goodCaps
  return (isCleanRefusal out)

-- | Over-cap adapter bound refuses before any fork.
overCapAdapter :: IO Bool
overCapAdapter = do
  out <- runCaptured baseRequest {srAdapterSecs = 7200} goodCaps
  return (isCleanRefusal out)

-- | Non-finite adapter bound refuses before any fork.
infiniteAdapter :: IO Bool
infiniteAdapter = do
  out <- runCaptured baseRequest {srAdapterSecs = 1 / 0} goodCaps
  return (isCleanRefusal out)

-- | NUL-bearing tool path refuses via the frozen argv builder.
nulTool :: IO Bool
nulTool = do
  out <- runCaptured baseRequest {srSupervisor = "/bin/true", srTool = "/bin/ec\0ho"} goodCaps
  return (isCleanRefusal out)

-- | Relative working directory refuses before any fork.
cwdRelative :: IO Bool
cwdRelative = do
  out <- runCapturedIn "relative/dir" absRequest goodCaps
  return (isCleanRefusal out && refusalIsCwd out)

-- | Empty working directory refuses before any fork.
cwdEmpty :: IO Bool
cwdEmpty = do
  out <- runCapturedIn "" absRequest goodCaps
  return (isCleanRefusal out && refusalIsCwd out)

-- | NUL-bearing working directory refuses before any fork.
cwdNul :: IO Bool
cwdNul = do
  out <- runCapturedIn "/tmp/\0cwd" absRequest goodCaps
  return (isCleanRefusal out && refusalIsCwd out)

-- | Missing working directory refuses before any fork.
cwdMissing :: IO Bool
cwdMissing = do
  out <- runCapturedIn "/tmp/cwdcheck-definitely-missing" absRequest goodCaps
  return (isCleanRefusal out && refusalIsCwd out)

-- | Non-directory working directory refuses before any fork.
-- '/bin/echo' is a fixed existing tool path, reused here as a
-- fixed existing non-directory.
cwdNotDir :: IO Bool
cwdNotDir = do
  out <- runCapturedIn "/bin/echo" absRequest goodCaps
  return (isCleanRefusal out && refusalIsCwd out)

refusalChecks :: IO Bool
refusalChecks = do
  results <-
    sequence
      [ check "relative supervisor refuses without spawn" relativeSupervisor
      , check "zero cap refuses without spawn" zeroCap
      , check "over-max drain refuses without spawn" hugeDrain
      , check "sub-second adapter bound refuses" subSecondAdapter
      , check "over-cap adapter bound refuses" overCapAdapter
      , check "non-finite adapter bound refuses" infiniteAdapter
      , check "NUL tool path refuses" nulTool
      , check "relative working directory refuses" cwdRelative
      , check "empty working directory refuses" cwdEmpty
      , check "NUL working directory refuses" cwdNul
      , check "missing working directory refuses" cwdMissing
      , check "non-directory working directory refuses" cwdNotDir
      ]
  return (and results)

-- ------------------------------------------------------------------
-- Live machinery probes (self-child fixture; NOT protocol
-- qualification).
-- ------------------------------------------------------------------

-- | The burst request: the check binary re-executed as its own
-- flooding child. The supervisor path is absolute; the argv still
-- goes through the frozen builder, and the child enters fixture
-- mode ONLY for that exact closed argv.
burstRequest :: FilePath -> SupervisedRequest
burstRequest self =
  SupervisedRequest
    { srSupervisor = self
    , srTool = "/bin/echo"
    , srToolArgs = ["hi"]
    , srTimeoutSecs = 30
    , srCpuSecs = 0
    , srAdapterSecs = 3
    }

burstCaps :: CaptureCaps
burstCaps = CaptureCaps 64 4096 64 4096

toBytes :: String -> [Word8]
toBytes = map (fromIntegral . ord)

-- | Fixed diagnostic emitted by the pinned supervisor after every
-- clean tool exit. Keep it in exact stderr expectations; successful
-- tool stderr precedes this protocol line.
terminalDiagnostic :: [Word8]
terminalDiagnostic = toBytes "supervisor: tool-terminal si_code si_status 1 0\n"

-- | The exact line the fixture child emits: a FIXED literal,
-- independent of platform and of the request argv (the old
-- argv-modelled expectation broke on BSD @yes@, which repeats
-- only its first operand).
fixtureLine :: String
fixtureLine = "burst-line-ok\n"

-- | Burst truncation: stdout hits the drain bound with the exact
-- 64-byte prefix of the fixed fixture line; stderr is empty at
-- EOF; the SIGTERM-cancelled fixture maps to a signal-death
-- refusal -- never 'ProcTimeout', which is reserved for an
-- ordered supervisor 125.
burstFlood :: FilePath -> IO Bool
burstFlood self = do
  out <- runCaptured (burstRequest self) burstCaps
  let wantPrefix = take 64 (toBytes (concat (repeat fixtureLine)))
  case (coProc out, coStdout out, coStderr out) of
    (ProcRefused _, Right drained, Right errDrained)
      | doKept drained == wantPrefix
          && doTotal drained > 64
          && doHitDrainBound drained
          && not (doEOF drained)
          && doKept errDrained == []
          && doTotal errDrained == 0
          && doEOF errDrained -> return True
    _ -> do
      hPutStrLn stderr ("unexpected burst-flood outcome: " ++ show out)
      return False

-- | Late positive: a tool that prints only AFTER eight seconds
-- must still 'ProcOk' with exact bytes (adapter bound 30s). This
-- discriminates the removed absolute drain deadline: any absolute
-- few-seconds drain cutoff would truncate this stream and fail the
-- exact-bytes assertion.
latePositive :: FilePath -> IO Bool
latePositive sup = do
  let req =
        SupervisedRequest
          { srSupervisor = sup
          , srTool = "/bin/sh"
          , srToolArgs = ["-c", "sleep 8; echo late-ok"]
          , srTimeoutSecs = 60
          , srCpuSecs = 0
          , srAdapterSecs = 30
          }
      caps = CaptureCaps 1024 4096 1024 4096
  out <- runCaptured req caps
  case (coProc out, coStdout out, coStderr out) of
    (ProcOk, Right drained, Right errDrained)
      | doKept drained == toBytes "late-ok\n"
          && doEOF drained
          && doKept errDrained == terminalDiagnostic
          && doTotal errDrained == length terminalDiagnostic
          && doEOF errDrained -> return True
    _ -> do
      hPutStrLn stderr ("unexpected late-positive outcome: " ++ show out)
      return False

-- | Async fd-cleanup stress: twenty rapid abandon cycles must each
-- finish inside the join bound, and a fresh burst afterwards must
-- still pass -- a leaked fd or thread per cycle would exhaust or
-- wedge the machinery instead.
fdStress :: FilePath -> IO Bool
fdStress self = do
  start <- getMonotonicTime
  okCycles <- mapM (const abandonOnce) [1 .. 20 :: Int]
  out <- runCaptured (burstRequest self) burstCaps
  end <- getMonotonicTime
  return (and okCycles && isBurstShaped out && end - start < 60)
  where
    abandonOnce :: IO Bool
    abandonOnce = do
      cycleStart <- getMonotonicTime
      doneBox <- newEmptyMVar
      tid <-
        forkIO
          ( (runCaptured (burstRequest self) burstCaps >> return ())
              `finally` putMVar doneBox ()
          )
      threadDelay 100000
      killThread tid
      joinBound doneBox (cycleStart + 10)

    joinBound :: MVar () -> Double -> IO Bool
    joinBound box deadline = do
      mDone <- tryTakeMVar box
      case mDone of
        Just () -> return True
        Nothing -> do
          now <- getMonotonicTime
          if now >= deadline
            then return False
            else threadDelay 50000 >> joinBound box deadline

    isBurstShaped :: CapturedOutcome -> Bool
    isBurstShaped shaped = case (coProc shaped, coStdout shaped) of
      (ProcRefused _, Right drained) ->
        doKept drained == take 64 (toBytes (concat (repeat fixtureLine)))
      _ -> False

-- | Async abandonment: killing the runner mid-burst must finish
-- the runner thread promptly with the kill itself propagating
-- (its masked handlers cancel and reap at most the owned child,
-- then re-raise async intent), and a repeat run must still work
-- (no fd exhaustion, no hang). Propagation is observed through a
-- box the runner thread fills with the 'try' verdict -- a mere
-- 'finally' fill would also accept a run that already completed
-- before the kill landed.
burstAbandon :: FilePath -> IO Bool
burstAbandon self = do
  start <- getMonotonicTime
  doneBox <- newEmptyMVar :: IO (MVar (Either SomeException CapturedOutcome))
  tid <-
    forkIO
      ( try (runCaptured (burstRequest self) burstCaps)
          >>= putMVar doneBox
      )
  threadDelay 100000
  killThread tid
  mResult <- takeBounded doneBox (start + 10)
  out2 <- runCaptured (burstRequest self) burstCaps
  return (killedPropagated mResult && isBurstShaped out2)
  where
    takeBounded :: MVar a -> Double -> IO (Maybe a)
    takeBounded box deadline = do
      mDone <- tryTakeMVar box
      case mDone of
        Just x -> return (Just x)
        Nothing -> do
          now <- getMonotonicTime
          if now >= deadline
            then return Nothing
            else threadDelay 50000 >> takeBounded box deadline

    killedPropagated :: Maybe (Either SomeException CapturedOutcome) -> Bool
    killedPropagated (Just (Left e)) = isThreadKilled e
    killedPropagated _ = False

    isThreadKilled :: SomeException -> Bool
    isThreadKilled e = case fromException e of
      Just ThreadKilled -> True
      _ -> False

    isBurstShaped :: CapturedOutcome -> Bool
    isBurstShaped out = case (coProc out, coStdout out) of
      (ProcRefused _, Right drained) ->
        doKept drained == take 64 (toBytes (concat (repeat fixtureLine)))
      _ -> False

machineryChecks :: IO Bool
machineryChecks = do
  self <- getExecutablePath
  results <-
    sequence
      [ check "burst flood truncates with exact prefix" (burstFlood self)
      , check "async abandonment propagates ThreadKilled, repeatable" (burstAbandon self)
      , check "20 abandon cycles leak nothing, burst still passes" (fdStress self)
      ]
  return (and results)

-- | One-shot abandon diagnostic (DEFAULT OFF, selected ONLY by an
-- explicit @--diagnose-abandon TRACE_DIR@ argv): runs the same
-- burst/kill/repeat shape as 'burstAbandon' but records monotonic
-- timestamps, the completion verdict, and the repeat run's full
-- actual outcome into @abandon-parent.txt@ (<= 8 KiB) instead of
-- asserting. The fixture child inherits ONLY 'diagTraceEnv'
-- (set here, removed afterwards) and logs into
-- @fixture-child.txt@ (a fixed handful of lines). Exit True
-- reports trace completion with the original assertion stated
-- explicitly -- never semantic acceptance; no existing assertion
-- is changed. SIGTERM masking is observed read-only, never
-- altered; no handler is installed as fake proof.
-- | Refuse unless both trace markers are absent: 'writeFile'
-- overwrites the parent trace while the child appends, so a
-- reused directory would corrupt the evidence. The caller binds
-- a fresh canonical owned empty directory (0700, checked before
-- GO); this guard is the in-test backstop, base/unix only.
traceFresh :: FilePath -> IO Bool
traceFresh traceDir = do
  parentGone <- missing (traceDir ++ "/abandon-parent.txt")
  childGone <- missing (traceDir ++ "/fixture-child.txt")
  return (parentGone && childGone)
  where
    missing :: FilePath -> IO Bool
    missing path = catch (getSymbolicLinkStatus path >> return False) gone
      where
        gone :: IOError -> IO Bool
        gone e
          | isDoesNotExistError e = return True
          | otherwise = ioError e

diagnoseAbandon :: FilePath -> FilePath -> IO Bool
diagnoseAbandon self traceDir = do
  fresh <- traceFresh traceDir
  if not fresh
    then do
      hPutStrLn stderr "diagnostic abandon: trace directory must be fresh (no existing trace files)"
      return False
    else do
      setEnv diagTraceEnv traceDir
      (wrote, summary) <- diagnoseBody `finally` unsetEnv diagTraceEnv
      putStrLn summary
      return wrote
  where
    diagnoseBody :: IO (Bool, String)
    diagnoseBody = do
      workerStart <- getMonotonicTime
      doneBox <- newEmptyMVar :: IO (MVar (Either SomeException CapturedOutcome))
      tid <-
        forkIO
          ( try (runCaptured (burstRequest self) burstCaps)
              >>= putMVar doneBox
          )
      threadDelay 100000
      killBegin <- getMonotonicTime
      killThread tid
      killEnd <- getMonotonicTime
      mResult <- takeBounded doneBox (workerStart + 10)
      boxEnd <- getMonotonicTime
      repeatOutcome <- try (runCaptured (burstRequest self) burstCaps) :: IO (Either SomeException CapturedOutcome)
      repeatEnd <- getMonotonicTime
      let verdict = killedPropagated mResult
          shaped = case repeatOutcome of
            Right out -> isBurstShaped out
            Left _ -> False
          original = verdict && shaped
          content =
            take
              8192
              ( unlines
                  [ "diagnostic=abandon"
                  , "worker-start=" ++ show workerStart
                  , "kill-begin=" ++ show killBegin
                  , "kill-end=" ++ show killEnd
                  , "box-take-end=" ++ show boxEnd
                  , "box-result=" ++ take 4096 (show mResult)
                  , "repeat-end=" ++ show repeatEnd
                  , "repeat-actual=" ++ take 4096 (show repeatOutcome)
                  , "original-assertion=" ++ show original
                  ]
              )
      wr <- try (writeFile (traceDir ++ "/abandon-parent.txt") content) :: IO (Either IOError ())
      case wr of
        Right () -> return (True, "DIAGNOSTIC abandon trace-complete original-assertion=" ++ show original)
        Left _ -> do
          hPutStrLn stderr "diagnostic abandon: trace directory not writable"
          return (False, "DIAGNOSTIC abandon trace-incomplete original-assertion=" ++ show original)

    takeBounded :: MVar a -> Double -> IO (Maybe a)
    takeBounded box deadline = do
      mDone <- tryTakeMVar box
      case mDone of
        Just x -> return (Just x)
        Nothing -> do
          now <- getMonotonicTime
          if now >= deadline
            then return Nothing
            else threadDelay 50000 >> takeBounded box deadline

    killedPropagated :: Maybe (Either SomeException CapturedOutcome) -> Bool
    killedPropagated (Just (Left e)) = isThreadKilled e
    killedPropagated _ = False

    isThreadKilled :: SomeException -> Bool
    isThreadKilled e = case fromException e of
      Just ThreadKilled -> True
      _ -> False

    isBurstShaped :: CapturedOutcome -> Bool
    isBurstShaped out = case (coProc out, coStdout out) of
      (ProcRefused _, Right drained) ->
        doKept drained == take 64 (toBytes (concat (repeat fixtureLine)))
      _ -> False

-- ------------------------------------------------------------------
-- Live supervisor probes (real C supervisor required).
-- ------------------------------------------------------------------

-- | DEVNULL positive: with the harness stdin at EOF, @\/bin\/echo@
-- through the real supervisor must still 'ProcOk' with exact bytes
-- on stdout and empty stderr -- the owned control-stdin pipe (not
-- ambient stdin) feeds the child.
devnullPositive :: FilePath -> IO Bool
devnullPositive sup = do
  let req =
        SupervisedRequest
          { srSupervisor = sup
          , srTool = "/bin/echo"
          , srToolArgs = ["hello"]
          , srTimeoutSecs = 10
          , srCpuSecs = 0
          , srAdapterSecs = 30
          }
      caps = CaptureCaps 1024 4096 1024 4096
  out <- runCaptured req caps
  case (coProc out, coStdout out, coStderr out) of
    (ProcOk, Right drained, Right errDrained)
      | doKept drained == toBytes "hello\n"
          && doEOF drained
          && doKept errDrained == terminalDiagnostic
          && doTotal errDrained == length terminalDiagnostic
          && doEOF errDrained -> return True
    _ -> do
      hPutStrLn stderr ("unexpected devnull-positive outcome: " ++ show out)
      return False

-- | Exact large two-stream burst: a fixed @\/bin\/sh@ script (no
-- untrusted fields) writes 2000 numbered lines to each stream. Both
-- kept prefixes must match the harness-computed bytes exactly, and
-- both totals must be exact (caps sized to hold the whole streams).
burstScript :: String
burstScript =
  "i=1; while [ $i -le 2000 ]; do echo out-$i; echo err-$i >&2; i=$((i+1)); done"

burstLine :: String -> Int -> String
burstLine tag i = tag ++ "-" ++ show i ++ "\n"

exactBurst :: FilePath -> IO Bool
exactBurst sup = do
  let req =
        SupervisedRequest
          { srSupervisor = sup
          , srTool = "/bin/sh"
          , srToolArgs = ["-c", burstScript]
          , srTimeoutSecs = 30
          , srCpuSecs = 0
          , srAdapterSecs = 60
          }
      caps = CaptureCaps (8 * 1024 * 1024) (64 * 1024 * 1024) (8 * 1024 * 1024) (64 * 1024 * 1024)
  out <- runCaptured req caps
  let wantOut = toBytes (concatMap (burstLine "out") [1 .. 2000])
      wantErr = toBytes (concatMap (burstLine "err") [1 .. 2000])
      wantSupervisorErr = wantErr ++ terminalDiagnostic
  case (coProc out, coStdout out, coStderr out) of
    (ProcOk, Right drained, Right errDrained)
      | doKept drained == wantOut
          && doTotal drained == length wantOut
          && doEOF drained
          && doKept errDrained == wantSupervisorErr
          && doTotal errDrained == length wantSupervisorErr
          && doEOF errDrained -> return True
    _ -> do
      hPutStrLn stderr ("unexpected exact-burst outcome: " ++ show (summarize out))
      return False
  where
    summarize :: CapturedOutcome -> (ProcOutcome, String, String)
    summarize o =
      ( coProc o
      , either (("L:" ++) . show . cfReason) (("R:" ++) . show . doTotal) (coStdout o)
      , either (("L:" ++) . show . cfReason) (("R:" ++) . show . doTotal) (coStderr o)
      )

-- | Owned writer hold past the deadline: the tool prints a prefix
-- then sleeps with the pipes held open. The adapter deadline must
-- win (bounded total time), the process verdict must be the
-- deadline path, and the printed prefix must survive in the stream
-- evidence (either side: completed EOF or deadline-truncated
-- partial -- never lost, never invented).
writerHold :: FilePath -> IO Bool
writerHold sup = do
  let req =
        SupervisedRequest
          { srSupervisor = sup
          , srTool = "/bin/sh"
          , srToolArgs = ["-c", "echo ready; sleep 30"]
          , srTimeoutSecs = 60
          , srCpuSecs = 0
          , srAdapterSecs = 3
          }
      caps = CaptureCaps 1024 4096 1024 4096
  start <- getMonotonicTime
  out <- runCaptured req caps
  end <- getMonotonicTime
  let elapsed = end - start
      prefix = toBytes "ready\n"
      stdoutPrefix = case coStdout out of
        Right drained -> prefix `isPrefixOf` doKept drained
        Left failure -> prefix `isPrefixOf` doKept (cfPartial failure)
  case coProc out of
    ProcTimeout ->
      return (stdoutPrefix && elapsed < 3 + drainBoundSecs + 15)
    ProcRefused _ ->
      -- SIGKILL-escalated or signal-death cancel path: still a
      -- bounded deadline verdict with the prefix preserved.
      return (stdoutPrefix && elapsed < 3 + drainBoundSecs + 15)
    _ -> do
      hPutStrLn stderr ("unexpected writer-hold outcome: " ++ show out)
      return False
  where
    drainBoundSecs = 5 + 1 + 5

supervisorChecks :: FilePath -> IO Bool
supervisorChecks sup = do
  results <-
    sequence
      [ check "devnull stdin still ProcOk with exact bytes" (devnullPositive sup)
      , check "large two-stream burst is byte-exact" (exactBurst sup)
      , check "writer hold loses to the deadline with prefix kept" (writerHold sup)
      , check "8s-late output still ProcOk exact (no drain cutoff)" (latePositive sup)
      , check "children land in two owned dirs with exact pwds" (cwdTwoDirs sup)
      , check "parent cwd unchanged across concurrent probes" (cwdConcurrent sup)
      , check "post-precheck chdir failure exits safe 126" (cwdNoSearch sup)
      ]
  return (and results)

-- ------------------------------------------------------------------
-- Child-directory probes (live supervisor only; spawn real children
-- under the real supervisor with fixed '/bin/sh' tools).
-- ------------------------------------------------------------------

-- | Owned scratch base: TMPDIR when the harness sets it, else /tmp.
scratchBase :: IO FilePath
scratchBase = do
  mTmp <- lookupEnv "TMPDIR"
  return (maybe "/tmp" id mTmp)

-- | Fresh 0700 scratch directory for one probe, removed afterwards
-- even on failure. Children create nothing inside, so removal is a
-- single rmdir; the caller restores any mode it changed first.
withScratchDir :: String -> (FilePath -> IO a) -> IO a
withScratchDir tag action = do
  base <- scratchBase
  dir <- mkdtemp (base ++ "/cwdcheck-" ++ tag ++ "-XXXXXX")
  action dir `finally` removeDirectory dir

-- | Exact physical working directory of a child started in 'dir':
-- the reference run resolves it through 'cd && pwd -P'
-- (inherited-cwd path), the probed run through 'runCapturedIn';
-- both must agree byte-for-byte, nonempty and newline-terminated,
-- with complete uncapped drains and the exact supervisor terminal
-- diagnostic at EOF. Equality
-- through two independent resolutions keeps the assertion
-- symlink-proof: no guessed prefix rewriting. The reference script
-- is FIXED ('cd "$1" ...'); the directory travels as positional
-- argv, never interpolated into shell source.
pwdBytes :: FilePath -> FilePath -> IO (Maybe [Word8])
pwdBytes sup dir = do
  let caps = CaptureCaps 1024 4096 1024 4096
      ref =
        SupervisedRequest
          { srSupervisor = sup
          , srTool = "/bin/sh"
          , srToolArgs = ["-c", "cd \"$1\" && pwd -P", "cwdcheck", dir]
          , srTimeoutSecs = 10
          , srCpuSecs = 0
          , srAdapterSecs = 30
          }
      probed =
        SupervisedRequest
          { srSupervisor = sup
          , srTool = "/bin/sh"
          , srToolArgs = ["-c", "pwd -P"]
          , srTimeoutSecs = 10
          , srCpuSecs = 0
          , srAdapterSecs = 30
          }
  expected <- runCaptured ref caps
  actual <- runCapturedIn dir probed caps
  case (expected, actual) of
    ( CapturedOutcome ProcOk (Right want) (Right wantErr)
      , CapturedOutcome ProcOk (Right got) (Right gotErr)
      )
      | doKept want == doKept got
          -- See Note [Total Last Byte].
          && lastByteMay (doKept got) == Just (fromIntegral (ord '\n'))
          && drainComplete want
          && drainComplete got
          && doEOF want
          && doEOF got
          && doKept wantErr == terminalDiagnostic
          && doTotal wantErr == length terminalDiagnostic
          && doKept gotErr == terminalDiagnostic
          && doTotal gotErr == length terminalDiagnostic
          && drainComplete wantErr
          && drainComplete gotErr
          && doEOF wantErr
          && doEOF gotErr ->
          return (Just (doKept got))
    _ -> do
      hPutStrLn
        stderr
        ("unexpected pwd-probe outcome: expected=" ++ show expected ++ " actual=" ++ show actual)
      return Nothing

-- | Children land in their own requested directories: two owned
-- dirs give different exact pwds, and the caller's own directory
-- is unchanged. Both probes must resolve ('pwdBytes' returns
-- 'Just' only for a nonempty result): a lone 'Nothing' would
-- otherwise pass 'a /= b'.
cwdTwoDirs :: FilePath -> IO Bool
cwdTwoDirs sup = do
  parent <- getWorkingDirectory
  a <- withScratchDir "a" (pwdBytes sup)
  b <- withScratchDir "b" (pwdBytes sup)
  after <- getWorkingDirectory
  return (parent == after && a /= Nothing && b /= Nothing && a /= b)

-- | Parent directory unchanged across four concurrent probes in
-- distinct owned dirs; every child still reports its own exact pwd.
cwdConcurrent :: FilePath -> IO Bool
cwdConcurrent sup = do
  parent <- getWorkingDirectory
  boxes <- mapM (const newEmptyMVar) [1 .. 4 :: Int]
  _ <- mapM (\(box, tag) -> forkIO (worker box tag)) (zip boxes ["c1", "c2", "c3", "c4"])
  results <- mapM takeMVar boxes
  after <- getWorkingDirectory
  return (and results && parent == after)
  where
    worker :: MVar Bool -> String -> IO ()
    worker box tag = action `catch` onFailure
      where
        action :: IO ()
        action = do
          ok <- withScratchDir tag (\dir -> fmap (/= Nothing) (pwdBytes sup dir))
          putMVar box ok
        onFailure :: SomeException -> IO ()
        onFailure _ = putMVar box False

-- | Post-precheck failure is safe 126: a directory that stats fine
-- but refuses chdir (mode 000 here) makes the child exit through
-- the frozen 126 path -- ProcRefused with empty EOF drains, never a
-- hang or a fabricated launch. Runs as the unprivileged harness
-- user, like every existing ownership check.
cwdNoSearch :: FilePath -> IO Bool
cwdNoSearch sup = withScratchDir "nosearch" $ \dir -> do
  let caps = CaptureCaps 1024 4096 1024 4096
      req =
        SupervisedRequest
          { srSupervisor = sup
          , srTool = "/bin/echo"
          , srToolArgs = ["x"]
          , srTimeoutSecs = 10
          , srCpuSecs = 0
          , srAdapterSecs = 30
          }
  setFileMode dir 0o000
  out <- runCapturedIn dir req caps `finally` setFileMode dir 0o700
  case out of
    CapturedOutcome (ProcRefused _) (Right stdoutDrained) (Right stderrDrained)
      | doKept stdoutDrained == []
          && doTotal stdoutDrained == 0
          && drainComplete stdoutDrained
          && doEOF stdoutDrained
          && doKept stderrDrained == []
          && doTotal stderrDrained == 0
          && drainComplete stderrDrained
          && doEOF stderrDrained ->
          return True
    _ -> do
      hPutStrLn stderr ("unexpected no-search outcome: " ++ show out)
      return False

-- | Trace directory shared with a diagnostic parent through one
-- explicit variable. The fixture never reads any other
-- environment for this purpose; without the variable it stays
-- silent and its control flow is unchanged.
diagTraceEnv :: String
diagTraceEnv = "CWD_DIAG_TRACE_DIR"

-- | Best-effort child trace line. A bad trace directory must never
-- change fixture control flow, so write failures are swallowed;
-- the parent's own trace (and the captured files) shows what
-- actually landed.
childLog :: Maybe FilePath -> String -> IO ()
childLog Nothing _ = return ()
childLog (Just dir) line = do
  pid <- getProcessID
  now <- getMonotonicTime
  catch (appendFile (dir ++ "/fixture-child.txt") (show pid ++ " " ++ show now ++ " " ++ line ++ "\n")) ignore
  where
    ignore :: SomeException -> IO ()
    ignore _ = return ()

-- | Self-child burst fixture: emits the fixed 'fixtureLine' in a
-- paced loop so a burst run stays in flight long enough for a
-- deterministic mid-run kill yet still hits the drain bound fast.
-- SIGPIPE is ignored in this FIXTURE CHILD ONLY (never on a
-- parent/test path): the drain-bound close then arrives as EPIPE,
-- on which the fixture parks until the adapter-deadline SIGTERM
-- (or its own 12s wall bound) instead of dying a natural death
-- that would change the expected cancel verdict. Any other write
-- failure fails closed. RTS signal behavior is otherwise
-- untouched: SIGTERM still kills. With 'diagTraceEnv' set (by the
-- diagnostic selector only), the child also logs its start,
-- read-only SIGTERM mask membership, EPIPE parking, and normal
-- 12s end -- one PID/timestamp-prefixed line per event (at most
-- four per child), never per-iteration logs.
fixtureBurst :: IO Bool
fixtureBurst = do
  _ <- installHandler sigPIPE Ignore Nothing
  hSetBuffering stdout LineBuffering
  mTrace <- lookupEnv diagTraceEnv
  childLog mTrace "start"
  case mTrace of
    Just _ -> do
      mask <- getSignalMask
      childLog mTrace ("sigterm-blocked=" ++ show (sigTERM `inSignalSet` mask))
    Nothing -> return ()
  start <- getMonotonicTime
  emitUntil mTrace start
  where
    emitUntil :: Maybe FilePath -> Double -> IO Bool
    emitUntil mTrace start = do
      now <- getMonotonicTime
      if now - start >= 12
        then do
          childLog mTrace "normal-12s-end"
          return True
        else do
          wr <- try (hPutStr stdout fixtureLine) :: IO (Either IOError ())
          case wr of
            Right () -> threadDelay 1000 >> emitUntil mTrace start
            Left e
              | isResourceVanishedError e -> do
                  childLog mTrace "epipe-park"
                  parkUntil mTrace start
              | otherwise -> do
                  childLog mTrace "write-failed"
                  return False
    parkUntil :: Maybe FilePath -> Double -> IO Bool
    parkUntil mTrace start = do
      now <- getMonotonicTime
      if now - start >= 12
        then do
          childLog mTrace "normal-12s-end"
          return True
        else threadDelay 100000 >> parkUntil mTrace start

main :: IO ()
main = do
  args <- getArgs
  ok <- case args of
    [] -> refusalChecks
    ["--live-machinery"] -> machineryChecks
    ["--diagnose-abandon", traceDir] -> do
      self <- getExecutablePath
      diagnoseAbandon self traceDir
    ["--live-supervisor", sup] -> supervisorChecks sup
    _ -> do
      self <- getExecutablePath
      case buildSupervisorArgv (burstRequest self) of
        Right (_ : want) | args == want -> fixtureBurst
        _ -> do
          hPutStrLn stderr "usage: SupervisedCaptureCheck [--live-machinery | --live-supervisor SUP]"
          exitFailure
  if ok then return () else exitFailure
