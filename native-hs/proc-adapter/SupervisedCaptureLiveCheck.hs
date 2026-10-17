-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Independent LIVE acceptance of the public SupervisedCapture interface.
-- Build -threaded with pinned GHC 9.14, base + unix only. Arguments:
-- ABSOLUTE_SUPERVISOR ABSOLUTE_PINNED_PYTHON ABSOLUTE_FIXTURE OWNED_RUN_DIR.
-- Run with caller stdin /dev/null, network denied, narrowly allowed fork/exec,
-- wall <=120s, CPU <=60s, processes <=24, and +RTS -M384m -RTS.
-- The fixture's fixed bytes and the frozen supervisor.c diagnostics determine
-- expectations; no implementation helper constructs an expected outcome.
module Main (main) where

import Capture (CaptureFailure (..), DrainOutcome (..))
import Control.Concurrent (forkIO, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (AsyncException (ThreadKilled), IOException, SomeException, catch, fromException, throwIO, try)
import Control.Monad (filterM, forM_, unless)
import Data.List (sort)
import Data.Word (Word8)
import GHC.Clock (getMonotonicTime)
import GHC.Conc (ThreadStatus (..), listThreads, threadStatus)
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..))
import SupervisedCapture (CaptureCaps (..), CapturedOutcome (..), runCaptured)
import System.Environment (getArgs)
import System.IO (BufferMode (LineBuffering), hIsEOF, hSetBuffering, stdin, stdout)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Directory (createDirectory)
import System.Posix.Files (fileExist)
import System.Posix.IO (FdOption (CloseOnExec), queryFdOption)
import System.Posix.Process (getProcessGroupIDOf)
import System.Posix.Types (Fd, ProcessID)
import System.Timeout (timeout)
import Text.Read (readMaybe)

assert :: String -> Bool -> IO ()
assert label ok = unless ok (ioError (userError label))

bounded :: String -> Int -> IO a -> IO a
bounded label seconds action = do
  result <- timeout (seconds * 1000000) action
  case result of
    Just value -> return value
    Nothing -> ioError (userError (label ++ ": exceeded bound"))

octets :: String -> [Word8]
octets = map (fromIntegral . fromEnum)

outPrefix, errPrefix, terminal :: [Word8]
outPrefix = [79,85,84,0,255,128,10]
errPrefix = [69,82,82,255,0,129,10]
terminal = octets "supervisor: tool-terminal si_code si_status 1 0\n"

burstOut, burstErr :: [Word8]
burstOut = concat (replicate 1024 [0..255])
burstErr = concat (replicate 1024 [255,254..0])

complete :: String -> Int -> [Word8] -> Either CaptureFailure DrainOutcome -> IO ()
complete label cap expected verdict = case verdict of
  Left failure -> ioError (userError (label ++ ": " ++ show failure))
  Right value -> do
    assert (label ++ ": exact bytes/prefix") (doKept value == take cap expected)
    assert (label ++ ": exact count") (doTotal value == length expected)
    assert (label ++ ": drained count") (doDrained value == length expected - min cap (length expected))
    assert (label ++ ": capped flag") (doCapped value == (length expected > cap))
    assert (label ++ ": EOF, no drain truncation") (doEOF value && not (doHitDrainBound value))

partial :: String -> [Word8] -> Either CaptureFailure DrainOutcome -> IO ()
partial label expected verdict = case verdict of
  Right value -> ioError (userError (label ++ ": expected explicit partial failure, got " ++ show value))
  Left failure -> do
    let value = cfPartial failure
    assert (label ++ ": reason") (not (null (cfReason failure)))
    assert (label ++ ": nonempty exact prefix") (doKept value == expected && doTotal value == length expected)
    assert (label ++ ": truthful partial flags") (not (doEOF value) && not (doHitDrainBound value))
    assert (label ++ ": partial accounting") (doDrained value == 0 && not (doCapped value))

-- Scan a bounded fd namespace without opening /dev/fd (which would add an fd).
-- This covers this harness, whose live budget is far below 512 descriptors.
fds :: IO [Fd]
fds = filterM open [0..511]
  where
    open fd = catch (queryFdOption fd CloseOnExec >> return True) absent
    absent :: IOException -> IO Bool
    absent _ = return False

liveThreads :: IO [String]
liveThreads = do
  threads <- listThreads
  alive <- filterM live threads
  return (sort (map show alive))
  where
    live tid = do
      status <- threadStatus tid
      return (case status of ThreadFinished -> False; ThreadDied -> False; _ -> True)

waitFile :: FilePath -> IO ()
waitFile path = bounded ("fixture marker " ++ path) 3 loop
  where
    loop = do
      exists <- fileExist path
      if exists then return () else threadDelay 10000 >> loop

-- Ledger IDs come only from the closed fixture in its private directory.
-- We never signal these numeric IDs. ESRCH after the documented self-bound
-- or supervisor reap is the evidence; stale/reused IDs fail conservatively.
gone :: ProcessID -> IO Bool
gone pid = catch (getProcessGroupIDOf pid >> return False) absent
  where
    absent :: IOException -> IO Bool
    absent err = if isDoesNotExistError err then return True else throwIO err

cleanupEvidence :: FilePath -> IO ()
cleanupEvidence directory = forM_ ["tool.pid", "holder.pid", "supervisor.pid"] $ \name -> do
  let path = directory ++ "/" ++ name
  exists <- fileExist path
  if not exists then return () else do
    raw <- readFile path
    case readMaybe raw of
      Nothing -> ioError (userError ("malformed owned PID ledger: " ++ path))
      Just pid -> do
        bounded ("owned process disappeared " ++ show (pid :: ProcessID)) 5 (loop pid)
        putStrLn ("REAPED " ++ name ++ "=" ++ show pid)
  where
    loop pid = do
      absent <- gone pid
      if absent then return () else threadDelay 20000 >> loop pid

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of
    [supervisor, python, fixture, owned] -> check supervisor python fixture owned
    _ -> ioError (userError "expected SUPERVISOR PYTHON FIXTURE OWNED_RUN_DIR")

check :: FilePath -> FilePath -> FilePath -> FilePath -> IO ()
check supervisor python fixture owned = do
  assert "caller stdin is DEVNULL/EOF" =<< hIsEOF stdin
  createDirectory owned 0o700
  let full = CaptureCaps 1048576 1048576 1048576 1048576
      request mode directory limit adapter = SupervisedRequest supervisor python [fixture, mode, directory] limit 4 adapter
      run name mode caps limit adapter = do
        let directory = owned ++ "/" ++ name
        createDirectory directory 0o700
        start <- getMonotonicTime
        value <- bounded name 16 (runCaptured (request mode directory limit adapter) caps)
        end <- getMonotonicTime
        writeFile (directory ++ "/outcome.txt") (show value ++ "\n")
        putStrLn (name ++ " process=" ++ show (coProc value) ++ " seconds=" ++ show (end-start))
        return (directory, value)
      success name = do
        (directory, value) <- run name "stdin" full 2 3
        assert (name ++ ": ProcOk") (coProc value == ProcOk)
        complete (name ++ ": stdout") 1048576 outPrefix (coStdout value)
        complete (name ++ ": stderr + frozen diagnostics") 1048576 (errPrefix ++ terminal) (coStderr value)
        cleanupEvidence directory
  -- Warm RTS event-manager resources before the leak baseline.
  success "warmup"
  beforeFds <- fds
  beforeThreads <- liveThreads
  success "consecutive-1"
  success "consecutive-2"
  (burstDir, burst) <- run "concurrent-binary" "burst" full 3 4
  assert "burst: ProcOk" (coProc burst == ProcOk)
  complete "burst stdout" 1048576 burstOut (coStdout burst)
  complete "burst stderr including diagnostics" 1048576 (burstErr ++ terminal) (coStderr burst)
  cleanupEvidence burstDir
  (prefixDir, prefixValue) <- run "prefix-full-drain" "burst" (CaptureCaps 257 1048576 257 1048576) 3 4
  assert "prefix: ProcOk" (coProc prefixValue == ProcOk)
  complete "prefix stdout" 257 burstOut (coStdout prefixValue)
  complete "prefix stderr" 257 (burstErr ++ terminal) (coStderr prefixValue)
  cleanupEvidence prefixDir
  (capDir, capped) <- run "drain-bound" "burst" (CaptureCaps 257 0 257 0) 3 4
  assert "drain-bound: ProcOk" (coProc capped == ProcOk)
  forM_ [("stdout", burstOut, coStdout capped), ("stderr", burstErr, coStderr capped)] $ \(label, expected, verdict) ->
    case verdict of
      Left failure -> ioError (userError (label ++ ": " ++ show failure))
      Right value -> do
        assert (label ++ ": drain-bound prefix") (doKept value == take 257 expected)
        assert (label ++ ": explicit truncated flag") (doHitDrainBound value && not (doEOF value) && doCapped value)
        -- Frozen Capture contract: a read consumes at most 4096 octets.
        assert (label ++ ": overshoot/count") (doTotal value > 257 && doTotal value <= 257 + 4096 && doDrained value == doTotal value - 257)
  cleanupEvidence capDir
  (slowDir, slowValue) <- run "healthy-over-five-seconds" "slow" full 8 9
  assert "healthy long tool: ProcOk" (coProc slowValue == ProcOk)
  complete "healthy late stdout" 1048576 (outPrefix ++ octets "lateOUT\NUL\255") (coStdout slowValue)
  complete "healthy late stderr" 1048576 (errPrefix ++ octets "lateERR\255\NUL" ++ terminal) (coStderr slowValue)
  cleanupEvidence slowDir
  (deadlineDir, deadlineValue) <- run "deadline" "deadline" full 0.3 2
  assert "deadline: ProcTimeout" (coProc deadlineValue == ProcTimeout)
  complete "deadline stdout" 1048576 outPrefix (coStdout deadlineValue)
  complete "deadline exact stderr" 1048576 (errPrefix ++ octets "supervisor: timeout-ms-exceeded 300 0\nsupervisor: timeout; tool contained\n") (coStderr deadlineValue)
  cleanupEvidence deadlineDir
  (holderDir, holder) <- run "owned-holder-escalation" "holder" full 20 1
  assert "escalation must refuse unproven containment" (case coProc holder of ProcRefused why -> not (null why); _ -> False)
  partial "holder stdout deadline" outPrefix (coStdout holder)
  partial "holder stderr deadline" errPrefix (coStderr holder)
  cleanupEvidence holderDir
  let abandonDir = owned ++ "/async-abandon"
  createDirectory abandonDir 0o700
  finished <- newEmptyMVar
  worker <- forkIO $ do
    result <- try (runCaptured (request "abandon" abandonDir 20 20) full) :: IO (Either SomeException CapturedOutcome)
    putMVar finished result
  waitFile (abandonDir ++ "/ready")
  marker <- readFile (abandonDir ++ "/ready")
  assert "abandonment follows emitted nonempty prefixes" (marker == "nonempty stdout and stderr emitted\n")
  threadDelay 100000
  bounded "deliver ThreadKilled" 12 (killThread worker)
  abandoned <- bounded "async completion" 2 (takeMVar finished)
  writeFile (abandonDir ++ "/outcome.txt") (show abandoned ++ "\n")
  assert "genuine async abandonment propagates ThreadKilled" (case abandoned of Left err -> fromException err == Just ThreadKilled; Right _ -> False)
  cleanupEvidence abandonDir
  -- Immediate reuse exercises descriptor-number reuse after async cleanup.
  success "after-async"
  threadDelay 100000
  afterFds <- fds
  afterThreads <- liveThreads
  writeFile (owned ++ "/leaks.txt") (show (beforeFds, afterFds, beforeThreads, afterThreads) ++ "\n")
  assert "no leaked descriptors" (beforeFds == afterFds)
  assert "no leaked Haskell threads" (beforeThreads == afterThreads)
  putStrLn "PASS 11 live cases: exact binary streams, bounded partials, healthy >5s tool, deadlines, escalation, async cleanup/reuse, consecutive calls, fd/thread/process checks"
