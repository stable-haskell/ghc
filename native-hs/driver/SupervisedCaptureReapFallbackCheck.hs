-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Owned-resource probe: a REAL supervised child reaped through the
-- untimed fallback when the reap BEGIN diagnostic is hostile.
--
-- SOURCE ONLY, UNRUN. The worker runs 'runCapturedTimed' over a real
-- supervisor+fixture tool with a 'Timing' whose reap-BEGIN sink throws
-- the RTS-shaped async: the timed reap attempt never runs its owned
-- body, the masked untimed fallback ('cancelAndReapCore', the same core
-- the attempt would have run) cancels and reaps the real child, and the
-- original async propagates -- never a refusal value. A genuine external
-- 'throwTo' 'ThreadKilled' starts the unwind while the tool is live
-- (fixture 'ready' marker first); no other signal is used, and the
-- sibling caps discipline is preserved (explicit bounded 1MiB caps).
--
-- What this probe does NOT claim: the DrainJoin interval is absent on
-- this path by construction (the exception skips the post-bracket join
-- and its box collection), and 'joinDrainers' elsewhere joins by bounded
-- 50ms polling -- that is a hang bound, never a speed claim. Async
-- abandonment fd/thread/process accounting stays with the sibling live
-- check and is not repeated here.
--
-- Toolchain (mirrors SupervisedCaptureLiveCheck): pinned oracle GHC,
-- @ghc --make -Wall -Werror -threaded@, deps base + unix, -i
-- driver + native-pipeline. Arguments: ABSOLUTE_SUPERVISOR
-- ABSOLUTE_PYTHON ABSOLUTE_FIXTURE OWNED_RUN_DIR. Run with caller stdin
-- /dev/null, network denied, narrowly allowed fork/exec, wall <=120s.
module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception
  ( AsyncException (ThreadKilled)
  , IOException
  , SomeException
  , catch
  , fromException
  , throwIO
  , throwTo
  , toException
  , try
  )
import Control.Monad (forM_, unless)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import PipelineTiming
  ( Phase (BootJavaSupervisorReap)
  , Timing
  , TimingEvent (..)
  , timingWithClock
  )
import ProcAdapter (SupervisedRequest (..))
import SupervisedCapture (CaptureCaps (..), CapturedOutcome, runCapturedTimed)
import System.Environment (getArgs)
import System.IO (BufferMode (LineBuffering), hIsEOF, hSetBuffering, stdin, stdout)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Directory (createDirectory)
import System.Posix.Files (fileExist)
import System.Posix.Process (getProcessGroupIDOf)
import System.Posix.Types (ProcessID)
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

-- | Async shaped exactly as the RTS delivers it: 'toException' on the
-- 'AsyncException' already keys the 'SomeAsyncException' layer the
-- 'diagnostic' gate inside 'withPhase' matches on.
injectedAsync :: SomeException
injectedAsync = toException ThreadKilled

-- | Hostile reap-BEGIN sink: only the reap BEGIN throws; every other
-- event is recorded. The timed reap attempt therefore never runs its
-- owned body and the masked untimed fallback reaps instead.
faultTiming :: IORef [TimingEvent] -> Timing
faultTiming events =
  timingWithClock (return 0) $ \event -> case event of
    TimingBegin BootJavaSupervisorReap _ -> throwIO injectedAsync
    _ -> modifyIORef' events (++ [event])

propagatedKill :: Either SomeException CapturedOutcome -> Bool
propagatedKill outcome = case outcome of
  Left err -> fromException err == Just ThreadKilled
  Right _ -> False

isReapEnd :: TimingEvent -> Bool
isReapEnd event = case event of
  TimingEnd BootJavaSupervisorReap _ _ _ -> True
  _ -> False

waitFile :: FilePath -> IO ()
waitFile path = bounded ("fixture marker " ++ path) 3 loop
  where
    loop = do
      exists <- fileExist path
      if exists then return () else threadDelay 10000 >> loop

-- Ledger IDs come only from the closed fixture in its private directory.
-- We never signal these numeric IDs. ESRCH after the documented reap is
-- the evidence; stale/reused IDs fail conservatively.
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
  events <- newIORef []
  finished <- newEmptyMVar
  let directory = owned ++ "/reap-fallback"
      caps = CaptureCaps 1048576 1048576 1048576 1048576
      request = SupervisedRequest supervisor python [fixture, "abandon", directory] 20 4 20
  createDirectory directory 0o700
  worker <- forkIO $ do
    result <- try (runCapturedTimed (faultTiming events) request caps) :: IO (Either SomeException CapturedOutcome)
    putMVar finished result
  waitFile (directory ++ "/ready")
  marker <- readFile (directory ++ "/ready")
  assert "abandonment follows emitted nonempty prefixes" (marker == "nonempty stdout and stderr emitted\n")
  threadDelay 100000
  bounded "deliver ThreadKilled" 12 (throwTo worker ThreadKilled)
  outcome <- bounded "async completion" 30 (takeMVar finished)
  writeFile (directory ++ "/outcome.txt") (show outcome ++ "\n")
  assert "hostile reap BEGIN still propagates ThreadKilled" (propagatedKill outcome)
  recorded <- readIORef events
  assert "hostile reap BEGIN records no reap END" (not (any isReapEnd recorded))
  cleanupEvidence directory
  putStrLn "PASS reap-fallback: real child reaped by the untimed fallback, ThreadKilled propagated"
