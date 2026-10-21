-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Owned-resource probe: a REAL stage directory restored and REAL
-- snapshot files removed through the cleanup core while async propagates.
--
-- SOURCE ONLY, UNRUN. The probe builds a real 0700 stage with real
-- snapshot files, locks it (0500, the tripwire shape), then runs the
-- exact cleanup core the boot validator uses on the exception path
-- ('restoreStageWritable' then 'cleanupSnapshots' as one untimed core)
-- under a hostile BEGIN sink: the timed attempt never runs, the masked
-- fallback restores owner-write and removes the copies, and the original
-- async propagates. Assertions are on real filesystem state (mode bits
-- back to 0700, snapshot paths gone, core ran exactly once via the
-- fallback) and on the propagated async -- never on model flags alone.
--
-- Toolchain (mirrors BootValidatorSnapshotTimingCheck): pinned oracle
-- GHC, @ghc --make -Wall -Werror@, deps base + directory + filepath +
-- unix, -i boot-validator-cli + boot-phase-timing + native-pipeline. No
-- arguments, no network, no child processes; the stage lives under the
-- system temporary directory with a pid-scoped name and is removed
-- afterwards. No timing or speed claim is made.
module Main where

import BootPhaseTiming (withUntimedFallback)
import BootValidatorSnapshot (cleanupSnapshots, lockStageForChild, restoreStageWritable)
import Control.Exception
  ( AsyncException (ThreadKilled)
  , SomeException
  , fromException
  , throwIO
  , toException
  , try
  )
import Data.Bits ((.&.))
import Data.IORef (modifyIORef', newIORef, readIORef)
import PipelineTiming (Phase (BootJavaCleanup), Timing, TimingEvent (..), timingWithClock)
import System.Directory (createDirectory, getTemporaryDirectory, removeDirectoryRecursive)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.Posix.Files (fileExist, fileMode, getSymbolicLinkStatus, setFileMode)
import System.Posix.Process (getProcessID)

check :: String -> Bool -> IO Int
check label passed = do
  putStrLn ((if passed then "PASS " else "FAIL ") ++ label)
  pure (if passed then 0 else 1)

-- | Async shaped exactly as the RTS delivers it: 'toException' on the
-- 'AsyncException' already keys the 'SomeAsyncException' layer the
-- 'diagnostic' gate inside 'withPhase' matches on.
injectedAsync :: SomeException
injectedAsync = toException ThreadKilled

faultBegin :: Timing
faultBegin = timingWithClock (return 0) $ \event -> case event of
  TimingBegin _ _ -> throwIO injectedAsync
  _ -> return ()

propagatedKill :: Either SomeException () -> Bool
propagatedKill outcome = case outcome of
  Left err -> fromException err == Just ThreadKilled
  Right _ -> False

modeOf :: FilePath -> IO Int
modeOf path = do
  st <- getSymbolicLinkStatus path
  return (fromIntegral (fileMode st) .&. 0o777)

main :: IO ()
main = do
  failures <- sequence [hostileBeginRestoresAndRemoves]
  if sum failures == 0 then pure () else exitFailure

-- | Hostile BEGIN sink over the real cleanup core: the timed attempt
-- never runs, so the core must run exactly once -- via the fallback --
-- restoring the real stage to 0700 and removing the real snapshots
-- before the original async propagates.
hostileBeginRestoresAndRemoves :: IO Int
hostileBeginRestoresAndRemoves = do
  tmp <- getTemporaryDirectory
  pid <- getProcessID
  let stage = tmp </> ("boot-cleanup-owned-probe-" ++ show pid)
  _ <- try (removeDirectoryRecursive stage) :: IO (Either SomeException ())
  createDirectory stage
  setFileMode stage 0o700
  let snaps = [stage </> "snap-0.jstg", stage </> "snap-1.jstg"]
  mapM_ (\snap -> writeFile snap "snapshot-bytes" >> setFileMode snap 0o400) snaps
  locked <- lockStageForChild stage
  runs <- newIORef (0 :: Int)
  let cleanupCore = do
        modifyIORef' runs (+ 1)
        _ <- restoreStageWritable stage
        cleanupSnapshots snaps
  outcome <- try (withUntimedFallback faultBegin BootJavaCleanup cleanupCore cleanupCore) :: IO (Either SomeException ())
  runCount <- readIORef runs
  mode <- modeOf stage
  gone <- mapM (fmap not . fileExist) snaps
  _ <- try (removeDirectoryRecursive stage) :: IO (Either SomeException ())
  check "hostile BEGIN restores the real stage and removes real snapshots before the async propagates"
    ( locked == Right () && runCount == 1 && mode == 0o700 && and gone && propagatedKill outcome)
