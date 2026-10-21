-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused regression checks for the untimed mandatory fallback
-- ('withUntimedFallback'): a timing/diagnostic fault at a phase
-- BEGIN/END -- including an async fault surfacing from the sink, which
-- 'withPhase' propagates without running the owned body -- must still
-- run the owned cleanup before the original exception propagates.
-- The legs pin the exact production shapes: the supervised-reap entry
-- ('cancelAndReap' runs the same untimed core for the attempt and the
-- fallback) and the boot-validator cleanup 'finally' (restore then
-- remove as one untimed core). No child process is spawned and no
-- filesystem is touched: the owned child is modelled by a thread the
-- fallback kills and joins, and the stage restore/removal by ordered
-- flags. Base-only imports; strict pinned GHC -Wall -Werror with -i
-- boot-phase-timing and -i native-pipeline, mirroring
-- BootPhaseTimingCheck.
module Main where

import BootPhaseTiming (withUntimedFallback)
import Control.Concurrent
  ( forkIO
  , killThread
  , newEmptyMVar
  , putMVar
  , takeMVar
  )
import Control.Exception
  ( AsyncException (..)
  , SomeException
  , finally
  , fromException
  , mask
  , throwIO
  , throwTo
  , toException
  , try
  )
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import PipelineTiming
  ( Phase (..)
  , Timing
  , TimingEvent (..)
  , TimingExit (Raised, Returned)
  , noTiming
  , timingWithClock
  )
import System.Exit (exitFailure)

main :: IO ()
main = do
  failures <- sequence
    [ beginAsyncSkipsTimedBodyRunsFallbackAndPropagates
    , endAsyncAfterSuccessStillRunsFallback
    , syncBodyFailureRethrowsOriginalAfterFallback
    , fallbackThrowPreservesOriginal
    , successPathRunsCoreOnceWithNoFallback
    , genuineDeliveryReapsOwnedChildAndPropagates
    , cleanupModelRestoresAndRemoves
    ]
  if sum failures == 0 then pure () else exitFailure

check :: String -> Bool -> IO Int
check label passed = do
  putStrLn ((if passed then "PASS " else "FAIL ") ++ label)
  pure (if passed then 0 else 1)

-- | Async shaped exactly as the RTS delivers it. 'ThreadKilled' is an
-- 'AsyncException', so 'toException' already keys the
-- 'SomeAsyncException' layer (via 'asyncExceptionToException') that the
-- 'diagnostic' gate inside 'withPhase' matches on -- the same layer
-- 'throwTo'/'killThread' delivery carries. A synchronous exception
-- would take the swallowed-sink path instead of exercising this one.
injectedAsync :: SomeException
injectedAsync = toException ThreadKilled

-- | Observation that throws the injected async on matching events and
-- records every other event in order.
faultTiming :: (TimingEvent -> Bool) -> IORef [TimingEvent] -> Timing
faultTiming isFault events =
  timingWithClock (return 0) $ \event ->
    if isFault event
      then throwIO injectedAsync
      else modifyIORef' events (++ [event])

isBegin :: TimingEvent -> Bool
isBegin event = case event of
  TimingBegin _ _ -> True
  _ -> False

isEnd :: TimingEvent -> Bool
isEnd event = case event of
  TimingEnd _ _ _ _ -> True
  _ -> False

benignTiming :: IORef [TimingEvent] -> Timing
benignTiming events =
  timingWithClock (return 0) (\event -> modifyIORef' events (++ [event]))

propagatedKill :: Either SomeException () -> Bool
propagatedKill outcome = case outcome of
  Left err -> fromException err == Just ThreadKilled
  Right _ -> False

-- | BEGIN-sink async (the reap-entry / cleanup-finally shape): the
-- timed body never runs, the untimed fallback runs, and the original
-- async propagates with no phase END recorded.
beginAsyncSkipsTimedBodyRunsFallbackAndPropagates :: IO Int
beginAsyncSkipsTimedBodyRunsFallbackAndPropagates = do
  events <- newIORef []
  timedRan <- newIORef False
  fallbackRan <- newIORef False
  outcome <- try (withUntimedFallback (faultTiming isBegin events) BootJavaSupervisorReap
    (writeIORef timedRan True)
    (writeIORef fallbackRan True)) :: IO (Either SomeException ())
  recorded <- readIORef events
  ranTimed <- readIORef timedRan
  ranFallback <- readIORef fallbackRan
  check "BEGIN-sink async skips the timed body, runs the fallback, and still propagates"
    (not ranTimed && ranFallback && propagatedKill outcome && null recorded)

-- | END-sink async after a successful body: the body ran once, the
-- fallback still reruns the owned core, and the async (not the value)
-- is the outcome.
endAsyncAfterSuccessStillRunsFallback :: IO Int
endAsyncAfterSuccessStillRunsFallback = do
  events <- newIORef []
  bodyCount <- newIORef (0 :: Int)
  fallbackCount <- newIORef (0 :: Int)
  outcome <- try (withUntimedFallback (faultTiming isEnd events) BootJavaSupervisorReap
    (modifyIORef' bodyCount (+ 1))
    (modifyIORef' fallbackCount (+ 1))) :: IO (Either SomeException ())
  recorded <- readIORef events
  bodyRuns <- readIORef bodyCount
  fallbackRuns <- readIORef fallbackCount
  check "END-sink async after success still runs the fallback and propagates"
    ( bodyRuns == 1 && fallbackRuns == 1 && propagatedKill outcome
      && recorded == [TimingBegin BootJavaSupervisorReap 0]
    )

-- | Sync body failure: the fallback still runs, but the ORIGINAL sync
-- error (not the fallback's outcome) propagates and the interval
-- still closes as Raised. Sync product semantics are unchanged.
syncBodyFailureRethrowsOriginalAfterFallback :: IO Int
syncBodyFailureRethrowsOriginalAfterFallback = do
  events <- newIORef []
  fallbackRan <- newIORef False
  outcome <- try (withUntimedFallback (benignTiming events) BootJavaCleanup
    (throwIO (userError "product"))
    (writeIORef fallbackRan True)) :: IO (Either SomeException ())
  recorded <- readIORef events
  ranFallback <- readIORef fallbackRan
  let preserved = case outcome of
        Left err -> show err == "user error (product)"
        Right _ -> False
  check "sync body failure still runs the fallback and rethrows the original"
    ( ranFallback && preserved
      && recorded == [ TimingBegin BootJavaCleanup 0
                     , TimingEnd BootJavaCleanup 0 0 Raised
                     ]
    )

-- | Fallback-throws regression: even when the masked fallback itself
-- throws synchronously, the ORIGINAL exception still propagates (the
-- fallback is best-effort, never a replacement). The fallback-ran flag
-- is the retained evidence that the fallback ran and failed. On the
-- old unguarded 'mask_' fallback this leg fails with the fallback's
-- own "user error (fallback)" instead of the original.
fallbackThrowPreservesOriginal :: IO Int
fallbackThrowPreservesOriginal = do
  events <- newIORef []
  fallbackRan <- newIORef False
  outcome <- try (withUntimedFallback (benignTiming events) BootJavaCleanup
    (throwIO (userError "product"))
    (writeIORef fallbackRan True >> throwIO (userError "fallback"))) :: IO (Either SomeException ())
  recorded <- readIORef events
  ranFallback <- readIORef fallbackRan
  let preserved = case outcome of
        Left err -> show err == "user error (product)"
        Right _ -> False
  check "fallback that throws still preserves the original exception"
    ( ranFallback && preserved
      && recorded == [ TimingBegin BootJavaCleanup 0
                     , TimingEnd BootJavaCleanup 0 0 Raised
                     ]
    )

-- | Success path: the value passes through, the fallback never runs,
-- the interval closes as Returned, and 'noTiming' stays the identity.
successPathRunsCoreOnceWithNoFallback :: IO Int
successPathRunsCoreOnceWithNoFallback = do
  events <- newIORef []
  fallbackRan <- newIORef False
  let fallback = writeIORef fallbackRan True >> return "unused"
  value <- withUntimedFallback (benignTiming events) BootJava (pure "ok") fallback
  valueOff <- withUntimedFallback noTiming BootJava (pure "ok") fallback
  recorded <- readIORef events
  ranFallback <- readIORef fallbackRan
  check "success passes the value through with no fallback and noTiming stays identity"
    ( value == "ok" && valueOff == "ok" && not ranFallback
      && recorded == [TimingBegin BootJava 0, TimingEnd BootJava 0 0 Returned]
    )

-- | Genuine external async into the timed body (the owned-child
-- shape): 'throwTo' kills the worker while it blocks in the timed
-- body; the fallback kills and joins the owned thread, then the kill
-- propagates. The setup runs masked and publishes a readiness
-- handshake inside the masked region, which the parent waits on before
-- 'throwTo': the kill can only land inside the timed body, never
-- before the 'try' handler is installed or the model child published
-- (which used to hang the parent on 'outcomeBox'). The died-box join
-- stays bounded by the fallback guarantee.
genuineDeliveryReapsOwnedChildAndPropagates :: IO Int
genuineDeliveryReapsOwnedChildAndPropagates = do
  events <- newIORef []
  reaped <- newIORef False
  go <- newEmptyMVar
  ready <- newEmptyMVar
  outcomeBox <- newEmptyMVar
  worker <- forkIO $ mask $ \restore -> do
    died <- newEmptyMVar
    child <- forkIO ((takeMVar go >> return ()) `finally` putMVar died ())
    -- Handshake inside the masked region: 'throwTo' cannot land before
    -- the 'try' below is installed, and 'putMVar outcomeBox' below runs
    -- masked once the kill is caught, so the parent never blocks forever.
    putMVar ready ()
    result <- try (restore (withUntimedFallback (benignTiming events) BootJavaSupervisorReap
      (takeMVar go)
      (killThread child >> takeMVar died >> writeIORef reaped True)))
    putMVar outcomeBox result
  takeMVar ready
  throwTo worker ThreadKilled
  outcome <- takeMVar outcomeBox
  wasReaped <- readIORef reaped
  check "genuine delivery reaps the owned child, then the kill propagates"
    (wasReaped && propagatedKill outcome)

-- | Cleanup-core shape (the boot-validator 'finally': restore then
-- remove as one core) under BEGIN-sink async: the core runs exactly
-- once -- via the fallback -- and the async propagates.
cleanupModelRestoresAndRemoves :: IO Int
cleanupModelRestoresAndRemoves = do
  events <- newIORef []
  runs <- newIORef (0 :: Int)
  restored <- newIORef False
  removed <- newIORef ([] :: [String])
  let cleanupCore = do
        modifyIORef' runs (+ 1)
        writeIORef restored True
        writeIORef removed ["snap"]
  outcome <- try (withUntimedFallback (faultTiming isBegin events) BootJavaCleanup
    cleanupCore cleanupCore) :: IO (Either SomeException ())
  runCount <- readIORef runs
  wasRestored <- readIORef restored
  wasRemoved <- readIORef removed
  check "cleanup BEGIN async restores and removes exactly once before propagating"
    ( runCount == 1 && wasRestored && wasRemoved == ["snap"]
      && propagatedKill outcome
    )
