-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused pure checks for the boot-gap timers. No validator
-- process is launched; assertions only cover the existing
-- 'timingWithClock' observation seam through the 'BootPhaseTiming'
-- wrappers, using existing 'Phase' constructors as stand-ins.
module Main where

import BootPhaseTiming
  ( withBootCleanup
  , withBootGap
  , withBootValidationGate
  , withSupervisedReap
  , withSupervisedWait
  )
import Control.Exception (SomeException, throwIO, try)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Word (Word64)
import PipelineTiming
  ( Phase (..)
  , TimingEvent (..)
  , TimingExit (Raised, Returned)
  , noTiming
  , timingWithClock
  )
import System.Exit (exitFailure)

main :: IO ()
main = do
  failures <- sequence
    [ gapPairsBeginEnd
    , gapOrderFollowsNesting
    , defaultOffIsSilent
    , gapExceptionPairsRaised
    ]
  if sum failures == 0 then pure () else exitFailure

check :: String -> Bool -> IO Int
check label passed = do
  putStrLn ((if passed then "PASS " else "FAIL ") ++ label)
  pure (if passed then 0 else 1)

-- | Deterministic clock/sink pair: each clock read ticks by one so
-- BEGIN/END ordering is fully determined.
newProbe :: IO (IO Word64, TimingEvent -> IO (), IO [TimingEvent])
newProbe = do
  tick <- newIORef (0 :: Word64)
  events <- newIORef ([] :: [TimingEvent])
  let clock = do
        value <- readIORef tick
        modifyIORef' tick (+ 1)
        pure value
      emit event = modifyIORef' events (++ [event])
  pure (clock, emit, readIORef events)

gapPairsBeginEnd :: IO Int
gapPairsBeginEnd = do
  (clock, emit, getEvents) <- newProbe
  let timing = timingWithClock clock emit
  _ <- withBootValidationGate timing BootJava (pure ())
  _ <- withSupervisedWait timing BootJava (pure ())
  _ <- withSupervisedReap timing BootJava (pure ())
  _ <- withBootCleanup timing BootJava (pure ())
  _ <- withBootGap timing BootJava (pure ())
  events <- getEvents
  check "each gap wrapper records one BEGIN/END pair"
    (length events == 10 && beginEndPairs (replicate 5 BootJava) events)

gapOrderFollowsNesting :: IO Int
gapOrderFollowsNesting = do
  (clock, emit, getEvents) <- newProbe
  let timing = timingWithClock clock emit
  _ <- withBootGap timing BootJava $ do
    _ <- withBootValidationGate timing BootJavaPreDigest (pure ())
    withSupervisedWait timing BootValidatorSnapshot (pure ())
  events <- getEvents
  check "nested gap timers order outer-BEGIN inner-pairs outer-END"
    (events
      == [ TimingBegin BootJava 0
         , TimingBegin BootJavaPreDigest 1
         , TimingEnd BootJavaPreDigest 2 1 Returned
         , TimingBegin BootValidatorSnapshot 3
         , TimingEnd BootValidatorSnapshot 4 1 Returned
         , TimingEnd BootJava 5 5 Returned
         ])

defaultOffIsSilent :: IO Int
defaultOffIsSilent = do
  -- Under 'noTiming' the wrappers inherit the exact identity from
  -- 'withPhase': values pass through and no event is recorded.
  (clock, emit, getEvents) <- newProbe
  let _ = timingWithClock clock emit `seq` ()
  a <- withBootValidationGate noTiming BootJava (pure "gate")
  b <- withSupervisedWait noTiming BootJava (pure "wait")
  c <- withSupervisedReap noTiming BootJava (pure "reap")
  d <- withBootCleanup noTiming BootJava (pure "cleanup")
  e <- withBootGap noTiming BootJava (pure "gap")
  events <- getEvents
  check "default-off wrappers are silent identity (values pass through)"
    (null events
      && a == "gate" && b == "wait" && c == "reap" && d == "cleanup" && e == "gap")

gapExceptionPairsRaised :: IO Int
gapExceptionPairsRaised = do
  (clock, emit, getEvents) <- newProbe
  let timing = timingWithClock clock emit
  outcome <- try (withBootCleanup timing BootJava (throwIO (userError "boom")))
    :: IO (Either SomeException ())
  events <- getEvents
  let raised = case outcome of
        Left _ -> True
        Right () -> False
  check "exception inside a gap wrapper still pairs BEGIN with a Raised END"
    ( raised && events
      == [TimingBegin BootJava 0, TimingEnd BootJava 1 1 Raised]
    )

beginEndPairs :: [Phase] -> [TimingEvent] -> Bool
beginEndPairs phases events = case (phases, events) of
  ([], []) -> True
  (phase : restPhases, TimingBegin beginPhase _ : TimingEnd endPhase _ _ Returned : restEvents) ->
    beginPhase == phase && endPhase == phase
      && beginEndPairs restPhases restEvents
  _ -> False
