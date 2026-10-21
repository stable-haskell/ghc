-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE DeriveDataTypeable #-}
module Main (main) where

import Control.Concurrent
  ( MVar
  , ThreadId
  , forkIO
  , newEmptyMVar
  , putMVar
  , takeMVar
  , tryPutMVar
  , yield
  )
import Control.Exception
  ( AsyncException (ThreadKilled)
  , Exception
  , SomeException
  , finally
  , fromException
  , throwTo
  , try
  , uninterruptibleMask_
  )
import Data.Typeable (Typeable)
import Data.IORef (newIORef, readIORef, writeIORef)
import GHC.Conc.Sync
  ( BlockReason (BlockedOnException, BlockedOnMVar)
  , ThreadStatus (..)
  , threadStatus
  )
import System.Exit (exitFailure)
import System.Timeout (timeout)

data Marker = FirstRequest | SecondRequest
  deriving (Eq, Show, Typeable)

instance Exception Marker

check :: String -> Bool -> IO Bool
check label passed = do
  putStrLn ((if passed then "ok " else "FAIL ") ++ label)
  pure passed

within :: String -> IO a -> IO a
within label action = do
  result <- timeout 5000000 action
  case result of
    Just value -> pure value
    Nothing -> ioError (userError ("timed out: " ++ label))

takeWithin :: String -> MVar a -> IO a
takeWithin label cell = within label (takeMVar cell)

waitBlocked :: ThreadId -> BlockReason -> Int -> IO Bool
waitBlocked tid reason = go
  where
    go 0 = pure False
    go remaining = do
      status <- threadStatus tid
      case status of
        ThreadBlocked actual | actual == reason -> pure True
        ThreadFinished -> pure False
        ThreadDied -> pure False
        _ -> yield >> go (remaining - 1)

waitFinished :: ThreadId -> Int -> IO Bool
waitFinished tid = go
  where
    go 0 = pure False
    go remaining = do
      status <- threadStatus tid
      case status of
        ThreadFinished -> pure True
        ThreadDied -> pure True
        _ -> yield >> go (remaining - 1)

markerIs :: Marker -> Either SomeException a -> Bool
markerIs expected outcome = case outcome of
  Left exception -> fromException exception == Just expected
  Right _ -> False

reap :: ThreadId -> IO ()
reap tid = do
  finished <- waitFinished tid 100000
  if finished
    then pure ()
    else do
      _ <- timeout 1000000 (throwTo tid ThreadKilled)
      finishedAfterKill <- waitFinished tid 100000
      if finishedAfterKill
        then pure ()
        else ioError (userError "owned worker survived bounded cleanup")

-- A target blocked on an interruptible MVar must receive E1 and release
-- throwTo's sender. This is the independent positive delivery control.
deliveryControl :: IO [Bool]
deliveryControl = do
  gate <- newEmptyMVar
  ready <- newEmptyMVar
  outcomeBox <- newEmptyMVar
  target <- forkIO $ do
    putMVar ready ()
    outcome <- try (takeMVar gate) :: IO (Either SomeException ())
    putMVar outcomeBox outcome
  let cleanup = do
        _ <- tryPutMVar gate ()
        reap target
  (do
      takeWithin "delivery target ready" ready
      parked <- within "delivery target reaches MVar wait" (waitBlocked target BlockedOnMVar 100000)
      sent <- if parked then within "synchronous E1 delivery" (throwTo target FirstRequest) else pure ()
      outcome <- takeWithin "delivery target result" outcomeBox
      finished <- within "delivery target finishes" (waitFinished target 100000)
      sequence
        [ check "interruptible blocked target reaches the observed MVar wait" parked
        , check "synchronous E1 delivery returns after target receives it" (parked && sent == ())
        , check "target catches the exact E1 request" (markerIs FirstRequest outcome)
        , check "positive-control target exits" finished
        ]) `finally` cleanup

-- T is actually blocked in an uninterruptible MVar wait. S's synchronous
-- throwTo(E1) is observed blocked on the pinned BlockedOnException status.
-- U then sends E2 to S, which interrupts that wait. Only after S catches E2
-- do we release T. The final result distinguishes a canceled E1 from one
-- incorrectly retained for delivery when T leaves its mask.
cancellationControl :: IO [Bool]
cancellationControl = do
  gate <- newEmptyMVar
  targetReady <- newEmptyMVar
  targetOutcomeBox <- newEmptyMVar
  senderOutcomeBox <- newEmptyMVar
  target <- forkIO $ do
    putMVar targetReady ()
    outcome <- try (uninterruptibleMask_ (takeMVar gate)) :: IO (Either SomeException ())
    putMVar targetOutcomeBox outcome
  senderRef <- newIORef Nothing
  let cleanup = do
        _ <- tryPutMVar gate ()
        sender <- readIORef senderRef
        (case sender of
          Just tid -> reap tid
          Nothing -> pure ()) `finally` reap target
  (`finally` cleanup) $ do
    takeWithin "masked target ready" targetReady
    targetParked <- within "target reaches uninterruptible MVar wait"
        (waitBlocked target BlockedOnMVar 100000)
    sender <- forkIO $ do
      result <- try (throwTo target FirstRequest) :: IO (Either SomeException ())
      putMVar senderOutcomeBox result
    writeIORef senderRef (Just sender)
    senderParked <- within "sender reaches throwTo wait"
        (waitBlocked sender BlockedOnException 100000)
    -- The target is still uninterruptibly parked, so E1 cannot complete here.
    targetStillParkedBeforeE2 <- within "target remains parked before E2"
        (waitBlocked target BlockedOnMVar 100000)
    secondSenderReturned <- within "E2 delivery interrupts blocked throwTo"
        (throwTo sender SecondRequest)
    senderOutcome <- takeWithin "sender catches E2" senderOutcomeBox
    senderFinished <- within "sender exits after E2" (waitFinished sender 100000)
    targetStillParkedAfterE2 <- within "target remains parked after sender cancellation"
        (waitBlocked target BlockedOnMVar 100000)
    _ <- tryPutMVar gate ()
    targetOutcome <- takeWithin "target completes after gate release" targetOutcomeBox
    targetFinished <- within "target exits after gate release" (waitFinished target 100000)
    sequence
      [ check "target reaches MVar wait before the first request" targetParked
      , check "sender blocks in throwTo(E1) while target is masked" senderParked
      , check "target stays parked while E1 is pending" targetStillParkedBeforeE2
      , check "synchronous E2 delivery returns after interrupting S" (secondSenderReturned == ())
      , check "S catches the exact E2 while waiting to deliver E1"
          (markerIs SecondRequest senderOutcome)
      , check "S exits after handling E2" senderFinished
      , check "E1 cancellation does not unlink T's independent MVar wait"
          targetStillParkedAfterE2
      , check "T leaves the wait normally; canceled E1 is not delivered"
          (case targetOutcome of
            Right () -> True
            Left _ -> False)
      , check "T exits after the gate is released" targetFinished
      ]

main :: IO ()
main = do
  positive <- deliveryControl
  canceled <- cancellationControl
  if and (positive ++ canceled) then pure () else exitFailure
