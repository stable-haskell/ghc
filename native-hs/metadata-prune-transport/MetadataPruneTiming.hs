{-# LANGUAGE ScopedTypeVariables #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Opt-in monotonic phase timing for the private metadata-prune helper CLI.
module MetadataPruneTiming
  ( TimingLog
  , TimingEvent (..)
  , newTimingLog
  , parseTimingFlag
  , timedPhase
  , readTimingEvents
  , emitTiming
  ) where

import Control.Exception (SomeException, catch, throwIO, try)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import GHC.Clock (getMonotonicTimeNSec)
import System.IO (hPutStrLn, stderr)
import System.IO.Error (IOException)

newtype TimingLog = TimingLog (IORef [TimingEvent])

data TimingEvent = TimingEvent
  { phase :: String
  , outcome :: String
  , elapsedNanoseconds :: Integer
  , inputBytes :: Integer
  , outputBytes :: Integer
  } deriving (Eq, Show)

newTimingLog :: IO TimingLog
newTimingLog = TimingLog <$> newIORef []

parseTimingFlag :: Maybe String -> Bool
parseTimingFlag (Just "1") = True
parseTimingFlag _ = False

-- | Run an action unchanged when timing is disabled. With a log, record both
-- returned outcomes and exceptions, then rethrow the original exception.
timedPhase
  :: forall a. Maybe TimingLog
  -> String
  -> Integer
  -> (a -> (String, Integer))
  -> IO a
  -> IO a
timedPhase Nothing _ _ _ action = action
timedPhase (Just (TimingLog events)) name bytesIn classify action = do
  start <- getMonotonicTimeNSec
  result <- try action :: IO (Either SomeException a)
  end <- getMonotonicTimeNSec
  let elapsed = toInteger (end - start)
  case result of
    Left exception -> do
      appendEvent events (TimingEvent name "exception" elapsed bytesIn 0)
      throwIO exception
    Right value -> do
      let (status, bytesOut) = classify value
      appendEvent events (TimingEvent name status elapsed bytesIn bytesOut)
      pure value

appendEvent :: IORef [TimingEvent] -> TimingEvent -> IO ()
appendEvent events event = atomicModifyIORef' events (\prior -> (event : prior, ()))

readTimingEvents :: TimingLog -> IO [TimingEvent]
readTimingEvents (TimingLog events) = reverse <$> readIORef events

-- | Timing output is opt-in and best-effort so a closed diagnostic stream
-- cannot change the helper's exit status or publication result.
emitTiming :: Maybe TimingLog -> IO ()
emitTiming Nothing = pure ()
emitTiming (Just logValue) = do
  events <- readTimingEvents logValue
  mapM_ (hPutStrLn stderr . renderEvent) events `catch` ignoreDiagnosticFailure
  hPutStrLn stderr "metadata-prune-timing: rts_heap_stats=unavailable"
    `catch` ignoreDiagnosticFailure

renderEvent :: TimingEvent -> String
renderEvent event =
  "metadata-prune-timing: phase=" ++ phase event
    ++ " outcome=" ++ outcome event
    ++ " elapsed_ns=" ++ show (elapsedNanoseconds event)
    ++ " input_bytes=" ++ show (inputBytes event)
    ++ " output_bytes=" ++ show (outputBytes event)

ignoreDiagnosticFailure :: IOException -> IO ()
ignoreDiagnosticFailure _ = pure ()
