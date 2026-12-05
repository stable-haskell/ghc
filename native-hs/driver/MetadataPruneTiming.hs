{-# LANGUAGE ScopedTypeVariables #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Opt-in monotonic phase timing for the private metadata-prune helper CLI.
-- Its internal phases separate outer parsing, inner canonical validation,
-- reachability/filter counts, and output rendering. The parser checks the
-- complete outer input; inner round trips validate complete embedded docs.
-- Filtered link fields remain lazy until rendering, and timing does not walk
-- decoded strings or identity keys a second time.
module MetadataPruneTiming
  ( TimingLog
  , TimingEvent (..)
  , newTimingLog
  , parseTimingFlag
  , timedPhase
  , timedPhaseWith
  , readTimingEvents
  , emitTiming
  ) where

import Control.Exception
  ( IOException, SomeAsyncException, SomeException, catch, fromException, throwIO, try )
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import GHC.Clock (getMonotonicTimeNSec)
import System.IO (hFlush, hPutStrLn, stderr)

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
--
-- B3: INLINE so the default-off lane inlines away instead of
-- allocating a wrapper closure per timed phase.
{-# INLINE timedPhase #-}
timedPhase
  :: forall a. Maybe TimingLog
  -> String
  -> Integer
  -> (a -> (String, Integer))
  -> IO a
  -> IO a
timedPhase Nothing _ _ _ action = action
timedPhase timing@(Just _) name bytesIn classify action =
  timedPhaseWith writeTimingLine timing name bytesIn classify action

-- | Narrow output-injection seam for focused ordering and interruption
-- controls. Production always uses 'writeTimingLine', which flushes stderr.
timedPhaseWith
  :: forall a. (String -> IO ())
  -> Maybe TimingLog
  -> String
  -> Integer
  -> (a -> (String, Integer))
  -> IO a
  -> IO a
timedPhaseWith _ Nothing _ _ _ action = action
timedPhaseWith writeLine (Just (TimingLog events)) name bytesIn classify action = do
  writeLine (renderStart name bytesIn)
  start <- getMonotonicTimeNSec
  result <- try action :: IO (Either SomeException a)
  case result of
    Left exception -> case fromException exception :: Maybe SomeAsyncException of
      Just asyncException -> throwIO asyncException
      Nothing -> do
        end <- getMonotonicTimeNSec
        let elapsed = toInteger (end - start)
        recordEnd writeLine events name "exception" elapsed bytesIn 0
        throwIO exception
    Right value -> do
      end <- getMonotonicTimeNSec
      let elapsed = toInteger (end - start)
      let (status, bytesOut) = classify value
      recordEnd writeLine events name status elapsed bytesIn bytesOut
      pure value

recordEnd
  :: (String -> IO ())
  -> IORef [TimingEvent]
  -> String
  -> String
  -> Integer
  -> Integer
  -> Integer
  -> IO ()
recordEnd writeLine events name status elapsed bytesIn bytesOut = do
  let event = TimingEvent name status elapsed bytesIn bytesOut
  appendEvent events event
  writeLine (renderEnd event)

appendEvent :: IORef [TimingEvent] -> TimingEvent -> IO ()
appendEvent events event = atomicModifyIORef' events (\prior -> (event : prior, ()))

readTimingEvents :: TimingLog -> IO [TimingEvent]
readTimingEvents (TimingLog events) = reverse <$> readIORef events

-- | Timing output is opt-in and best-effort so a closed diagnostic stream
-- cannot change the helper's exit status or publication result.
emitTiming :: Maybe TimingLog -> IO ()
emitTiming Nothing = pure ()
emitTiming (Just _) = writeTimingLine "metadata-prune-timing: rts_heap_stats=not_collected"

renderStart :: String -> Integer -> String
renderStart name bytesIn =
  "metadata-prune-timing: event=start phase=" ++ name
    ++ " input_bytes=" ++ show bytesIn

renderEnd :: TimingEvent -> String
renderEnd event =
  "metadata-prune-timing: phase=" ++ phase event
    ++ " event=end"
    ++ " outcome=" ++ outcome event
    ++ " elapsed_ns=" ++ show (elapsedNanoseconds event)
    ++ " input_bytes=" ++ show (inputBytes event)
    ++ " output_bytes=" ++ show (outputBytes event)

writeTimingLine :: String -> IO ()
writeTimingLine line = (hPutStrLn stderr line >> hFlush stderr) `catch` ignoreDiagnosticFailure

ignoreDiagnosticFailure :: IOException -> IO ()
ignoreDiagnosticFailure _ = pure ()
