-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
module MetadataPruneTimingCheck (main) where

import Control.Concurrent
  ( forkIO, newEmptyMVar, putMVar, takeMVar, throwTo )
import Control.Exception
  ( AsyncException (..), IOException, displayException, try )
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import MetadataPruneTiming
  ( TimingEvent (..), emitTiming, newTimingLog, parseTimingFlag
  , readTimingEvents, timedPhase, timedPhaseWith )
import System.Timeout (timeout)

main :: IO ()
main = do
  check "timing is off when unset" (not (parseTimingFlag Nothing))
  check "timing is on only for exact 1" (parseTimingFlag (Just "1"))
  check "other timing values stay off"
    (not (parseTimingFlag (Just "true")) && not (parseTimingFlag (Just "0")))
  logValue <- newTimingLog
  marker <- newIORef False
  value <- timedPhase Nothing "read" 0 (const ("ok", 0)) $ do
    writeIORef marker True
    pure (17 :: Int)
  markerValue <- readIORef marker
  check "disabled timing preserves action result" (value == 17 && markerValue)
  disabledEvents <- readTimingEvents logValue
  check "disabled timing has no events" (null disabledEvents)
  output <- newIORef []
  actionSawStart <- newIORef False
  let capture line = modifyIORef' output (\linesWritten -> linesWritten ++ [line])
  encoded <- timedPhaseWith capture (Just logValue) "reachability_filter" 12
    classifyInt $ do
      beforeAction <- readIORef output
      writeIORef actionSawStart (case beforeAction of
        [startLine] -> "event=start phase=reachability_filter" `isInfixOf` startLine
        _ -> False)
      pure (Right 34)
  events <- readTimingEvents logValue
  linesWritten <- readIORef output
  sawStart <- readIORef actionSawStart
  check "enabled phase records bounded byte/outcome facts"
    (encoded == Right 34 && case events of
      [event] -> phase event == "reachability_filter" && outcome event == "planned"
        && elapsedNanoseconds event >= 0 && inputBytes event == 12 && outputBytes event == 34
      _ -> False)
  check "phase start is emitted before end with explicit start marker"
    (sawStart && (case linesWritten of
      [startLine, endLine] -> "event=start phase=reachability_filter" `isInfixOf` startLine
        && "phase=reachability_filter event=end" `isInfixOf` endLine
      _ -> False))
  refused <- timedPhaseWith capture (Just logValue) "reachability_filter" 12
    classifyInt (pure (Left "bad export"))
  refusedEvents <- readTimingEvents logValue
  refusalLines <- readIORef output
  check "plan refusal value and diagnostic outcome are preserved"
    (refused == Left "bad export" && case reverse refusedEvents of
      event : _ -> outcome event == "refused" && inputBytes event == 12 && outputBytes event == 0
      [] -> False)
  check "failure still has a start and refused end record"
    (case refusalLines of
      [_, _, startLine, endLine] -> "event=start phase=reachability_filter" `isInfixOf` startLine
        && "outcome=refused" `isInfixOf` endLine
      _ -> False)
  syncFailure <- try (timedPhaseWith capture (Just logValue) "publish" 34
    (const ("published", 34)) (ioError (userError "expected test exception")))
    :: IO (Either IOException ())
  afterFailure <- readTimingEvents logValue
  check "publication exception is rethrown with its diagnostic and recorded"
    (case (syncFailure, reverse afterFailure) of
      (Left exception, event : _) ->
        "expected test exception" `isInfixOf` displayException exception
          && phase event == "publish" && outcome event == "exception"
          && inputBytes event == 34 && outputBytes event == 0
      _ -> False)
  asyncOutcome <- asyncControl
  check "async exception identity is rethrown and leaves only incomplete start"
    asyncOutcome
  emitTiming Nothing
  putStrLn "MetadataPruneTimingCheck: 11 checks passed"

asyncControl :: IO Bool
asyncControl = do
  started <- newEmptyMVar
  finished <- newEmptyMVar
  gate <- newEmptyMVar
  linesRef <- newIORef []
  logValue <- newTimingLog
  let capture line = do
        modifyIORef' linesRef (\linesWritten -> linesWritten ++ [line])
        if "event=start phase=read" `isInfixOf` line
          then putMVar started ()
          else pure ()
  thread <- forkIO $ do
    result <- try (timedPhaseWith capture (Just logValue) "read" 0
      (const ("ok", 0)) (takeMVar gate))
      :: IO (Either AsyncException ())
    putMVar finished result
  startSeen <- timeout 1000000 (takeMVar started)
  case startSeen of
    Nothing -> do
      throwTo thread ThreadKilled
      _ <- timeout 1000000 (takeMVar finished)
      pure False
    Just () -> do
      throwTo thread ThreadKilled
      result <- timeout 1000000 (takeMVar finished)
      output <- readIORef linesRef
      events <- readTimingEvents logValue
      pure $ case result of
        Just (Left exception) -> exception == ThreadKilled && null events
          && (case output of
            [startLine] -> "event=start phase=read" `isInfixOf` startLine
            _ -> False)
        _ -> False

check :: String -> Bool -> IO ()
check label ok = if ok then pure () else ioError (userError ("failed: " ++ label))

classifyInt :: Either String Int -> (String, Integer)
classifyInt result = case result of
  Left _ -> ("refused", 0)
  Right bytes -> ("planned", toInteger bytes)
