-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
module MetadataPruneTimingCheck (main) where

import Control.Exception (IOException, try)
import Data.IORef (newIORef, readIORef, writeIORef)
import MetadataPruneTiming
  ( TimingEvent (..), emitTiming, newTimingLog, parseTimingFlag
  , readTimingEvents, timedPhase )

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
    pure 17
  markerValue <- readIORef marker
  check "disabled timing preserves action result" (value == 17 && markerValue)
  disabledEvents <- readTimingEvents logValue
  check "disabled timing has no events" (null disabledEvents)
  encoded <- timedPhase (Just logValue) "plan_encode" 12
    classifyInt (pure (Right 34))
  events <- readTimingEvents logValue
  check "enabled phase records bounded byte/outcome facts"
    (encoded == Right 34 && case events of
      [event] -> phase event == "plan_encode" && outcome event == "planned"
        && elapsedNanoseconds event >= 0 && inputBytes event == 12 && outputBytes event == 34
      _ -> False)
  refused <- timedPhase (Just logValue) "plan_encode" 12 classifyInt (pure (Left "bad export"))
  refusedEvents <- readTimingEvents logValue
  check "plan refusal value and diagnostic outcome are preserved"
    (refused == Left "bad export" && case reverse refusedEvents of
      event : _ -> outcome event == "refused" && inputBytes event == 12 && outputBytes event == 0
      [] -> False)
  _ <- try (timedPhase (Just logValue) "publish" 34
    (const ("published", 34)) (ioError (userError "expected test exception")))
    :: IO (Either IOException ())
  afterFailure <- readTimingEvents logValue
  check "publication exception is rethrown and recorded, not converted"
    (case reverse afterFailure of
      event : _ -> phase event == "publish" && outcome event == "exception"
        && inputBytes event == 34 && outputBytes event == 0
      [] -> False)
  emitTiming Nothing
  putStrLn "MetadataPruneTimingCheck: 8 checks passed"

check :: String -> Bool -> IO ()
check label ok = if ok then pure () else ioError (userError ("failed: " ++ label))

classifyInt :: Either String Int -> (String, Integer)
classifyInt result = case result of
  Left _ -> ("refused", 0)
  Right bytes -> ("planned", toInteger bytes)
