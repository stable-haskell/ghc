-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic instrumentation controls. No compiler, child process,
-- filesystem fixture, real elapsed-time threshold, or independent oracle.
module Main (main) where

import Control.Exception
  ( AsyncException (ThreadKilled), IOException, SomeException, fromException
  , throwIO, try )
import Control.Monad (unless)
import Data.IORef (newIORef, readIORef, modifyIORef', atomicModifyIORef')
import Data.Word (Word64)
import PipelineTiming

check :: String -> Bool -> IO ()
check label ok = do
  unless ok (fail label)
  putStrLn ("PASS " ++ label)

observer :: [Word64] -> IO (Timing, IO [TimingEvent])
observer ticks = do
  clock <- newIORef ticks
  events <- newIORef []
  let next = atomicModifyIORef' clock $ \remaining -> case remaining of
        [] -> error "test clock exhausted"
        n : rest -> (rest, n)
      emit event = modifyIORef' events (++ [event])
  return (timingWithClock next emit, readIORef events)

main :: IO ()
main = do
  effects <- newIORef (0 :: Int)
  value <- withPhase noTiming Frontend (modifyIORef' effects (+ 1) >> return (23 :: Int))
  count <- readIORef effects
  check "disabled returns value and executes exactly once" (value == 23 && count == 1)
  offError <- try (withPhase noTiming Frontend (throwIO (userError "original-off"))) :: IO (Either IOException ())
  check "disabled preserves original exception" (either ((== "user error (original-off)") . show) (const False) offError)
  (timing, observed) <- observer [100, 125]
  refusal <- withPhase timing ResourceDigests (return (Left "typed-refusal" :: Either String ()))
  events <- observed
  check "returned refusal unchanged" (refusal == Left "typed-refusal")
  check "exact begin/end units; returned is not PASS"
    (events == [TimingBegin ResourceDigests 100, TimingEnd ResourceDigests 125 25 Returned])
  (nested, nesting) <- observer [10, 20, 30, 50]
  _ <- withPhase nested JvmEmission (withPhase nested ArchiveBinding (return ()))
  nest <- nesting
  check "nested phase ordering" (nest ==
    [TimingBegin JvmEmission 10, TimingBegin ArchiveBinding 20,
     TimingEnd ArchiveBinding 30 10 Returned, TimingEnd JvmEmission 50 40 Returned])
  (failed, failureEvents) <- observer [1, 9]
  failedValue <- try (withPhase failed FullValidation (throwIO (userError "original-on"))) :: IO (Either IOException ())
  raised <- failureEvents
  check "enabled preserves original exception" (either ((== "user error (original-on)") . show) (const False) failedValue)
  check "exception closes observed interval" (raised ==
    [TimingBegin FullValidation 1, TimingEnd FullValidation 9 8 Raised])
  (cancelled, cancellationEvents) <- observer [2, 8]
  cancelledValue <- try (withPhase cancelled Frontend (throwIO ThreadKilled)) :: IO (Either AsyncException ())
  cancellation <- cancellationEvents
  check "asynchronous intent preserved" (cancelledValue == Left ThreadKilled)
  check "async END is exception, not returned" (cancellation ==
    [TimingBegin Frontend 2, TimingEnd Frontend 8 6 Raised])
  let brokenSink = timingWithClock (return 5) (\_ -> throwIO (userError "sink"))
  sinkValue <- withPhase brokenSink Assembly (return (17 :: Int))
  check "failed diagnostic sink preserves product value" (sinkValue == 17)
  sinkError <- try (withPhase brokenSink Assembly (throwIO (userError "product"))) :: IO (Either IOException ())
  check "failed sink preserves original product error" (either ((== "user error (product)") . show) (const False) sinkError)
  let endFailure = timingWithClock (return 7) $ \event -> case event of
        TimingBegin _ _ -> return ()
        TimingEnd _ _ _ _ -> throwIO (userError "end sink")
  endValue <- withPhase endFailure Assembly (return (31 :: Int))
  check "END sink failure preserves returned value" (endValue == 31)
  endError <- try (withPhase endFailure Assembly (throwIO (userError "original-end"))) :: IO (Either IOException ())
  check "END sink failure preserves original error" (either ((== "user error (original-end)") . show) (const False) endError)
  let brokenClock = timingWithClock (throwIO (userError "clock")) (\_ -> fail "unexpected sink")
  clockValue <- withPhase brokenClock Publication (return (19 :: Int))
  check "failed diagnostic clock preserves value" (clockValue == 19)
  clockError <- try (withPhase brokenClock Publication (throwIO (userError "product-clock"))) :: IO (Either IOException ())
  check "failed clock preserves original error" (either ((== "user error (product-clock)") . show) (const False) clockError)
  clockReads <- newIORef (0 :: Int)
  partialEvents <- newIORef []
  let partialClock = do
        n <- atomicModifyIORef' clockReads (\x -> (x + 1, x))
        if n == 0 then return 4 else throwIO (userError "end clock")
      partial = timingWithClock partialClock (\event -> modifyIORef' partialEvents (++ [event]))
  partialValue <- withPhase partial Publication (return (37 :: Int))
  partialTrace <- readIORef partialEvents
  check "END clock failure leaves incomplete BEGIN without changing value"
    (partialValue == 37 && partialTrace == [TimingBegin Publication 4])
  let cancelSink = timingWithClock (return 5) (\_ -> throwIO ThreadKilled)
  sinkCancel <- try (withPhase cancelSink Assembly (return ())) :: IO (Either SomeException ())
  check "diagnostic async cancellation is not swallowed"
    (either (maybe False (== ThreadKilled) . fromException) (const False) sinkCancel)
  check "fixed BEGIN rendering" (renderTimingEvent (TimingBegin Frontend 123) ==
    "timing: BEGIN frontend monotonic_ns=123")
  check "fixed END rendering" (renderTimingEvent (TimingEnd FullValidation 130 7 Returned) ==
    "timing: END native-full-validation monotonic_ns=130 elapsed_ns=7 outcome=returned")
  (useTiming, useEvents) <- observer [10, 20, 30, 50, 60, 90, 100, 120]
  _ <- withPhase useTiming BootReceiptRecheck (return ())
  _ <- withPhase useTiming BootArchiveEstablishment (return ())
  _ <- withPhase useTiming NativeEnvelope (return ())
  _ <- withPhase useTiming NativeEnvelopeStage (return ())
  useTrace <- useEvents
  check "at-use/link phases are observed in order" (useTrace ==
    [TimingBegin BootReceiptRecheck 10, TimingEnd BootReceiptRecheck 20 10 Returned,
     TimingBegin BootArchiveEstablishment 30, TimingEnd BootArchiveEstablishment 50 20 Returned,
     TimingBegin NativeEnvelope 60, TimingEnd NativeEnvelope 90 30 Returned,
     TimingBegin NativeEnvelopeStage 100, TimingEnd NativeEnvelopeStage 120 20 Returned])
  check "fixed boot-receipt-recheck rendering" (renderTimingEvent (TimingBegin BootReceiptRecheck 123) ==
    "timing: BEGIN boot-receipt-recheck monotonic_ns=123")
  check "fixed boot-archive-establishment rendering" (renderTimingEvent (TimingBegin BootArchiveEstablishment 123) ==
    "timing: BEGIN boot-archive-establishment monotonic_ns=123")
  check "fixed native-envelope rendering" (renderTimingEvent (TimingBegin NativeEnvelope 123) ==
    "timing: BEGIN native-envelope monotonic_ns=123")
  check "fixed native-envelope-stage rendering" (renderTimingEvent (TimingBegin NativeEnvelopeStage 123) ==
    "timing: BEGIN native-envelope-stage monotonic_ns=123")
  (bootTiming, bootEvents) <- observer [100, 125]
  _ <- withPhase bootTiming BootJava (return ())
  bootTrace <- bootEvents
  check "boot-java validation closes returned interval" (bootTrace ==
    [TimingBegin BootJava 100, TimingEnd BootJava 125 25 Returned])
  (bootFailed, bootFailureEvents) <- observer [1, 9]
  bootFailedValue <- try (withPhase bootFailed BootJava (throwIO (userError "original-boot"))) :: IO (Either IOException ())
  bootRaised <- bootFailureEvents
  check "boot-java validation preserves original exception" (either ((== "user error (original-boot)") . show) (const False) bootFailedValue)
  check "boot-java validation closes raised interval" (bootRaised ==
    [TimingBegin BootJava 1, TimingEnd BootJava 9 8 Raised])
  check "fixed boot-java BEGIN rendering" (renderTimingEvent (TimingBegin BootJava 123) ==
    "timing: BEGIN boot-java-validation monotonic_ns=123")
  check "fixed boot-java END rendering" (renderTimingEvent (TimingEnd BootJava 130 7 Returned) ==
    "timing: END boot-java-validation monotonic_ns=130 elapsed_ns=7 outcome=returned")
  (innerTiming, innerEvents) <- observer [1000, 200, 260, 300, 390, 400, 520, 1300]
  _ <- withPhase innerTiming BootJava $ do
    _ <- withPhase innerTiming BootJavaPreDigest (return ())
    _ <- withPhase innerTiming BootJavaDirSetup (return ())
    withPhase innerTiming BootJavaPostDigest (return ())
  innerTrace <- innerEvents
  check "inner boot-java phases nest inside outer interval in order" (innerTrace ==
    [TimingBegin BootJava 1000,
     TimingBegin BootJavaPreDigest 200, TimingEnd BootJavaPreDigest 260 60 Returned,
     TimingBegin BootJavaDirSetup 300, TimingEnd BootJavaDirSetup 390 90 Returned,
     TimingBegin BootJavaPostDigest 400, TimingEnd BootJavaPostDigest 520 120 Returned,
     TimingEnd BootJava 1300 300 Returned])
  -- The validator intervals below are sequential siblings in runSnapped
  -- order (snapshot, version pin, validation), not nested: digest checks
  -- sit in the untimed gaps between them.
  (validatorTiming, validatorEvents) <- observer [10, 30, 40, 70, 80, 120]
  _ <- withPhase validatorTiming BootValidatorSnapshot (return ())
  _ <- withPhase validatorTiming BootValidatorVersionTool (return ())
  _ <- withPhase validatorTiming BootValidatorValidationTool (return ())
  validatorTrace <- validatorEvents
  check "validator snapshot/tool intervals run in order" (validatorTrace ==
    [TimingBegin BootValidatorSnapshot 10, TimingEnd BootValidatorSnapshot 30 20 Returned,
     TimingBegin BootValidatorVersionTool 40, TimingEnd BootValidatorVersionTool 70 30 Returned,
     TimingBegin BootValidatorValidationTool 80, TimingEnd BootValidatorValidationTool 120 40 Returned])
  check "fixed boot-java-pre-digest BEGIN rendering" (renderTimingEvent (TimingBegin BootJavaPreDigest 123) ==
    "timing: BEGIN boot-java-pre-digest monotonic_ns=123")
  check "fixed boot-java-dir-setup BEGIN rendering" (renderTimingEvent (TimingBegin BootJavaDirSetup 123) ==
    "timing: BEGIN boot-java-dir-setup monotonic_ns=123")
  check "fixed boot-java-post-digest BEGIN rendering" (renderTimingEvent (TimingBegin BootJavaPostDigest 123) ==
    "timing: BEGIN boot-java-post-digest monotonic_ns=123")
  check "fixed boot-validator-snapshot BEGIN rendering" (renderTimingEvent (TimingBegin BootValidatorSnapshot 123) ==
    "timing: BEGIN boot-validator-snapshot monotonic_ns=123")
  check "fixed boot-snapshot-read BEGIN rendering" (renderTimingEvent (TimingBegin BootSnapshotRead 123) ==
    "timing: BEGIN boot-snapshot-read monotonic_ns=123")
  check "fixed boot-snapshot-write BEGIN rendering" (renderTimingEvent (TimingBegin BootSnapshotWrite 123) ==
    "timing: BEGIN boot-snapshot-write monotonic_ns=123")
  check "fixed boot-snapshot-reread BEGIN rendering" (renderTimingEvent (TimingBegin BootSnapshotReread 123) ==
    "timing: BEGIN boot-snapshot-reread monotonic_ns=123")
  check "fixed boot-snapshot-compare BEGIN rendering" (renderTimingEvent (TimingBegin BootSnapshotCompare 123) ==
    "timing: BEGIN boot-snapshot-compare monotonic_ns=123")
  -- The four snapshot stages below are sequential siblings INSIDE the
  -- outer snapshot interval (read, write, re-read, compare), matching
  -- snapshotDocumentsTimed stage order. They observe only; no storage
  -- or comparison claim follows from an interval alone.
  (snapTiming, snapEvents) <- observer [5, 15, 25, 45, 55, 75, 85, 95, 105, 125]
  _ <- withPhase snapTiming BootValidatorSnapshot $ do
    _ <- withPhase snapTiming BootSnapshotRead (return ())
    _ <- withPhase snapTiming BootSnapshotWrite (return ())
    _ <- withPhase snapTiming BootSnapshotReread (return ())
    withPhase snapTiming BootSnapshotCompare (return ())
  snapTrace <- snapEvents
  check "snapshot read/write/reread/compare nest inside snapshot interval in order" (snapTrace ==
    [TimingBegin BootValidatorSnapshot 5,
     TimingBegin BootSnapshotRead 15, TimingEnd BootSnapshotRead 25 10 Returned,
     TimingBegin BootSnapshotWrite 45, TimingEnd BootSnapshotWrite 55 10 Returned,
     TimingBegin BootSnapshotReread 75, TimingEnd BootSnapshotReread 85 10 Returned,
     TimingBegin BootSnapshotCompare 95, TimingEnd BootSnapshotCompare 105 10 Returned,
     TimingEnd BootValidatorSnapshot 125 120 Returned])
  -- Tool intervals include sandbox-policy setup plus the supervised
  -- launch (policy lifecycle untouched, not split): never pure Java
  -- time, never claimed as such.
  check "fixed boot-validator-version-tool BEGIN rendering" (renderTimingEvent (TimingBegin BootValidatorVersionTool 123) ==
    "timing: BEGIN boot-validator-version-tool monotonic_ns=123")
  check "fixed boot-validator-validation-tool BEGIN rendering" (renderTimingEvent (TimingBegin BootValidatorValidationTool 123) ==
    "timing: BEGIN boot-validator-validation-tool monotonic_ns=123")
  check "fixed boot-java-gate BEGIN rendering" (renderTimingEvent (TimingBegin BootJavaGate 123) ==
    "timing: BEGIN boot-java-gate monotonic_ns=123")
  check "fixed boot-java-supervisor-wait BEGIN rendering" (renderTimingEvent (TimingBegin BootJavaSupervisorWait 123) ==
    "timing: BEGIN boot-java-supervisor-wait monotonic_ns=123")
  check "fixed boot-java-supervisor-reap BEGIN rendering" (renderTimingEvent (TimingBegin BootJavaSupervisorReap 123) ==
    "timing: BEGIN boot-java-supervisor-reap monotonic_ns=123")
  check "fixed boot-java-drain-join BEGIN rendering" (renderTimingEvent (TimingBegin BootJavaDrainJoin 123) ==
    "timing: BEGIN boot-java-drain-join monotonic_ns=123")
  check "fixed boot-java-cleanup BEGIN rendering" (renderTimingEvent (TimingBegin BootJavaCleanup 123) ==
    "timing: BEGIN boot-java-cleanup monotonic_ns=123")
  (lazyTiming, lazyEvents) <- observer [0, 1]
  lazyValue <- withPhase lazyTiming Assembly (return (error "result forced" :: Int))
  lazyTrace <- lazyEvents
  check "wrapper does not force arbitrary product result"
    (const True lazyValue && lazyTrace ==
      [TimingBegin Assembly 0, TimingEnd Assembly 1 1 Returned])
  putStrLn "pipeline-timing-checks 43"
