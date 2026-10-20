-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic instrumentation controls. No compiler, child process,
-- filesystem fixture, real elapsed-time threshold, or independent oracle.
module Main where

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
  (innerTiming, innerEvents) <- observer [1000, 200, 260, 300, 390, 400, 520, 500, 650, 600, 800, 1300]
  _ <- withPhase innerTiming BootJava $ do
    _ <- withPhase innerTiming BootJavaPreDigest (return ())
    _ <- withPhase innerTiming BootJavaSnapshot (return ())
    _ <- withPhase innerTiming BootJavaPolicy (return ())
    _ <- withPhase innerTiming BootJavaValidator (return ())
    _ <- withPhase innerTiming BootJavaPostDigest (return ())
  innerTrace <- innerEvents
  check "inner boot-java phases nest inside outer interval in order" (innerTrace ==
    [TimingBegin BootJava 1000,
     TimingBegin BootJavaPreDigest 200, TimingEnd BootJavaPreDigest 260 60 Returned,
     TimingBegin BootJavaSnapshot 300, TimingEnd BootJavaSnapshot 390 90 Returned,
     TimingBegin BootJavaPolicy 400, TimingEnd BootJavaPolicy 520 120 Returned,
     TimingBegin BootJavaValidator 500, TimingEnd BootJavaValidator 650 150 Returned,
     TimingBegin BootJavaPostDigest 600, TimingEnd BootJavaPostDigest 800 200 Returned,
     TimingEnd BootJava 1300 300 Returned])
  check "fixed boot-java-pre-digest BEGIN rendering" (renderTimingEvent (TimingBegin BootJavaPreDigest 123) ==
    "timing: BEGIN boot-java-pre-digest monotonic_ns=123")
  check "fixed boot-java-snapshot BEGIN rendering" (renderTimingEvent (TimingBegin BootJavaSnapshot 123) ==
    "timing: BEGIN boot-java-snapshot monotonic_ns=123")
  check "fixed boot-java-policy BEGIN rendering" (renderTimingEvent (TimingBegin BootJavaPolicy 123) ==
    "timing: BEGIN boot-java-policy monotonic_ns=123")
  check "fixed boot-java-validator BEGIN rendering" (renderTimingEvent (TimingBegin BootJavaValidator 123) ==
    "timing: BEGIN boot-java-validator monotonic_ns=123")
  check "fixed boot-java-post-digest BEGIN rendering" (renderTimingEvent (TimingBegin BootJavaPostDigest 123) ==
    "timing: BEGIN boot-java-post-digest monotonic_ns=123")
  (lazyTiming, lazyEvents) <- observer [0, 1]
  lazyValue <- withPhase lazyTiming Assembly (return (error "result forced" :: Int))
  lazyTrace <- lazyEvents
  check "wrapper does not force arbitrary product result"
    (const True lazyValue && lazyTrace ==
      [TimingBegin Assembly 0, TimingEnd Assembly 1 1 Returned])
  putStrLn "pipeline-timing-checks 31"
