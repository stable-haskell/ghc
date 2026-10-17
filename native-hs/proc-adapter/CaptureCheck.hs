-- SPDX-License-Identifier: Apache-2.0
-- | Focused checks for 'Capture' (base + unix only).
--
-- Pure legs prove validation ranges, prefix keeping, exact totals,
-- and the @total == cap@ boundary. Live legs fork finite writer
-- children (no exec, no network, no supervisor involved), hand their
-- output pipes to 'drainFd', and prove kept-prefix content, byte
-- caps, full-drain EOF, the drain-bound stop, the zero-bound
-- overshoot stop, arbitrary-octet fidelity, failure payload shape,
-- and backpressure draining of streams larger than the pipe buffer,
-- plus a tiny-cap multi-MiB discard. Every forked child runs under
-- 'withChild': the read end is closed and the child is collected
-- (SIGKILL fallback) even when a check fails, and the writer exit
-- status is asserted, so a cancelled or crashed writer fails loudly
-- instead of passing silently.
--
-- Pinned invocation (interpreter-free, owned outputs under /tmp):
--
-- @\/nix\/store\/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14\/bin\/ghc --make -Wall -rtsopts -inative-hs\/proc-adapter native-hs\/proc-adapter\/CaptureCheck.hs -o \/tmp\/capture-check && \/tmp\/capture-check@
--
-- Bounded-heap replay (retention discriminator: a run that retains
-- discarded bytes exhausts this cap and dies instead of passing):
--
-- @\/tmp\/capture-check +RTS -M64M -RTS@
module Main (main) where

import Capture
import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, catch)
import Control.Monad (unless)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Word (Word8)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (withArray)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import System.Exit (ExitCode (..), exitFailure)
import System.Posix.IO (closeFd, createPipe, fdReadBuf, fdWriteBuf)
import System.Posix.Process (ProcessStatus (..), exitImmediately, forkProcess, getProcessStatus)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Posix.Types (ByteCount, Fd, ProcessID)

-- | Fail-fast check line.
check :: String -> Bool -> IO ()
check name True = putStrLn ("PASS " ++ name)
check name False = do
  putStrLn ("FAIL " ++ name)
  exitFailure

-- | True for 'Left' (validation refusals and capture failures alike).
isRefusal :: Either e a -> Bool
isRefusal (Left _) = True
isRefusal _ = False

-- | Deterministic ASCII stream bytes.
toW8 :: Char -> Word8
toW8 = fromIntegral . fromEnum

-- | Deterministic test stream of exactly n bytes.
genStream :: Int -> [Word8]
genStream n = map toW8 (take n (cycle ['A' .. 'Z']))

-- | 4096-byte deterministic full-range block: every octet 0..255
-- appears exactly 16 times. The big-discard leg repeats it, so the
-- writer holds one block at a time (constant memory) while the
-- stream is multi-MiB.
streamBlock :: [Word8]
streamBlock = map (fromIntegral . (`mod` (256 :: Int))) ([0 .. 4095] :: [Int])

-- | Infinite expected stream for block writers.
streamCycle :: [Word8]
streamCycle = cycle streamBlock

-- | Write every byte (partial pipe writes are looped, never lost).
writeAllBuf :: Fd -> [Word8] -> IO ()
writeAllBuf _ [] = return ()
writeAllBuf fd bytes =
  withArray bytes $ \ptr -> go ptr (length bytes)
  where
    go :: Ptr Word8 -> Int -> IO ()
    go _ 0 = return ()
    go ptr remaining = do
      n <- fdWriteBuf fd (castPtr ptr) (fromIntegral remaining :: ByteCount)
      let wrote = fromIntegral n :: Int
      if wrote <= 0
        then return ()
        else go (ptr `plusPtr` wrote) (remaining - wrote)

-- | Fork a finite writer child feeding exactly the given bytes down
-- a pipe, then closing and exiting. Returns the parent-held read
-- end (write end already closed) plus the child pid for reaping.
spawnWriter :: [Word8] -> IO (Fd, ProcessID)
spawnWriter bytes = do
  (r, w) <- createPipe
  pid <- forkProcess (writerChild r w bytes)
  closeFd w
  return (r, pid)

-- | Writer-child body: never throws past 'exitImmediately' (a crash
-- is reported as a nonzero exit the parent asserts on).
writerChild :: Fd -> Fd -> [Word8] -> IO ()
writerChild r w bytes =
  catch body (\(_ :: SomeException) -> exitImmediately (ExitFailure 1))
  where
    body :: IO ()
    body = do
      closeFd r
      writeAllBuf w bytes
      closeFd w
      exitImmediately ExitSuccess

-- | Fork a constant-memory writer child emitting exactly @total@
-- bytes of 'streamCycle' in 4096-byte blocks (@total@ must be a
-- multiple of 4096). The parent never materializes the stream.
spawnBlockWriter :: Int -> IO (Fd, ProcessID)
spawnBlockWriter total = do
  (r, w) <- createPipe
  pid <- forkProcess (blockChild r w total)
  closeFd w
  return (r, pid)

-- | Block-writer child body: never throws past 'exitImmediately'.
blockChild :: Fd -> Fd -> Int -> IO ()
blockChild r w total =
  catch body (\(_ :: SomeException) -> exitImmediately (ExitFailure 1))
  where
    body :: IO ()
    body = do
      closeFd r
      go total
      closeFd w
      exitImmediately ExitSuccess
    go :: Int -> IO ()
    go remaining
      | remaining <= 0 = return ()
      | otherwise = writeAllBuf w streamBlock >> go (remaining - 4096)

-- | Close quietly (cleanup path: double closes are ignored).
closeQuiet :: Fd -> IO ()
closeQuiet fd = catch (closeFd fd) (\(_ :: SomeException) -> return ())

-- | SIGKILL quietly (cleanup path: a dead pid reports ESRCH here).
killQuiet :: ProcessID -> IO ()
killQuiet pid = catch (signalProcess sigKILL pid) (\(_ :: SomeException) -> return ())

-- | Bounded zombie collection after a kill (outcome ignored: the
-- failing check already reported).
collectBounded :: ProcessID -> Int -> IO ()
collectBounded pid n = do
  mst <- getProcessStatus False False pid
  case mst of
    Just _ -> return ()
    Nothing
      | n <= 0 -> return ()
      | otherwise -> threadDelay 50000 >> collectBounded pid (n - 1)

-- | Assert the writer exited cleanly (reaps it). A cancelled or
-- crashed writer fails loudly here instead of passing silently.
expectWriterOk :: String -> ProcessID -> IO ()
expectWriterOk name pid = go (100 :: Int)
  where
    go n = do
      mst <- getProcessStatus False False pid
      case mst of
        Just (Exited ExitSuccess) -> putStrLn ("PASS " ++ name)
        Just st -> do
          putStrLn ("FAIL " ++ name ++ " (writer status: " ++ show st ++ ")")
          exitFailure
        Nothing
          | n <= 0 -> do
              putStrLn ("FAIL " ++ name ++ " (writer unreaped)")
              exitFailure
          | otherwise -> threadDelay 50000 >> go (n - 1)

-- | Run a body against a writer child's read end, then assert the
-- writer exited cleanly. Cleanup owns the fd close and guarantees
-- no live or zombie child escapes, even when the body fails: an
-- exited child is collected; a still-running child (wedged on a
-- full pipe after an early failure) is SIGKILLed and collected
-- under a bound. The body must NOT close or reap.
withChild :: String -> IO (Fd, ProcessID) -> (Fd -> IO ()) -> IO ()
withChild name spawn body = do
  (r, pid) <- spawn
  reaped <- newIORef False
  bracket
    (return (r, pid))
    (\(r', pid') -> do
      closeQuiet r'
      already <- readIORef reaped
      unless already $ do
        mst <- getProcessStatus False False pid'
        case mst of
          Just _ -> return ()
          Nothing -> killQuiet pid' >> collectBounded pid' 20)
    (\(r', pid') -> body r' >> expectWriterOk (name ++ "-writer-ok") pid' >> writeIORef reaped True)

-- | True once a drained fd reads empty (the pipe holds nothing).
provesDrained :: Fd -> IO Bool
provesDrained fd =
  allocaBytes 16 $ \buf -> do
    n <- fdReadBuf fd (castPtr buf) 16
    return (n == 0)

main :: IO ()
main = do
  -- Pure validation ranges.
  check "cap-zero-refused" (isRefusal (validateCap 0))
  check "cap-negative-refused" (isRefusal (validateCap (-5)))
  check "cap-over-max-refused" (isRefusal (validateCap (maxCapBytes + 1)))
  check "cap-one-accepted" (validateCap 1 == Right 1)
  check "cap-max-accepted" (validateCap maxCapBytes == Right maxCapBytes)
  check "drain-negative-refused" (isRefusal (validateDrainBound (-1)))
  check "drain-over-max-refused" (isRefusal (validateDrainBound (maxDrainBytes + 1)))
  check "drain-zero-accepted" (validateDrainBound 0 == Right 0)
  check "drain-max-accepted" (validateDrainBound maxDrainBytes == Right maxDrainBytes)

  -- Pure accumulator: prefix keeping, exact totals, boundaries.
  let stUnder = feedBytes (newCapture 10) [1, 2, 3, 4, 5]
  check "feed-under-cap-kept" (captureKept stUnder == [1, 2, 3, 4, 5])
  check "feed-under-cap-total" (captureTotal stUnder == 5)
  check "feed-under-cap-open" (not (captureCapped stUnder))
  let stOver = feedBytes (newCapture 4) [1 .. 10]
  check "feed-over-cap-kept" (captureKept stOver == [1, 2, 3, 4])
  check "feed-over-cap-total" (captureTotal stOver == 10)
  check "feed-over-cap-capped" (captureCapped stOver)
  let stExact = feedBytes (newCapture 5) [1 .. 5]
  check "feed-exact-cap-kept-all" (captureKept stExact == [1 .. 5])
  check "feed-exact-cap-not-capped" (not (captureCapped stExact))
  let stChunks = foldl feedBytes (newCapture 5) [[1, 2], [3, 4, 5], [6, 7, 8]]
  check "feed-multi-chunk-prefix" (captureKept stChunks == [1 .. 5])
  check "feed-multi-chunk-total" (captureTotal stChunks == 8)
  check "feed-multi-chunk-capped" (captureCapped stChunks)
  let stEmpty = feedBytes (newCapture 7) []
  check "feed-empty" (captureKept stEmpty == [] && captureTotal stEmpty == 0)
  let stWide = foldl feedBytes (newCapture 7) (map (: []) [1 .. 200])
  check "kept-never-exceeds-cap" (length (captureKept stWide) == 7 && captureTotal stWide == 200)
  -- Pure: feeding past a full cap keeps the first-cap prefix and
  -- still counts every byte (surplus discarded, totals exact).
  let stFull = foldl feedBytes (newCapture 3) [[1, 2, 3], [4, 5], [6, 7, 8, 9]]
  check "feed-past-full-kept" (captureKept stFull == [1, 2, 3])
  check "feed-past-full-total" (captureTotal stFull == 9)

  -- Live: short stream fully kept, EOF observed.
  withChild "live-small" (spawnWriter (genStream 100)) $ \r -> do
    e1 <- drainFd r 1000 65536
    case e1 of
      Left cf -> check ("live-small-kept (" ++ cfReason cf ++ ")") False
      Right o -> do
        check "live-small-kept" (doKept o == genStream 100)
        check "live-small-total" (doTotal o == 100)
        check "live-small-open" (not (doCapped o) && doDrained o == 0)
        check "live-small-eof" (doEOF o && not (doHitDrainBound o))
    check "live-small-drained" =<< provesDrained r

  -- Live: empty stream is EOF with nothing kept.
  withChild "live-empty" (spawnWriter []) $ \r -> do
    e2 <- drainFd r 1000 65536
    case e2 of
      Left cf -> check ("live-empty-eof (" ++ cfReason cf ++ ")") False
      Right o ->
        check
          "live-empty-eof"
          (doKept o == [] && doTotal o == 0 && doEOF o && not (doCapped o))

  -- Live: cap truncates the kept prefix but the tail is still
  -- drained (EOF observed, exact discard count).
  withChild "live-cap" (spawnWriter (genStream 5000)) $ \r -> do
    e3 <- drainFd r 100 65536
    case e3 of
      Left cf -> check ("live-cap-truncates (" ++ cfReason cf ++ ")") False
      Right o -> do
        check "live-cap-keeps-prefix" (doKept o == take 100 (genStream 5000))
        check "live-cap-total" (doTotal o == 5000)
        check "live-cap-capped" (doCapped o && doDrained o == 4900)
        check "live-cap-eof" (doEOF o && not (doHitDrainBound o))
    check "live-cap-tail-drained" =<< provesDrained r

  -- Live: drain bound stops an over-long tail early and says so.
  withChild "live-drain-bound" (spawnWriter (genStream 5000)) $ \r -> do
    e4 <- drainFd r 100 200
    case e4 of
      Left cf -> check ("live-drain-bound (" ++ cfReason cf ++ ")") False
      Right o -> do
        check "live-drain-bound-hit" (doHitDrainBound o && not (doEOF o))
        check "live-drain-bound-capped" (doCapped o && length (doKept o) == 100)
        check
          "live-drain-bound-bounded"
          (doTotal o <= 100 + 200 + readChunkBytes)

  -- Live: a stream larger than the pipe buffer is fully drained
  -- under backpressure (the writer would wedge forever if the
  -- reader stopped at the cap instead of draining).
  withChild "live-backpressure" (spawnWriter (genStream 200000)) $ \r -> do
    e5 <- drainFd r 1024 300000
    case e5 of
      Left cf -> check ("live-backpressure (" ++ cfReason cf ++ ")") False
      Right o -> do
        check "live-backpressure-prefix" (doKept o == take 1024 (genStream 200000))
        check "live-backpressure-total" (doTotal o == 200000)
        check "live-backpressure-eof" (doEOF o && not (doHitDrainBound o))
    check "live-backpressure-drained" =<< provesDrained r

  -- Live: a refusal reads nothing and carries the empty partial
  -- plus the refusal reason (the bytes are all still there).
  withChild "live-refusal" (spawnWriter (genStream 100)) $ \r -> do
    e6bad <- drainFd r 0 100
    check "live-refusal-reads-nothing" (isRefusal e6bad)
    case e6bad of
      Left cf -> do
        check "live-refusal-reason" (not (null (cfReason cf)))
        check "live-refusal-partial-empty" (doKept (cfPartial cf) == [] && doTotal (cfPartial cf) == 0)
      Right _ -> check "live-refusal-reason" False
    e6 <- drainFd r 1000 65536
    case e6 of
      Left cf -> check ("live-after-refusal-intact (" ++ cfReason cf ++ ")") False
      Right o -> check "live-after-refusal-intact" (doKept o == genStream 100 && doEOF o)

  -- Live: every octet value round-trips exactly (no locale
  -- decoding anywhere in the path, NUL and high bytes intact).
  withChild "live-octets" (spawnWriter ([0 .. 255] :: [Word8])) $ \r -> do
    e7 <- drainFd r 1000 65536
    case e7 of
      Left cf -> check ("live-octets-kept (" ++ cfReason cf ++ ")") False
      Right o -> do
        check "live-octets-kept" (doKept o == [0 .. 255])
        check "live-octets-total" (doTotal o == 256)
        check "live-octets-eof" (doEOF o && not (doCapped o) && doDrained o == 0)
    check "live-octets-drained" =<< provesDrained r

  -- Live: a wider full-range stream keeps the exact prefix and the
  -- exact total (high bytes and NULs past the cap still counted).
  withChild "live-octets-wide" (spawnWriter (take 20000 (cycle ([0 .. 255] :: [Word8])))) $ \r -> do
    e8 <- drainFd r 512 65536
    case e8 of
      Left cf -> check ("live-octets-wide (" ++ cfReason cf ++ ")") False
      Right o -> do
        check "live-octets-wide-prefix" (doKept o == take 512 (cycle ([0 .. 255] :: [Word8])))
        check "live-octets-wide-total" (doTotal o == 20000)
        check "live-octets-wide-capped" (doCapped o && doDrained o == 20000 - 512)
        check "live-octets-wide-eof" (doEOF o && not (doHitDrainBound o))
    check "live-octets-wide-drained" =<< provesDrained r

  -- Live: a zero drain bound keeps the prefix, consumes at most one
  -- overshoot read past the cap, and stops saying so (the fd is NOT
  -- fully drained by design, so no provesDrained here).
  withChild "live-zero-drain" (spawnWriter (genStream 5000)) $ \r -> do
    e9 <- drainFd r 100 0
    case e9 of
      Left cf -> check ("live-zero-drain (" ++ cfReason cf ++ ")") False
      Right o -> do
        check "live-zero-drain-hit" (doHitDrainBound o && not (doEOF o))
        check "live-zero-drain-prefix" (doKept o == take 100 (genStream 5000))
        check "live-zero-drain-overshoot" (doTotal o <= 100 + readChunkBytes)
        check "live-zero-drain-capped" (doCapped o)

  -- Live: a tiny keep cap over a multi-MiB stream keeps the prefix
  -- and counts every discarded byte (retention discriminator: a
  -- build that holds discarded bytes dies under a heap cap instead
  -- of passing; replay with +RTS -M64M -RTS).
  let bigTotal = 4194304
  check "big-total-block-aligned" (bigTotal `mod` 4096 == 0)
  withChild "live-tiny-cap" (spawnBlockWriter bigTotal) $ \r -> do
    e10 <- drainFd r 16 (8 * 1024 * 1024)
    case e10 of
      Left cf -> check ("live-tiny-cap (" ++ cfReason cf ++ ")") False
      Right o -> do
        check "live-tiny-cap-prefix" (doKept o == take 16 streamCycle)
        check "live-tiny-cap-total" (doTotal o == bigTotal)
        check "live-tiny-cap-discarded" (doDrained o == bigTotal - 16)
        check "live-tiny-cap-eof" (doEOF o && not (doHitDrainBound o))
    check "live-tiny-cap-drained" =<< provesDrained r

  -- Live: reading a closed fd fails, and the failure carries a
  -- nonempty reason plus a bounded (here empty) partial -- never a
  -- bare string, never an exception.
  do
    (rx, wx) <- createPipe
    closeFd rx
    closeFd wx
    e11 <- drainFd rx 100 100
    case e11 of
      Left cf -> do
        check "live-read-failure-reported" (not (null (cfReason cf)))
        check
          "live-read-failure-partial-bounded"
          (length (doKept (cfPartial cf)) <= 100 && doTotal (cfPartial cf) == 0)
      Right _ -> check "live-read-failure-reported" False

  putStrLn "ALL CAPTURE CHECKS PASSED"
