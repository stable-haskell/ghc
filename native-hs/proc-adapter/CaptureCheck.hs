-- SPDX-License-Identifier: Apache-2.0
-- | Focused checks for 'Capture' (base + unix only).
--
-- Pure legs prove validation ranges, prefix keeping, exact totals,
-- and the @total == cap@ boundary. Live legs fork a finite writer
-- child (no exec, no network, no supervisor involved), hand its
-- output pipe to 'drainFd', and prove kept-prefix content, byte
-- caps, full-drain EOF, the drain-bound stop, and backpressure
-- draining of a stream larger than the pipe buffer. Every forked
-- child is reaped under a bound; nothing escapes.
--
-- Pinned invocation (interpreter-free, owned outputs under /tmp):
--
-- @\/nix\/store\/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14\/bin\/ghc --make -Wall -inative-hs\/proc-adapter native-hs\/proc-adapter\/CaptureCheck.hs -o \/tmp\/capture-check && \/tmp\/capture-check@
module Main (main) where

import Capture
import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, catch)
import Data.Word (Word8)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (withArray)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import System.Exit (ExitCode (..), exitFailure)
import System.Posix.IO (closeFd, createPipe, fdReadBuf, fdWriteBuf)
import System.Posix.Process (exitImmediately, forkProcess, getProcessStatus)
import System.Posix.Types (ByteCount, Fd, ProcessID)

-- | Fail-fast check line.
check :: String -> Bool -> IO ()
check name True = putStrLn ("PASS " ++ name)
check name False = do
  putStrLn ("FAIL " ++ name)
  exitFailure

-- | True for 'Left'.
isRefusal :: Either String a -> Bool
isRefusal (Left _) = True
isRefusal _ = False

-- | Deterministic ASCII stream bytes.
toW8 :: Char -> Word8
toW8 = fromIntegral . fromEnum

-- | Deterministic test stream of exactly n bytes.
genStream :: Int -> [Word8]
genStream n = map toW8 (take n (cycle ['A' .. 'Z']))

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

-- | Writer-child body: never throws past 'exitImmediately'.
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

-- | Bounded nonblocking reap: True once the child is reaped.
reapBounded :: ProcessID -> Int -> IO Bool
reapBounded pid n = do
  mst <- getProcessStatus False False pid
  case mst of
    Just _ -> return True
    Nothing
      | n <= 0 -> return False
      | otherwise -> threadDelay 50000 >> reapBounded pid (n - 1)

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

  -- Live: short stream fully kept, EOF observed.
  (r1, p1) <- spawnWriter (genStream 100)
  e1 <- drainFd r1 1000 65536
  case e1 of
    Left why -> check ("live-small-kept (" ++ why ++ ")") False
    Right o -> do
      check "live-small-kept" (doKept o == genStream 100)
      check "live-small-total" (doTotal o == 100)
      check "live-small-open" (not (doCapped o) && doDrained o == 0)
      check "live-small-eof" (doEOF o && not (doHitDrainBound o))
  check "live-small-drained" =<< provesDrained r1
  closeFd r1
  check "live-small-reaped" =<< reapBounded p1 100

  -- Live: empty stream is EOF with nothing kept.
  (r2, p2) <- spawnWriter []
  e2 <- drainFd r2 1000 65536
  case e2 of
    Left why -> check ("live-empty-eof (" ++ why ++ ")") False
    Right o ->
      check
        "live-empty-eof"
        (doKept o == [] && doTotal o == 0 && doEOF o && not (doCapped o))
  closeFd r2
  check "live-empty-reaped" =<< reapBounded p2 100

  -- Live: cap truncates the kept prefix but the tail is still
  -- drained (EOF observed, exact discard count).
  (r3, p3) <- spawnWriter (genStream 5000)
  e3 <- drainFd r3 100 65536
  case e3 of
    Left why -> check ("live-cap-truncates (" ++ why ++ ")") False
    Right o -> do
      check "live-cap-keeps-prefix" (doKept o == take 100 (genStream 5000))
      check "live-cap-total" (doTotal o == 5000)
      check "live-cap-capped" (doCapped o && doDrained o == 4900)
      check "live-cap-eof" (doEOF o && not (doHitDrainBound o))
  check "live-cap-tail-drained" =<< provesDrained r3
  closeFd r3
  check "live-cap-reaped" =<< reapBounded p3 100

  -- Live: drain bound stops an over-long tail early and says so.
  (r4, p4) <- spawnWriter (genStream 5000)
  e4 <- drainFd r4 100 200
  case e4 of
    Left why -> check ("live-drain-bound (" ++ why ++ ")") False
    Right o -> do
      check "live-drain-bound-hit" (doHitDrainBound o && not (doEOF o))
      check "live-drain-bound-capped" (doCapped o && length (doKept o) == 100)
      check
        "live-drain-bound-bounded"
        (doTotal o <= 100 + 200 + readChunkBytes)
  closeFd r4
  check "live-drain-bound-reaped" =<< reapBounded p4 100

  -- Live: a stream larger than the pipe buffer is fully drained
  -- under backpressure (the writer would wedge forever if the
  -- reader stopped at the cap instead of draining).
  (r5, p5) <- spawnWriter (genStream 200000)
  e5 <- drainFd r5 1024 300000
  case e5 of
    Left why -> check ("live-backpressure (" ++ why ++ ")") False
    Right o -> do
      check "live-backpressure-prefix" (doKept o == take 1024 (genStream 200000))
      check "live-backpressure-total" (doTotal o == 200000)
      check "live-backpressure-eof" (doEOF o && not (doHitDrainBound o))
  check "live-backpressure-drained" =<< provesDrained r5
  closeFd r5
  check "live-backpressure-reaped" =<< reapBounded p5 100

  -- Live: a refusal reads nothing (the bytes are all still there).
  (r6, p6) <- spawnWriter (genStream 100)
  e6bad <- drainFd r6 0 100
  check "live-refusal-reads-nothing" (isRefusal e6bad)
  e6 <- drainFd r6 1000 65536
  case e6 of
    Left why -> check ("live-after-refusal-intact (" ++ why ++ ")") False
    Right o -> check "live-after-refusal-intact" (doKept o == genStream 100 && doEOF o)
  closeFd r6
  check "live-refusal-reaped" =<< reapBounded p6 100

  putStrLn "ALL CAPTURE CHECKS PASSED"
