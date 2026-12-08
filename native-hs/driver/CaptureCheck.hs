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
-- Sandboxed runs need process-fork and signal(target children) for
-- these owned fixtures; the outer owner still bounds the whole run.
--
-- Pinned invocation (interpreter-free, owned outputs under /tmp):
--
-- @\/nix\/store\/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14\/bin\/ghc --make -Wall -Werror -threaded -rtsopts -inative-hs\/driver native-hs\/driver\/CaptureCheck.hs -o \/tmp\/capture-check && \/tmp\/capture-check@
--
-- Bounded-heap replay (retention discriminator: a run that retains
-- discarded bytes exhausts this cap and dies instead of passing):
--
-- @\/tmp\/capture-check +RTS -M64M -RTS@
module Main (main) where

import Capture
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, readMVar, threadDelay, threadWaitRead, throwTo)
import Control.Exception (AsyncException (ThreadKilled), IOException, SomeException, bracket, bracketOnError, catch, finally, mask, mask_, onException, throwIO, try, uninterruptibleMask_)
import Control.Monad (unless, when)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import Data.Word (Word8)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (withArray)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import System.Exit (ExitCode (..), exitFailure)
import GHC.Conc (BlockReason (BlockedOnException), ThreadStatus (ThreadBlocked, ThreadFinished), threadStatus)
import System.Posix.IO (closeFd, createPipe, fdReadBuf, fdWriteBuf)
import System.Posix.Process (ProcessStatus (..), exitImmediately, forkProcess, getProcessStatus)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Posix.Types (ByteCount, Fd, ProcessID)
import System.IO.Error (isDoesNotExistError)
import System.Timeout (timeout)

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

-- | Strict left walk feeding chunks in order. Total: complete
-- @[]@\/@(:)@ patterns with a 'seq'-forced accumulator instead of
-- the lazy 'Prelude.foldl', which would pile a thunk per chunk.
feedAll :: CaptureState -> [[Word8]] -> CaptureState
feedAll acc [] = acc
feedAll acc (chunk : rest) =
  let acc' = feedBytes acc chunk
  in acc' `seq` feedAll acc' rest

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
spawnWriter :: [Word8] -> IO Child
spawnWriter bytes = spawnChild (\r w -> writerChild r w bytes)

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
spawnBlockWriter :: Int -> IO Child
spawnBlockWriter total = spawnChild (\r w -> blockChild r w total)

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

-- | Ownership is allocated before fork and updated in the same masked
-- step that observes a reap. No diagnostic can expose a stale live pid.
data Child = Child
  { childRead :: Fd
  , childPid :: ProcessID
  , childReaped :: IORef Bool
  }

spawnChild :: (Fd -> Fd -> IO ()) -> IO Child
spawnChild body = mask_ $ do
  reaped <- newIORef False
  bracketOnError createPipe (\(r, w) -> closeQuiet r >> closeQuiet w) $ \(r, w) -> do
    pid <- forkProcess (body r w)
    let child = Child r pid reaped
    (closeFd w >> return child) `onException` collectChild child

pollChild :: Child -> IO (Maybe ProcessStatus)
pollChild child = mask_ $ do
  already <- readIORef (childReaped child)
  if already
    then ioError (userError "capture check: attempted to reap an already-reaped child")
    else do
      mst <- getProcessStatus False False (childPid child)
      case mst of
        Just _ -> writeIORef (childReaped child) True
        Nothing -> return ()
      return mst

-- | A bounded wait reports exhaustion instead of claiming collection.
collectBounded :: Child -> Int -> IO ()
collectBounded child n = do
  mst <- pollChild child
  case mst of
    Just _ -> return ()
    Nothing
      | n <= 0 -> ioError (userError "capture check: child unreaped after cleanup bound")
      | otherwise -> threadDelay 50000 >> collectBounded child (n - 1)

-- | Only bounded, nonblocking reap polls and one owned-pid signal run
-- uninterruptibly; a second cancellation cannot abandon this cleanup.
collectChild :: Child -> IO ()
collectChild child = uninterruptibleMask_ $ do
  already <- readIORef (childReaped child)
  unless already $ do
    mst <- pollChild child
    case mst of
      Just _ -> return ()
      Nothing -> do
        sent <- try (signalProcess sigKILL (childPid child)) :: IO (Either IOException ())
        collectBounded child 20 `catch` \(err :: IOException) ->
          ioError (userError (show err ++ case sent of
            Left sendError -> "; owned-child SIGKILL failed: " ++ show sendError
            Right () -> "; owned-child SIGKILL sent"))
        case sent of
          Left err | not (isDoesNotExistError err) -> throwIO err
          _ -> return ()

cleanupChild :: Child -> IO ()
cleanupChild child = closeQuiet (childRead child) `finally` collectChild child

-- | Assert the writer exited cleanly (reaps it). A cancelled or
-- crashed writer fails loudly here instead of passing silently.
expectWriterOk :: String -> Child -> IO ()
expectWriterOk name child = go (100 :: Int)
  where
    go n = do
      mst <- pollChild child
      case mst of
        Just (Exited ExitSuccess) -> putStrLn ("PASS " ++ name)
        Just st -> ioError (userError (name ++ " (writer status: " ++ show st ++ ")"))
        Nothing
          | n <= 0 -> ioError (userError (name ++ " (writer unreaped)"))
          | otherwise -> threadDelay 50000 >> go (n - 1)

-- | Run a body against a writer child's read end, then assert the
-- writer exited cleanly. Cleanup owns the fd close and guarantees
-- no live or zombie child escapes, even when the body fails: an
-- exited child is collected; a still-running child (wedged on a
-- full pipe after an early failure) is SIGKILLed and collected
-- under a bound. The body must NOT close or reap.
withChild :: String -> IO Child -> (Fd -> IO ()) -> IO ()
withChild name spawn body =
  bracket spawn cleanupChild $ \child ->
    body (childRead child) >> expectWriterOk (name ++ "-writer-ok") child

-- | True once a drained fd reads empty (the pipe holds nothing).
provesDrained :: Fd -> IO Bool
provesDrained fd =
  allocaBytes 16 $ \buf -> do
    n <- fdReadBuf fd (castPtr buf) 16
    return (n == 0)

-- | Time bounds on test coordination, not a deadline added to Capture.
bounded :: String -> IO a -> IO a
bounded name action = do
  result <- timeout 3000000 action
  case result of
    Just value -> return value
    Nothing -> ioError (userError (name ++ " exceeded 3s coordination bound"))

-- | A nonempty prefix is written before READY; the child then holds
-- stdout open without writing. The owner, not Capture, releases the
-- blocked safe foreign read by collecting this writer after requesting
-- cancellation. This is deliberate: unix fdReadBuf is safe, not an
-- interruptible foreign call.
cancelPartialCheck :: IO ()
cancelPartialCheck =
  bracket createPipe (\(r, w) -> closeQuiet r >> closeQuiet w) $ \(readyR, readyW) -> do
    let prefixBytes = 1024 * 1024
        writer r w = do
          closeFd r
          closeFd readyR
          let writeBlocks 0 = return ()
              writeBlocks n = writeAllBuf w streamBlock >> writeBlocks (n - 4096)
          writeBlocks prefixBytes
          writeAllBuf readyW [82]
          closeFd readyW
          threadDelay 30000000
          closeFd w
          exitImmediately ExitSuccess
    bracket (spawnChild writer) cleanupChild $ \child -> mask $ \restore -> do
      done <- newEmptyMVar
      cancelled <- newEmptyMVar
      senderStarted <- newIORef False
      tid <- forkIO $ restore $ mask $ \unmask -> do
        result <- try (unmask (drainFd (childRead child) 16 (2 * 1024 * 1024)))
        putMVar done (result :: Either SomeException (Either CaptureFailure DrainOutcome))
      let cleanup = do
            collectChild child
            bounded "cancel-drainer cleanup" (throwTo tid ThreadKilled)
            _ <- bounded "cancel-drainer completion" (readMVar done)
            started <- readIORef senderStarted
            when started $ bounded "cancel sender cleanup" (readMVar cancelled)
      restore (do
        bounded "cancel-writer READY" $ do
          threadWaitRead readyR
          allocaBytes 1 $ \buf -> do
            got <- fdReadBuf readyR (castPtr buf) 1
            check "live-cancel-writer-ready" (got == 1)
        killer <- mask_ $ do
          sender <- forkIO (restore (throwTo tid ThreadKilled) `finally` putMVar cancelled ())
          writeIORef senderStarted True
          return sender
        bounded "cancellation request" $ do
          let wait = do
                status <- threadStatus killer
                case status of
                  ThreadBlocked BlockedOnException -> return ()
                  -- Delivery between reads can finish immediately.
                  ThreadFinished -> return ()
                  _ -> threadDelay 1000 >> wait
          wait
        -- The writer is still holding the output fd here. Its owned
        -- collection allows a queued cancellation to be delivered;
        -- immediate delivery between reads is equally valid.
        collectChild child
        result <- bounded "cancel-drainer result" (readMVar done)
        bounded "cancel sender completion" (readMVar cancelled)
        check "live-cancel-writer-collected" =<< readIORef (childReaped child)
        case result of
          Right (Left failure) -> do
            let partial = cfPartial failure
                total = doTotal partial
            check "live-cancel-reason" ("thread killed" `isInfixOf` cfReason failure)
            check "live-cancel-nonempty-prefix" (doKept partial == take 16 streamCycle)
            check "live-cancel-processed-count" (total >= 16 && total <= prefixBytes)
            check "live-cancel-discard-count" (doDrained partial == total - 16)
            check "live-cancel-status" (doCapped partial && not (doEOF partial) && not (doHitDrainBound partial))
          _ -> check "live-cancel-failure-value" False)
        `finally` cleanup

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
  let stChunks = feedAll (newCapture 5) [[1, 2], [3, 4, 5], [6, 7, 8]]
  check "feed-multi-chunk-prefix" (captureKept stChunks == [1 .. 5])
  check "feed-multi-chunk-total" (captureTotal stChunks == 8)
  check "feed-multi-chunk-capped" (captureCapped stChunks)
  let stEmpty = feedBytes (newCapture 7) []
  check "feed-empty" (captureKept stEmpty == [] && captureTotal stEmpty == 0)
  let stWide = feedAll (newCapture 7) (map (: []) [1 .. 200])
  check "kept-never-exceeds-cap" (length (captureKept stWide) == 7 && captureTotal stWide == 200)
  -- Pure: feeding past a full cap keeps the first-cap prefix and
  -- still counts every byte (surplus discarded, totals exact).
  let stFull = feedAll (newCapture 3) [[1, 2, 3], [4, 5], [6, 7, 8, 9]]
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

  cancelPartialCheck

  -- Reaping a failed writer is recorded before reporting its error;
  -- cleanup must neither reap again nor replace the original reason.
  failedChild <- newIORef Nothing
  failed <- try (withChild "failed-writer"
    (do child <- spawnChild (\r w -> closeFd r >> closeFd w >> exitImmediately (ExitFailure 7))
        writeIORef failedChild (Just child)
        return child)
    (\_ -> return ())) :: IO (Either IOException ())
  check "failed-writer-original-reason" (case failed of Left err -> "ExitFailure 7" `isInfixOf` show err; Right _ -> False)
  owned <- readIORef failedChild
  check "failed-writer-reap-recorded" =<< maybe (return False) (readIORef . childReaped) owned

  -- An exception in the body also collects a writer that may still
  -- be blocked on its full output pipe.
  abandonedChild <- newIORef Nothing
  abandoned <- try (withChild "abandoned-writer"
    (do child <- spawnBlockWriter (4 * 1024 * 1024)
        writeIORef abandonedChild (Just child)
        return child)
    (\_ -> ioError (userError "intentional body failure"))) :: IO (Either IOException ())
  check "abandoned-writer-original-reason" (case abandoned of Left err -> "intentional body failure" `isInfixOf` show err; Right _ -> False)
  abandonedOwned <- readIORef abandonedChild
  check "abandoned-writer-collected" =<< maybe (return False) (readIORef . childReaped) abandonedOwned

  putStrLn "ALL CAPTURE CHECKS PASSED"
