-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ForeignFunctionInterface #-}
module ExitSlice
  ( shutdownHaskellAndExit
  , shutdownHaskellAndSignal
  , exitCode
  , signalSelf
  , caughtExit
  , caughtSignal
  , bufferedExit
  , childExit
  ) where

import Control.Concurrent (forkIO, newEmptyMVar, takeMVar)
import Control.Exception (SomeException, catch)
import Foreign.C.Types (CInt(..))
import Prelude
import System.IO (BufferMode(BlockBuffering), hSetBuffering, stdout)

-- Shutdown ccall acceptance slice (Goal 0028 Hello production path).
--
-- Pinned C shape (pinned-GHC RtsAPI.h, both STG_NORETURN):
--   void shutdownHaskellAndExit(int exitCode, int fastExit);
--   void shutdownHaskellAndSignal(int sig, int fastExit);
-- Both value arguments are signed C int; both flags are C int read as
-- boolean (any nonzero value selects the fast path). Every entry below
-- terminates the process, so the differential runner invokes one case
-- per process and observes stdout/stderr/exit-status (or death-by-signal
-- for the signal cases) on the native leg versus the JVM leg. This task
-- is typecheck-only; execution queues behind the single heavy lease.

foreign import ccall safe "shutdownHaskellAndExit" shutdownHaskellAndExit
  :: CInt -> CInt -> IO ()
foreign import ccall safe "shutdownHaskellAndSignal" shutdownHaskellAndSignal
  :: CInt -> CInt -> IO ()

-- Uncaught status case: the process must exit with exactly this code.
exitCode :: CInt -> CInt -> IO ()
exitCode code fast = shutdownHaskellAndExit code fast

-- Signal case: the process must die by exactly this signal (a real
-- signal terminal, never a synthesized 128+sig exit status).
signalSelf :: CInt -> CInt -> IO ()
signalSelf sig fast = shutdownHaskellAndSignal sig fast

-- Caught-continuation case: the shutdown request is a non-catchable
-- terminal control. Neither the handler nor the continuation may run on
-- either leg; the observable outcome is identical to 'exitCode'.
caughtExit :: CInt -> CInt -> IO ()
caughtExit code fast = do
  r <- (shutdownHaskellAndExit code fast >> return "continued")
    `catch` (\(e :: SomeException) -> return ("caught: " ++ show e))
  putStrLn r

-- Signal variant of the caught-continuation case.
caughtSignal :: CInt -> CInt -> IO ()
caughtSignal sig fast = do
  r <- (shutdownHaskellAndSignal sig fast >> return "continued")
    `catch` (\(e :: SomeException) -> return ("caught: " ++ show e))
  putStrLn r

-- Buffered-output fast-vs-safe distinguisher: the marker sits in a
-- block buffer with no flush. The safe path flushes it at shutdown;
-- the fast path drops it. The queued native run records which leg
-- shows the marker; the JVM leg must agree.
bufferedExit :: CInt -> IO ()
bufferedExit fast = do
  hSetBuffering stdout (BlockBuffering Nothing)
  putStr "exit-buffered-marker\n"
  shutdownHaskellAndExit 7 fast

-- Child-request case: a forked thread issues the shutdown request while
-- the main thread blocks. The request is process-owned-observable, so
-- the process must exit with the child's code.
childExit :: CInt -> CInt -> IO ()
childExit code fast = do
  done <- newEmptyMVar
  _ <- forkIO (shutdownHaskellAndExit code fast)
  takeMVar done
