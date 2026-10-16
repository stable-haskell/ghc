-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ForeignFunctionInterface #-}
-- | Direct safe-FFI @shutdownHaskellAndSignal@ acceptance program
-- (Goal 0028 exit path).
--
-- STATUS: typecheck-only at this slice; execution queues behind the
-- single heavy lease (see README.md). This program exercises the
-- NATIVE oracle side of the differential: it shuts Haskell down and
-- re-raises the given signal against its own pid, so the process is
-- expected to die BY the signal (never by @exit@), mirroring the
-- pinned @RtsStartup.c:879-903@ order the JVM half (@SignalTerminal@)
-- implements. Stop\/continue signals are the documented exclusion:
-- the native runtime does not deliver those to itself.
--
-- Usage (queued execution): @SignalTermExec \<signo\>@ prints a
-- flushed @RAISING@ marker, then calls @shutdownHaskellAndSignal sig
-- 0@ (non-fast exit). Expected native outcomes: fatal signals die by
-- the signal (@WIFSIGNALED@); stop\/continue exclusions and
-- default-ignored signals end the process from inside the RTS (@exit@
-- 255, never by returning here). Reaching the Haskell continuation is
-- a contract SLIP (@SLIPPED-ALIVE@ + exit 42, which fails the queued
-- acceptance loudly).
module Main where

import Foreign.C.Types (CInt (..))
import System.Environment (getArgs)
import System.Exit (ExitCode (..), die, exitWith)
import System.IO (hFlush, stdout)
import Text.Read (readMaybe)

-- | @shutdownHaskellAndSignal(int sig, HsBool fastExit)@: @HsBool@ is
-- C @int@, hence @CInt -> CInt -> IO ()@ (NOT @CBool@: Haskell
-- @CBool@ marshals as C @_Bool@, one byte, which would misread the
-- flag). @safe@ (blocking) like every shutdown-path foreign call.
foreign import ccall safe "shutdownHaskellAndSignal"
  shutdownHaskellAndSignal :: CInt -> CInt -> IO ()

main :: IO ()
main = do
  args <- getArgs
  sig <- case args of
    [sigText] -> case readMaybe sigText of
      Just sig | sig > 0 -> pure (sig :: Int)
      _ -> die "usage: SignalTermExec <positive-signo>"
    _ -> die "usage: SignalTermExec <positive-signo>"
  putStrLn ("RAISING " ++ show sig)
  hFlush stdout
  shutdownHaskellAndSignal (fromIntegral sig) 0
  -- NATIVE CONTRACT: shutdownHaskellAndSignal NEVER returns to the
  -- Haskell continuation. Fatal signals die by delivery; ignored and
  -- excluded-signal paths exit 255 from inside the RTS. Reaching here
  -- means the terminal action SLIPPED past its contract: print the
  -- negative witness and exit 42 so queued acceptance fails LOUDLY
  -- instead of mistaking survival for success.
  putStrLn ("SLIPPED-ALIVE " ++ show sig)
  hFlush stdout
  exitWith (ExitFailure 42)
