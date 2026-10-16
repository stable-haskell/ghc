-- SPDX-License-Identifier: Apache-2.0
module Main where

import ExitSlice
import Foreign.C.Types (CInt(..))
import Prelude
import System.Environment (getArgs)
import System.Exit (die)

-- Exit-slice native driver (Goal 0028). One case per process invocation:
-- every case terminates the process, so the differential runner runs
-- argv-selected cases and compares stdout/stderr/exit-status (or
-- death-by-signal) between the native leg and the JVM leg. Typecheck-only
-- in this task; execution queues behind the single heavy lease.

usage :: String
usage = unlines
  [ "usage:"
  , "  ExitNativeMain exit <code> <fast>"
  , "  ExitNativeMain signal <sig> <fast>"
  , "  ExitNativeMain caught <code> <fast>"
  , "  ExitNativeMain caught-signal <sig> <fast>"
  , "  ExitNativeMain buffered <fast>"
  , "  ExitNativeMain child <code> <fast>"
  ]

readCInt :: String -> String -> IO CInt
readCInt what s = case reads s of
  [(n, "")] -> return (fromInteger n)
  _ -> die ("bad " ++ what ++ ": " ++ s)

main :: IO ()
main = do
  argv <- getArgs
  case argv of
    ["exit", code, fast] -> do
      c <- readCInt "code" code
      f <- readCInt "fast" fast
      exitCode c f
    ["signal", sig, fast] -> do
      g <- readCInt "sig" sig
      f <- readCInt "fast" fast
      signalSelf g f
    ["caught", code, fast] -> do
      c <- readCInt "code" code
      f <- readCInt "fast" fast
      caughtExit c f
    ["caught-signal", sig, fast] -> do
      g <- readCInt "sig" sig
      f <- readCInt "fast" fast
      caughtSignal g f
    ["buffered", fast] -> do
      f <- readCInt "fast" fast
      bufferedExit f
    ["child", code, fast] -> do
      c <- readCInt "code" code
      f <- readCInt "fast" fast
      childExit c f
    _ -> die usage
