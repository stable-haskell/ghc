{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- SPDX-License-Identifier: Apache-2.0
-- Native denominator fixture for the slot-12 exception-unwind triad.
-- Mirrors the Java harness legs at Haskell level so the triad can report
-- JVM-per-op vs native-per-op on identical shapes:
--
-- * bracket: 64-deep bracket_ tower with MVar cleanup per level and one
--   outer catch (the exception-catch-unwind:sync shape), timed per level.
-- * nested: 8-deep nested catch# rethrow chain (no MVar), per level.
-- * masked: masked-region catch round-trip.
--
-- Usage: exbench <bracketRounds> <nestedRounds> <maskedRounds>
-- Prints native-<leg>-sec=<seconds> and native-<leg>-count=<got>/<want>
-- lines; exact outcome counters prove no dead code was eliminated.
-- Bad argv (wrong count, negative numbers) exits nonzero.
module Main (main) where

import Control.Concurrent (newMVar, readMVar, modifyMVar_)
import Control.Exception (Exception, bracket_, catch, mask, throwIO)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Text.Printf (printf)

data BenchExc = BenchExc deriving (Show)
instance Exception BenchExc

depth :: Int
depth = 64

nestedDepth :: Int
nestedDepth = 8

bracketRound :: IO Int
bracketRound = do
  cleaned <- newMVar (0 :: Int)
  let frame 0 = throwIO BenchExc
      frame k = bracket_ (pure ()) (modifyMVar_ cleaned (pure . (+ 1))) (frame (k - 1))
  _ <- frame depth `catch` (\(_ :: BenchExc) -> pure ())
  n <- readMVar cleaned
  if n /= depth
    then error "fixture: cleanup count mismatch"
    else pure n

nestedRound :: IO Int
nestedRound = go nestedDepth `catch` (\(_ :: BenchExc) -> pure nestedDepth)
  where
    go 0 = throwIO BenchExc
    go k = (go (k - 1) `catch` (\(_ :: BenchExc) -> throwIO BenchExc))

maskedRound :: IO Int
maskedRound = mask $ \restore -> do
  x <- restore (pure (1 :: Int)) `catch` (\(_ :: BenchExc) -> pure 0)
  _ <- (throwIO BenchExc :: IO Int) `catch` (\(_ :: BenchExc) -> pure 2)
  pure (x + 2)

timeIt :: String -> Int -> IO Int -> IO ()
timeIt name rounds act = do
  t0 <- getCurrentTime
  total <- go rounds 0
  t1 <- getCurrentTime
  let dt = realToFrac (diffUTCTime t1 t0) :: Double
  printf "native-%s-sec=%.6f\n" name dt
  printf "native-%s-count=%d/%d\n" name total (rounds * wantPerRound)
  where
    wantPerRound = case name of
      "bracket" -> depth
      "nested" -> nestedDepth
      _ -> 3
    go 0 !acc = pure acc
    go k !acc = do
      !v <- act
      go (k - 1) (acc + v)

main :: IO ()
main = do
  argv <- getArgs
  case argv of
    [a, b, c] ->
      case (reads a, reads b, reads c) of
        ([(ra, "")], [(rb, "")], [(rc, "")])
          | ra >= 0 && rb >= 0 && rc >= 0 -> do
              timeIt "bracket" ra bracketRound
              timeIt "nested" rb nestedRound
              timeIt "masked" rc maskedRound
        _ -> do
          hPutStrLn stderr "usage: exbench <bracketRounds> <nestedRounds> <maskedRounds> (non-negative ints)"
          exitFailure
    _ -> do
      hPutStrLn stderr "usage: exbench <bracketRounds> <nestedRounds> <maskedRounds>"
      exitFailure
