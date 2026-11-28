{-# LANGUAGE DeriveDataTypeable #-}
-- SPDX-License-Identifier: Apache-2.0
--
-- Native-GHC timing denominator for the rem-p2-perf-sub2x
-- exception catch/unwind fast-path triad
-- (tests/bench/test_exception_catch_fastpath_triad.py).
--
-- Runs four logically-matched workloads and prints per-leg wall seconds
-- plus exact outcome counters (the counters prove every iteration did real
-- exception work; GHC must not discard the loops):
--
--   sync    : N single catch/throwIO round-trips (matches the RTS
--             push/raise/inline-unwind/finish round-trip).
--   nested  : M rounds of 8-deep nested catch with rethrow (matches the
--             RTS 8-deep compiled-catch rethrow chain; 8 catches/round).
--   mask    : K mask_ round-trips (matches the RTS MaskFrame push/finish
--             lattice leg).
--   async   : Self-throwTo deliveries (single-threaded throwTo to
--             the thread's own id, caught immediately). Deterministic by
--             construction; measures throwTo delivery throughput as the
--             ratio denominator. Cross-thread interleave semantics (LIFO
--             order, masked deferral, empty drain) are pinned by the
--             RTS-level Java legs driving the real pending-async queue.
--
-- Usage: ExceptionCatchFastpath [syncN nestedM maskK mcatchC asyncA]
-- Defaults are zero (smoke): counts must be given explicitly.
-- Exit status: 0 on success with all counters exact, 1 otherwise
-- (including unparseable argv: fail-closed CLI).
module Main (main) where

import Control.Concurrent (myThreadId, throwTo)
import Control.Exception (Exception, mask_, catch, throwIO)
import Control.Monad (forM_)
import Data.IORef (IORef, newIORef, modifyIORef', readIORef)
import Data.Time.Clock (getCurrentTime, diffUTCTime)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, hSetBuffering, stdout, stderr, BufferMode (..))
import Text.Read (readMaybe)

data CatchEx = CatchEx deriving (Show, Eq)

instance Exception CatchEx

timeIt :: IO a -> IO (a, Double)
timeIt act = do
  t0 <- getCurrentTime
  r <- act
  t1 <- getCurrentTime
  let dt = realToFrac (diffUTCTime t1 t0) :: Double
  return (r, dt)

loopSync :: IORef Int -> Int -> IO ()
loopSync _ 0 = return ()
loopSync ref k = do
  catch (throwIO CatchEx) (\CatchEx -> modifyIORef' ref (+1))
  loopSync ref (k - 1)

nested8 :: IORef Int -> IO ()
nested8 ref =
  catch (catch (catch (catch (catch (catch (catch (catch
    (throwIO CatchEx)
    (\CatchEx -> throwIO CatchEx))
    (\CatchEx -> throwIO CatchEx))
    (\CatchEx -> throwIO CatchEx))
    (\CatchEx -> throwIO CatchEx))
    (\CatchEx -> throwIO CatchEx))
    (\CatchEx -> throwIO CatchEx))
    (\CatchEx -> throwIO CatchEx))
    (\CatchEx -> modifyIORef' ref (+8))

loopNested :: IORef Int -> Int -> IO ()
loopNested _ 0 = return ()
loopNested ref k = nested8 ref >> loopNested ref (k - 1)

loopMask :: IORef Int -> Int -> IO ()
loopMask _ 0 = return ()
loopMask ref k = do
  mask_ (return ())
  modifyIORef' ref (+1)
  loopMask ref (k - 1)

loopMaskedCatch :: IORef Int -> Int -> IO ()
loopMaskedCatch _ 0 = return ()
loopMaskedCatch ref k = do
  mask_ (catch (throwIO CatchEx) (\CatchEx -> modifyIORef' ref (+1)))
  loopMaskedCatch ref (k - 1)

loopAsync :: Int -> IO Int
loopAsync n = do
  -- Deterministic by construction: single-threaded self-throwTo. An
  -- earlier cross-thread ping-pong design (worker throwTo-ing the main
  -- thread once per go-token, acknowledged 1:1) flaked under host load
  -- (uncaught CatchEx in ~10-20% of 200k-round runs): with two green
  -- threads no MVar handshake can totally order a pending throwTo
  -- delivery against the catch scope and loop exit, so no pairing
  -- invariant closes the race. Cross-thread interleave SEMANTICS (LIFO
  -- order, masked deferral, empty drain) are pinned instead by the
  -- RTS-level Java legs, which drive the real pending-async queue; this
  -- leg measures throwTo delivery throughput as the ratio denominator.
  me <- myThreadId
  ref <- newIORef (0 :: Int)
  forM_ [1 .. n] $ \_ ->
    catch (throwTo me CatchEx) (\CatchEx -> modifyIORef' ref (+1))
  readIORef ref

main :: IO ()
main = do
  argv <- getArgs
  case mapM readMaybe argv of
    Just [s, ne, mk, mc, a]
      | s >= 0 && ne >= 0 && mk >= 0 && mc >= 0 && a >= 0 -> run s ne mk mc a
    _ -> do
      hPutStrLn stderr "usage: ExceptionCatchFastpath syncN nestedM maskK mcatchC asyncA (all >= 0)"
      exitFailure

run :: Int -> Int -> Int -> Int -> Int -> IO ()
run s ne mk mc a = do
  -- Line buffering: a crash must leave the completed legs' lines behind
  -- instead of losing everything in the block buffer.
  hSetBuffering stdout LineBuffering
  sRef <- newIORef (0 :: Int)
  ((), sT) <- timeIt (loopSync sRef s)
  sN <- readIORef sRef
  hPutStrLn stderr "LEG sync done"
  nRef <- newIORef (0 :: Int)
  ((), nT) <- timeIt (loopNested nRef ne)
  nN <- readIORef nRef
  hPutStrLn stderr "LEG nested done"
  mRef <- newIORef (0 :: Int)
  ((), mT) <- timeIt (loopMask mRef mk)
  mN <- readIORef mRef
  hPutStrLn stderr "LEG mask done"
  cRef <- newIORef (0 :: Int)
  ((), cT) <- timeIt (loopMaskedCatch cRef mc)
  cN <- readIORef cRef
  hPutStrLn stderr "LEG mcatch done"
  (aN, aT) <- timeIt (loopAsync a)
  hPutStrLn stderr "LEG async done"
  putStrLn ("native-sync-sec=" ++ show sT)
  putStrLn ("native-sync-count=" ++ show sN ++ "/" ++ show s)
  putStrLn ("native-nested-sec=" ++ show nT)
  putStrLn ("native-nested-count=" ++ show nN ++ "/" ++ show (8 * ne))
  putStrLn ("native-mask-sec=" ++ show mT)
  putStrLn ("native-mask-count=" ++ show mN ++ "/" ++ show mk)
  putStrLn ("native-masked-catch-sec=" ++ show cT)
  putStrLn ("native-masked-catch-count=" ++ show cN ++ "/" ++ show mc)
  putStrLn ("native-async-sec=" ++ show aT)
  putStrLn ("native-async-count=" ++ show aN ++ "/" ++ show a)
  if sN == s && nN == 8 * ne && mN == mk && cN == mc && aN == a
    then exitSuccess
    else do
      hPutStrLn stderr "counter mismatch: dead code eliminated or delivery lost"
      exitFailure
