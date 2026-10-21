-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Control.Concurrent
  ( MVar, forkIO, newEmptyMVar, putMVar, readMVar, takeMVar
  , tryPutMVar, tryTakeMVar
  )
import Control.Exception
  ( AsyncException (ThreadKilled), SomeException, evaluate, fromException, try )
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import GHC.Conc.Sync
  ( BlockReason (BlockedOnMVar), ThreadId
  , ThreadStatus (ThreadBlocked, ThreadDied, ThreadFinished)
  , threadStatus, throwTo, yield
  )
import System.Exit (exitFailure)
import System.IO.Unsafe (unsafePerformIO)

require :: String -> Bool -> IO ()
require name ok = if ok then putStrLn ("ok " ++ name) else do
  putStrLn ("FAIL " ++ name)
  exitFailure

bump :: IORef Int -> IO ()
bump ref = atomicModifyIORef' ref (\n -> let !next = n + 1 in (next, ()))

-- Keep a single shared UPDATE around an actual blocking put. Cancellation
-- must suspend that put, not commit it or restart the already-run IO prefix.
pendingPut :: MVar Int -> IORef Int -> IORef Int -> Int
pendingPut box prefix suffix = unsafePerformIO $ do
  bump prefix
  putMVar box 22
  bump suffix
  pure 74
{-# NOINLINE pendingPut #-}

awaitPutPark :: ThreadId -> Int -> IO Bool
awaitPutPark tid = go
  where
    go 0 = pure False
    go n = do
      status <- threadStatus tid
      case status of
        ThreadBlocked BlockedOnMVar -> pure True
        ThreadFinished -> pure False
        ThreadDied -> pure False
        _ -> yield >> go (n - 1)

forceWorker :: Int -> MVar (Either SomeException Int) -> IO ThreadId
forceWorker shared done = forkIO $ do
  -- The exception catch is outside the shared thunk's UPDATE.
  result <- try (evaluate shared)
  putMVar done result

main :: IO ()
main = do
  fast <- newEmptyMVar
  putMVar fast (41 :: Int)
  refused <- tryPutMVar fast 99
  original <- takeMVar fast
  require "failed tryPut preserves value" (not refused && original == 41)
  accepted <- tryPutMVar fast 42
  observed <- readMVar fast
  taken <- takeMVar fast
  require "put and tryPut return with exact values" (accepted && observed == 42 && taken == 42)

  box <- newEmptyMVar
  putMVar box 11
  prefix <- newIORef 0
  suffix <- newIORef 0
  let shared = pendingPut box prefix suffix
  done <- newEmptyMVar
  worker <- forceWorker shared done
  parked <- awaitPutPark worker 100000
  if not parked then do
    -- Release the full cell before joining on this exceptional setup path.
    _ <- tryTakeMVar box
    _ <- takeMVar done
    require "first force really blocks on put" False
  else pure ()
  throwTo worker ThreadKilled
  killed <- takeMVar done
  require "ordinary cancellation caught" (case killed of
    Left ex -> fromException ex == Just ThreadKilled
    Right _ -> False)
  stillFirst <- readMVar box
  starts <- readIORef prefix
  ends <- readIORef suffix
  require "cancel does not commit pending value" (stillFirst == 11 && starts == 1 && ends == 0)

  retryDone <- newEmptyMVar
  resumer <- forceWorker shared retryDone
  reparked <- awaitPutPark resumer 100000
  if not reparked then do
    _ <- tryTakeMVar box
    _ <- takeMVar retryDone
    require "reforce retries pending put" False
  else pure ()
  first <- takeMVar box
  resumed <- takeMVar retryDone
  second <- takeMVar box
  startsAfter <- readIORef prefix
  endsAfter <- readIORef suffix
  require "reforce conserves both payloads" (first == 11 && second == 22 && case resumed of
    Right value -> value == 74
    Left _ -> False)
  require "prefix and suffix run once" (startsAfter == 1 && endsAfter == 1)
  again <- evaluate shared
  leftover <- tryTakeMVar box
  require "shared result never repeats put" (again == 74 && leftover == Nothing)
