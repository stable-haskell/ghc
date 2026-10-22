-- SPDX-License-Identifier: Apache-2.0
module Main (main) where

import Control.Concurrent
  ( MVar, ThreadId, forkFinally, newEmptyMVar, putMVar, takeMVar, tryPutMVar, tryReadMVar, yield )
import Control.Exception
  ( AsyncException (ThreadKilled), SomeException, fromException, mask, throwIO, throwTo, try )
import Control.Monad (forM_, unless)
import GHC.Conc.Sync
  ( BlockReason (BlockedOnSTM), ThreadStatus (ThreadBlocked, ThreadDied, ThreadFinished)
  , TVar, atomically, newTVarIO, readTVar, readTVarIO, retry, threadStatus, writeTVar )

budget :: Int
budget = 100000

failure :: String -> IO a
failure label = ioError (userError label)

require :: String -> Bool -> IO ()
require label condition = unless condition (failure label)

awaitBox :: String -> MVar a -> IO a
awaitBox label box = go budget
  where
    go 0 = failure ("bounded observation unavailable: " ++ label)
    go remaining = do
      value <- tryReadMVar box
      case value of
        Just result -> pure result
        Nothing -> yield >> go (remaining - 1)

awaitPark :: String -> ThreadId -> IO ()
awaitPark label tid = go budget
  where
    go 0 = failure ("worker did not reach BlockedOnSTM: " ++ label)
    go remaining = do
      status <- threadStatus tid
      case status of
        ThreadBlocked BlockedOnSTM -> pure ()
        ThreadFinished -> failure ("worker finished before STM park: " ++ label)
        ThreadDied -> failure ("worker died before STM park: " ++ label)
        _ -> yield >> go (remaining - 1)

reap :: ThreadId -> MVar (Either SomeException a) -> IO ()
reap tid done = do
  completed <- tryReadMVar done
  case completed of
    Nothing -> throwTo tid ThreadKilled
    Just _ -> pure ()
  _ <- awaitBox "owned child completion" done
  let go 0 = failure "owned child did not terminate during bounded cleanup"
      go remaining = do
        status <- threadStatus tid
        case status of
          ThreadFinished -> pure ()
          ThreadDied -> pure ()
          _ -> yield >> go (remaining - 1)
  go budget

-- Cleanup runs even if park observation or delivery fails. Keep the original
-- body exception if cleanup also fails; successful bodies must pass cleanup.
withChild :: IO a -> IO () -> (ThreadId -> MVar (Either SomeException a) -> IO b) -> IO b
withChild action release use = mask $ \restore -> do
  done <- newEmptyMVar
  tid <- forkFinally (restore action) (putMVar done)
  outcome <- try (restore (use tid done))
  -- Open fixture-owned gates before cancelling: this worker intentionally
  -- catches its first ThreadKilled and must not re-park during failed setup.
  released <- try release
  cleaned <- try (reap tid done)
  case outcome of
    Left exception -> throwIO (exception :: SomeException)
    Right value -> case released of
      Left exception -> throwIO (exception :: SomeException)
      Right () -> case cleaned of
        Left exception -> throwIO (exception :: SomeException)
        Right () -> pure value

childResult :: String -> MVar (Either SomeException a) -> IO a
childResult label done = do
  outcome <- awaitBox label done
  case outcome of
    Left exception -> throwIO exception
    Right value -> pure value

worker :: TVar Int -> TVar Int -> TVar Int -> TVar Int -> MVar () -> IO Int
worker oldA oldB freshA freshB caught = do
  original <- try (atomically $ do
    a <- readTVar oldA
    b <- readTVar oldB
    if a + b < 0 then pure (a + b) else retry)
  case original of
    Right _ -> failure "old transaction unexpectedly completed"
    Left exception -> case fromException exception of
      Just ThreadKilled -> pure ()
      _ -> throwIO (exception :: SomeException)
  -- This handshake is AFTER the same worker's catch, before its disjoint retry.
  putMVar caught ()
  atomically $ do
    a <- readTVar freshA
    b <- readTVar freshB
    if a == 0 && b == 42 then pure b else retry

main :: IO ()
main = do
  oldA <- newTVarIO 0
  oldB <- newTVarIO 0
  freshA <- newTVarIO 0
  freshB <- newTVarIO 0
  caught <- newEmptyMVar
  writerStarted <- newEmptyMVar
  finishChurn <- newEmptyMVar
  withChild (worker oldA oldB freshA freshB caught)
      (atomically (writeTVar freshB 42)) $ \tid done -> do
    awaitPark "old two-TVar read set" tid
    putStrLn "ok worker parked on old two-TVar read set"
    let oldWriter = do
          putMVar writerStarted ()
          forM_ [1 .. 128 :: Int] $ \n -> do
            atomically (writeTVar oldB n)
            yield
          takeMVar finishChurn
          forM_ [129 .. 256 :: Int] $ \n -> do
            atomically (writeTVar oldB n)
            yield
    let releaseWriter = do
          _ <- tryPutMVar finishChurn ()
          pure ()
    withChild oldWriter releaseWriter $ \_ writerDone -> do
      _ <- awaitBox "old writer started" writerStarted
      throwTo tid ThreadKilled
      _ <- awaitBox "same worker caught ThreadKilled" caught
      putStrLn "ok same worker caught synchronous ThreadKilled"
      awaitPark "disjoint fresh two-TVar read set" tid
      putStrLn "ok worker parked on disjoint fresh two-TVar read set"
      putMVar finishChurn ()
      childResult "old writer finished" writerDone
      oldValue <- readTVarIO oldB
      require "old writer did not complete its bounded churn" (oldValue == 256)
      awaitPark "fresh retry after old writer finished" tid
      putStrLn "ok old writer finished without completing fresh retry"
      -- freshA is read first and remains unchanged: write the noncanonical TVar.
      atomically (writeTVar freshB 42)
      result <- childResult "fresh transaction result" done
      oldAValue <- readTVarIO oldA
      freshAValue <- readTVarIO freshA
      require "fresh noncanonical write did not produce exact result"
        (result == 42 && oldAValue == 0 && freshAValue == 0)
      putStrLn "ok fresh noncanonical TVar write returned 42"
