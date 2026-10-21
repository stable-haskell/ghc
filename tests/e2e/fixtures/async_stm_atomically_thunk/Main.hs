-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Control.Concurrent (MVar, forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (AsyncException (ThreadKilled), SomeException, evaluate, fromException, try)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import GHC.Conc.Sync
  ( BlockReason (BlockedOnSTM)
  , ThreadId
  , ThreadStatus (ThreadBlocked, ThreadDied, ThreadFinished)
  , TVar
  , atomically
  , newTVarIO
  , readTVar
  , readTVarIO
  , retry
  , throwTo
  , threadStatus
  , writeTVar
  , yield
  )
import System.Exit (exitFailure)
import System.IO.Unsafe (unsafePerformIO)

-- The unsafePerformIO result is intentionally one shared thunk. Its IO prefix
-- starts outside STM, then writes and retries inside atomically. Cancelling
-- its first force while parked must leave the TVar write uncommitted; forcing
-- the same binding later must re-enter the STM action and commit it without
-- replaying the surrounding IO prefix.
restartable :: TVar Bool -> TVar Int -> IORef Int -> Int
restartable gate stored starts = unsafePerformIO $ do
  atomicModifyIORef' starts (\n -> let !next = n + 1 in (next, ()))
  value <- atomically $ do
    writeTVar stored 73
    ready <- readTVar gate
    if ready then pure 73 else retry
  pure (value + 1)
{-# NOINLINE restartable #-}

awaitStmPark :: ThreadId -> Int -> IO Bool
awaitStmPark tid = go
  where
    go 0 = pure False
    go remaining = do
      status <- threadStatus tid
      case status of
        ThreadBlocked BlockedOnSTM -> pure True
        ThreadFinished -> pure False
        ThreadDied -> pure False
        _ -> yield >> go (remaining - 1)

wasThreadKilled :: Either SomeException Int -> Bool
wasThreadKilled outcome = case outcome of
  Left exception -> case (fromException exception :: Maybe AsyncException) of
    Just ThreadKilled -> True
    _ -> False
  Right _ -> False

check :: String -> Bool -> IO Bool
check label passed = do
  putStrLn ((if passed then "ok " else "FAIL ") ++ label)
  pure passed

main :: IO ()
main = do
  gate <- newTVarIO False
  stored <- newTVarIO 0
  starts <- newIORef 0
  let shared = restartable gate stored starts
  readyBox <- newEmptyMVar :: IO (MVar ())
  resultBox <- newEmptyMVar :: IO (MVar (Either SomeException Int))
  worker <- forkIO $ do
    outcome <- try $ do
      putMVar readyBox ()
      evaluate shared
    putMVar resultBox outcome

  takeMVar readyBox
  parked <- awaitStmPark worker 100000
  if parked
    then pure ()
    else do
      putStrLn "FAIL worker did not reach BlockedOnSTM; test cancellation not sent"
      exitFailure
  -- throwTo synchronously delivers the async exception; takeMVar separately
  -- observes the worker's caught result after its handler completes.
  throwTo worker ThreadKilled
  firstOutcome <- takeMVar resultBox
  startsAfterAbort <- readIORef starts
  valueAfterAbort <- readTVarIO stored

  atomically (writeTVar gate True)
  secondOutcome <- try (evaluate shared) :: IO (Either SomeException Int)
  startsAfterRestart <- readIORef starts
  valueAfterRestart <- readTVarIO stored
  thirdOutcome <- try (evaluate shared) :: IO (Either SomeException Int)
  startsAfterShare <- readIORef starts
  valueAfterShare <- readTVarIO stored

  let secondValue = case secondOutcome of
        Right value -> Just value
        Left _ -> Nothing
      thirdValue = case thirdOutcome of
        Right value -> Just value
        Left _ -> Nothing
  checks <- sequence
    [ check "first force reached BlockedOnSTM before cancellation" parked
    , check "worker caught the delivered ThreadKilled"
        (wasThreadKilled firstOutcome)
    , check "first STM write was aborted"
        (startsAfterAbort == 1 && valueAfterAbort == 0)
    , check "same thunk restarted and committed the transaction"
        (secondValue == Just 74 && startsAfterRestart == 1 && valueAfterRestart == 73)
    , check "later force shares without replaying the unsafe IO prefix"
        (thirdValue == Just 74 && startsAfterShare == 1 && valueAfterShare == 73)
    ]
  if and checks then pure () else exitFailure
