{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 3 family 18: STM contended bank (Section 9).
-- Workers perform fixed transfers around a shared account ring; debit and
-- credit happen in one transaction. Separate deterministic rounds force
-- retry and orElse through barrier-controlled empty/nonempty accounts.
-- Verifies conserved funds, nonnegative balances, completed transfer
-- counts, and joined workers. One capability is the baseline.
module Main (main) where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception (evaluate)
import Control.Monad (forM_, replicateM_, when)
import BenchmarkHarness (Params (..), runBenchmark)

paramWorkers :: Params -> Int
paramWorkers p = maybe 4 read (lookup "workers" (pExtra p))

paramTransfers :: Params -> Int
paramTransfers p = maybe 2000 read (lookup "transfers" (pExtra p))

-- Deterministic retry round: waiter blocks on an empty account until the
-- barrier releases the funder; orElse picks the first nonempty account.
retryRound :: Int -> IO Int
retryRound seed = do
  empty <- newTVarIO (0 :: Int)
  full <- newTVarIO (10 :: Int)
  gate <- newEmptyMVar
  waiterDone <- newEmptyMVar
  funderDone <- newEmptyMVar
  _ <- forkIO $ do
    v <- atomically $ do
      e <- readTVar empty
      if e <= 0 then retry else pure e
    putMVar waiterDone v
  _ <- forkIO $ do
    takeMVar gate
    atomically $ writeTVar empty (7 :: Int)
    putMVar funderDone ()
  -- orElse probe before funding: full wins deterministically.
  picked <- atomically $
    (readTVar empty >>= \e -> if e > 0 then pure e else retry)
      `orElse` readTVar full
  when (picked /= 10) (error "stm-contended-bank: orElse picked wrong account")
  putMVar gate ()
  funded <- takeMVar waiterDone
  takeMVar funderDone
  when (funded /= 7) (error "stm-contended-bank: retry wake value mismatch")
  pure (seed + picked + funded)

kernel :: Int -> Int -> Int -> IO Int
kernel workers transfers seed = do
  accounts <- mapM (const (newTVarIO (2 * transfers))) [1 .. workers]
  dones <- mapM (const newEmptyMVar) [1 .. workers]
  forM_ [0 .. workers - 1] $ \w ->
    forkIO (worker (accounts !! w) (accounts !! ((w + 1) `mod` workers)) (dones !! w))
      >> pure ()
  mapM_ takeMVar dones
  balances <- mapM readTVarIO accounts
  let total = sum balances
  when (total /= workers * 2 * transfers) (error "stm-contended-bank: funds not conserved")
  when (any (< 0) balances) (error "stm-contended-bank: negative balance")
  extra <- retryRound seed
  pure (total + extra)
  where
    worker from to done = go transfers
      where
        go 0 = putMVar done ()
        go k = do
          atomically $ do
            a <- readTVar from
            when (a <= 0) retry
            writeTVar from (a - 1)
            b <- readTVar to
            writeTVar to (b + 1)
          go (k - 1)

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let workers = paramWorkers params
      transfers = paramTransfers params
  pure $ \seed -> kernel workers transfers seed >>= evaluate

main :: IO ()
main = runBenchmark "stm-contended-bank" prepare
