-- SPDX-License-Identifier: Apache-2.0
-- | Taker FIFO via forkIO + BlockedOnMVar barriers (no timing).
-- Fingerprint is sorted by waiter id so done-channel races do not mask value binding.
module Main (main) where
import Control.Concurrent
import Control.Monad (void, replicateM)
import Data.List (sortOn)
import GHC.Conc (ThreadStatus(..), BlockReason(..), threadStatus)

waitBlocked :: ThreadId -> IO ()
waitBlocked tid = do
  st <- threadStatus tid
  case st of
    ThreadBlocked BlockedOnMVar -> return ()
    _ -> do
      yield
      waitBlocked tid

main :: IO ()
main = do
  m <- newEmptyMVar :: IO (MVar Int)
  done <- newEmptyMVar
  t1 <- forkIO $ do
    v <- takeMVar m
    putMVar done (1 :: Int, v)
  waitBlocked t1
  t2 <- forkIO $ do
    v <- takeMVar m
    putMVar done (2 :: Int, v)
  waitBlocked t2
  putMVar m 10
  putMVar m 20
  rs <- replicateM 2 (takeMVar done)
  let [(a, va), (b, vb)] = sortOn fst rs
  -- FIFO: waiter 1 gets first put (10); waiter 2 gets 20 → 2120.
  print (a * 1000 + va * 100 + b * 10 + vb)
