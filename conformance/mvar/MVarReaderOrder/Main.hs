-- SPDX-License-Identifier: Apache-2.0
-- | Reader LIFO via forkIO + BlockedOnMVar barriers.
-- Fingerprint uses wake order (done channel), not id-sort — LIFO is about wake order.
module Main (main) where
import Control.Concurrent
import Control.Monad (void)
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
  older <- forkIO $ do
    v <- readMVar m
    putMVar done (1 :: Int, v)
  waitBlocked older
  newer <- forkIO $ do
    v <- readMVar m
    putMVar done (2 :: Int, v)
  waitBlocked newer
  putMVar m 9
  (a, va) <- takeMVar done
  (b, vb) <- takeMVar done
  -- LIFO among readers: newer (2) should appear first on done.
  print (a * 1000 + va * 100 + b * 10 + vb)
