-- SPDX-License-Identifier: Apache-2.0
-- Weak qualification source: one finalizer action fires after key death.
-- Standalone Main --io program (module Main); compile this file alone.
-- r1 fix: primitive MutVar# keying (base mkWeakIORef shape), never the box.
module Main (main) where

import Control.Concurrent (threadDelay)
import Data.IORef
import System.Mem (performGC)
import System.Mem.Weak (Weak, mkWeakIORef)

-- NOINLINE keeps the key from floating out to the caller.
-- The finalizer closes over the counter only, never the key or value.
-- No roots here by intent: the key must die. Keyed on the primitive
-- MutVar# inside the IORef (box identity splits at -O1).
{-# NOINLINE mkFinalized #-}
mkFinalized :: IORef Int -> IO (Weak (IORef Int))
mkFinalized fired = do
  key <- newIORef (1 :: Int)
  val <- newIORef (99 :: Int)
  mkWeakIORef key val (Just (modifyIORef' fired (+ 1)))

-- Bounded settle loop: GC + short sleep until the action runs or budget ends.
settle :: IORef Int -> Int -> IO ()
settle _ 0 = pure ()
settle fired n = do
  seen <- readIORef fired
  if seen > 0
    then pure ()
    else do
      performGC
      threadDelay 50000
      settle fired (n - 1)

main :: IO ()
main = do
  putStrLn "WEAK-FINALIZER start"
  fired <- newIORef (0 :: Int)
  _w <- mkFinalized fired
  performGC
  settle fired 40
  n <- readIORef fired
  putStrLn ("WEAK-FINALIZER fired=" ++ show n)
  putStrLn "WEAK-FINALIZER end"
