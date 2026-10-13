-- SPDX-License-Identifier: Apache-2.0
-- Weak qualification source: one finalizer action fires after key death.
-- Standalone Main --io program (module Main); compile this file alone.
-- r2 fix: key on the IORef's MutVar# via mkWeakCell, never the box.
-- See README.md for the r1 defect and pinned lineage.
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main (main) where

import Control.Concurrent (threadDelay)
import Data.IORef (modifyIORef', newIORef, readIORef)
import GHC.Exts (mkWeak#, mkWeakNoFinalizer#)
import GHC.IO (IO (..))
import GHC.IORef (IORef (..))
import GHC.STRef (STRef (..))
import GHC.Weak (Weak (..))
import System.Mem (performGC)

-- Key on the primitive MutVar# inside the IORef (base mkWeakIORef
-- keying shape) with arbitrary lifted value + optional finalizer
-- (base mkWeak shape). The Weak# is wrapped in the lifted Weak
-- constructor so public deRefWeak/finalize types are preserved.
mkWeakCell :: IORef k -> v -> Maybe (IO ()) -> IO (Weak v)
mkWeakCell (IORef (STRef key#)) val Nothing = IO $ \s ->
  case mkWeakNoFinalizer# key# val s of (# s1, w# #) -> (# s1, Weak w# #)
mkWeakCell (IORef (STRef key#)) val (Just (IO fin)) = IO $ \s ->
  case mkWeak# key# val fin s of (# s1, w# #) -> (# s1, Weak w# #)

-- NOINLINE keeps the key from floating out to the caller.
-- The finalizer closes over the counter only, never the key or value.
-- No roots here by intent: the key must die. Keyed on the primitive
-- MutVar# inside the IORef (box identity splits at -O1).
{-# NOINLINE mkFinalized #-}
mkFinalized :: IORef Int -> IO (Weak (IORef Int))
mkFinalized fired = do
  key <- newIORef (1 :: Int)
  val <- newIORef (99 :: Int)
  mkWeakCell key val (Just (modifyIORef' fired (+ 1)))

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
