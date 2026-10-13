-- SPDX-License-Identifier: Apache-2.0
-- Weak qualification source: dead key reads Nothing after GC.
-- Standalone Main --io program (module Main); compile this file alone.
-- r2 fix: key on the IORef's MutVar# via mkWeakCell, never the box.
-- See README.md for the r1 defect and pinned lineage.
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main (main) where

import Data.IORef (newIORef)
import GHC.Exts (mkWeak#, mkWeakNoFinalizer#)
import GHC.IO (IO (..))
import GHC.IORef (IORef (..))
import GHC.STRef (STRef (..))
import GHC.Weak (Weak (..))
import System.Mem (performGC)
import System.Mem.Weak (deRefWeak)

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
-- No roots here by intent: the key must die. Keyed on the primitive
-- MutVar# inside the IORef (box identity splits at -O1).
{-# NOINLINE mkDead #-}
mkDead :: IO (Weak (IORef Int))
mkDead = do
  key <- newIORef (1 :: Int)
  val <- newIORef (99 :: Int)
  mkWeakCell key val Nothing

main :: IO ()
main = do
  putStrLn "WEAK-DEAD-KEY start"
  w <- mkDead
  performGC
  performGC
  mval <- deRefWeak w
  putStrLn ("WEAK-DEAD-KEY alive=" ++ show (case mval of Nothing -> False; Just _ -> True))
  putStrLn "WEAK-DEAD-KEY end"
