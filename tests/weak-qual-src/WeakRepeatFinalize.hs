-- SPDX-License-Identifier: Apache-2.0
-- Weak qualification source: repeated explicit finalize runs the action once.
-- Standalone Main --io program (module Main); compile this file alone.
-- r2 fix: key on the IORef's MutVar# via mkWeakCell (never the box) +
-- key-only opaque touchPrim root; live-before-first-call control guards
-- the explicit-finalize reading. See README.md for the r1 defect and
-- pinned lineage.
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main (main) where

import Data.IORef (modifyIORef', newIORef, readIORef)
import GHC.Exts (mkWeak#, mkWeakNoFinalizer#, touch#)
import GHC.IO (IO (..))
import GHC.IORef (IORef (..))
import GHC.STRef (STRef (..))
import GHC.Weak (Weak (..))
import System.Mem.Weak (deRefWeak, finalize)

-- Key on the primitive MutVar# inside the IORef (base mkWeakIORef
-- keying shape) with arbitrary lifted value + optional finalizer
-- (base mkWeak shape). The Weak# is wrapped in the lifted Weak
-- constructor so public deRefWeak/finalize types are preserved.
mkWeakCell :: IORef k -> v -> Maybe (IO ()) -> IO (Weak v)
mkWeakCell (IORef (STRef key#)) val Nothing = IO $ \s ->
  case mkWeakNoFinalizer# key# val s of (# s1, w# #) -> (# s1, Weak w# #)
mkWeakCell (IORef (STRef key#)) val (Just (IO fin)) = IO $ \s ->
  case mkWeak# key# val fin s of (# s1, w# #) -> (# s1, Weak w# #)

-- Opaque root on the primitive cell inside the IORef (reviewed
-- touchPrim shape). Keeps the key cell alive across the finalize calls
-- so the key cannot die mid-case (a plain read root folds away at -O1).
touchPrim :: IORef a -> IO ()
touchPrim c = IO $ \s -> case c of IORef (STRef c#) -> case touch# c# s of s1 -> (# s1, () #)

main :: IO ()
main = do
  putStrLn "WEAK-REPEAT-FINALIZE start"
  key <- newIORef (1 :: Int)
  val <- newIORef (99 :: Int)
  fired <- newIORef (0 :: Int)
  -- Keyed on the primitive MutVar# inside the IORef, never the box.
  -- val is never read or rooted after this line (key-only touch below).
  w <- mkWeakCell key val (Just (modifyIORef' fired (+ 1)))
  -- Live-before-first-call control: the weak must be alive here, so a
  -- dead read later cannot masquerade as explicit-finalize behavior.
  mBefore <- deRefWeak w
  putStrLn ("WEAK-REPEAT-FINALIZE before=" ++ show (case mBefore of Nothing -> False; Just _ -> True))
  -- Repeat: the first call runs the action; later calls are no-ops.
  finalize w
  finalize w
  finalize w
  n <- readIORef fired
  mval <- deRefWeak w
  k <- readIORef key
  -- Key-only opaque root after the observations; the key stays live
  -- while the weak itself is dead by explicit finalize.
  touchPrim key
  putStrLn ("WEAK-REPEAT-FINALIZE key=" ++ show k)
  putStrLn ("WEAK-REPEAT-FINALIZE fired=" ++ show n)
  putStrLn ("WEAK-REPEAT-FINALIZE alive=" ++ show (case mval of Nothing -> False; Just _ -> True))
  putStrLn "WEAK-REPEAT-FINALIZE end"
