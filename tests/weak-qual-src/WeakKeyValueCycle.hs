-- SPDX-License-Identifier: Apache-2.0
-- Weak qualification source: key/value cycle held only via the weak record.
-- Standalone Main --io program (module Main); compile this file alone.
-- r2 fix: key on the IORef's MutVar# via mkWeakCell (never the box);
-- the Node links back to the key IORef. See README.md for the r1
-- defect and pinned-signature lineage.
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main (main) where

import Data.IORef (newIORef, writeIORef)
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
-- (The genuine 2-arg Data.IORef.mkWeakIORef cannot express this case:
-- its value is fixed to the IORef itself, never a Node.)
mkWeakCell :: IORef k -> v -> Maybe (IO ()) -> IO (Weak v)
mkWeakCell (IORef (STRef key#)) val Nothing = IO $ \s ->
  case mkWeakNoFinalizer# key# val s of (# s1, w# #) -> (# s1, Weak w# #)
mkWeakCell (IORef (STRef key#)) val (Just (IO fin)) = IO $ \s ->
  case mkWeak# key# val fin s of (# s1, w# #) -> (# s1, Weak w# #)

data Node = Node Int (IORef (Maybe Node))

-- NOINLINE keeps the cycle from floating out to the caller.
-- No roots here by intent: the pair must die. Keyed on the primitive
-- MutVar# inside the key IORef, so no box-identity hazard.
{-# NOINLINE mkCycle #-}
mkCycle :: IO (Weak Node)
mkCycle = do
  keyRef <- newIORef (Nothing :: Maybe Node)
  let value = Node 7 keyRef
  writeIORef keyRef (Just value)
  mkWeakCell keyRef value Nothing

main :: IO ()
main = do
  putStrLn "WEAK-CYCLE start"
  w <- mkCycle
  performGC
  performGC
  mval <- deRefWeak w
  putStrLn ("WEAK-CYCLE alive=" ++ show (case mval of Nothing -> False; Just _ -> True))
  putStrLn "WEAK-CYCLE end"
