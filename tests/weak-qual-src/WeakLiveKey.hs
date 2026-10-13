-- SPDX-License-Identifier: Apache-2.0
-- Weak qualification source: live key stays dereferenceable after GC,
-- and the weak-retained value payload reads back through the weak.
-- Standalone Main --io program (module Main); compile this file alone.
-- r2 fix: key on the IORef's MutVar# via mkWeakCell (never the box) +
-- key-only opaque touchPrim root; value payload read solely through
-- the weak. See README.md for the r1 defect and pinned lineage.
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main (main) where

import Data.IORef (newIORef, readIORef)
import GHC.Exts (mkWeak#, mkWeakNoFinalizer#, touch#)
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

-- Opaque root on the primitive cell inside the IORef (reviewed
-- touchPrim shape). A plain read root folds to a constant at -O1
-- (cell dead at GC); the touch keeps the cell alive.
touchPrim :: IORef a -> IO ()
touchPrim c = IO $ \s -> case c of IORef (STRef c#) -> case touch# c# s of s1 -> (# s1, () #)

-- NOINLINE keeps the value allocation inside the helper: after return
-- the value is reachable solely via the weak record, never from main.
-- Keyed on the primitive MutVar# inside the key IORef, never the box:
-- box identity splits under unbox/rebox at -O1 (stillborn weak even
-- with the box held -- WEAKCHAIN-003 shape).
{-# NOINLINE mkLive #-}
mkLive :: IORef Int -> IO (Weak (IORef Int))
mkLive key = do
  val <- newIORef (99 :: Int)
  mkWeakCell key val Nothing

main :: IO ()
main = do
  putStrLn "WEAK-LIVE-KEY start"
  key <- newIORef (1 :: Int)
  w <- mkLive key
  performGC
  mval <- deRefWeak w
  k <- readIORef key
  -- Payload read ONLY through the returned weak value: proves
  -- conditional value retention, not just the alive flag.
  payload <- case mval of
    Nothing -> pure (-1 :: Int)
    Just vc -> readIORef vc
  -- Key-only opaque root after the observations; there is deliberately
  -- no value root (an independent val touch would hide a
  -- conditional-retention failure).
  touchPrim key
  putStrLn ("WEAK-LIVE-KEY key=" ++ show k)
  putStrLn ("WEAK-LIVE-KEY alive=" ++ show (case mval of Nothing -> False; Just _ -> True))
  putStrLn ("WEAK-LIVE-KEY payload=" ++ show payload)
  putStrLn "WEAK-LIVE-KEY end"
