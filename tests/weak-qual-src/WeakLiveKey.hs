-- SPDX-License-Identifier: Apache-2.0
-- Weak qualification source: live key stays dereferenceable after GC.
-- Standalone Main --io program (module Main); compile this file alone.
-- r1 fix: primitive MutVar# keying (base mkWeakIORef shape) + opaque
-- touch# roots so -O0/-O1 agree by construction.
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main (main) where

import Data.IORef
import GHC.Exts (touch#)
import GHC.IO (IO (..))
import System.Mem (performGC)
import System.Mem.Weak (deRefWeak, mkWeakIORef)

-- Opaque root: 'touch#' sequenced after the observation. A plain
-- 'readIORef' root folds to a constant at -O1 (cell dead at GC, flag 0);
-- the touch keeps the cell alive. Mirrors the reviewed witness touchPrim.
touchRef :: a -> IO ()
touchRef x = IO $ \s -> case touch# x s of s1 -> (# s1, () #)

main :: IO ()
main = do
  putStrLn "WEAK-LIVE-KEY start"
  key <- newIORef (1 :: Int)
  val <- newIORef (99 :: Int)
  -- Keyed on the primitive MutVar# inside the IORef, never the box: box
  -- identity splits under unbox/rebox at -O1 (stillborn weak even with
  -- the box held -- WEAKCHAIN-003 shape).
  w <- mkWeakIORef key val Nothing
  performGC
  mval <- deRefWeak w
  k <- readIORef key
  -- Opaque roots after the dereference; without these the read above
  -- folds away and the cells are dead at the GC.
  touchRef key
  touchRef val
  putStrLn ("WEAK-LIVE-KEY key=" ++ show k)
  putStrLn ("WEAK-LIVE-KEY alive=" ++ show (case mval of Nothing -> False; Just _ -> True))
  putStrLn "WEAK-LIVE-KEY end"
