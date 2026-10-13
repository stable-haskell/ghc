-- SPDX-License-Identifier: Apache-2.0
-- Weak qualification source: repeated explicit finalize runs the action once.
-- Standalone Main --io program (module Main); compile this file alone.
-- r1 fix: primitive MutVar# keying (base mkWeakIORef shape) + opaque
-- touch# roots so no auto-GC path is in play at any -O level.
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main (main) where

import Data.IORef
import GHC.Exts (touch#)
import GHC.IO (IO (..))
import System.Mem.Weak (deRefWeak, finalize, mkWeakIORef)

-- Opaque root: 'touch#' sequenced after the observation. Keeps the key
-- cell alive across the finalize calls so only the explicit finalize
-- path is in play (a plain 'readIORef' root folds away at -O1).
touchRef :: a -> IO ()
touchRef x = IO $ \s -> case touch# x s of s1 -> (# s1, () #)

main :: IO ()
main = do
  putStrLn "WEAK-REPEAT-FINALIZE start"
  key <- newIORef (1 :: Int)
  val <- newIORef (99 :: Int)
  fired <- newIORef (0 :: Int)
  -- Keyed on the primitive MutVar# inside the IORef, never the box.
  w <- mkWeakIORef key val (Just (modifyIORef' fired (+ 1)))
  -- Repeat: the first call runs the action; later calls are no-ops.
  finalize w
  finalize w
  finalize w
  n <- readIORef fired
  mval <- deRefWeak w
  k <- readIORef key
  -- Opaque roots after the observations; the key stays live while the
  -- weak itself is dead by explicit finalize.
  touchRef key
  touchRef val
  putStrLn ("WEAK-REPEAT-FINALIZE key=" ++ show k)
  putStrLn ("WEAK-REPEAT-FINALIZE fired=" ++ show n)
  putStrLn ("WEAK-REPEAT-FINALIZE alive=" ++ show (case mval of Nothing -> False; Just _ -> True))
  putStrLn "WEAK-REPEAT-FINALIZE end"
