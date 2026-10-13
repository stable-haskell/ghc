-- SPDX-License-Identifier: Apache-2.0
-- Weak qualification source: dead key reads Nothing after GC.
-- Standalone Main --io program (module Main); compile this file alone.
module Main (main) where

import Data.IORef
import System.Mem (performGC)
import System.Mem.Weak (Weak, deRefWeak, mkWeak)

-- NOINLINE keeps the key from floating out to the caller.
{-# NOINLINE mkDead #-}
mkDead :: IO (Weak (IORef Int))
mkDead = do
  key <- newIORef (1 :: Int)
  val <- newIORef (99 :: Int)
  mkWeak key val Nothing

main :: IO ()
main = do
  putStrLn "WEAK-DEAD-KEY start"
  w <- mkDead
  performGC
  performGC
  mval <- deRefWeak w
  putStrLn ("WEAK-DEAD-KEY alive=" ++ show (case mval of Nothing -> False; Just _ -> True))
  putStrLn "WEAK-DEAD-KEY end"
