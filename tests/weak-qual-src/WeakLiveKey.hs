-- SPDX-License-Identifier: Apache-2.0
-- Weak qualification source: live key stays dereferenceable after GC.
-- Standalone Main --io program (module Main); compile this file alone.
module Main (main) where

import Data.IORef
import System.Mem (performGC)
import System.Mem.Weak (deRefWeak, mkWeak)

main :: IO ()
main = do
  putStrLn "WEAK-LIVE-KEY start"
  key <- newIORef (1 :: Int)
  val <- newIORef (99 :: Int)
  w <- mkWeak key val Nothing
  performGC
  mval <- deRefWeak w
  -- Touch the key after GC so it stays live across the collection.
  k <- readIORef key
  putStrLn ("WEAK-LIVE-KEY key=" ++ show k)
  putStrLn ("WEAK-LIVE-KEY alive=" ++ show (case mval of Nothing -> False; Just _ -> True))
  putStrLn "WEAK-LIVE-KEY end"
