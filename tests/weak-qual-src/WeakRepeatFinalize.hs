-- SPDX-License-Identifier: Apache-2.0
-- Weak qualification source: repeated explicit finalize runs the action once.
-- Standalone Main --io program (module Main); compile this file alone.
module Main (main) where

import Data.IORef
import System.Mem.Weak (deRefWeak, finalize, mkWeak)

main :: IO ()
main = do
  putStrLn "WEAK-REPEAT-FINALIZE start"
  key <- newIORef (1 :: Int)
  val <- newIORef (99 :: Int)
  fired <- newIORef (0 :: Int)
  w <- mkWeak key val (Just (modifyIORef' fired (+ 1)))
  -- Repeat: the first call runs the action; later calls are no-ops.
  finalize w
  finalize w
  finalize w
  n <- readIORef fired
  mval <- deRefWeak w
  -- Touch the key so only the explicit finalize calls are in play.
  k <- readIORef key
  putStrLn ("WEAK-REPEAT-FINALIZE key=" ++ show k)
  putStrLn ("WEAK-REPEAT-FINALIZE fired=" ++ show n)
  putStrLn ("WEAK-REPEAT-FINALIZE alive=" ++ show (case mval of Nothing -> False; Just _ -> True))
  putStrLn "WEAK-REPEAT-FINALIZE end"
