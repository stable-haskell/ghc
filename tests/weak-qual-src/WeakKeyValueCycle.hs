-- SPDX-License-Identifier: Apache-2.0
-- Weak qualification source: key/value cycle held only via the weak record.
-- Standalone Main --io program (module Main); compile this file alone.
module Main (main) where

import Data.IORef
import System.Mem (performGC)
import System.Mem.Weak (Weak, deRefWeak, mkWeak)

data Node = Node Int (IORef (Maybe Node))

-- NOINLINE keeps the cycle from floating out to the caller.
{-# NOINLINE mkCycle #-}
mkCycle :: IO (Weak Node)
mkCycle = do
  keyRef <- newIORef (Nothing :: Maybe Node)
  let value = Node 7 keyRef
  writeIORef keyRef (Just value)
  mkWeak keyRef value Nothing

main :: IO ()
main = do
  putStrLn "WEAK-CYCLE start"
  w <- mkCycle
  performGC
  performGC
  mval <- deRefWeak w
  putStrLn ("WEAK-CYCLE alive=" ++ show (case mval of Nothing -> False; Just _ -> True))
  putStrLn "WEAK-CYCLE end"
