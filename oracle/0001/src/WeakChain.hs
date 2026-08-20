-- SPDX-License-Identifier: Apache-2.0
-- HRP-003 analog: chained ephemerons. Root keeps k1; v1 is k2's key.
module Main (main) where

import Data.IORef
import System.Mem
import System.Mem.Weak

main :: IO ()
main = do
  k1 <- newIORef (1 :: Int)
  k2 <- newIORef (2 :: Int)
  v1 <- newIORef k2
  v2 <- newIORef (42 :: Int)
  w1 <- mkWeak k1 v1 Nothing
  w2 <- mkWeak k2 v2 Nothing
  performGC
  r1 <- deRefWeak w1
  r2 <- deRefWeak w2
  _ <- readIORef k1
  print ("HRP-003", r1 /= Nothing, r2 /= Nothing)
