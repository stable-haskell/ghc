-- SPDX-License-Identifier: Apache-2.0
-- HRP-001 analog: true root keeps the key; weak value must remain retrievable.
module Main (main) where

import Data.IORef
import System.Mem
import System.Mem.Weak

main :: IO ()
main = do
  key <- newIORef (1 :: Int)
  val <- newIORef (99 :: Int)
  w <- mkWeakIORef key (pure ())
  -- Keep an additional weak from key to val.
  wv <- mkWeak key val Nothing
  performGC
  stillKey <- deRefWeak w
  stillVal <- deRefWeak wv
  -- The key root is live through `key`.
  k <- readIORef key
  print ("HRP-001", k, stillKey /= Nothing, stillVal /= Nothing)
