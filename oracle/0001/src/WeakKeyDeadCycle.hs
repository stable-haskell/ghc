-- SPDX-License-Identifier: Apache-2.0
-- HRP-002 analog: only the weak record holds key/value; value points at key.
-- After major GC the cycle must be semantically inactive (deRefWeak is Nothing).
-- Finalizer completion is not the signal (that is HRP-006).
module Main (main) where

import Data.IORef
import System.Mem
import System.Mem.Weak

data Node = Node Int (IORef (Maybe Node))

main :: IO ()
main = do
  w <- do
    keyRef <- newIORef (Nothing :: Maybe Node)
    let value = Node 7 keyRef
    writeIORef keyRef (Just value)
    mkWeak keyRef value Nothing
  performGC
  performGC
  gone <- deRefWeak w
  print ("HRP-002", case gone of Nothing -> True; Just _ -> False)
