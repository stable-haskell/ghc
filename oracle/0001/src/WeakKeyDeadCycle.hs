-- SPDX-License-Identifier: Apache-2.0
-- HRP-002 analog: only the weak record holds key/value; value points at key.
-- After GC the weak should not keep the cycle alive.
module Main (main) where

import Data.IORef
import System.Mem
import System.Mem.Weak

data Node = Node Int (IORef (Maybe Node))

main :: IO ()
main = do
  cleared <- newIORef False
  let
    run = do
      keyRef <- newIORef (Nothing :: Maybe Node)
      let value = Node 7 keyRef
      writeIORef keyRef (Just value)
      _ <- mkWeak keyRef value (Just (writeIORef cleared True))
      pure ()
  run
  performGC
  performGC
  gone <- readIORef cleared
  print ("HRP-002", gone)
