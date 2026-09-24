-- SPDX-License-Identifier: Apache-2.0
-- | Native harness: IORef write/read mirrors MutVarRW.entry (9+1 → 10).
module Main (main) where

import Data.IORef (newIORef, readIORef, writeIORef)
import Prelude

main :: IO ()
main = do
  mv <- newIORef (0 :: Int)
  writeIORef mv 9
  n <- readIORef mv
  print (n + 1)
