-- SPDX-License-Identifier: Apache-2.0
-- STACK-006 analog: noDuplicate-protected effect must run once.
module Main (main) where

import Data.IORef
import GHC.IO
import System.IO.Unsafe

main :: IO ()
main = do
  n <- newIORef (0 :: Int)
  let
    once =
      unsafePerformIO $
        noDuplicate >>
        modifyIORef' n (+ 1) >>
        readIORef n
  print ("STACK-006", once, once)
