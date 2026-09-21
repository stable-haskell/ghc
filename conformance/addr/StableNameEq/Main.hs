-- SPDX-License-Identifier: Apache-2.0
-- | Identity StableName: two equal but distinct lists → (True, False) (RO-4 / W1.14).
-- Each list is allocated in IO so -O1 CSE cannot merge them into one heap object.
module Main (main) where

import Control.Exception (evaluate)
import Data.IORef (newIORef, readIORef)
import System.Mem.StableName
import Prelude

-- | Allocate a fresh [1,2,3] each call (IORef side-effect blocks CSE).
newEqualList :: IO [Int]
newEqualList = do
  r <- newIORef (0 :: Int)
  n <- readIORef r
  evaluate [1 + n, 2 + n, 3 + n]

main :: IO ()
main = do
  x <- newEqualList
  y <- newEqualList
  n1 <- makeStableName x
  n2 <- makeStableName y
  -- Value equality holds; StableName identity must not.
  print (x == y, eqStableName n1 n2)
