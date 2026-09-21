-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import Foreign.StablePtr
main :: IO ()
main = do
  sp <- newStablePtr (99 :: Int)
  v <- deRefStablePtr sp
  freeStablePtr sp
  print v
