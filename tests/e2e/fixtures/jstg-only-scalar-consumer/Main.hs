-- SPDX-License-Identifier: Apache-2.0
module Main where

import ScalarSupport (greeting, plusOne)
import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  putStrLn greeting
  print (plusOne (length args))
  mapM_ putStrLn args
