-- SPDX-License-Identifier: Apache-2.0
module Main where
import System.Environment (getArgs)
main :: IO ()
main = do
  args <- getArgs
  mapM_ putStrLn args
