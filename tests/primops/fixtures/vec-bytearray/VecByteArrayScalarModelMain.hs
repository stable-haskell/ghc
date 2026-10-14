-- SPDX-License-Identifier: Apache-2.0
module Main where
import VecByteArrayScalarModel

main :: IO ()
main = mapM_ printRow (zip [0..] shapes)
  where
    printRow (i, (bytes, lanes)) = putStrLn (show i ++ " " ++ show (model i bytes lanes))
    shapes = [(1, 16), (2, 8), (4, 4), (8, 2), (1, 32), (2, 16), (4, 8), (8, 4), (1, 64), (2, 32), (4, 16), (8, 8), (1, 16), (2, 8), (4, 4), (8, 2), (1, 32), (2, 16), (4, 8), (8, 4), (1, 64), (2, 32), (4, 16), (8, 8), (4, 4), (8, 2), (4, 8), (8, 4), (4, 16), (8, 8)]
