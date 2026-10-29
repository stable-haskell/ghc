-- SPDX-License-Identifier: Apache-2.0
module Main where

import LocalValue (answer)

main :: IO ()
main = putStrLn ("native-reference-ok:" ++ show answer)
