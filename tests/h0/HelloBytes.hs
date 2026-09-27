-- SPDX-License-Identifier: Apache-2.0
module Main where

-- H0 differential: the literal's bytes. putStr does not add a newline.
main :: IO ()
main = putStr "Hello JVM!"
