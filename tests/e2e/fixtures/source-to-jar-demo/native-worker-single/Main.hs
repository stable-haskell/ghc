-- SPDX-License-Identifier: Apache-2.0
module Main where

{-# NOINLINE applySucc #-}
applySucc :: Int -> Int
applySucc n = n + 1

main :: IO ()
main = print (applySucc 41)
