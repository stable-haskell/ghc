-- SPDX-License-Identifier: Apache-2.0
module ScalarSupport (greeting, plusOne) where

{-# NOINLINE greeting #-}
greeting :: String
greeting = "jstg-only scalar"

{-# NOINLINE plusOne #-}
plusOne :: Int -> Int
plusOne n = n + 1
