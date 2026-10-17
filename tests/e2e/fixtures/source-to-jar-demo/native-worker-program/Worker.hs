-- SPDX-License-Identifier: Apache-2.0
module Worker (applySucc) where

{-# NOINLINE applySucc #-}
applySucc :: Int -> Int
applySucc n = n + 1
