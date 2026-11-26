-- SPDX-License-Identifier: Apache-2.0
-- | Real-GHC fixture for @ghcd --mcp@: plain value declarations with
-- real signatures, call edges, a mutual-recursion group, and boolean
-- case discrimination. Loaded through the real GHC 9.14 parser (see
-- Note [Real-Haskell workspace loading]).
module HsDemo where

inc :: Int -> Int
inc x = x + 1

double :: Int -> Int
double x = x * 2

quad :: Int -> Int
quad x = double (double x)

isEven :: Int -> Int
isEven n = if n == 0 then 1 else isOdd (n - 1)

isOdd :: Int -> Int
isOdd n = if n == 0 then 0 else isEven (n - 1)

sign :: Int -> Int
sign n = case n == 0 of
  True -> 0
  False -> 1
