-- SPDX-License-Identifier: Apache-2.0
-- Class 4: a self-recursive binding, a mutually recursive let, and a
-- lazily knot-tied value.

module C4Rec
  ( fac
  , parity
  , ones
  ) where

fac :: Int -> Int
fac 0 = 1
fac n = n * fac (n - 1)

parity :: Int -> Bool
parity n =
  let even k = if k == 0 then True else odd (k - 1)
      odd k = if k == 0 then False else even (k - 1)
  in  even n

ones :: [Int]
ones = 1 : ones
