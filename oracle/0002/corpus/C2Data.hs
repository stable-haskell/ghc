-- SPDX-License-Identifier: Apache-2.0
-- Class 2: data type with >=3 constructors, one strict field, one lazy
-- field, and one nullary constructor.

module C2Data
  ( T (..)
  , size
  ) where

data T
  = Nil
  | One !Int
  | Cons Int T

size :: T -> Int
size Nil = 0
size (One _) = 1
size (Cons _ xs) = 1 + size xs
