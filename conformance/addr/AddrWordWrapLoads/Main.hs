-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- The intermediate address is never dereferenced. Word-width address
-- addition restores the final read to the start of the same static literal.
module Main (main) where
import Data.Char (ord)
import GHC.Exts

{-# NOINLINE charRead #-}
charRead :: Addr# -> Int# -> Int
charRead address offset =
  ord (C# (indexCharOffAddr# (plusAddr# address offset) offset))

{-# NOINLINE int8Read #-}
int8Read :: Addr# -> Int# -> Int
int8Read address offset =
  I# (int8ToInt# (indexInt8OffAddr# (plusAddr# address offset) offset))

main :: IO ()
main = case (minBound :: Int) of
  I# offset -> print (charRead "AB"# offset, int8Read "AB"# offset)
