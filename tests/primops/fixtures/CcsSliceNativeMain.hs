-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- | Pinned-native driver for 'CcsSlice.isNullCcs': apply to @error@,
-- print @1@ for null. Deterministic stdout @1\n@ at O0 and O1.
module Main where

import CcsSlice (isNullCcs)
import GHC.Exts (Int (I#), realWorld#)

main :: IO ()
main = case isNullCcs (error "ccs dummy forced") realWorld# of
  (# _, n #) -> print (I# n)
