-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- | Pinned-native driver for 'CcsOfSlice.isNullCcsOf': apply to @error@,
-- print @1@ for null. Deterministic stdout @1\n@ at O0 and O1.
module Main where

import CcsOfSlice (isNullCcsOf)
import GHC.Exts (Int (I#), realWorld#)

main :: IO ()
main = case isNullCcsOf (error "ccs-of object forced") realWorld# of
  (# _, n #) -> print (I# n)
