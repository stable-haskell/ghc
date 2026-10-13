-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- | Pinned-native driver for 'CcsClearSlice.clearInt': print @42@.
-- Deterministic stdout @42\n@ at O0 and O1. Exception transparency
-- (@clearCCS (error e) == error e@) is proven by @CcsClearCheck@
-- (raised-identity exec), not by this driver (which would crash).
module Main where

import CcsClearSlice (clearInt)
import GHC.Exts (realWorld#)

main :: IO ()
main = case clearInt realWorld# of
  (# _, n #) -> print n
