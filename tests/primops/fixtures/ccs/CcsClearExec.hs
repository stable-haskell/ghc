-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- | JVM-leg entry for 'CcsClearSlice.clearInt': @entry@ ignores its @Int#@
-- argument and returns the unboxed @42#@ through the transparent edge.
-- Any skipped action, altered result, or extra CCS read\/write changes
-- the output from @42@.
module CcsClearExec (entry) where

import CcsClearSlice (clearInt)
import GHC.Exts (Int (I#), Int#, realWorld#)

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry _ = case clearInt realWorld# of
  (# _, I# n #) -> n
