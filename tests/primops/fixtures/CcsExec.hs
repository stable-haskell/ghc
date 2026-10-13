-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- | JVM-leg entry for 'CcsSlice.isNullCcs': @entry@ ignores its @Int#@
-- argument, applies the primop to a self-loop bottom (forcing it would
-- hang, never @1@), and returns @1#@ for the null token. Any forcing
-- or non-null result hangs or returns @0#@ instead of printing @1@.
module CcsExec (entry) where

import CcsSlice (isNullCcs)
import GHC.Exts (Int#, realWorld#)

bottom :: a
bottom = bottom

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry _ = case isNullCcs bottom realWorld# of
  (# _, n #) -> n
