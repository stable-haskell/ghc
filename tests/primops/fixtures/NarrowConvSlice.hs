-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module NarrowConvSlice
  ( narrow8i, narrow16i, narrow32i
  , narrow8w, narrow16w, narrow32w
  , entry
  ) where

import GHC.Exts

-- Explicit narrowing of native-sized ints and words (pinned vendor
-- primops/vendor/primops.txt.pp section "Narrowings", byte-identical to
-- the oracle GHC primops.txt.pp line 1093ff): Int# results keep the low
-- N bits sign-extended, Word# results keep the low N bits zero-extended.
-- Keep inputs dynamic and preserve each primop in the captured STG.

{-# NOINLINE narrow8i #-}
narrow8i :: Int# -> Int#
narrow8i n = narrow8Int# n

{-# NOINLINE narrow16i #-}
narrow16i :: Int# -> Int#
narrow16i n = narrow16Int# n

{-# NOINLINE narrow32i #-}
narrow32i :: Int# -> Int#
narrow32i n = narrow32Int# n

{-# NOINLINE narrow8w #-}
narrow8w :: Word# -> Word#
narrow8w n = narrow8Word# n

{-# NOINLINE narrow16w #-}
narrow16w :: Word# -> Word#
narrow16w n = narrow16Word# n

{-# NOINLINE narrow32w #-}
narrow32w :: Word# -> Word#
narrow32w n = narrow32Word# n

-- Arity-1 stock link-gate probe (ghc_jvm build links Module.entry at
-- int -> int). Body reuses narrow8i; the differential corpus covers it.
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = narrow8i n
