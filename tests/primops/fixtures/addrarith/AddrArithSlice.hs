-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module AddrArithSlice (addrDiff, addrRem) where

import GHC.Exts

-- Focused AddrArith slice: minusAddr# same-owner diffs and remAddr#
-- unsigned remainder. Both primops are NoEffect (2, 1) scalar rows over
-- the ordinary lane ABI: minus takes two Addr# references and returns
-- the wraparound difference on the word lane; rem takes an Addr#
-- reference plus an Int# modulus and returns the unsigned remainder on
-- the word lane. The NOINLINE wrappers keep the primop calls strict and
-- visible at -O0 and -O1 (operands are opaque entry parameters, so GHC
-- cannot fold the address arithmetic away and the JVM differential leg
-- observes the real primops, never constants).
--
-- Corpus driver: addrarith/NativeMain.hs prints ("adiff",offA,offB,diff)
-- and ("arem",off,modulus,rem) tuples with null-relative offsets; the
-- JVM leg materializes the same pure-token addresses and must print
-- byte-identical lines. Static, cross-owner, and by-zero inputs are NOT
-- in the corpus (native defines static minus and crashes on divide by
-- zero, while the JVM REFUSEs all three per the pre-existing Addr
-- contracts); those arms are pinned by AddrArithCheck instead.
{-# NOINLINE addrDiff #-}
addrDiff :: Addr# -> Addr# -> Int#
addrDiff a b = minusAddr# a b

{-# NOINLINE addrRem #-}
addrRem :: Addr# -> Int# -> Int#
addrRem a m = remAddr# a m
