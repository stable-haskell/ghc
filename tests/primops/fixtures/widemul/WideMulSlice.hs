-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- W2-R4 WIDE-MUL slice: timesWord2# over Word# pairs and mulIntMayOflo#
-- over Int# pairs. Native compile with pinned GHC; the NOINLINE wrappers
-- keep the primops visible in the captured STG.
module WideMulSlice (widemul, mayoflo) where

import GHC.Exts

-- timesWord2# returns the HIGH word first and the LOW word second
-- (vendor primops.txt.pp: "Returns (# high, low #)").
{-# NOINLINE widemul #-}
widemul :: Word# -> Word# -> (# Word#, Word# #)
widemul a b = timesWord2# a b

-- mulIntMayOflo# is nonzero iff the signed multiply may overflow.
{-# NOINLINE mayoflo #-}
mayoflo :: Int# -> Int# -> Int#
mayoflo a b = mulIntMayOflo# a b
