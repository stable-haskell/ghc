-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Word64Slice where

import GHC.Exts

-- Word64#-lane Word bit operations over the launcher's Word# protocol.
-- The pinned machine model gives Word64# exactly 64 bits, so the
-- wordToWord64#/word64ToWord# conversions are bitwise identities. Inputs
-- arrive at runtime and each primop stays visible with -O1.
{-# NOINLINE popcount64 #-}
popcount64 :: Word# -> Word#
popcount64 n = popCnt64# (wordToWord64# n)

{-# NOINLINE leading64 #-}
leading64 :: Word# -> Word#
leading64 n = clz64# (wordToWord64# n)

{-# NOINLINE trailing64 #-}
trailing64 :: Word# -> Word#
trailing64 n = ctz64# (wordToWord64# n)

{-# NOINLINE bswap64 #-}
bswap64 :: Word# -> Word#
bswap64 n = word64ToWord# (byteSwap64# (wordToWord64# n))

{-# NOINLINE brev64 #-}
brev64 :: Word# -> Word#
brev64 n = word64ToWord# (bitReverse64# (wordToWord64# n))

-- Argument order is (src, mask), matching GHC's BMI2 deposit/extract.
{-# NOINLINE deposit64 #-}
deposit64 :: Word# -> Word# -> Word#
deposit64 s m = word64ToWord# (pdep64# (wordToWord64# s) (wordToWord64# m))

{-# NOINLINE extract64 #-}
extract64 :: Word# -> Word# -> Word#
extract64 s m = word64ToWord# (pext64# (wordToWord64# s) (wordToWord64# m))
