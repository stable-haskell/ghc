-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module WordBitNarrowSlice where

import GHC.Exts

-- Narrow zero counts still accept and return Word#. Higher input bits do
-- not contribute; a zero low-width input returns that width.
{-# NOINLINE leading8 #-}
leading8 :: Int# -> Int#
leading8 n = word2Int# (clz8# (int2Word# n))

{-# NOINLINE leading16 #-}
leading16 :: Int# -> Int#
leading16 n = word2Int# (clz16# (int2Word# n))

{-# NOINLINE leading32 #-}
leading32 :: Int# -> Int#
leading32 n = word2Int# (clz32# (int2Word# n))

{-# NOINLINE trailing8 #-}
trailing8 :: Int# -> Int#
trailing8 n = word2Int# (ctz8# (int2Word# n))

{-# NOINLINE trailing16 #-}
trailing16 :: Int# -> Int#
trailing16 n = word2Int# (ctz16# (int2Word# n))

{-# NOINLINE trailing32 #-}
trailing32 :: Int# -> Int#
trailing32 n = word2Int# (ctz32# (int2Word# n))
