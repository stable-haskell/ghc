-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module WordBitSlice where

import GHC.Exts

-- Int# wrappers use the launcher's existing one-word protocol. The Word#
-- primops stay visible with -O1; inputs arrive at runtime, not as literals.
{-# NOINLINE population8 #-}
population8 :: Int# -> Int#
population8 n = word2Int# (popCnt8# (int2Word# n))

{-# NOINLINE population16 #-}
population16 :: Int# -> Int#
population16 n = word2Int# (popCnt16# (int2Word# n))

{-# NOINLINE population32 #-}
population32 :: Int# -> Int#
population32 n = word2Int# (popCnt32# (int2Word# n))

{-# NOINLINE population #-}
population :: Int# -> Int#
population n = word2Int# (popCnt# (int2Word# n))

{-# NOINLINE leading #-}
leading :: Int# -> Int#
leading n = word2Int# (clz# (int2Word# n))

{-# NOINLINE trailing #-}
trailing :: Int# -> Int#
trailing n = word2Int# (ctz# (int2Word# n))

-- GHC defines only the low 16/32 result bits for these narrow swaps.
{-# NOINLINE swap16 #-}
swap16 :: Int# -> Int#
swap16 n = word2Int# (and# (byteSwap16# (int2Word# n)) 65535##)

{-# NOINLINE swap32 #-}
swap32 :: Int# -> Int#
swap32 n = word2Int# (and# (byteSwap32# (int2Word# n)) 4294967295##)

{-# NOINLINE swap #-}
swap :: Int# -> Int#
swap n = word2Int# (byteSwap# (int2Word# n))

{-# NOINLINE reverseBits #-}
reverseBits :: Int# -> Int#
reverseBits n = word2Int# (bitReverse# (int2Word# n))
