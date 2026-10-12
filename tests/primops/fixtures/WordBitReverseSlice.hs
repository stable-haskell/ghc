-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module WordBitReverseSlice where

import GHC.Exts

-- Int# wrappers use the launcher's existing one-word protocol. The Word#
-- primops stay visible with -O1; inputs arrive at runtime, not as literals.
-- GHC defines only the low 8/16/32 result bits for these narrow reversals.
{-# NOINLINE reverse8 #-}
reverse8 :: Int# -> Int#
reverse8 n = word2Int# (and# (bitReverse8# (int2Word# n)) 255##)

{-# NOINLINE reverse16 #-}
reverse16 :: Int# -> Int#
reverse16 n = word2Int# (and# (bitReverse16# (int2Word# n)) 65535##)

{-# NOINLINE reverse32 #-}
reverse32 :: Int# -> Int#
reverse32 n = word2Int# (and# (bitReverse32# (int2Word# n)) 4294967295##)
