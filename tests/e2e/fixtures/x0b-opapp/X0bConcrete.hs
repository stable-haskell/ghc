-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}

-- | X0b adjacent positives: concrete primop results keep their exact
-- derivation (exported on base, byte-identical after the fix): a void
-- (unit-scrutinized) @raise#@, a multi-lane tuple result, an ordinary
-- @Int#@ op.
module X0bConcrete (useRaise, add3, mul2) where

import GHC.Exts

useRaise :: [Char] -> Int#
useRaise e = case raise# e of (# #) -> 1#

add3 :: Int# -> Int#
add3 n = n +# 3#

mul2 :: Int# -> Int# -> (# Int#, Int#, Int# #)
mul2 x y = timesInt2# x y
