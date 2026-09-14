-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples, UnboxedSums #-}

module P11SumThree (entry) where

import GHC.Exts

parse :: Int# -> (# Int# | Char# | (# #) #)
parse k = case remInt# k 3# of
  0# -> (# k | | #)
  1# -> (# | chr# (andI# k 127#) | #)
  _ -> (# | | (# #) #)
{-# NOINLINE parse #-}

unpack :: Int# -> Int#
unpack k = case parse k of
  (# a | | #) -> a
  (# | c | #) -> ord# c +# 1000#
  (# | | (# #) #) -> 7#

-- Three consecutive arguments take all three alternatives in one run.
entry :: Int# -> Int#
entry n = unpack n +# 10000# *# unpack (n +# 1#) +# 100000000# *# unpack (n +# 2#)
