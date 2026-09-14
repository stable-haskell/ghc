-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P05StrictPair (entry) where

import GHC.Exts

-- Sums, so that worker/wrapper keeps the constructors at -O1.
data Box = Box Int# | Nil
data Pair = Pair !Box !Box | Solo

box :: Int# -> Box
box k = case k ==# 0# of
  1# -> Nil
  _ -> Box (k -# 5#)
{-# NOINLINE box #-}

pair :: Int# -> Pair
pair k = case box k of
  b1 -> case box (k *# 2#) of
    b2 -> case k ># 100# of
      1# -> Solo
      _ -> Pair b1 b2
{-# NOINLINE pair #-}

value :: Int# -> Int#
value k = case pair k of
  Pair (Box x) (Box y) -> xorI# x y
  Pair _ _ -> 1#
  Solo -> 2#

-- With ARGS 8 the arguments 8, 0 and 200 take the three alternatives in one
-- run. They derive from n: a literal argument floats to a CAF at -O1.
entry :: Int# -> Int#
entry n = value n +# 100# *# value (n -# 8#) +# 10000# *# value (n +# 192#)
