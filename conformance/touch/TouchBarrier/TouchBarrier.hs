-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: thread the real-world state token through touch# over a
-- boxed payload (the base `touch = IO $ \s -> case touch# x s of ...`
-- call shape), keeping the payload alive across the token, then compute
-- from the entry Int#. The NOINLINE barrier keeps the primop application
-- strict and visible at -O0 and -O1; the primop's ReadWriteEffect keeps
-- GHC from dropping the call. Expected value: n *# 2# +# 1# = 15.
module TouchBarrier (entry) where

import GHC.Exts

{-# NOINLINE barrier #-}
barrier :: State# RealWorld -> Int# -> Int#
barrier s n = let x = I# n in case touch# x s of _ -> n

entry :: Int# -> Int#
entry n = barrier realWorld# n *# 2# +# 1#
