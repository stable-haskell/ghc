-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: countdown loop that executes touch# once per step over the
-- boxed loop counter, with the state token properly threaded (each step
-- consumes the previous step's state result, the standard IO sequencing
-- shape), accumulating the sum 1 + ... + n. The ReadWriteEffect keeps
-- every touch# application in program order at -O0 and -O1. Expected
-- value: sum 1..7 = 28.
module TouchChain (entry) where

import GHC.Exts

{-# NOINLINE go #-}
go :: State# RealWorld -> Int# -> Int# -> Int#
go s acc n = case n of
  0# -> case touch# (I# acc) s of _ -> acc
  _ -> case touch# (I# n) s of s' -> go s' (acc +# n) (n -# 1#)

entry :: Int# -> Int#
entry n = go realWorld# 0# n
