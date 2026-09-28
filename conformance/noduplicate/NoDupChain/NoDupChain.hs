-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: countdown loop that executes noDuplicate# once per step with
-- the state token properly threaded (each barrier consumes the previous
-- step's state result, the standard IO sequencing shape), accumulating the
-- sum 1 + ... + n. The ReadWriteEffect keeps every barrier application in
-- program order at -O0 and -O1. Expected value: sum 1..7 = 28.
module NoDupChain (entry) where

import GHC.Exts

{-# NOINLINE go #-}
go :: State# RealWorld -> Int# -> Int# -> Int#
go s acc n = case n of
  0# -> case noDuplicate# s of _ -> acc
  _ -> case noDuplicate# s of s' -> go s' (acc +# n) (n -# 1#)

entry :: Int# -> Int#
entry n = go realWorld# 0# n
