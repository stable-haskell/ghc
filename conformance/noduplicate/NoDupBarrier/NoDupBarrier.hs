-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: thread the real-world state token through noDuplicate# (the
-- base `noDuplicate = IO $ \s -> case noDuplicate# s of ...` call shape),
-- then compute from the entry Int#. The NOINLINE barrier keeps the primop
-- application strict and visible at -O0 and -O1; the primop's
-- ReadWriteEffect keeps GHC from dropping the call. Expected value:
-- n *# 2# +# 1# = 7 * 2 + 1 = 15.
module NoDupBarrier (entry) where

import GHC.Exts

{-# NOINLINE barrier #-}
barrier :: State# RealWorld -> Int# -> Int#
barrier s n = case noDuplicate# s of _ -> n

entry :: Int# -> Int#
entry n = barrier realWorld# n *# 2# +# 1#
