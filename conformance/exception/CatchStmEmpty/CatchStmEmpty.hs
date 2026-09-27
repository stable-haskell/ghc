-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | catch# (atomically# retry#) with an empty read set. The handler seqs the
-- exception and returns 7#. Native prints 7. GHC raises this when GC finds the
-- thread; the JVM may abort at retry time (target-defined timing).
module CatchStmEmpty (entry) where

import GHC.Exts

body :: State# RealWorld -> (# State# RealWorld, Int #)
body s = retry# s
{-# NOINLINE body #-}

-- seq stays in STG. A null or non-closure payload faults instead of returning 7.
handler :: a -> State# RealWorld -> (# State# RealWorld, Int #)
handler e s = case e `seq` I# 7# of
  I# n -> (# s, I# n #)
{-# NOINLINE handler #-}

entry :: Int# -> Int#
entry _ = case runRW# (\s -> catch# (\s0 -> atomically# body s0) handler s) of
  (# _, I# r #) -> r
