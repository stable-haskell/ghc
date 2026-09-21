-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM entry: catch# recovers from raise# (handler taken). Fingerprint 1.
module CatchEvaluate (entry) where

import GHC.Exts

boom :: State# RealWorld -> (# State# RealWorld, Int #)
boom s = raise# (I# 0#)
{-# NOINLINE boom #-}

handler :: b -> State# RealWorld -> (# State# RealWorld, Int #)
handler _ s = (# s, I# 1# #)
{-# NOINLINE handler #-}

entry :: Int# -> Int#
entry _ = case runRW# (\s -> catch# boom handler s) of
  (# _, I# r #) -> r
