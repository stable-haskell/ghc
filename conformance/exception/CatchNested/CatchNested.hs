-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | Nested catch: inner handler re-raises; outer recovers. Fingerprint 2.
module CatchNested (entry) where

import GHC.Exts

boom :: State# RealWorld -> (# State# RealWorld, Int #)
boom s = raise# (I# 0#)
{-# NOINLINE boom #-}

innerH :: b -> State# RealWorld -> (# State# RealWorld, Int #)
innerH ex s = raise# ex
{-# NOINLINE innerH #-}

outerH :: b -> State# RealWorld -> (# State# RealWorld, Int #)
outerH _ s = (# s, I# 2# #)
{-# NOINLINE outerH #-}

inner :: State# RealWorld -> (# State# RealWorld, Int #)
inner s = catch# boom innerH s
{-# NOINLINE inner #-}

entry :: Int# -> Int#
entry _ = case runRW# (\s -> catch# inner outerH s) of
  (# _, I# r #) -> r
