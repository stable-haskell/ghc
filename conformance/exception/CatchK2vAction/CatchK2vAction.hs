-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | S1 primop-site probe: catch# over a multi-void PAP with one void
-- outstanding (the mv shape: k2v applied to its lane and first void).
-- Fingerprint n+200 (arg 7 -> 207).
module CatchK2vAction (entry) where

import GHC.Exts

k2v :: Int -> State# RealWorld -> State# RealWorld -> (# State# RealWorld, Int #)
k2v (I# x) s t = (# t, I# (x +# 200#) #)
{-# NOINLINE k2v #-}

handler :: b -> State# RealWorld -> (# State# RealWorld, Int #)
handler _ s = (# s, I# (-1#) #)
{-# NOINLINE handler #-}

entry :: Int# -> Int#
entry n = case runRW# (\s -> catch# (k2v (I# n) s) handler s) of
  (# _, I# r #) -> r
