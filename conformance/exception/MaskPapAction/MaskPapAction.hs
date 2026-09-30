-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | S1 primop-site probe: maskAsyncExceptions# over a 1-void PAP action.
-- The void step is delivered through the mask site (enterNullary).
-- Fingerprint n+100 (arg 7 -> 107).
module MaskPapAction (entry) where

import GHC.Exts

kE :: Int -> State# RealWorld -> (# State# RealWorld, Int #)
kE (I# x) s = (# s, I# (x +# 100#) #)
{-# NOINLINE kE #-}

entry :: Int# -> Int#
entry n = case runRW# (\s -> maskAsyncExceptions# (kE (I# n)) s) of
  (# _, I# r #) -> r
