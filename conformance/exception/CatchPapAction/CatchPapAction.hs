-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | S1 primop-site probe: catch# over a 1-void PAP action (the pu/ek
-- shape). The void step is delivered through catch#'s io path
-- (enterNullary saturates the PAP). Fingerprint n+100 (arg 7 -> 107).
module CatchPapAction (entry) where

import GHC.Exts

kE :: Int -> State# RealWorld -> (# State# RealWorld, Int #)
kE (I# x) s = (# s, I# (x +# 100#) #)
{-# NOINLINE kE #-}

handler :: b -> State# RealWorld -> (# State# RealWorld, Int #)
handler _ s = (# s, I# (-1#) #)
{-# NOINLINE handler #-}

entry :: Int# -> Int#
entry n = case runRW# (\s -> catch# (kE (I# n)) handler s) of
  (# _, I# r #) -> r
