-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | Deep non-tail recursion under catch#. The handler seqs the exception
-- (polymorphic case) and returns 7#. Native +RTS -K8m prints 7 at -O0 and -O1.
module CatchStackOverflow (entry) where

import GHC.Exts

go :: Int# -> State# RealWorld -> (# State# RealWorld, Int #)
go n s = case n of
  0# -> (# s, I# 1# #)
  _ -> case go (n -# 1#) s of
    (# s', I# r #) -> (# s', I# (r +# 1#) #)
{-# NOINLINE go #-}

-- seq stays in STG (a bare `case e of _ ->` is dropped by the desugarer).
-- A non-closure faults here instead of returning 7.
handler :: a -> State# RealWorld -> (# State# RealWorld, Int #)
handler e s = case e `seq` I# 7# of
  I# n -> (# s, I# n #)
{-# NOINLINE handler #-}

entry :: Int# -> Int#
entry n = case runRW# (\s -> catch# (go n) handler s) of
  (# _, I# r #) -> r
