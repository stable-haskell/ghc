-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | Same overflow as CatchStackOverflow, but the handler does not force e.
-- The result stays 9.
module CatchStackOverflowIgn (entry) where

import GHC.Exts

go :: Int# -> State# RealWorld -> (# State# RealWorld, Int #)
go n s = case n of
  0# -> (# s, I# 1# #)
  _ -> case go (n -# 1#) s of
    (# s', I# r #) -> (# s', I# (r +# 1#) #)
{-# NOINLINE go #-}

handler :: a -> State# RealWorld -> (# State# RealWorld, Int #)
handler _ s = (# s, I# 9# #)
{-# NOINLINE handler #-}

entry :: Int# -> Int#
entry n = case runRW# (\s -> catch# (go n) handler s) of
  (# _, I# r #) -> r
