-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | catch# delivers the thrown value. raiseIO# (I# 5#) plus 10# is 15.
module CatchPayload (entry) where

import GHC.Exts

boom :: State# RealWorld -> (# State# RealWorld, Int #)
boom s = case raiseIO# (I# 5#) s of (# s', r #) -> (# s', r #)
{-# NOINLINE boom #-}

handler :: Int -> State# RealWorld -> (# State# RealWorld, Int #)
handler e s = case e of
  I# v -> (# s, I# (v +# 10#) #)
{-# NOINLINE handler #-}

entry :: Int# -> Int#
entry _ = case runRW# (\s -> catch# boom handler s) of
  (# _, I# r #) -> r
