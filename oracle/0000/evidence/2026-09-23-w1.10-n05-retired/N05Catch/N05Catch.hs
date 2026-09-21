-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | catch# over an action that does not throw. Both the action and the handler
-- are top-level NOINLINE functions rather than lambdas: a lambda passed to a
-- primop becomes a let-bound closure, and admission refuses that as a function
-- value (freeze §6, N02) before it ever reaches catch#.
module N05Catch (entry) where

import GHC.Exts

act :: State# RealWorld -> (# State# RealWorld, Int #)
act s = (# s, I# 1# #)
{-# NOINLINE act #-}

handler :: b -> State# RealWorld -> (# State# RealWorld, Int #)
handler _ s = (# s, I# 0# #)
{-# NOINLINE handler #-}

entry :: Int# -> Int#
entry n = case runRW# (\s -> catch# act handler s) of
  (# _, I# r #) -> r +# n
