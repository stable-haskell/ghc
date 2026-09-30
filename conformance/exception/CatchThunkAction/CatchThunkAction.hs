-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | S1 (ADR 0018 §5, VD-4c): catch# over a lazily selected thunk action.
-- GHC strictly evaluates catch#'s io argument and case-binds case-args to
-- primops eagerly (STG dumps: a bare case, a source let, a helper call, and
-- a NOINLINE-wrapper call all arrive forced or eta-expanded), so the thunk
-- is carried in a cell behind a NOINLINE barrier: the case selecting a1/a2
-- is wrapped in myLazy (STG: entry_sat = \u [], a genuine updatable
-- thunk), stored unevaluated by newMutVar#, and read back; readMutVar# does
-- not force, so the variable reaching catch# is a thunk and the RTS takes
-- the enterNullary THUNK case (ENTER + marker-only void frame).
-- Fingerprint 202.
module CatchThunkAction (entry) where

import GHC.Exts

a1 :: State# RealWorld -> (# State# RealWorld, Int #)
a1 s = (# s, I# 101# #)
{-# NOINLINE a1 #-}

a2 :: State# RealWorld -> (# State# RealWorld, Int #)
a2 s = (# s, I# 202# #)
{-# NOINLINE a2 #-}

myLazy :: a -> a
myLazy x = x
{-# NOINLINE myLazy #-}

handler :: b -> State# RealWorld -> (# State# RealWorld, Int #)
handler _ s = (# s, I# (-1#) #)
{-# NOINLINE handler #-}

entry :: Int# -> Int#
entry b = case runRW# (\s0 ->
  let act = myLazy (case b ># 100# of 0# -> a2; _ -> a1)
  in case newMutVar# act s0 of
    (# s1, m #) ->
      case readMutVar# m s1 of
        (# s2, act2 #) -> catch# act2 handler s2) of
  (# _, I# r #) -> r
