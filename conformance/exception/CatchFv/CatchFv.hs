-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
-- | SF-4: catch# / maskAsyncExceptions# with MutVar# free vars (enterNullary Pap).
-- entryC → 111; entryM → 211; entryCW → 305 (word free var).
module CatchFv (entryC, entryM, entryCW) where
import GHC.Exts

boom :: MutVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int #)
boom mv s = case readMutVar# mv s of
  (# s1, _ #) -> raise# (I# 0#)
{-# NOINLINE boom #-}

handler :: MutVar# RealWorld Int -> b -> State# RealWorld -> (# State# RealWorld, Int #)
handler mv _ s = case readMutVar# mv s of
  (# s1, I# v #) -> (# s1, I# (v +# 100#) #)
{-# NOINLINE handler #-}

entryC :: Int# -> Int#
entryC _ =
  case runRW# (\s0 ->
    case newMutVar# (I# 11#) s0 of
      (# s1, mv #) ->
        case catch# (boom mv) (handler mv) s1 of
          (# s2, I# r #) -> (# s2, r #)) of
    (# _, out #) -> out

maskedRead :: MutVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int #)
maskedRead mv s = case readMutVar# mv s of
  (# s1, I# v #) -> (# s1, I# (v +# 200#) #)
{-# NOINLINE maskedRead #-}

entryM :: Int# -> Int#
entryM _ =
  case runRW# (\s0 ->
    case newMutVar# (I# 11#) s0 of
      (# s1, mv #) ->
        case maskAsyncExceptions# (maskedRead mv) s1 of
          (# s2, I# r #) -> (# s2, r #)) of
    (# _, out #) -> out

wordAct :: Int# -> State# RealWorld -> (# State# RealWorld, Int #)
wordAct n s = (# s, I# (n +# 300#) #)
{-# NOINLINE wordAct #-}

entryCW :: Int# -> Int#
entryCW n =
  case runRW# (\s0 ->
    case maskAsyncExceptions# (wordAct n) s0 of
      (# s1, I# r #) -> (# s1, r #)) of
    (# _, out #) -> out
