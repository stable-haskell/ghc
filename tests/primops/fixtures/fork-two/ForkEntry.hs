-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module ForkEntry (entryPlain, entryOn, entryLazyResult) where

import GHC.Exts
  ( Int#, MVar#, MutableByteArray#, RealWorld, State#
  , fork#, forkOn#, newByteArray#, newMVar#, putMVar#, readIntArray#
  , takeMVar#, writeIntArray#
  )

-- A lifted marker token keeps the MVar dependency within these primops.
{-# NOINLINE token #-}
token :: Int -> Int
token value = value

{-# NOINLINE entryPlain #-}
entryPlain :: Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
entryPlain marker state0 = case newByteArray# 8# state0 of
  (# state1, cells #) -> case newMVar# state1 of
    (# state2, done #) -> case fork# (plainChild cells done marker) state2 of
      (# state3, _threadId #) -> case takeMVar# done state3 of
        (# state4, _token #) -> case readIntArray# cells 0# state4 of
          (# state5, observed #) -> (# state5, observed #)

plainChild :: MutableByteArray# RealWorld -> MVar# RealWorld (Int -> Int)
           -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
plainChild cells done marker state0 = case writeIntArray# cells 0# marker state0 of
  state1 -> case putMVar# done token state1 of
    state2 -> (# state2, 0# #)
{-# NOINLINE plainChild #-}

{-# NOINLINE entryOn #-}
entryOn :: Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
entryOn cpu marker state0 = case newByteArray# 8# state0 of
  (# state1, cells #) -> case newMVar# state1 of
    (# state2, done #) -> case forkOn# cpu (onChild cells done marker) state2 of
      (# state3, _threadId #) -> case takeMVar# done state3 of
        (# state4, _token #) -> case readIntArray# cells 0# state4 of
          (# state5, observed #) -> (# state5, observed #)

onChild :: MutableByteArray# RealWorld -> MVar# RealWorld (Int -> Int)
         -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
onChild cells done marker state0 = case writeIntArray# cells 0# marker state0 of
  state1 -> case putMVar# done token state1 of
    state2 -> (# state2, 0# #)
{-# NOINLINE onChild #-}

{-# NOINLINE bottomResult #-}
bottomResult :: Int
bottomResult = bottomResult

{-# NOINLINE entryLazyResult #-}
entryLazyResult :: State# RealWorld -> (# State# RealWorld, Int# #)
entryLazyResult state0 = case newMVar# state0 of
  (# state1, done #) -> case fork# (lazyChild done) state1 of
    (# state2, _threadId #) -> case takeMVar# done state2 of
      (# state3, _token #) -> (# state3, 5901# #)

lazyChild :: MVar# RealWorld (Int -> Int) -> State# RealWorld
          -> (# State# RealWorld, Int #)
lazyChild done state0 = case putMVar# done token state0 of
  state1 -> (# state1, bottomResult #)
{-# NOINLINE lazyChild #-}
