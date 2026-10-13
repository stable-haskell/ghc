-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module RaiseSlice
  ( catchUf, catchOf, catchDz, forceUf, forceOf, forceDz, floatDz, dupUfOf
  ) where

import GHC.Exts

-- Entry-style differential workers for the P4 RAISE slice. Caught arms
-- answer 7; uncaught arms raise past the entry (compared via
-- stderr/exit, not values). State threaded explicitly off realWorld#
-- (no runRW#). NOINLINE keeps sites visible at -O0/-O1. Typed
-- elimination is HELD (XU-D5): handlers ignore their argument.

{-# NOINLINE catchUf #-}
catchUf :: Int# -> Int#
catchUf _ = case catch#
  (\s -> case (raiseUnderflow# void# :: Int#) of r -> (# s, I# r #))
  (\_ s -> (# s, I# 7# #))
  realWorld# of (# _, I# v #) -> v

{-# NOINLINE catchOf #-}
catchOf :: Int# -> Int#
catchOf _ = case catch#
  (\s -> case (raiseOverflow# void# :: Int#) of r -> (# s, I# r #))
  (\_ s -> (# s, I# 7# #))
  realWorld# of (# _, I# v #) -> v

{-# NOINLINE catchDz #-}
catchDz :: Int# -> Int#
catchDz _ = case catch#
  (\s -> case (raiseDivZero# void# :: Int#) of r -> (# s, I# r #))
  (\_ s -> (# s, I# 7# #))
  realWorld# of (# _, I# v #) -> v

{-# NOINLINE forceUf #-}
forceUf :: Int# -> Int#
forceUf _ = case catch#
  (\s -> case (raiseUnderflow# void# :: Int#) of r -> (# s, I# r #))
  (\_ s -> case (I# 3#, I# 4#) of (I# a, I# b) -> (# s, I# (a +# b) #))
  realWorld# of (# _, I# v #) -> v

{-# NOINLINE forceOf #-}
forceOf :: Int# -> Int#
forceOf _ = case catch#
  (\s -> case (raiseOverflow# void# :: Int#) of r -> (# s, I# r #))
  (\_ s -> case (I# 3#, I# 4#) of (I# a, I# b) -> (# s, I# (a +# b) #))
  realWorld# of (# _, I# v #) -> v

{-# NOINLINE forceDz #-}
forceDz :: Int# -> Int#
forceDz _ = case catch#
  (\s -> case (raiseDivZero# void# :: Int#) of r -> (# s, I# r #))
  (\_ s -> case (I# 3#, I# 4#) of (I# a, I# b) -> (# s, I# (a +# b) #))
  realWorld# of (# _, I# v #) -> v

{-# NOINLINE floatDz #-}
floatDz :: Int# -> Int#
floatDz n = case catch#
  (\s -> case n of
    0# -> case (raiseDivZero# void# :: Int#) of r -> (# s, I# r #)
    _ -> case (raiseDivZero# void# :: Int#) of r -> (# s, I# r #))
  (\_ s -> (# s, I# 7# #))
  realWorld# of (# _, I# v #) -> v

{-# NOINLINE dupUfOf #-}
dupUfOf :: Int# -> Int#
dupUfOf n = case catch#
  (\s -> case n of
    0# -> case (raiseUnderflow# void# :: Int#) of r -> (# s, I# r #)
    _ -> case (raiseOverflow# void# :: Int#) of r -> (# s, I# r #))
  (\_ s -> (# s, I# 7# #))
  realWorld# of (# _, I# v #) -> v
