-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples, ScopedTypeVariables #-}
-- | Imprecise-exception fixture for the raise trio (Goal 0024 P4, C4 §1):
-- the trio are @botDiv@ (imprecise, exactly like @raise#@). GHC may float
-- a trio site out of a @case@ scrutinee, float it out of a @let@, or
-- duplicate it into branches; forcing the result still raises. Both
-- entries below are OPPAQUE to keep the sites visible at -O0 and -O1;
-- each answers 7 when caught, never a pure value.
module RaiseFloat (floatOut, dupBranch) where

import GHC.Exts

{-# NOINLINE floatBody #-}
floatBody :: Int# -> State# RealWorld -> (# State# RealWorld, Int #)
floatBody n s =
  let x = raiseDivZero# void# :: Int#
  in case n of
    0# -> case x of r -> (# s, I# r #)
    _ -> case x of r -> (# s, I# r #)

{-# NOINLINE branchBody #-}
branchBody :: Int# -> State# RealWorld -> (# State# RealWorld, Int #)
branchBody n s = case n of
  0# -> case raiseUnderflow# void# of (r :: Int#) -> (# s, I# r #)
  _ -> case raiseOverflow# void# of (r :: Int#) -> (# s, I# r #)

{-# NOINLINE handler #-}
handler :: a -> State# RealWorld -> (# State# RealWorld, Int #)
handler e s = case e `seq` I# 7# of
  I# n -> (# s, I# n #)

-- | @let@-floated @raiseDivZero#@ forced under both @case@ branches:
-- caught, answers 7 (the float does not escape the @catch#@).
floatOut :: Int# -> Int#
floatOut n =
  case runRW# (\s -> catch# (\s0 -> floatBody n s0) handler s) of
    (# _, I# r #) -> r

-- | Branch-duplicated trio sites (@underflow@ vs @overflow@): caught,
-- answers 7 on either branch.
dupBranch :: Int# -> Int#
dupBranch n =
  case runRW# (\s -> catch# (\s0 -> branchBody n s0) handler s) of
    (# _, I# r #) -> r
