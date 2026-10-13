-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- | Goal 0024 P5 slice: @getCCSOf#@ in the supported nonprofiling
-- profile. Pinned semantics: without profiling the call returns NULL;
-- the object argument is never demanded (no forcing, no evaluation,
-- no tag test). Applying to @error@ and observing @1@ proves both
-- null and nonforcing. Downstream @whoCreated@\/@ccsToStrings@ yield
-- @[]@ for the null token; no profiling stack is fabricated.
module CcsOfSlice (probeCcsOf, isNullCcsOf) where

import GHC.Exts (Addr#, Int#, RealWorld, State#, eqAddr#, nullAddr#)
import GHC.Prim (getCCSOf#)

-- | Raw primop call. @x@ is never demanded.
{-# NOINLINE probeCcsOf #-}
probeCcsOf :: a -> State# RealWorld -> (# State# RealWorld, Addr# #)
probeCcsOf x s = getCCSOf# x s

-- | @1#@ iff the object's CCS is the null token.
{-# NOINLINE isNullCcsOf #-}
isNullCcsOf :: a -> State# RealWorld -> (# State# RealWorld, Int# #)
isNullCcsOf x s = case probeCcsOf x s of
  (# s', a #) -> (# s', eqAddr# a nullAddr# #)
