-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- | Goal 0024 ka9 slice: @getCurrentCCS#@ in the supported nonprofiling
-- profile. Pinned semantics: without profiling the call returns NULL;
-- the dummy argument prevents floating and must not be forced. The
-- call below applies the primop to @error@: forcing the dummy would
-- explode, so a clean @1@ proves both null and nonforcing.
module CcsSlice (probeCcs, isNullCcs) where

import GHC.Exts (Addr#, Int#, RealWorld, State#, eqAddr#, nullAddr#)
import GHC.Prim (getCurrentCCS#)

-- | Raw primop call. @x@ is never demanded.
{-# NOINLINE probeCcs #-}
probeCcs :: a -> State# RealWorld -> (# State# RealWorld, Addr# #)
probeCcs x s = getCurrentCCS# x s

-- | @1#@ iff the current CCS is the null token.
{-# NOINLINE isNullCcs #-}
isNullCcs :: a -> State# RealWorld -> (# State# RealWorld, Int# #)
isNullCcs x s = case probeCcs x s of
  (# s', a #) -> (# s', eqAddr# a nullAddr# #)
