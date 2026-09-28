-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE DataKinds, MagicHash, PolyKinds, UnboxedTuples #-}

-- | X0b second reproducer: tuple-shaped representation-polymorphic results.
-- @myRaiseIO@ ends in @raiseIO#@ at @(# State# RealWorld, b #)@ with
-- @b :: TYPE r@; the base frontend panicked on it (rc=1,
-- @runtimeRepPrimRep@). @myUnderflow@ ends in @raiseUnderflow#@ at @b@
-- (rc=3 on base). Both export after the fix with one lifted lane, and
-- both closures omit @type_reps@.
module X0bRaiseIO (myRaiseIO, myUnderflow) where

import GHC.Exts

myRaiseIO :: forall (r :: RuntimeRep) (b :: TYPE r). [Char] -> State# RealWorld -> (# State# RealWorld, b #)
myRaiseIO e s = raiseIO# e s

myUnderflow :: forall (r :: RuntimeRep) (b :: TYPE r). (# #) -> b
myUnderflow uu = raiseUnderflow# uu
