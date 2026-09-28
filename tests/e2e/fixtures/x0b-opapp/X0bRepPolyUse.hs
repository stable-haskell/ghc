-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE DataKinds, MagicHash, PolyKinds, UnboxedTuples #-}

-- | X0b adjacent negative: representation polymorphism in a primop's
-- argument (negative) position stays rejected by GHC (GHC-55287, exit 1,
-- no document). Only result positions can reach STG representation
-- polymorphic; this locks the boundary the lane derivation rests on.
module X0bRepPolyUse (myCatch) where

import GHC.Exts

myCatch :: forall (r :: RuntimeRep) (b :: TYPE r).
           (State# RealWorld -> (# State# RealWorld, b #))
        -> ([Char] -> State# RealWorld -> (# State# RealWorld, b #))
        -> State# RealWorld -> (# State# RealWorld, b #)
myCatch io h s = catch# io h s
