-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module RefVoidField (Box(..), runBox, bump, newCounter) where

import GHC.Prim
import GHC.Types (IO(..))

-- Shrunk ka6 shape: the applied function is an actual constructor FIELD
-- of raw state-passing type, applied to [lifted value, state token] in
-- case-scrutinee position. (An IO-typed field hides the state application
-- inside (>>=)'s imported definition; the raw State# type materializes
-- the genuine unknown-local [REF, VOID] site in this module's JSTG.)
data Box = Box (Int -> State# RealWorld -> (# State# RealWorld, Int #))

{-# NOINLINE runBox #-}
runBox :: Box -> Int -> IO Int
runBox (Box f) x = IO (\s -> case f x s of (# s', r #) -> (# s', r + 1 #))

{-# NOINLINE newCounter #-}
newCounter :: State# RealWorld -> (# State# RealWorld, MutVar# RealWorld Int #)
newCounter s = newMutVar# 0 s

{-# NOINLINE bump #-}
bump :: MutVar# RealWorld Int -> State# RealWorld -> State# RealWorld
bump v s = case readMutVar# v s of (# s1, n #) -> writeMutVar# v (n + 1) s1
