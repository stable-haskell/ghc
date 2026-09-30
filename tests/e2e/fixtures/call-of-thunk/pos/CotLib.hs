-- SPDX-License-Identifier: Apache-2.0
-- CALL-OF-THUNK positive fixture: top-level THUNKs evaluating to functions.
-- addK/addK2 project a function out of a NOINLINE-opaque case, so GHC keeps
-- them updatable thunks (args 0) at -O0 and -O1 instead of eta-expanding to
-- FUNs; CotEntry calls them with 1 and 2 real arguments (StgApp of a THUNK).
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module CotLib (addK, addK2, Box(..), Box2(..)) where
import GHC.Exts
data Box = Box (Int# -> Int#)
mkBox :: Box
mkBox = Box (\x -> x +# 41#)
{-# NOINLINE mkBox #-}
addK :: Int# -> Int#
addK = case mkBox of Box f -> f
{-# NOINLINE addK #-}
data Box2 = Box2 (Int# -> Int# -> Int#)
mkBox2 :: Box2
mkBox2 = Box2 (\x y -> x +# y +# 1000#)
{-# NOINLINE mkBox2 #-}
addK2 :: Int# -> Int# -> Int#
addK2 = case mkBox2 of Box2 f -> f
{-# NOINLINE addK2 #-}
