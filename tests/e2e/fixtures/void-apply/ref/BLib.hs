-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY ref fixture: getB is a top-level THUNK whose value maps
-- the state token to a LIFTED Box. The single-void call lowers via
-- Apply.applyVoid with a reference result through the return frame.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module BLib (getB, BBox(..), Box(..)) where
import GHC.Exts
data Box = Box Int#
data BBox = BBox (State# RealWorld -> Box)
mkBBox :: BBox
mkBBox = BBox (\s -> Box 43#)
{-# NOINLINE mkBBox #-}
getB :: State# RealWorld -> Box
getB = case mkBBox of BBox f -> f
{-# NOINLINE getB #-}
