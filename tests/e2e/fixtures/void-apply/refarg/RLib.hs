-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY refarg fixture: getR is a top-level THUNK whose value
-- takes the state token and a LIFTED Box. The single-void call lowers via
-- Apply.applyVoid to a PAP, which the entry completes locally with a
-- reference argument (over-saturation relative to the single-void call,
-- applyRef on the void-produced PAP). entry n = 100 + n.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module RLib (getR, RBox(..), Box(..)) where
import GHC.Exts
data Box = Box Int#
data RBox = RBox (State# RealWorld -> Box -> Int#)
mkRBox :: RBox
mkRBox = RBox (\s (Box x) -> 100# +# x)
{-# NOINLINE mkRBox #-}
getR :: State# RealWorld -> Box -> Int#
getR = case mkRBox of RBox f -> f
{-# NOINLINE getR #-}
