-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY over fixture: getO is a top-level THUNK whose value takes
-- the state token and an Int#. The single-void call lowers via
-- Apply.applyVoid to a PAP, which the entry completes locally with a real
-- argument (over-saturation relative to the single-void call).
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module OLib (getO, OBox(..)) where
import GHC.Exts
data OBox = OBox (State# RealWorld -> Int# -> Int#)
mkOBox :: OBox
mkOBox = OBox (\s x -> 42# +# x)
{-# NOINLINE mkOBox #-}
getO :: State# RealWorld -> Int# -> Int#
getO = case mkOBox of OBox f -> f
{-# NOINLINE getO #-}
