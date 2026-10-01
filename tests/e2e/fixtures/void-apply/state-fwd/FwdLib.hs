-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY state-fwd fixture: getV is a top-level THUNK whose value
-- is a function of the state token; fwd forwards the state token to the
-- THUNK call (StgApp getV [void#]: unarisation globalises the local formal,
-- in tail position), lowered via Apply.applyVoid.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module FwdLib (getV, VBox(..)) where
import GHC.Exts
data VBox = VBox (State# RealWorld -> Int#)
mkVBox :: VBox
mkVBox = VBox (\s -> 43#)
{-# NOINLINE mkVBox #-}
getV :: State# RealWorld -> Int#
getV = case mkVBox of VBox f -> f
{-# NOINLINE getV #-}
