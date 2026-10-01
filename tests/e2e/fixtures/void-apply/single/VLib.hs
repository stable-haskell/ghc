-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY single fixture: getV is a top-level THUNK whose value is
-- a function of the state token (the AC15 getLocaleEncoding shape:
-- StgApp getV [realWorld#] after unarisation). Lowered via Apply.applyVoid.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module VLib (getV, VBox(..)) where
import GHC.Exts
data VBox = VBox (State# RealWorld -> Int#)
mkVBox :: VBox
mkVBox = VBox (\s -> 43#)
{-# NOINLINE mkVBox #-}
getV :: State# RealWorld -> Int#
getV = case mkVBox of VBox f -> f
{-# NOINLINE getV #-}
