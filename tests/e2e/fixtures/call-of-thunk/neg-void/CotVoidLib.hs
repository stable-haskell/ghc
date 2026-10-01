-- SPDX-License-Identifier: Apache-2.0
-- CALL-OF-THUNK void fixture (positive since HELLO-VOID-APPLY): getV is a
-- top-level THUNK whose value is a function of the state token (the AC15
-- getLocaleEncoding shape: StgApp getV [realWorld#]), lowered through the
-- ADR 0018 void step (Apply.applyVoid). The directory keeps its historical
-- neg-void name.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module CotVoidLib (getV, VBox(..)) where
import GHC.Exts
data VBox = VBox (State# RealWorld -> Int#)
mkVBox :: VBox
mkVBox = VBox (\s -> 43#)
{-# NOINLINE mkVBox #-}
getV :: State# RealWorld -> Int#
getV = case mkVBox of VBox f -> f
{-# NOINLINE getV #-}
