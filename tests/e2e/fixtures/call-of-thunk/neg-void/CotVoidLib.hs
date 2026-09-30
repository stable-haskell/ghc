-- SPDX-License-Identifier: Apache-2.0
-- CALL-OF-THUNK void negative fixture: getV is a top-level THUNK whose value
-- is a function of the state token (the AC15 getLocaleEncoding shape:
-- StgApp getV [realWorld#]). Correct lowering needs the ADR 0018 void step
-- (void-arg-s1, RTS-owned), so the backend must refuse it loudly.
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
