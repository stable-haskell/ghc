-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY under negative fixture: getU is a top-level THUNK whose
-- value takes TWO state tokens, called here with ONE (under-saturated PAP)
-- and completed by a LOCAL void application. The top-level single-void call
-- lowers, but the local completion keeps refusing (void-arg S2 owns the
-- local unknown-apply flip; S1-VK pins thE).
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module ULib (getU, UBox(..)) where
import GHC.Exts
data UBox = UBox (State# RealWorld -> State# RealWorld -> Int#)
mkUBox :: UBox
mkUBox = UBox (\a b -> 44#)
{-# NOINLINE mkUBox #-}
getU :: State# RealWorld -> State# RealWorld -> Int#
getU = case mkUBox of UBox f -> f
{-# NOINLINE getU #-}
