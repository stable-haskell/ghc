-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY under fixture: getU is a top-level THUNK whose
-- value takes TWO state tokens, called here with ONE (under-saturated PAP)
-- and completed by a LOCAL void application. The top-level single-void call
-- lowers, and void-arg S2 (Goal 0024 queue2) admits the local
-- unknown-apply completion; S1-VK pins thE admitted.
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
