-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY multi negative fixture: getV2 is a top-level THUNK whose
-- value takes TWO state tokens. Only the single-void shape lowers; the
-- multi-void shape keeps refusing loudly (S2 owns the general flip).
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module V2Lib (getV2, V2Box(..)) where
import GHC.Exts
data V2Box = V2Box (State# RealWorld -> State# RealWorld -> Int#)
mkV2Box :: V2Box
mkV2Box = V2Box (\a b -> 44#)
{-# NOINLINE mkV2Box #-}
getV2 :: State# RealWorld -> State# RealWorld -> Int#
getV2 = case mkV2Box of V2Box f -> f
{-# NOINLINE getV2 #-}
