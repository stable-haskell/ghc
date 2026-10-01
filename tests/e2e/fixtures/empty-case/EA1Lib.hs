-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | SHOW-A1 D6e golden: the cross-module callee. Imported by EA1Xmod.
-- Uses its argument so the caller's site cannot float to a CAF.
module EA1Lib (xbot) where

import GHC.Exts (Char#, Int#, isTrue#, (==#))

{-# NOINLINE xbot #-}
xbot :: Int# -> Char#
xbot n = if isTrue# (n ==# 0#) then error "zero" else error "other"
