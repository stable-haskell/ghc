-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY throw fixture: getT is a top-level THUNK whose evaluation
-- raises (forcing boom raises Int 7, and the updatee is updated to re-raise,
-- as in GHC). Each single-void call runs through Apply.applyVoid under
-- catch#; the handler answers 1000# per catch.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module TLib (getT, TBox(..)) where
import GHC.Exts
data TBox = TBox (State# RealWorld -> Int#)
boom :: TBox
boom = raise# (I# 7#)
{-# NOINLINE boom #-}
getT :: State# RealWorld -> Int#
getT = case boom of TBox f -> f
{-# NOINLINE getT #-}
