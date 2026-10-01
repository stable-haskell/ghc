-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY pap fixture (HVA-3): getP is a top-level THUNK whose
-- VALUE is a PAP with a captured Int# argument (f 3#); the single-void call
-- lowers via Apply.applyVoid onto a non-empty PAP. getQ likewise (g 1#).
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module PLib (getP, getQ, PBox(..), QBox(..)) where
import GHC.Exts
data PBox = PBox (Int# -> State# RealWorld -> Int#)
mkPBox :: PBox
mkPBox = PBox (\x s -> 40# +# x)
{-# NOINLINE mkPBox #-}
getP :: State# RealWorld -> Int#
getP = case mkPBox of PBox f -> f 3#
{-# NOINLINE getP #-}
data QBox = QBox (Int# -> State# RealWorld -> Int#)
mkQBox :: QBox
mkQBox = QBox (\x s -> 40# +# x)
{-# NOINLINE mkQBox #-}
getQ :: State# RealWorld -> Int#
getQ = case mkQBox of QBox g -> g 1#
{-# NOINLINE getQ #-}
