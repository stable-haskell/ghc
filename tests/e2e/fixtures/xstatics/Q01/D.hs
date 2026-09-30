-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module D (Box(..), box) where
import GHC.Exts
data Box = Box (Int# -> Int#)
inc :: Int# -> Int#
inc k = k +# 7#
{-# NOINLINE inc #-}
box :: Box
box = Box inc
{-# NOINLINE box #-}
