-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY over fixture entry: complete the void PAP locally in a
-- separate NOINLINE function (blocks saturation into one mixed StgApp).
-- entry n = 42 + n.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module OEntry (entry) where
import GHC.Exts
import OLib (getO)
complete :: (Int# -> Int#) -> Int# -> Int#
complete f x = f x
{-# NOINLINE complete #-}
entry :: Int# -> Int#
entry n = complete (getO realWorld#) n
