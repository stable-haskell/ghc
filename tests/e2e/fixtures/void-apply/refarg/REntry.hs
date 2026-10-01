-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY refarg fixture entry: complete the void PAP locally
-- with a boxed argument in a separate NOINLINE function (blocks
-- saturation into one mixed StgApp). entry n = 100 + n.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module REntry (entry) where
import GHC.Exts
import RLib (getR, Box(..))
complete :: (Box -> Int#) -> Box -> Int#
complete f x = f x
{-# NOINLINE complete #-}
entry :: Int# -> Int#
entry n = complete (getR realWorld#) (Box n)
