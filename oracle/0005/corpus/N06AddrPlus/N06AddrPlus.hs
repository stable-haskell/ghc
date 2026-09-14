-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module N06AddrPlus (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = minusAddr# (plusAddr# "abcdef"# (remInt# n 6#)) "abcdef"#
