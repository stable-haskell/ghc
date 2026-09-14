-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module N06AddrString (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = ord# (indexCharOffAddr# "negative corpus"# (remInt# n 15#))
