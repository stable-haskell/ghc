-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P07TailCall (entry) where

import GHC.Exts

finish :: Int# -> Int# -> Int#
finish acc k = acc -# k
{-# NOINLINE finish #-}

step :: Int# -> Int#
step k = finish (k *# k) k
{-# NOINLINE step #-}

entry :: Int# -> Int#
entry n = step n
