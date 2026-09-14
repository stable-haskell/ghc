-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnliftedFFITypes #-}

module N03Sin (entry) where

import GHC.Exts

foreign import ccall unsafe "cos" c_cos :: Double# -> Double#

entry :: Int# -> Int#
entry n = double2Int# (c_cos (int2Double# n) *## 1000.0##)
