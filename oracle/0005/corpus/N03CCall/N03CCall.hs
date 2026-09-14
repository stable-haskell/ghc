-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnliftedFFITypes #-}

module N03CCall (entry) where

import GHC.Exts

foreign import ccall unsafe "llabs" c_llabs :: Int# -> Int#

entry :: Int# -> Int#
entry n = c_llabs (negateInt# n)
