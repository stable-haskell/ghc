-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnliftedFFITypes #-}

-- | N3: a reachable foreign call.
module N03Foreign (entry) where

import GHC.Exts

foreign import ccall unsafe "labs" c_labs :: Int# -> Int#

entry :: Int# -> Int#
entry n = c_labs n
