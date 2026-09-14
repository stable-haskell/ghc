-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module N02Lambda (entry) where

import GHC.Exts

twice :: (Int# -> Int#) -> Int# -> Int#
twice f x = f (f x)
{-# NOINLINE twice #-}

entry :: Int# -> Int#
entry n = twice (\k -> k +# n) 1#
