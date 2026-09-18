-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module N02RecursiveApply (entry) where

import GHC.Exts

inc :: Int# -> Int#
inc k = k +# 3#
{-# NOINLINE inc #-}

applyN :: (Int# -> Int#) -> Int# -> Int# -> Int#
applyN _ 0# x = x
applyN f k x = applyN f (k -# 1#) (f x)
{-# NOINLINE applyN #-}

entry :: Int# -> Int#
entry n = applyN inc n 0#
