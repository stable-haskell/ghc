-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}

module N03LabelCall (entry) where

import GHC.Exts (FunPtr, Int (I#), Int#, negateInt#)

foreign import ccall unsafe "&llabs" llabsPtr :: FunPtr (Int -> Int)

foreign import ccall unsafe "dynamic" callThrough :: FunPtr (Int -> Int) -> Int -> Int

entry :: Int# -> Int#
entry n = case callThrough llabsPtr (I# (negateInt# n)) of I# r -> r
