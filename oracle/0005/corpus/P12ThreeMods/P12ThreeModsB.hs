-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P12ThreeModsB (midB) where

import GHC.Exts

import P12ThreeModsA

midB :: Int# -> Int#
midB k = andI# (baseA (k *# 2#)) 255#
{-# NOINLINE midB #-}
