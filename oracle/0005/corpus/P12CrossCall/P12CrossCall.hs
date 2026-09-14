-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module P12CrossCall (entry) where

import GHC.Exts

import P12CrossCallLib

entry :: Int# -> Int#
entry n = scale (scale n) -# n
