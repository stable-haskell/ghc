-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module P12CrossWord (entry) where

import GHC.Exts

import P12CrossWordLib

entry :: Int# -> Int#
entry n = word2Int# (rotl (rotl (int2Word# n)))
