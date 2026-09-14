-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P12CrossWordLib (rotl) where

import GHC.Exts

rotl :: Word# -> Word#
rotl w = or# (uncheckedShiftL# w 3#) (uncheckedShiftRL# w 61#)
{-# NOINLINE rotl #-}
