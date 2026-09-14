-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | S1: a literal result.
module S01Lit (entry) where

import GHC.Exts (Int#)

entry :: Int# -> Int#
entry _ = 42#
