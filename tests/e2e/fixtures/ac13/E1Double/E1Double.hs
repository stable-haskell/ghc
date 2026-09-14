-- SPDX-License-Identifier: Apache-2.0
-- AC13 review finding F1: an entry that returns a Double#, not an Int#.
-- The word lane would hold its bit pattern, so the link must refuse it.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module E1Double (entry) where

import GHC.Exts

entry :: Int# -> Double#
entry n = int2Double# n
