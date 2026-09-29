-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | TL-9 q15 importer module: forces the tail CAF across modules.
module Q15E (entry) where

import GHC.Exts
import Q15D

entry :: Int# -> Int#
entry n = case ys0 of { (I# a : _) -> a +# n; [] -> n }
