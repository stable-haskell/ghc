-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
-- | TL-9 q15 owner module: the cyclic list and the tail CAF over it.
-- STG shape (pinned oracle, -O0 and -O1):
-- @ys0 = \\u [] case D.xs\<TagProper\> of : _ ys -> ys@.
module Q15D (xs, ys0) where

import GHC.Types (Int (..))

xs :: [Int]
xs = I# 1# : xs
{-# NOINLINE xs #-}

ys0 :: [Int]
ys0 = case xs of { (_ : ys) -> ys; [] -> [] }
{-# NOINLINE ys0 #-}
