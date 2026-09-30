-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module D (xs) where
import GHC.Types (Int(..))
xs :: [Int]
xs = I# 1# : xs
{-# NOINLINE xs #-}
