-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE MagicHash #-}
-- | SHOW-A1 D6e golden (EXPORT-B, F2): cross-module alt-position site.
-- Mirrors the cross-module Stack.Decode alternative-position corpus site
-- (callee in another document, derived from the interface).
module EA1XmodAlt (xuseAlt) where

import EA1Lib (xbot)
import GHC.Exts (Int#)

xuseAlt :: Int# -> Int# -> Int#
xuseAlt m n = case m of
  0# -> case xbot n of {}
  _ -> n
