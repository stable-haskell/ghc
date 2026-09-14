{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Fixture source: a SIMD vector representation.

module F4Vec
  ( vecId
  ) where

import GHC.Exts (DoubleX2#)

{-# NOINLINE vecId #-}
vecId :: DoubleX2# -> DoubleX2#
vecId v = v
