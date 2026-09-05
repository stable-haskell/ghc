{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- SPDX-License-Identifier: Apache-2.0
-- Class 7: STG form the adapter must refuse. unpackClosure# returns an
-- info-table address and a raw GHC closure payload. That is outside the
-- JSTG v1 surface (AC3 / compatibility "unsupported" list).

module C7Reject
  ( inspect
  ) where

import GHC.Exts (Addr#, Array#, ByteArray#, unpackClosure#)

inspect :: a -> (# Addr#, ByteArray#, Array# b #)
inspect x = unpackClosure# x
