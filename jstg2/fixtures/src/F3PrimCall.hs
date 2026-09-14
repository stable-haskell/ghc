{-# LANGUAGE GHCForeignImportPrim #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnliftedFFITypes #-}
-- SPDX-License-Identifier: Apache-2.0
-- Fixture source: a Cmm primitive call (foreign import prim).

module F3PrimCall
  ( callPrim
  ) where

import GHC.Exts (Int#)

foreign import prim "stg_jstgFixturePrim" jstgFixturePrim# :: Int# -> Int#

callPrim :: Int# -> Int#
callPrim x = jstgFixturePrim# x
