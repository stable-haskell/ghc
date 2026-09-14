-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE BangPatterns, MagicHash #-}

-- | A call of Integer multiplication in ghc-internal; the product is forced, so no thunk is built.
module N04IntegerMul (entry) where

import GHC.Exts (Int#)
import GHC.Num.Integer (Integer (IS), integerMul, integerToInt#)

entry :: Int# -> Int#
entry n = case integerMul (IS n) (IS 1000003#) of
  !r -> integerToInt# r
