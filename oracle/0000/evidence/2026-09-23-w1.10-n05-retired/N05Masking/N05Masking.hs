-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module N05Masking (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = case runRW# (\s -> getMaskingState# s) of
  (# _, m #) -> m +# n
