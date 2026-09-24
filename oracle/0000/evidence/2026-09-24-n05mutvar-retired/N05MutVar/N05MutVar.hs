-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module N05MutVar (entry) where

import GHC.Exts

data Box = Box Int#

entry :: Int# -> Int#
entry n = case runRW# (\s -> case newMutVar# (Box n) s of (# s1, mv #) -> readMutVar# mv s1) of
  (# _, Box x #) -> x
