-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | S3: self tail recursion over many iterations (backedge polls).
module S03Loop (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = go n 0# 0#

-- Top level, so that no local function value exists at -O0.
go :: Int# -> Int# -> Int# -> Int#
go n i acc = case i ==# n of
  1# -> acc
  _ -> go n (i +# 1#) (acc +# remInt# i 7#)
