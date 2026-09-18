-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- Case-force then use twice: the seq stand-in (freeze §7.1).
module L01Seq01 (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = case (let x = n *# 2# in x) of
  x' -> x' +# x'
