-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module JstgOnlyBottomLib (bottoming) where

import GHC.Exts (Char#, Int#, isTrue#, (==#))

{-# NOINLINE bottoming #-}
bottoming :: Int# -> Char#
bottoming n =
  if isTrue# (n ==# 0#)
    then error "zero"
    else error "nonzero"
