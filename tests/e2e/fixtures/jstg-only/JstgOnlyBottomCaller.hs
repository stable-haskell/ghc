-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE MagicHash #-}
module JstgOnlyBottomCaller (useBottom) where

import GHC.Exts (Int#)
import JstgOnlyBottomLib (bottoming)

useBottom :: Int# -> Int#
useBottom n = case bottoming n of {}
