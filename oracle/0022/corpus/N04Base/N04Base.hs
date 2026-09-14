-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}

-- | N4: a reachable function from another unit. At -O0, `+` on Int is a call
-- to the Num Int instance in ghc-internal. At -O1 GHC inlines it, so this
-- program is a negative case at -O0 only (see OPT).
module N04Base (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = case I# n + I# 1# of
  I# r -> r
