-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | S10: a module with a refused binding that the program never reaches.
-- `unused` is a CAF, an updatable thunk, which Goal 0022 refuses. `entry`
-- does not refer to it, so the program must still link and run.
module S10Unused (entry, unused) where

import GHC.Exts

data Box = Box Int#

mkBox :: Int# -> Box
mkBox k = Box k
{-# NOINLINE mkBox #-}

unused :: Box
unused = mkBox 5#

entry :: Int# -> Int#
entry n = n +# 1#
