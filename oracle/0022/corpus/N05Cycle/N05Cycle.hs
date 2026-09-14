-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | N5: reachable cyclic top-level constructors.
module N05Cycle (entry) where

import GHC.Exts

data Ring = Ring Int# Ring

ring :: Ring
ring = Ring 1# ring

entry :: Int# -> Int#
entry n = case ring of
  Ring x _ -> x +# n
