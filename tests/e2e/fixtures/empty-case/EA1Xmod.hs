-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE MagicHash #-}
-- | SHOW-A1 D6e golden: cross-module site. Reconstructs at -O1 (the
-- interface carries the demand signature); stays a bare app at -O0
-- (the importer ignores interface pragmas, SDR-4).
module EA1Xmod (xuse) where

import EA1Lib (xbot)
import GHC.Exts (Int#)

xuse :: Int# -> Int#
xuse n = case xbot n of {}
