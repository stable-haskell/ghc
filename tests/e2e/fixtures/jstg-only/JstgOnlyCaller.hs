-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module JstgOnlyCaller where

import GHC.Exts
import JstgOnlyVectorLib

{-# NOINLINE callVector #-}
callVector :: ByteArray# -> Int# -> Int8X16#
callVector bytes index = loadVector bytes index
