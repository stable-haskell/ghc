-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module JstgOnlyEntry where

import GHC.Exts
import JstgOnlyVectorLib

{-# NOINLINE entry #-}
entry :: ByteArray# -> Int# -> Int8X16#
entry = loadVector

{-# NOINLINE entry256 #-}
entry256 :: ByteArray# -> Int# -> Int8X32#
entry256 = loadVector256

{-# NOINLINE entry512 #-}
entry512 :: ByteArray# -> Int# -> Int16X32#
entry512 = loadVector512
