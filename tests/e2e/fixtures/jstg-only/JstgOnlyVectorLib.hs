-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module JstgOnlyVectorLib where

import GHC.Exts

{-# NOINLINE loadVector #-}
loadVector :: ByteArray# -> Int# -> Int8X16#
loadVector bytes index = indexInt8X16Array# bytes index

{-# NOINLINE loadVector256 #-}
loadVector256 :: ByteArray# -> Int# -> Int8X32#
loadVector256 bytes index = indexInt8X32Array# bytes index

{-# NOINLINE loadVector512 #-}
loadVector512 :: ByteArray# -> Int# -> Int16X32#
loadVector512 bytes index = indexInt16X32Array# bytes index
