-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module VecByteArrayEntry (entry) where
import GHC.Exts
import VecByteArrayInt
import VecByteArrayWord
import VecByteArrayFloat

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  0# -> runInt8X16 (n +# 11#)
  1# -> runInt16X8 (n +# 11#)
  2# -> runInt32X4 (n +# 11#)
  3# -> runInt64X2 (n +# 11#)
  4# -> runInt8X32 (n +# 11#)
  5# -> runInt16X16 (n +# 11#)
  6# -> runInt32X8 (n +# 11#)
  7# -> runInt64X4 (n +# 11#)
  8# -> runInt8X64 (n +# 11#)
  9# -> runInt16X32 (n +# 11#)
  10# -> runInt32X16 (n +# 11#)
  11# -> runInt64X8 (n +# 11#)
  12# -> runWord8X16 (n +# 11#)
  13# -> runWord16X8 (n +# 11#)
  14# -> runWord32X4 (n +# 11#)
  15# -> runWord64X2 (n +# 11#)
  16# -> runWord8X32 (n +# 11#)
  17# -> runWord16X16 (n +# 11#)
  18# -> runWord32X8 (n +# 11#)
  19# -> runWord64X4 (n +# 11#)
  20# -> runWord8X64 (n +# 11#)
  21# -> runWord16X32 (n +# 11#)
  22# -> runWord32X16 (n +# 11#)
  23# -> runWord64X8 (n +# 11#)
  24# -> runFloatX4 (n +# 11#)
  25# -> runDoubleX2 (n +# 11#)
  26# -> runFloatX8 (n +# 11#)
  27# -> runDoubleX4 (n +# 11#)
  28# -> runFloatX16 (n +# 11#)
  29# -> runDoubleX8 (n +# 11#)
  _ -> (0# -# 1#)
