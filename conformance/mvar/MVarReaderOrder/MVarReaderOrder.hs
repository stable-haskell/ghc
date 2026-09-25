-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM fingerprint twin for reader LIFO: newer-first → 2*1000+9*100+1*10+9 = 2919.
module MVarReaderOrder (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry _ =
  2# *# 1000# +# 9# *# 100# +# 1# *# 10# +# 9#
