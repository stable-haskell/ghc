-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM fingerprint twin for MVarFifo FIFO order: 1,10 then 2,20 → 2040.
module MVarFifo (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry _ =
  1# *# 1000# +# 10# *# 100# +# 2# *# 10# +# 20#
