-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples, UnboxedSums #-}

module P02DoubleCompare (entry) where

import GHC.Exts

-- Each comparison contributes one bit, so one run takes every path.
entry :: Int# -> Int#
entry n =
  let d = int2Double# n
   in (d >## 2.5##)
        +# 2# *# (d <=## 1000.0##)
        +# 4# *# (d ==## 3.0##)
        +# 8# *# (d <## -1.0##)
        +# 16# *# (d >=## 3.0##)
        +# 32# *# (d /=## 3.0##)
