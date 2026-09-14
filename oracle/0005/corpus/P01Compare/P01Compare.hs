-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P01Compare (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let lt = n <# 100#
      ge = n >=# 50#
      eq = n ==# 77#
      ne = n /=# 0#
      le = n <=# 1000#
      gt = n ># -5#
   in lt +# (ge *# 2#) +# (eq *# 4#) +# (ne *# 8#) +# (le *# 16#) +# (gt *# 32#)
