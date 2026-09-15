-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P01CharUnsigned (entry) where

import GHC.Exts

-- Char# orderings compare unsigned, as GHC's Cmm does (MO_U_Lt and friends):
-- a Char# whose top bit is set sorts above every code point.
entry :: Int# -> Int#
entry n =
  let big = chr# n
      small = chr# (remInt# (negateInt# n) 26# +# 97#)
      a = ltChar# big small
      b = leChar# small big
      c = gtChar# big small
      d = geChar# small big
      e = neChar# big small
   in a +# 2# *# b +# 4# *# c +# 8# *# d +# 16# *# e +# 32# *# ord# small
