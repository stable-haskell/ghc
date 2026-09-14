-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P01Char (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let c = chr# (remInt# n 26# +# 97#)
      o = ord# c
      lt = ltChar# c 'm'#
      eq = eqChar# c 'q'#
   in o +# (lt *# 1000#) +# (eq *# 100000#)
