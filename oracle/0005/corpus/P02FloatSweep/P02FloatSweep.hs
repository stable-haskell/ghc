-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ExtendedLiterals, MagicHash, NoImplicitPrelude #-}

module P02FloatSweep (entry) where

import GHC.Exts

-- Float# and unsigned conversions not reached by the other P02 programs:
-- Float# comparisons, negate and fabs, word2Float# and word2Double# of a word
-- with its high bit set, a literal Float# division.
entry :: Int# -> Int#
entry n =
  let f = int2Float# n
      big = int2Word# (negateInt# n)
      c = ltFloat# f 0.5# +# 2# *# geFloat# f 0.5# +# 4# *# neFloat# f f +# 8# *# eqFloat# (negateFloat# f) (fabsFloat# f)
      g = word2Int# (word32ToWord# (castFloatToWord32# (word2Float# big)))
      d = word2Int# (word64ToWord# (castDoubleToWord64# (word2Double# big)))
      q = word2Int# (word32ToWord# (castFloatToWord32# (divideFloat# 1.0# 3.0#)))
      t = word2Int# (word32ToWord# (castFloatToWord32# (plusFloat# f (timesFloat# f 0.25#))))
   in c +# g +# d +# q +# t
