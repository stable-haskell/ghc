-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, TemplateHaskell #-}

-- | Goal 0022 finding A6: a Double# literal alternative matches by value, so
-- -0.0 takes the 0.0 alternative, and a NaN or an infinity takes the default.
-- GHC's parser rejects an unboxed floating literal pattern (GHC-76595); a
-- Template Haskell splice builds the same alternative, which GHC compiles.
module P04DoubleLitCase (entry) where

import GHC.Exts
import Language.Haskell.TH (doublePrimL, litP)

code :: Double# -> Int#
code d = case d of
  $(litP (doublePrimL 0)) -> 1#
  $(litP (doublePrimL 1.5)) -> 2#
  $(litP (doublePrimL (toRational (5.0e-324 :: Double)))) -> 4#
  _ -> 3#
{-# NOINLINE code #-}

-- | The Double# with these bits xor n: with ARGS 5, the pattern minus 5.
bits :: Int# -> Word# -> Double#
bits n w = castWord64ToDouble# (wordToWord64# (xor# (int2Word# n) w))

-- With ARGS 5 the arguments are -0.0, +0.0, 1.5, 5.0, a NaN, +infinity,
-- -infinity, the smallest subnormal and the largest subnormal, one per decimal
-- digit, each derived from n: a constant argument floats to a top-level
-- closure at -O1.
entry :: Int# -> Int#
entry n =
  let z = int2Double# (xorI# n 5#)
   in code (negateDouble# z)
        +# 10# *# code z
        +# 100# *# code (int2Double# (xorI# n 4#) *## 1.5##)
        +# 1000# *# code (int2Double# n)
        +# 10000# *# code (bits n 0x7FF8000000000005##)
        +# 100000# *# code (bits n 0x7FF0000000000005##)
        +# 1000000# *# code (bits n 0xFFF0000000000005##)
        +# 10000000# *# code (bits n 0x0000000000000004##)
        +# 100000000# *# code (bits n 0x000FFFFFFFFFFFFA##)
