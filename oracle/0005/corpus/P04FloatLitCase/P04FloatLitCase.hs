-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, TemplateHaskell #-}

-- | Goal 0022 finding A6 for Float#: a literal alternative matches by value, so
-- -0.0 takes the 0.0 alternative, and a NaN or an infinity takes the default.
-- A Template Haskell splice builds the unboxed floating literal pattern the
-- parser rejects.
module P04FloatLitCase (entry) where

import GHC.Exts
import Language.Haskell.TH (floatPrimL, litP)

code :: Float# -> Int#
code f = case f of
  $(litP (floatPrimL 0)) -> 1#
  $(litP (floatPrimL 0.25)) -> 2#
  $(litP (floatPrimL (toRational (1.0e-45 :: Float)))) -> 4#
  _ -> 3#
{-# NOINLINE code #-}

-- | The Float# with these bits xor n: with ARGS 5, the pattern minus 5.
bits :: Int# -> Word# -> Float#
bits n w = castWord32ToFloat# (wordToWord32# (xor# (int2Word# n) w))

-- With ARGS 5 the arguments are -0.0, +0.0, 0.25, 5.0, a NaN, +infinity,
-- -infinity, the smallest subnormal and the largest subnormal, one per decimal
-- digit, each derived from n: a constant argument floats to a top-level
-- closure at -O1.
entry :: Int# -> Int#
entry n =
  let z = int2Float# (xorI# n 5#)
   in code (negateFloat# z)
        +# 10# *# code z
        +# 100# *# code (timesFloat# (int2Float# (xorI# n 4#)) 0.25#)
        +# 1000# *# code (int2Float# n)
        +# 10000# *# code (bits n 0x7FC00005##)
        +# 100000# *# code (bits n 0x7F800005##)
        +# 1000000# *# code (bits n 0xFF800005##)
        +# 10000000# *# code (bits n 0x00000004##)
        +# 200000000# *# code (bits n 0x00FFFFFA##)
