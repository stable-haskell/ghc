-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Fixed IEEE-754 representation vectors, not floating computations or
-- an oracle reimplementing the conversion. Component check only: no JVM
-- program, boxed constructor lowering, or compatibility qualification.
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import Jstg.Ast (AstLiteral (..))
import StaticFpPayload (staticFpPayload)

main :: IO ()
main = do
  mapM_ (vector FloatBits) floatVectors
  mapM_ (vector DoubleBits) doubleVectors
  mapM_ (refuses . FloatBits)
    ["", "0000000", "000000000", "7F800000", "7f80000G", "0x000000", "-0000000", " 0000000", "0000000\n"]
  mapM_ (refuses . DoubleBits)
    ["", "000000000000000", "00000000000000000", "7FF0000000000000", "7ff000000000000g",
     "0x00000000000000", "+000000000000000", "000000000000000 ", "000000000000000\n"]
  mapM_ refuses
    [NumberLiteral "int" "0", NumberLiteral "word" "18446744073709551615",
     NumberLiteral "float" "1.0", NumberLiteral "double" "1.0",
     NullAddrLiteral, CharLiteral "a", StringLiteral "00000000", RubbishLiteral [],
     LabelLiteral "symbol" "function", FloatBits "0.000000", DoubleBits "3ff000000000000."]
  putStrLn "StaticFpPayloadCheck: fixed source-bit vectors and closed-scope refusals passed (JVM/program UNRUN)"
  where
    vector constructor (name,bits,expected) = unless
      (staticFpPayload (constructor bits) == Right (LM.ArgWord expected)) (fail name)
    refuses literal = case staticFpPayload literal of
      Left _ -> pure ()
      Right _ -> fail ("out-of-scope static FP literal admitted: " ++ show literal)

-- Expected decimal carrier strings are fixed representation constants.
-- Negative Float encodings remain positive 64-bit payloads (zero extension).
floatVectors :: [(String,String,String)]
floatVectors =
  [ ("float +zero", "00000000", "0")
  , ("float -zero zero-extends", "80000000", "2147483648")
  , ("float +one", "3f800000", "1065353216")
  , ("float -one zero-extends", "bf800000", "3212836864")
  , ("float minimum subnormal", "00000001", "1")
  , ("float maximum subnormal", "007fffff", "8388607")
  , ("float minimum normal", "00800000", "8388608")
  , ("float maximum finite", "7f7fffff", "2139095039")
  , ("float +infinity", "7f800000", "2139095040")
  , ("float -infinity", "ff800000", "4286578688")
  , ("float quiet NaN payload", "7fc00001", "2143289345")
  , ("float signaling NaN payload", "7f800001", "2139095041")
  , ("float all bits one zero-extends", "ffffffff", "4294967295")
  ]

doubleVectors :: [(String,String,String)]
doubleVectors =
  [ ("double +zero", "0000000000000000", "0")
  , ("double -zero", "8000000000000000", "-9223372036854775808")
  , ("double +one", "3ff0000000000000", "4607182418800017408")
  , ("double -one", "bff0000000000000", "-4616189618054758400")
  , ("double minimum subnormal", "0000000000000001", "1")
  , ("double maximum subnormal", "000fffffffffffff", "4503599627370495")
  , ("double minimum normal", "0010000000000000", "4503599627370496")
  , ("double maximum finite", "7fefffffffffffff", "9218868437227405311")
  , ("double +infinity", "7ff0000000000000", "9218868437227405312")
  , ("double -infinity", "fff0000000000000", "-4503599627370496")
  , ("double quiet NaN payload", "7ff8000000000001", "9221120237041090561")
  , ("double signaling NaN payload", "7ff0000000000001", "9218868437227405313")
  , ("double all bits one", "ffffffffffffffff", "-1")
  ]
