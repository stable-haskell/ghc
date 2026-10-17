{-# LANGUAGE ForeignFunctionInterface #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Minimal Float foreign-lowering probe: three boundary-lattice values
-- classified through the five pinned 'Float -> Int' foreign imports.
-- Each line is 8 lowercase hex digits, a space, then 5 digits in fixed
-- order: NaN Infinite Denormalized NegativeZero Finite. Values are built
-- with 'castWord32ToFloat' from raw bit patterns, exactly like the
-- reference fixture in tests/e2e/fixtures/float-classification/
-- (which this probe does not duplicate: 3 rows here, 20 there).
-- Current status: Admission refuses every import below with
-- 'foreign operation <label>' (needFeature "ffi"); a reachable use
-- fails the link with exit 3. When lowering lands, these rows must
-- equal the corresponding pinned rows of the 300-byte lattice.
module Main (main) where

import Data.Word (Word32)
import GHC.Float (castWord32ToFloat)
import Numeric (showHex)

foreign import ccall unsafe "isFloatNaN" c_isFloatNaN :: Float -> Int
foreign import ccall unsafe "isFloatInfinite" c_isFloatInfinite :: Float -> Int
foreign import ccall unsafe "isFloatDenormalized" c_isFloatDenormalized :: Float -> Int
foreign import ccall unsafe "isFloatNegativeZero" c_isFloatNegativeZero :: Float -> Int
foreign import ccall unsafe "isFloatFinite" c_isFloatFinite :: Float -> Int

lattice :: [Word32]
lattice =
  [ 0x00000000 -- +0
  , 0x80000000 -- -0
  , 0x7FC00000 -- quiet NaN
  ]

hex8 :: Word32 -> String
hex8 w = let s = showHex w "" in replicate (8 - length s) '0' ++ s

digit :: Int -> Char
digit 0 = '0'
digit 1 = '1'
digit _ = '?'

row :: Word32 -> String
row w =
  let x = castWord32ToFloat w
  in hex8 w ++ " "
    ++ [ digit (c_isFloatNaN x)
       , digit (c_isFloatInfinite x)
       , digit (c_isFloatDenormalized x)
       , digit (c_isFloatNegativeZero x)
       , digit (c_isFloatFinite x)
       ]

main :: IO ()
main = mapM_ (putStrLn . row) lattice
