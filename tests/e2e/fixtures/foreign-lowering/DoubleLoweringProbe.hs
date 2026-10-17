{-# LANGUAGE ForeignFunctionInterface #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Minimal Double foreign-lowering probe: three boundary-lattice values
-- classified through the five pinned 'Double -> Int' foreign imports.
-- Each line is 16 lowercase hex digits, a space, then 5 digits in fixed
-- order: NaN Infinite Denormalized NegativeZero Finite. Values are built
-- with 'castWord64ToDouble' from raw bit patterns, exactly like the
-- reference fixture in tests/e2e/fixtures/double-classification/
-- (which this probe does not duplicate: 3 rows here, 20 there).
-- Current status: Admission refuses every import below with
-- 'foreign operation <label>' (needFeature "ffi"); a reachable use
-- fails the link with exit 3. When lowering lands, these rows must
-- equal the corresponding pinned rows of the 460-byte lattice.
module Main (main) where

import Data.Word (Word64)
import GHC.Float (castWord64ToDouble)
import Numeric (showHex)

foreign import ccall unsafe "isDoubleNaN" c_isDoubleNaN :: Double -> Int
foreign import ccall unsafe "isDoubleInfinite" c_isDoubleInfinite :: Double -> Int
foreign import ccall unsafe "isDoubleDenormalized" c_isDoubleDenormalized :: Double -> Int
foreign import ccall unsafe "isDoubleNegativeZero" c_isDoubleNegativeZero :: Double -> Int
foreign import ccall unsafe "isDoubleFinite" c_isDoubleFinite :: Double -> Int

lattice :: [Word64]
lattice =
  [ 0x0000000000000000 -- +0
  , 0x8000000000000000 -- -0
  , 0x7FF8000000000000 -- quiet NaN
  ]

hex16 :: Word64 -> String
hex16 w = let s = showHex w "" in replicate (16 - length s) '0' ++ s

digit :: Int -> Char
digit 0 = '0'
digit 1 = '1'
digit _ = '?'

row :: Word64 -> String
row w =
  let d = castWord64ToDouble w
  in hex16 w ++ " "
    ++ [ digit (c_isDoubleNaN d)
       , digit (c_isDoubleInfinite d)
       , digit (c_isDoubleDenormalized d)
       , digit (c_isDoubleNegativeZero d)
       , digit (c_isDoubleFinite d)
       ]

main :: IO ()
main = mapM_ (putStrLn . row) lattice
