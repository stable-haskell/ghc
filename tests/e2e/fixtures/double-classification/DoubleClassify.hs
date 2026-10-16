{-# LANGUAGE ForeignFunctionInterface #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Double classifier fixture: prints one line per boundary-lattice value.
-- Each line is 16 lowercase hex digits, a space, then 5 digits in fixed
-- order: NaN Infinite Denormalized NegativeZero Finite ('?' if a call
-- returns anything other than 0 or 1). Doubles are built from raw Word64
-- bit patterns via castWord64ToDouble. RED-UNVERIFIED: source-only slice;
-- the coordinator builds and runs the e2e legs; no run result is claimed.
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
  , 0x0000000000000001 -- min subnormal
  , 0x000FFFFFFFFFFFFF -- max subnormal
  , 0x8000000000000001 -- min subnormal, negative
  , 0x800FFFFFFFFFFFFF -- max subnormal, negative
  , 0x0010000000000000 -- min normal
  , 0x8010000000000000 -- min normal, negative
  , 0x7FEFFFFFFFFFFFFF -- max finite
  , 0xFFEFFFFFFFFFFFFF -- max finite, negative
  , 0x7FF0000000000000 -- +inf
  , 0xFFF0000000000000 -- -inf
  , 0x7FF8000000000000 -- quiet NaN
  , 0xFFF8000000000000 -- quiet NaN, negative
  , 0x7FF0000000000001 -- signaling NaN (quiet bit clear)
  , 0xFFF0000000000001 -- signaling NaN, negative
  , 0x3FF0000000000000 -- 1.0
  , 0xBFF0000000000000 -- -1.0
  , 0x4004000000000000 -- 2.5
  , 0x3FE0000000000000 -- 0.5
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
