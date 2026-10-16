{-# LANGUAGE ForeignFunctionInterface #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Float classifier fixture: prints one line per boundary-lattice value.
-- Each line is 8 lowercase hex digits, a space, then 5 digits in fixed
-- order: NaN Infinite Denormalized NegativeZero Finite ('?' if a call
-- returns anything other than 0 or 1). Lattice values are built with
-- 'castWord32ToFloat' from raw bit patterns; the five classifiers are
-- 'Float -> Int' foreign imports. Compiled with the pinned native GHC
-- these imports link against the real pinned-base RTS classifiers
-- ('GHC.Float' 'isFloatNaN', 'isFloatInfinite', 'isFloatDenormalized',
-- 'isFloatNegativeZero', 'isFloatFinite'); on the JVM they lower to the
-- rawbits (J)J RTS ops. RED-UNVERIFIED: source-only slice; the
-- coordinator builds and runs the e2e legs; no run result is claimed.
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
  , 0x00000001 -- min subnormal
  , 0x007FFFFF -- max subnormal
  , 0x80000001 -- min subnormal, negative
  , 0x807FFFFF -- max subnormal, negative
  , 0x00800000 -- min normal
  , 0x80800000 -- min normal, negative
  , 0x7F7FFFFF -- max finite
  , 0xFF7FFFFF -- max finite, negative
  , 0x7F800000 -- +inf
  , 0xFF800000 -- -inf
  , 0x7FC00000 -- quiet NaN
  , 0xFFC00000 -- quiet NaN, negative
  , 0x7FA00000 -- signaling NaN (quiet bit clear)
  , 0xFFA00000 -- signaling NaN, negative
  , 0x3F800000 -- 1.0
  , 0xBF800000 -- -1.0
  , 0x40200000 -- 2.5
  , 0x3F000000 -- 0.5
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
