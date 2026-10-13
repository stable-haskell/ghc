-- SPDX-License-Identifier: Apache-2.0
-- IntWraparound: signed Int add/sub/mul overflow wraparound.
--
-- Standalone: base only, `main :: IO ()`, deterministic stdout.
-- Each line shows the wrapping Int result plus the exact Integer reference.
-- No execution performed; predictions below are UNVERIFIED.
--
-- Predicted stdout (UNVERIFIED, assumes 64-bit two's complement wrap):
--   ADD_HI_1 int=-9223372036854775808 integer=9223372036854775808
--   SUB_LO_1 int=9223372036854775807 integer=-9223372036854775809
--   ADD_HI_HI int=-2 integer=18446744073709551614
--   ADD_LO_LO int=0 integer=-18446744073709551616
--   SUB_LO_HI int=1 integer=-18446744073709551615
--   MUL_HI_2 int=-2 integer=18446744073709551614
--   MUL_LO_2 int=0 integer=-18446744073709551616
--   MUL_HI_HI int=1 integer=85070591730234615847396907784232501249
--   MUL_LO_LO int=0 integer=85070591730234615865843651857942052864
--   MUL_LO_NEG1 int=-9223372036854775808 integer=9223372036854775808
--
-- Boundary notes:
-- * Covers +1/-1 overflow, double-extrema add, mixed sub, and mul overflow.
-- * MUL_LO_NEG1 is negate-minBound via (*) and must agree with IntExtrema NEG_MIN.
-- Open questions: none for +/-/* wrap shape; width assumption only (see README.md).

module Main (main) where

main :: IO ()
main = do
  let lo = minBound :: Int
      hi = maxBound :: Int
      loI = toInteger lo
      hiI = toInteger hi
      row :: String -> Int -> Integer -> IO ()
      row tag i exact =
        putStrLn (tag ++ " int=" ++ show i ++ " integer=" ++ show exact)
  row "ADD_HI_1" (hi + 1) (hiI + 1)
  row "SUB_LO_1" (lo - 1) (loI - 1)
  row "ADD_HI_HI" (hi + hi) (hiI + hiI)
  row "ADD_LO_LO" (lo + lo) (loI + loI)
  row "SUB_LO_HI" (lo - hi) (loI - hiI)
  row "MUL_HI_2" (hi * 2) (hiI * 2)
  row "MUL_LO_2" (lo * 2) (loI * 2)
  row "MUL_HI_HI" (hi * hi) (hiI * hiI)
  row "MUL_LO_LO" (lo * lo) (loI * loI)
  row "MUL_LO_NEG1" (lo * (-1)) (loI * (-1))
