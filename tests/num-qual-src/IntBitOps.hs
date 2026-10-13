-- SPDX-License-Identifier: Apache-2.0
-- IntBitOps: and/or/xor/complement/shift/testBit on signed Int extrema.
--
-- Standalone: base only, `main :: IO ()`, deterministic `TAG=value` stdout.
-- Shifts use DEFINED amounts only: shiftL/shiftR in [0,63], shift in [-63,63].
-- Out-of-range shifts (e.g. by 64, negative shiftL) are intentionally absent:
-- Data.Bits documents them as undefined; see README.md open questions.
-- No execution performed; predictions below are UNVERIFIED.
--
-- Predicted stdout (UNVERIFIED, assumes 64-bit, arithmetic shiftR):
--   INT_BITS=64
--   AND_LO_HI=0
--   OR_LO_HI=-1
--   XOR_LO_HI=-1
--   AND_HI_NEG1=9223372036854775807
--   OR_LO_0=-9223372036854775808
--   COMP_0=-1
--   COMP_NEG1=0
--   COMP_LO=9223372036854775807
--   COMP_HI=-9223372036854775808
--   SHL_1_0=1
--   SHL_1_62=4611686018427387904
--   SHL_1_63=-9223372036854775808
--   SHR_NEG1_63=-1
--   SHR_LO_63=-1
--   SHR_HI_62=1
--   SHIFT_8_NEG2=2
--   SHIFT_NEG8_NEG2=-2
--   SHIFT_1_63=-9223372036854775808
--   SHIFT_1_NEG1=0
--   TESTBIT_LO_63=True
--   TESTBIT_HI_63=False
--   TESTBIT_NEG1_0=True
--   TESTBIT_0_0=False
--
-- Boundary notes:
-- * AND/OR/XOR pairs extrema against each other, -1, and 0.
-- * Shifts hit 0/62/63 edges and negative `shift` (defined opposite direction).
-- Open questions: undefined-shift behavior, shiftR arithmetic guarantee; see README.md.

module Main (main) where

import Data.Bits
  ( complement,
    finiteBitSize,
    shift,
    shiftL,
    shiftR,
    testBit,
    xor,
    (.&.),
    (.|.),
  )

main :: IO ()
main = do
  let lo = minBound :: Int
      hi = maxBound :: Int
  putStrLn ("INT_BITS=" ++ show (finiteBitSize (0 :: Int)))
  putStrLn ("AND_LO_HI=" ++ show (lo .&. hi))
  putStrLn ("OR_LO_HI=" ++ show (lo .|. hi))
  putStrLn ("XOR_LO_HI=" ++ show (xor lo hi))
  putStrLn ("AND_HI_NEG1=" ++ show (hi .&. (-1)))
  putStrLn ("OR_LO_0=" ++ show (lo .|. 0))
  putStrLn ("COMP_0=" ++ show (complement (0 :: Int)))
  putStrLn ("COMP_NEG1=" ++ show (complement (-1 :: Int)))
  putStrLn ("COMP_LO=" ++ show (complement lo))
  putStrLn ("COMP_HI=" ++ show (complement hi))
  putStrLn ("SHL_1_0=" ++ show (shiftL (1 :: Int) 0))
  putStrLn ("SHL_1_62=" ++ show (shiftL (1 :: Int) 62))
  putStrLn ("SHL_1_63=" ++ show (shiftL (1 :: Int) 63))
  putStrLn ("SHR_NEG1_63=" ++ show (shiftR (-1 :: Int) 63))
  putStrLn ("SHR_LO_63=" ++ show (shiftR lo 63))
  putStrLn ("SHR_HI_62=" ++ show (shiftR hi 62))
  putStrLn ("SHIFT_8_NEG2=" ++ show (shift (8 :: Int) (-2)))
  putStrLn ("SHIFT_NEG8_NEG2=" ++ show (shift (-8 :: Int) (-2)))
  putStrLn ("SHIFT_1_63=" ++ show (shift (1 :: Int) 63))
  putStrLn ("SHIFT_1_NEG1=" ++ show (shift (1 :: Int) (-1)))
  putStrLn ("TESTBIT_LO_63=" ++ show (testBit lo 63))
  putStrLn ("TESTBIT_HI_63=" ++ show (testBit hi 63))
  putStrLn ("TESTBIT_NEG1_0=" ++ show (testBit (-1 :: Int) 0))
  putStrLn ("TESTBIT_0_0=" ++ show (testBit (0 :: Int) 0))
