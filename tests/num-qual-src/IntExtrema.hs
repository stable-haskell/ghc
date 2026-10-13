-- SPDX-License-Identifier: Apache-2.0
-- IntExtrema: signed Int extrema, width, and negation boundary.
--
-- Standalone: base only, `main :: IO ()`, deterministic `TAG=value` stdout.
-- No execution performed; predictions below are UNVERIFIED.
--
-- Predicted stdout (UNVERIFIED, assumes 64-bit Int):
--   INT_BITS=64
--   INT_MIN=-9223372036854775808
--   INT_MAX=9223372036854775807
--   INT_MIN_AS_INTEGER=-9223372036854775808
--   INT_MAX_AS_INTEGER=9223372036854775807
--   NEG_MIN=-9223372036854775808
--   NEG_MAX=-9223372036854775807
--   ABS_MIN=-9223372036854775808
--   SIGNUM_MIN=-1
--
-- Boundary notes:
-- * NEG_MIN wraps: -minBound is unrepresentable; two's complement wraps to minBound.
-- * ABS_MIN wraps likewise; SIGNUM_MIN anchors sign.
-- Open questions: 32-bit vs 64-bit width; see README.md.

module Main (main) where

import Data.Bits (finiteBitSize)

main :: IO ()
main = do
  let lo = minBound :: Int
      hi = maxBound :: Int
  putStrLn ("INT_BITS=" ++ show (finiteBitSize (0 :: Int)))
  putStrLn ("INT_MIN=" ++ show lo)
  putStrLn ("INT_MAX=" ++ show hi)
  putStrLn ("INT_MIN_AS_INTEGER=" ++ show (toInteger lo))
  putStrLn ("INT_MAX_AS_INTEGER=" ++ show (toInteger hi))
  putStrLn ("NEG_MIN=" ++ show (negate lo))
  putStrLn ("NEG_MAX=" ++ show (negate hi))
  putStrLn ("ABS_MIN=" ++ show (abs lo))
  putStrLn ("SIGNUM_MIN=" ++ show (signum lo))
