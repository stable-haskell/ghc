-- SPDX-License-Identifier: Apache-2.0
-- IntDivision: signed Int division edge cases, total (zero-division guarded).
--
-- Standalone: base only, `main :: IO ()`, deterministic `TAG=value` stdout.
-- Division by zero is guarded and prints a marker; unguarded quot/rem/div/mod
-- by zero would throw DivideByZero. No execution performed; UNVERIFIED.
--
-- Predicted stdout (UNVERIFIED, assumes 64-bit wrap for minBound/(-1)):
--   QUOT_MIN_NEG1=-9223372036854775808
--   REM_MIN_NEG1=0
--   QUOTREM_MIN_NEG1=(-9223372036854775808,0)
--   DIV_MIN_NEG1=-9223372036854775808
--   MOD_MIN_NEG1=0
--   DIVMOD_MIN_NEG1=(-9223372036854775808,0)
--   QUOT_MAX_NEG1=-9223372036854775807
--   REM_MAX_NEG1=0
--   QUOT_7_NEG3=-2
--   REM_7_NEG3=1
--   DIV_7_NEG3=-3
--   MOD_7_NEG3=-2
--   QUOT_1_0=guarded:DivideByZero
--   REM_1_0=guarded:DivideByZero
--   DIV_1_0=guarded:DivideByZero
--   MOD_1_0=guarded:DivideByZero
--
-- Boundary notes:
-- * minBound/(-1) overflows (result 2^63 unrepresentable); predicted wrap to minBound.
-- * 7/(-3) anchors trunc-vs-floor sign rules; zero cases stay total via guards.
-- Open questions: wrap vs exception for minBound quot/div by -1; see README.md.

module Main (main) where

quotG :: Int -> Int -> String
quotG _ 0 = "guarded:DivideByZero"
quotG a b = show (a `quot` b)

remG :: Int -> Int -> String
remG _ 0 = "guarded:DivideByZero"
remG a b = show (a `rem` b)

divG :: Int -> Int -> String
divG _ 0 = "guarded:DivideByZero"
divG a b = show (a `div` b)

modG :: Int -> Int -> String
modG _ 0 = "guarded:DivideByZero"
modG a b = show (a `mod` b)

main :: IO ()
main = do
  let lo = minBound :: Int
      hi = maxBound :: Int
  putStrLn ("QUOT_MIN_NEG1=" ++ show (lo `quot` (-1)))
  putStrLn ("REM_MIN_NEG1=" ++ show (lo `rem` (-1)))
  putStrLn ("QUOTREM_MIN_NEG1=" ++ show (lo `quotRem` (-1)))
  putStrLn ("DIV_MIN_NEG1=" ++ show (lo `div` (-1)))
  putStrLn ("MOD_MIN_NEG1=" ++ show (lo `mod` (-1)))
  putStrLn ("DIVMOD_MIN_NEG1=" ++ show (lo `divMod` (-1)))
  putStrLn ("QUOT_MAX_NEG1=" ++ show (hi `quot` (-1)))
  putStrLn ("REM_MAX_NEG1=" ++ show (hi `rem` (-1)))
  putStrLn ("QUOT_7_NEG3=" ++ show ((7 :: Int) `quot` (-3)))
  putStrLn ("REM_7_NEG3=" ++ show ((7 :: Int) `rem` (-3)))
  putStrLn ("DIV_7_NEG3=" ++ show ((7 :: Int) `div` (-3)))
  putStrLn ("MOD_7_NEG3=" ++ show ((7 :: Int) `mod` (-3)))
  putStrLn ("QUOT_1_0=" ++ quotG 1 0)
  putStrLn ("REM_1_0=" ++ remG 1 0)
  putStrLn ("DIV_1_0=" ++ divG 1 0)
  putStrLn ("MOD_1_0=" ++ modG 1 0)
