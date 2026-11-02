-- SPDX-License-Identifier: Apache-2.0
-- Boot-closure qualification: Numeric.Natural, UnboxedSums, and
-- Prelude.round / properFraction / floor / ceiling / truncate over
-- Double and Float (the round legs run through rintDouble / rintFloat).
-- Standalone Main --io program (module Main); compile this file alone.
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}
module Main (main) where

import GHC.Float (castFloatToWord32)
import Numeric.Natural (Natural)

foreign import ccall unsafe "rintFloat" c_rintFloat :: Float -> Float
foreign import ccall unsafe "__int_encodeFloat" c_intEncodeFloat :: Int -> Int -> Float

valsD :: [Double]
valsD = [-2.5, -1.5, -0.5, -0.2, 0.0, 0.2, 0.5, 1.5, 2.5, 1e15 + 0.5]

valsF :: [Float]
valsF = [-2.5, -1.5, -0.5, -0.2, 0.0, 0.2, 0.5, 1.5, 2.5, 1e15 + 0.5]

asInt :: (# Int | String #) -> Int
asInt (# i | #) = i
asInt (# | _ #) = -1

asStr :: (# Int | String #) -> String
asStr (# _ | #) = "is-int"
asStr (# | s #) = s

unboxPair :: (# (# Int, Int #) | String #) -> Int
unboxPair (# (# a, b #) | #) = a + b
unboxPair (# | _ #) = -1

main :: IO ()
main = do
  putStrLn ("NAT-SUB sub=" ++ show ((100 :: Natural) - 37))
  putStrLn ("NAT-SUB big=" ++ show ((2 ^ (130 :: Int) :: Natural) - (2 ^ (65 :: Int) + 1)))
  putStrLn ("NAT-QUOTREM qr=" ++ show (quotRem (100 :: Natural) 7))
  putStrLn ("NAT-GCD gcd=" ++ show (gcd (48 :: Natural) 18))
  putStrLn ("NAT-SHOW pow=" ++ show (2 ^ (200 :: Int) :: Natural))
  putStrLn ("SUM-INT int=" ++ show (asInt (# 42 | #)))
  putStrLn ("SUM-INT str=" ++ show (asInt (# | "nope" #)))
  putStrLn ("SUM-STR int=" ++ asStr (# 7 | #))
  putStrLn ("SUM-STR str=" ++ asStr (# | "ok" #))
  putStrLn ("SUM-NEST pair=" ++ show (unboxPair (# (# 3, 4 #) | #)))
  putStrLn ("SUM-NEST str=" ++ show (unboxPair (# | "s" #)))
  putStrLn ("RF-ROUND-DI " ++ show (map (\x -> round x :: Int) valsD))
  putStrLn ("RF-ROUND-DG " ++ show (map (\x -> round x :: Integer) valsD))
  putStrLn ("RF-ROUND-FI " ++ show (map (\x -> round x :: Int) valsF))
  putStrLn ("RF-ROUND-FG " ++ show (map (\x -> round x :: Integer) valsF))
  putStrLn ("RF-PROPER-D " ++ show (map (\x -> properFraction x :: (Int, Double)) valsD))
  putStrLn ("RF-PROPER-F " ++ show (map (\x -> properFraction x :: (Int, Float)) valsF))
  putStrLn ("RF-FLOOR-D " ++ show (map (\x -> floor x :: Int) valsD))
  putStrLn ("RF-CEIL-D " ++ show (map (\x -> ceiling x :: Int) valsD))
  putStrLn ("RF-TRUNC-D " ++ show (map (\x -> truncate x :: Int) valsD))
  putStrLn ("RF-FLOOR-F " ++ show (map (\x -> floor x :: Int) valsF))
  putStrLn ("RF-CEIL-F " ++ show (map (\x -> ceiling x :: Int) valsF))
  putStrLn ("RF-TRUNC-F " ++ show (map (\x -> truncate x :: Int) valsF))
  putStrLn ("RF-CASTW32=" ++ show (castFloatToWord32 (c_rintFloat (-1.3))))
  putStrLn ("RF-ENCF-NEG=" ++ show (castFloatToWord32 (c_intEncodeFloat (-1) 0)))
