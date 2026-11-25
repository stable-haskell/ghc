-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original two-return-worker source. Capture/EXACT-two eligibility is BET.
-- Sixteen rows call BOTH workers:32 full signed64 arithmetic observations.
-- Asymmetry, signs and overflow are observed without masks/normalization.
-- Fresh native/JAR qualification remains owed; no stored stdout oracle.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawAdd #-}
rawAdd :: Int# -> Int# -> Int#
rawAdd x y = x +# y

{-# NOINLINE rawSub #-}
rawSub :: Int# -> Int# -> Int#
rawSub x y = x -# y

{-# NOINLINE observe #-}
observe :: (Int,Int) -> String
observe (I# x,I# y) = show (I# (rawAdd x y)) ++ ":" ++ show (I# (rawSub x y))

main :: IO ()
main = mapM_ (putStrLn . observe)
  [(0,0),
   (1,2),
   (2,1),
   (-1,1),
   (1,-1),
   (-7,-11),
   (7,-11),
   (-7,11),
   (9223372036854775807,1),
   (-9223372036854775808,1),
   (9223372036854775807,-1),
   (-9223372036854775808,-1),
   (9223372036854775807,-9223372036854775808),
   (-9223372036854775808,9223372036854775807),
   (0,-9223372036854775808),
   (-9223372036854775808,-9223372036854775808)]
