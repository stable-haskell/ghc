-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Original source: fresh pinned capture must prove the direct unary worker.
-- Exact magnitude bits for non-NaNs; NaNs are observed only by class.
-- This does not qualify fabs/bitcast raw NaN compositions. No stored oracle.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawAbs #-}
rawAbs :: Double# -> Double#
rawAbs x = fabsDouble# x

{-# NOINLINE observe #-}
observe :: Word -> String
observe (W# bits) = case rawAbs (castWord64ToDouble# (wordToWord64# bits)) of
  result -> if isTrue# (result /=## result)
    then "NaN"
    else show (W# (word64ToWord# (castDoubleToWord64# result)))

main :: IO ()
main = mapM_ (putStrLn . observe)
  [0,0x8000000000000000,1,0x8000000000000001,0x000fffffffffffff,0x800fffffffffffff,
   0x0010000000000000,0x8010000000000000,0x3ff0000000000000,0xbff0000000000000,
   0x7fefffffffffffff,0xffefffffffffffff,0x7ff0000000000000,0xfff0000000000000,
   0x7ff8123456789abc,0xfff8123456789abc,0x7ff0000000000001,0xfff0000000000001]
