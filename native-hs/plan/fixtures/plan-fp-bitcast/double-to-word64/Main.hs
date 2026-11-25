-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Original source, no stored oracle. Every raw bit, including NaN payload,
-- sign and signaling bits, must survive. Fresh direct-worker capture is owed.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawCast #-}
rawCast :: Double# -> Word64#
rawCast x = castDoubleToWord64# x

{-# NOINLINE observe #-}
observe :: Word -> String
observe (W# bits) = case rawCast (castWord64ToDouble# (wordToWord64# bits)) of
  result -> show (W# (word64ToWord# result))

main :: IO ()
main = mapM_ (putStrLn . observe)
  [0,0x8000000000000000,1,0x8000000000000001,0x000fffffffffffff,0x800fffffffffffff,
   0x0010000000000000,0x8010000000000000,0x3ff0000000000000,0xbff0000000000000,
   0x7fefffffffffffff,0xffefffffffffffff,0x7ff0000000000000,0xfff0000000000000,
   0x7ff8123456789abc,0xfff8123456789abc,0x7ff0000000000001,0xfff0000000000001]
