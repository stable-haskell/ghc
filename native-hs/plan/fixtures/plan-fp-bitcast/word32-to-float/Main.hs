-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Original source, no stored oracle. Every raw bit, including NaN payload,
-- sign and signaling bits, must survive. Fresh direct-worker capture is owed.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawCast #-}
rawCast :: Word32# -> Float#
rawCast x = castWord32ToFloat# x

{-# NOINLINE observe #-}
observe :: Word -> String
observe (W# bits) = case rawCast (wordToWord32# bits) of
  result -> show (W# (word32ToWord# (castFloatToWord32# result)))

main :: IO ()
main = mapM_ (putStrLn . observe)
  [0,0x80000000,1,0x80000001,0x007fffff,0x807fffff,0x00800000,0x80800000,
   0x3f800000,0xbf800000,0x7f7fffff,0xff7fffff,0x7f800000,0xff800000,
   0x7fc12345,0xffc12345,0x7f800001,0xff800001]
