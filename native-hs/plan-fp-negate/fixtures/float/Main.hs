-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Original source: fresh pinned capture must prove the direct unary worker.
-- Exact bits for non-NaNs; NaNs are classified without a payload/sign claim.
-- No stored stdout or synthetic JSTG stands in for an independent native run.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawNegate #-}
rawNegate :: Float# -> Float#
rawNegate x = negateFloat# x

{-# NOINLINE observe #-}
observe :: Word -> String
observe (W# bits) = case rawNegate (castWord32ToFloat# (wordToWord32# bits)) of
  result -> if isTrue# (neFloat# result result)
    then "NaN"
    else show (W# (word32ToWord# (castFloatToWord32# result)))

main :: IO ()
main = mapM_ (putStrLn . observe)
  [0,0x80000000,1,0x80000001,0x007fffff,0x807fffff,0x00800000,0x80800000,
   0x3f800000,0xbf800000,0x7f7fffff,0xff7fffff,0x7f800000,0xff800000,
   0x7fc12345,0xffc12345,0x7f800001,0xff800001]
