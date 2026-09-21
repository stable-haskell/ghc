-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Unsigned Addr# ord/rem fingerprint: gt(null-1,null)=1, rem(null-8,5)=3 → 13.
-- Signed mutant yields 0 / -3 and cannot match this expected value.
module Main (main) where

import GHC.Exts
import Prelude

main :: IO ()
main = do
  let z = nullAddr#
      neg1 = plusAddr# z (-1#)
      neg8 = plusAddr# z (-8#)
      gt = I# (gtAddr# neg1 z)       -- 1 unsigned; 0 signed
      r = I# (remAddr# neg8 5#)      -- 3 unsigned; -3 signed
  print (gt * 10 + r)
