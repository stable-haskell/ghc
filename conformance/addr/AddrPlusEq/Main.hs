-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Addr# plus/eq/minus fingerprint: nullAddr#+8 eq and distance → 18.
module Main (main) where

import GHC.Exts
import Prelude

main :: IO ()
main = do
  let a = nullAddr#
      b = plusAddr# a 8#
      c = plusAddr# a 8#
      eq = I# (eqAddr# b c)           -- 1
      dist = I# (minusAddr# b a)     -- 8
  -- eq*10 + dist → 18; rejects plus-ignored (dist≠8) and eq-always-false.
  print (eq * 10 + dist)
