-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | plusAddr# chaining/associativity: (a+7)+1000000 == a+(7+1000000),
-- distance 1000007. Fingerprint 3000007. Native-only until the
-- eqAddr#/minusAddr# observers land on the JVM (addr precedent: no
-- jvm_entry yet). Re-cut on post-batch-1 master; values re-verified
-- via tool-written captures (prior tip d54f8482 reference only).
module Main (main) where

import GHC.Exts
import Prelude

main :: IO ()
main = do
  let a = nullAddr#
      n = 1000000#                          -- big offset
      l = plusAddr# (plusAddr# a 7#) n      -- chained
      r = plusAddr# a (7# +# n)              -- folded
      assoc = I# (eqAddr# l r)               -- 1
      dist = I# (minusAddr# l a)             -- 1000007
  -- assoc*2000000 + dist -> 3000007; rejects plus-ignored
  -- (dist<>1000007), eq-always-false (assoc=0), and non-associative
  -- lowering (assoc=0 with dist right).
  print (assoc * 2000000 + dist)
