-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | plusAddr# negative/zero offsets: back-distance -8, zero-offset
-- identity, chained net -5. Fingerprint -849. Native-only until the
-- eqAddr#/minusAddr# observers land on the JVM (addr precedent: no
-- jvm_entry yet). Re-cut on post-batch-1 master; values re-verified
-- via tool-written captures (prior tip d54f8482 reference only).
module Main (main) where

import GHC.Exts
import Prelude

main :: IO ()
main = do
  let a = nullAddr#
      b = plusAddr# a (-8#)                  -- back 8
      back = I# (minusAddr# b a)             -- -8
      idem = I# (eqAddr# (plusAddr# a 0#) a) -- 1
      c = plusAddr# b 3#                     -- net -5 from a
      net = I# (minusAddr# c a)              -- -5
  -- back*100 + net*10 + idem -> -849; rejects dropped offsets (back=0),
  -- unsigned coercion (back huge), zero-offset drift (idem=0), and lost
  -- chaining (net<>-5).
  print (back * 100 + net * 10 + idem)
