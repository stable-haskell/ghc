-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | eqAddr# native pin, identical literals: two occurrences of "ab"#
-- compare 0 at -O0 (distinct objects) but 1 at -O1 (GHC merges them).
-- This level-divergence is WHY identical literals are excluded from the
-- JVM equivalence claim: jvm-ghc interns expression literals by content
-- (Admission.exprLiteralKey), so the JVM computes 1 at both levels
-- (EQ-1, target-defined; recorded in profiles/initial-profile.json and
-- pinned by the identical arm of the EqAddrExec pipeline test).
-- Native-only: this case must NEVER gain a plain jvm_entry (at -O0
-- check-jvm would report DIFFERENT and invite an INV-TEST-003 edit);
-- the absence of jvm_entry is guarded by test_eqaddr_exec.py.
module Main (main) where

import GHC.Exts
import Prelude

{-# NOINLINE eqPair #-}
eqPair :: Addr# -> Addr# -> Int#
eqPair a b = eqAddr# a b

main :: IO ()
main = do
  print (I# (eqAddr# "ab"# "ab"#))
  print (I# (eqPair "ab"# "ab"#))
