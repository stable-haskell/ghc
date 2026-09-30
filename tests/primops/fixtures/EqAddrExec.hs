-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | HELLO-EQADDR-RECUT fixture source: entry selects by its Int# argument.
-- Argument 0 reads self-equality of "ab"# plus 100 (1 + 100 = 101);
-- argument 9 reads identical-literal equality "ab"# vs "ab"# plus 300
-- (EQ-1: 1 + 300 = 301 on the JVM at both levels, since expression
-- literals are interned by content; natively 0 + 300 = 300 at -O0 and
-- 1 + 300 = 301 at -O1 — target-defined, recorded in
-- profiles/initial-profile.json); any other argument reads
-- distinct-bytes "ab"# vs "cd"# plus 200 (0 + 200 = 200). The NOINLINE
-- wrappers keep eqAddr# visible at -O0 and -O1 (the primop is NoEffect
-- but its address operands are link-time values GHC cannot fold; the
-- tests assert the primop survived in the emitted JSTG). Natively the
-- 0/7 arms compute the same values (EqAddrStatic corpus twins); on the
-- JVM the static profile computes (owner identity plus token).
-- Regenerate the committed JSTG with:
--   ghc-jvm-frontend --jstg-out <dir> -O<0|1> -no-link EqAddrExec.hs
-- then store the document compact (the Java reader rejects whitespace).
module EqAddrExec (entry) where

import GHC.Exts

{-# NOINLINE eqSelf #-}
eqSelf :: Addr# -> Int#
eqSelf a = eqAddr# a a

{-# NOINLINE eqPair #-}
eqPair :: Addr# -> Addr# -> Int#
eqPair a b = eqAddr# a b

entry :: Int# -> Int#
entry n = case n of
  0# -> eqSelf "ab"# +# 100#
  9# -> eqPair "ab"# "ab"# +# 300#
  _ -> eqPair "ab"# "cd"# +# 200#
