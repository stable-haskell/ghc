-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | eqAddr# native pin: self-equality over a static literal (1) and
-- distinct-bytes literals (0). The NOINLINE wrappers keep the primop
-- applications visible at -O0 and -O1; GHC cannot fold eqAddr# on
-- addresses it only learns at link time. Native-only: Addr# results
-- are not observable through check-jvm (no jvm_entry); the JVM side is
-- pinned by the EqAddrExec pipeline tests (same values) plus the
-- eqaddr-* MemCheck cases.
module Main (main) where

import GHC.Exts
import Prelude

{-# NOINLINE eqSelf #-}
eqSelf :: Addr# -> Int#
eqSelf a = eqAddr# a a

{-# NOINLINE eqPair #-}
eqPair :: Addr# -> Addr# -> Int#
eqPair a b = eqAddr# a b

main :: IO ()
main = do
  print (I# (eqSelf "ab"#))
  print (I# (eqPair "ab"# "cd"#))
