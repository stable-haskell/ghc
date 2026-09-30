-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | eqAddr# native pin, null-adjacent: nullAddr# against itself (1) and
-- against a static literal (0). Native-only (no jvm_entry). On the JVM
-- side these shapes are NOT compiled today: the nullAddr# literal is
-- refused at admission (EQ-2 is its own WP), so the null/literal pair
-- never reaches Addr.eq from generated code; the direct-call RTS
-- behaviour (null/null 1 by pure token equality; null/literal refused
-- cross-profile, target-defined) is pinned by the eqaddr-* MemCheck
-- cases instead.
module Main (main) where

import GHC.Exts
import Prelude

{-# NOINLINE eqPair #-}
eqPair :: Addr# -> Addr# -> Int#
eqPair a b = eqAddr# a b

main :: IO ()
main = do
  print (I# (eqAddr# nullAddr# nullAddr#))
  print (I# (eqPair nullAddr# "ab"#))
