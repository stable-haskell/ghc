-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY pap fixture entry (HVA-3): call the PAP-valued CAF getP
-- twice through the NOINLINE addP barrier (one static site, two dynamic
-- calls, both non-tail, so the second call sees the evaluated CAF), plus
-- one non-tail call of getQ. entry n = 43 + 43 + 41 + n = 130 at n = 3.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module PEntry (entry) where
import GHC.Exts
import PLib (getP, getQ)
addP :: Int# -> Int#
addP acc = case getP realWorld# of p -> acc +# p
{-# NOINLINE addP #-}
entry :: Int# -> Int#
entry n = case getQ realWorld# of q -> addP (addP (q +# n))
