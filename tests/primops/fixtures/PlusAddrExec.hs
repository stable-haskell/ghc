-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | HELLO-PLUSADDR-RECUT admission fixture source: entry forces plusAddr#
-- on a static Addr#. The NOINLINE bump keeps the primop call strict and
-- visible at -O0 and -O1 (the unboxed-tuple case scrutinises the call
-- result). Admission only; execution is proven via the plusaddr-write
-- native-vs-JVM byte differential. Regenerate the committed JSTG with:
--   ghc-jvm-frontend --jstg-out <dir> -O<0|1> -no-link PlusAddrExec.hs
-- then store the document compact (the Java reader rejects whitespace).
module PlusAddrExec (entry) where

import GHC.Exts

{-# NOINLINE bump #-}
bump :: Addr# -> Int# -> Addr#
bump a k = plusAddr# a k

entry :: Int# -> Int#
entry n = case (# bump "abcdef"# n, n #) of (# _, m #) -> m
