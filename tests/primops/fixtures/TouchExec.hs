-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | PRIMOP-FAM-TOUCH fixture source: entry threads the real-world state
-- token through touch# (the base `touch = IO $ \s -> case touch# x s of ...`
-- call shape), keeping the boxed payload alive across the token, then
-- computes from its Int# argument. The NOINLINE barrier keeps the primop
-- call strict and visible at -O0 and -O1 (the case scrutinises the state
-- result); the primop carries a ReadWriteEffect so GHC cannot drop the
-- call. Executing entry on the JVM runs the keep-alive call edge
-- lowering and prints n *# 2# +# 1#. Regenerate the committed JSTG with:
--   ghc-jvm-frontend --jstg-out <dir> -O<0|1> -no-link TouchExec.hs
-- then store the document compact (the Java reader rejects whitespace).
module TouchExec (entry) where

import GHC.Exts

{-# NOINLINE barrier #-}
barrier :: State# RealWorld -> Int# -> Int#
barrier s n = let x = I# n in case touch# x s of _ -> n

entry :: Int# -> Int#
entry n = barrier realWorld# n *# 2# +# 1#
