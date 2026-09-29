-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | HELLO-NODUPLICATE fixture source: entry threads the real-world state
-- token through noDuplicate# (the base `noDuplicate = IO $ \s -> case
-- noDuplicate# s of ...` call shape), then computes from its Int# argument.
-- The NOINLINE barrier keeps the primop call strict and visible at -O0 and
-- -O1 (the case scrutinises the state result); the primop carries a
-- ReadWriteEffect so GHC cannot drop the call. Executing entry on the JVM
-- runs the no-op lowering (the native n_caps == 1 fast path) and prints
-- n *# 2# +# 1#. Regenerate the committed JSTG with:
--   ghc-jvm-frontend --jstg-out <dir> -O<0|1> -no-link NoDupExec.hs
-- then store the document compact (the Java reader rejects whitespace).
module NoDupExec (entry) where

import GHC.Exts

{-# NOINLINE barrier #-}
barrier :: State# RealWorld -> Int# -> Int#
barrier s n = case noDuplicate# s of _ -> n

entry :: Int# -> Int#
entry n = barrier realWorld# n *# 2# +# 1#
