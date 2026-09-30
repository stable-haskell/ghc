-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | HELLO-STABLENAME fixture source: entry selects by its Int# argument.
-- Argument 0 names the same pair twice and reads toInt-equality plus 100
-- (1 + 100 = 101); any other argument names two same-payload distinct
-- pairs plus 200 (0 + 200 = 200). The NOINLINE wrappers keep both primops
-- visible at -O0 and -O1 (the tests assert they survived in the emitted
-- JSTG). Boxed pairs (imported @(,)@, saturated applications) stand in
-- for lists: a bare @[]@ value reaches the old linker as a @var@ it
-- refuses at -O1 ("missing constructor"), while a locally-defined
-- product type drags dead @$krep@ metadata the compiler refuses loudly;
-- saturated applications of the imported pair constructor link silently
-- at both levels. Natively this computes the same values (checked with
-- the pinned oracle; the StableSelf corpus twin agrees on both
-- polarities); on the JVM the StableTable memoizes per object identity.
-- Regenerate the committed JSTG with:
--   ghc-jvm-frontend --jstg-out <dir> -O<0|1> -no-link StableExec.hs
-- then store the document compact (the Java reader rejects whitespace).
module StableExec (entry) where

import GHC.Exts

{-# NOINLINE mkA #-}
mkA :: Int# -> (Int, Int)
mkA n = (I# n, I# 2#)

{-# NOINLINE mkB #-}
mkB :: Int# -> (Int, Int)
mkB n = (I# n, I# 2#)

{-# NOINLINE snEq #-}
snEq :: (Int, Int) -> (Int, Int) -> Int#
snEq a b =
  case makeStableName# a realWorld# of
    (# _, sna #) ->
      case makeStableName# b realWorld# of
        (# _, snb #) ->
          stableNameToInt# sna ==# stableNameToInt# snb

entry :: Int# -> Int#
entry n = case n of
  0# -> let xs = mkA 1# in snEq xs xs +# 100#
  _ -> snEq (mkA 1#) (mkB 1#) +# 200#
