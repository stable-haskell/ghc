-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | WRITEWORD8 fixture source: entry writes the low byte of its Int#
-- argument at offset 0 of the static literal "abcd"# through
-- writeWord8OffAddr# (the Storable/poke call shape: Addr# + Int#
-- offset + Word8# value + state token), then returns its Int#
-- argument. The NOINLINE poke keeps the primop call strict and visible
-- at -O0 and -O1; the primop carries a write effect so GHC cannot drop
-- the call. Natively this stores the low byte then computes n; on the
-- JVM the static profile refuses loudly (target-defined: the OffAddr
-- write family writes live memory). Regenerate the committed JSTG with:
--   ghc-jvm-frontend --jstg-out <dir> -O<0|1> -no-link WriteWord8Exec.hs
-- then store the document compact (the Java reader rejects whitespace).
module WriteWord8Exec (entry) where

import GHC.Exts

{-# NOINLINE poke0 #-}
poke0 :: Int# -> Int#
poke0 n = case writeWord8OffAddr# "abcd"# 0# (wordToWord8# (int2Word# n)) realWorld# of
  _ -> n

entry :: Int# -> Int#
entry n = poke0 n
