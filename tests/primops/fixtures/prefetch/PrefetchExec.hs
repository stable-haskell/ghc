-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | PREFETCH fixture source: entry threads the real-world state token
-- through all 16 prefetch primops (ByteArray/MutableByteArray/Addr/Value
-- x locality 0..3), then returns its Int# argument. The NOINLINE barrier
-- keeps the primop calls strict and visible at -O0 and -O1 (each case
-- scrutinises the state result); the primops carry ReadWriteEffect so GHC
-- keeps the calls ordered. Each call is a pure cache hint erased at
-- lowering (PPC parity: prefetch*N is a no-op there), so executing entry
-- on the JVM runs 16 empty lowerings and returns the offset unchanged.
-- Regenerate the committed JSTG with:
--   ghc-jvm-frontend --jstg-out <dir> -O<0|1> -no-link PrefetchExec.hs
-- then store the document compact (the Java reader rejects whitespace).
module PrefetchExec (entry) where

import GHC.Exts

{-# NOINLINE barrier #-}
barrier :: ByteArray# -> MutableByteArray# RealWorld -> Addr# -> Int -> Int# -> State# RealWorld -> Int#
barrier barr marr addr val off s00 =
  case prefetchByteArray0# barr off s00 of s01 ->
  case prefetchByteArray1# barr off s01 of s02 ->
  case prefetchByteArray2# barr off s02 of s03 ->
  case prefetchByteArray3# barr off s03 of s04 ->
  case prefetchMutableByteArray0# marr off s04 of s05 ->
  case prefetchMutableByteArray1# marr off s05 of s06 ->
  case prefetchMutableByteArray2# marr off s06 of s07 ->
  case prefetchMutableByteArray3# marr off s07 of s08 ->
  case prefetchAddr0# addr off s08 of s09 ->
  case prefetchAddr1# addr off s09 of s10 ->
  case prefetchAddr2# addr off s10 of s11 ->
  case prefetchAddr3# addr off s11 of s12 ->
  case prefetchValue0# val s12 of s13 ->
  case prefetchValue1# val s13 of s14 ->
  case prefetchValue2# val s14 of s15 ->
  case prefetchValue3# val s15 of _ -> off

entry :: ByteArray# -> MutableByteArray# RealWorld -> Addr# -> Int -> Int# -> Int#
entry barr marr addr val off = barrier barr marr addr val off realWorld#
