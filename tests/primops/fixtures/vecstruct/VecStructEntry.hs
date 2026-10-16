-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Actual-Haskell consumer dispatch for the SIMD struct slice (Goal 0024
-- SIMD-S1 STRUCT lane, Lane B).
--
-- 'entry' maps one 'Int#' selector to one 'Int#' checksum: @sel = input * 31
-- + k@ with @input@ in 0-7 and @k@ the observer index (0-29 in the pinned
-- oracle row order shared by @VecStructNativeMain@ and @VecStructModelMain@,
-- 30 for the combined 'VecStructSlice.entry'). The reg_suite @haskell-diff@
-- legs build @VecStructEntry.entry@ through febuild at -O0/-O1 and run one
-- arm per oracle row on a JVM Fiber (@VecStructEmitCheck --haskell@), so
-- every one of the 150 primop sites executes through the real compiled path
-- (including the 64-wide inline64 shapes, consumed here to small results)
-- and must agree byte-exactly with the scalar-model oracle.
--
-- Each observer is NOINLINE of its runtime input and the dispatch itself is
-- NOINLINE, so STG cannot fold arms to literals at either opt level; the
-- coordinator heavy runs additionally check O0/O1 emitted JSTG for primop
-- survival. Selectors outside 0-247 (never sent by the @--haskell@
-- consumer, which verifies each oracle row) fall through to the @987654321#@
-- default probe. Execution is coordinator-owned (heavy legs); this source is
-- parked unexecuted in the authoring lane.
module VecStructEntry (entry) where

import GHC.Exts
import VecStructSlice hiding (entry)
import qualified VecStructSlice

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry sel = run (quotInt# sel 31#) (remInt# sel 31#)
  where
    run :: Int# -> Int# -> Int#
    run input k = case k of
      0#  -> obsInt8X16 input
      1#  -> obsInt16X8 input
      2#  -> obsInt32X4 input
      3#  -> obsInt64X2 input
      4#  -> obsInt8X32 input
      5#  -> obsInt16X16 input
      6#  -> obsInt32X8 input
      7#  -> obsInt64X4 input
      8#  -> obsInt8X64 input
      9#  -> obsInt16X32 input
      10# -> obsInt32X16 input
      11# -> obsInt64X8 input
      12# -> obsWord8X16 input
      13# -> obsWord16X8 input
      14# -> obsWord32X4 input
      15# -> obsWord64X2 input
      16# -> obsWord8X32 input
      17# -> obsWord16X16 input
      18# -> obsWord32X8 input
      19# -> obsWord64X4 input
      20# -> obsWord8X64 input
      21# -> obsWord16X32 input
      22# -> obsWord32X16 input
      23# -> obsWord64X8 input
      24# -> obsFloatX4 input
      25# -> obsDoubleX2 input
      26# -> obsFloatX8 input
      27# -> obsDoubleX4 input
      28# -> obsFloatX16 input
      29# -> obsDoubleX8 input
      30# -> VecStructSlice.entry input
      _   -> 987654321#
