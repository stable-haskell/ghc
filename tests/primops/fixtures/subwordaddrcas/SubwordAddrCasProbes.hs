-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module SubwordAddrCasProbes
  ( cas8Addr
  , cas8AliasAddr
  , cas8NeighborAddr
  , cas16Addr
  , cas16AliasAddr
  , cas16NeighborAddr
  ) where

import GHC.Exts

-- Frozen builtin-Haskell entry/selector contract for
-- @atomicCasWord8Addr#@/@atomicCasWord16Addr#@, independent of any runtime
-- representation. The SELECT module packs @n = caseIdx *# 2# +# observation@
-- with @caseIdx@ in @0..15@ and @observation@ in @0..1@ (32 selectors).
--
-- Witness encoding (all cases): observation 0 returns the CAS witness, the
-- pre-CAS lane value zero-extended (@Word8#@/@Word16#@ widened to @Int#@).
-- Success holds exactly when the witness equals the expected value, and the
-- store is applied; failure returns the actual old value with no store.
-- Observation 1 is the case-specific second observation named per row below.
-- High-bit input truncation (wide @Int#@ inputs narrowed to 8/16 bits) is a
-- JVM-representation concern pinned RTS-side (@SubwordAddrCasCheck@
-- @inputs-truncate@ rows): the Haskell corpus cannot express wide @Word8#@
-- inputs, so every Haskell expected/update value already fits its width.
--
-- Selector rows (observation 1 in parentheses):
--
-- * 0-3: @cas8Addr@ sub 0-3, byte offsets 0-3 (Entry rows 0-3 reproduced:
--   win, MSB win, loss, win; obs1 = lane contents).
-- * 4: @cas8Addr@ sub 4, byte offset 7 win (legal exact logical 1-byte tail:
--   the lane ends exactly at the span end; obs1 = lane contents).
-- * 5: @cas8Addr@ sub 5, byte offset 7 loss (exact-tail failure witness;
--   obs1 = lane contents, unchanged).
-- * 6-7: @cas8AliasAddr@ sub 0-1, 16-bit lane initialized to @0x1234@ with an
--   8-bit CAS on the low/high-address byte; the expected value is read back
--   (never named across widths, so the source is byte-order free); obs1 =
--   full 16-bit lane after the CAS (mixed-width alias observation).
-- * 8-11: @cas16Addr@ sub 0-3, even tokens 0/2/4/6 (Entry rows 4-7
--   reproduced: win, MSB win, loss, exact-tail win; obs1 = lane contents).
-- * 12: @cas16Addr@ sub 4, token 6 loss (legal exact logical 2-byte tail
--   failure witness; obs1 = lane contents, unchanged).
-- * 13: @cas16AliasAddr@ sub 0, bytes 4-5 initialized with an order-free
--   read-back expected 16-bit CAS; obs1 = overlapping byte 4 after the CAS
--   (mixed-width alias observation, widened value-preservingly).
-- * 14: @cas8NeighborAddr@, sentinel span with an 8-bit CAS at offset 3;
--   obs1 = neighbor byte 2 in the SAME 32-bit cover (neighbor preservation
--   across the cover-word RMW).
-- * 15: @cas16NeighborAddr@, sentinel span with a 16-bit CAS at token 2;
--   obs1 = adjacent 16-bit lane at token 0 (neighbor preservation).
--
-- Alias values are host-order-pinned via the native oracle: the source never
-- names a cross-width byte, but the observed numbers depend on platform byte
-- order, so alias rows compare under same-host differentials only (both
-- targets LE on supported hosts). Neighbor rows are same-width reads and
-- byte-order free.
--
-- Boundary/alignment refusal (NOT in the Haskell corpus; JVM-side,
-- @SubwordAddrCasCheck@ refusals; loud refusal, never UB): odd-token 16-bit
-- lanes, tokens outside @[0, size-lane]@, closed or read-only owners,
-- lifted-cell intersections, and non-NATIVE Addr. Valid in-span cover tails
-- (exact 1/2-byte owners and @size % 4@ remainder tails holding the full
-- narrow lane) are positive acceptance, never malformed-input refusals: they
-- are the exact-span corpus plus the RTS @SubwordAddrCasExactSpanCheck@
-- PENDING-SEAM targets, and @--require-seam@ must fail until the real
-- integrator-owned exact-span envelope/gate works.
--
-- Lifetime discipline: every probe allocates its own pinned byte array inside
-- 'runRW#', derives @Addr#@ from 'mutableByteArrayContents#' plus 'plusAddr#',
-- performs exactly one narrow Addr CAS, observes, and returns a pure @Int#@.
-- The @Addr#@ never escapes 'runRW#', never aliases across probes, is never
-- used concurrently, and never outlives its byte array. ByteArray-Pin/native
-- concurrent interop (ADR 0022 D5) is NOT exercised here and stays
-- UNQUALIFIED, explicitly never UB.

{-# NOINLINE cas8Addr #-}
cas8Addr :: Int# -> Int# -> Int#
cas8Addr sub observation =
  case runRW# (\s0 -> case newPinnedByteArray# 8# s0 of
      (# s1, bytes #) ->
        let base = mutableByteArrayContents# bytes
            off = case sub of
              4# -> 7#
              5# -> 7#
              _# -> sub
            address = plusAddr# base off
            initial = case sub of
              0# -> wordToWord8# 0x12##
              1# -> wordToWord8# 0x80##
              2# -> wordToWord8# 0xFF##
              3# -> wordToWord8# 0xAA##
              4# -> wordToWord8# 0x12##
              _# -> wordToWord8# 0xFF##
            expected = case sub of
              0# -> wordToWord8# 0x12##
              1# -> wordToWord8# 0x80##
              2# -> wordToWord8# 0x00##
              3# -> wordToWord8# 0xAA##
              4# -> wordToWord8# 0x12##
              _# -> wordToWord8# 0x00##
            update = case sub of
              0# -> wordToWord8# 0x34##
              1# -> wordToWord8# 0xFF##
              2# -> wordToWord8# 0x00##
              3# -> wordToWord8# 0x55##
              4# -> wordToWord8# 0x34##
              _# -> wordToWord8# 0x00##
        in case writeWord8OffAddr# base off initial s1 of
          s2 -> case atomicCasWord8Addr# address expected update s2 of
            (# s3, old #) -> case readWord8OffAddr# base off s3 of
              (# s4, current #) -> case observation of
                0# -> (# s4, old #)
                _# -> (# s4, current #)) of
    (# _, result #) -> word2Int# (word8ToWord# result)

{-# NOINLINE cas16Addr #-}
cas16Addr :: Int# -> Int# -> Int#
cas16Addr sub observation =
  case runRW# (\s0 -> case newPinnedByteArray# 8# s0 of
      (# s1, bytes #) ->
        let base = mutableByteArrayContents# bytes
            sub16 = case sub of
              4# -> 3#
              _# -> sub
            address = plusAddr# base (sub16 *# 2#)
            initial = case sub of
              0# -> wordToWord16# 0x1234##
              1# -> wordToWord16# 0x8000##
              2# -> wordToWord16# 0xFFFF##
              3# -> wordToWord16# 0xAAAA##
              _# -> wordToWord16# 0xFFFF##
            expected = case sub of
              0# -> wordToWord16# 0x1234##
              1# -> wordToWord16# 0x8000##
              2# -> wordToWord16# 0x0000##
              3# -> wordToWord16# 0xAAAA##
              _# -> wordToWord16# 0x0000##
            update = case sub of
              0# -> wordToWord16# 0x5678##
              1# -> wordToWord16# 0xFFFF##
              2# -> wordToWord16# 0x0000##
              3# -> wordToWord16# 0x5555##
              _# -> wordToWord16# 0x0000##
        in case writeWord16OffAddr# base sub16 initial s1 of
          s2 -> case atomicCasWord16Addr# address expected update s2 of
            (# s3, old #) -> case readWord16OffAddr# base sub16 s3 of
              (# s4, current #) -> case observation of
                0# -> (# s4, old #)
                _# -> (# s4, current #)) of
    (# _, result #) -> word2Int# (word16ToWord# result)

{-# NOINLINE cas8AliasAddr #-}
cas8AliasAddr :: Int# -> Int# -> Int#
cas8AliasAddr sub observation =
  case runRW# (\s0 -> case newPinnedByteArray# 8# s0 of
      (# s1, bytes #) ->
        let base = mutableByteArrayContents# bytes
            off = case sub of
              0# -> 0#
              _# -> 1#
            address = plusAddr# base off
            update = case sub of
              0# -> wordToWord8# 0x78##
              _# -> wordToWord8# 0xAB##
        in case writeWord16OffAddr# base 0# (wordToWord16# 0x1234##) s1 of
          s2 -> case readWord8OffAddr# base off s2 of
            (# s3, expected #) -> case atomicCasWord8Addr# address expected update s3 of
              (# s4, old #) -> case readWord16OffAddr# base 0# s4 of
                (# s5, current #) -> case observation of
                  0# -> (# s5, wordToWord16# (word8ToWord# old) #)
                  _# -> (# s5, current #)) of
    (# _, result #) -> word2Int# (word16ToWord# result)

{-# NOINLINE cas16AliasAddr #-}
cas16AliasAddr :: Int# -> Int# -> Int#
cas16AliasAddr _sub observation =
  case runRW# (\s0 -> case newPinnedByteArray# 8# s0 of
      (# s1, bytes #) ->
        let base = mutableByteArrayContents# bytes
            address = plusAddr# base 4#
        in case writeWord8OffAddr# base 4# (wordToWord8# 0x11##) s1 of
          s2 -> case writeWord8OffAddr# base 5# (wordToWord8# 0x22##) s2 of
            s3 -> case readWord16OffAddr# base 2# s3 of
              (# s4, expected #) ->
                case atomicCasWord16Addr# address expected (wordToWord16# 0x7788##) s4 of
                  (# s5, old #) -> case readWord8OffAddr# base 4# s5 of
                    (# s6, byte #) -> case observation of
                      0# -> (# s6, old #)
                      _# -> (# s6, wordToWord16# (word8ToWord# byte) #)) of
    (# _, result #) -> word2Int# (word16ToWord# result)

{-# NOINLINE cas8NeighborAddr #-}
cas8NeighborAddr :: Int# -> Int# -> Int#
cas8NeighborAddr _sub observation =
  case runRW# (\s0 -> case newPinnedByteArray# 8# s0 of
      (# s1, bytes #) ->
        let base = mutableByteArrayContents# bytes
            address = plusAddr# base 3#
            sentinel = wordToWord16# 0x5A5A##
        in case writeWord16OffAddr# base 0# sentinel s1 of
          s2 -> case writeWord16OffAddr# base 1# sentinel s2 of
            s3 -> case writeWord16OffAddr# base 2# sentinel s3 of
              s4 -> case writeWord16OffAddr# base 3# sentinel s4 of
                s5 -> case atomicCasWord8Addr# address
                        (wordToWord8# 0x5A##) (wordToWord8# 0xA5##) s5 of
                  (# s6, old #) -> case readWord8OffAddr# base 2# s6 of
                    (# s7, neighbor #) -> case observation of
                      0# -> (# s7, old #)
                      _# -> (# s7, neighbor #)) of
    (# _, result #) -> word2Int# (word8ToWord# result)

{-# NOINLINE cas16NeighborAddr #-}
cas16NeighborAddr :: Int# -> Int# -> Int#
cas16NeighborAddr _sub observation =
  case runRW# (\s0 -> case newPinnedByteArray# 8# s0 of
      (# s1, bytes #) ->
        let base = mutableByteArrayContents# bytes
            address = plusAddr# base 2#
            sentinel = wordToWord16# 0x5A5A##
        in case writeWord16OffAddr# base 0# sentinel s1 of
          s2 -> case writeWord16OffAddr# base 1# sentinel s2 of
            s3 -> case writeWord16OffAddr# base 2# sentinel s3 of
              s4 -> case writeWord16OffAddr# base 3# sentinel s4 of
                s5 -> case atomicCasWord16Addr# address
                        (wordToWord16# 0x5A5A##) (wordToWord16# 0xA5A5##) s5 of
                  (# s6, old #) -> case readWord16OffAddr# base 0# s6 of
                    (# s7, neighbor #) -> case observation of
                      0# -> (# s7, old #)
                      _# -> (# s7, neighbor #)) of
    (# _, result #) -> word2Int# (word16ToWord# result)
