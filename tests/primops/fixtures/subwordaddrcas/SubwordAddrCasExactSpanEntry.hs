-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module SubwordAddrCasExactSpanEntry (exactSpanEntry) where

import GHC.Exts

-- Exact-span narrow Addr CAS corpus (W5SUBWORDFIX correction).
--
-- Correction context: byte offset 7 inside an 8-byte pinned buffer is a
-- 1-byte REMAINDER of a larger span, not an exact 1-byte native owner. A
-- valid in-range 8/16-bit CAS on an exact 1/2-byte logical native span, or
-- on a size % 4 remainder tail that still holds the full narrow lane, is
-- POSITIVE acceptance: success/failure witness plus neighbor preservation.
-- It is never a malformed-input PASS/refusal.
--
-- Entry ABI: the argument is the packed selector @n = caseIdx *# 2# +#
-- observation@ with @caseIdx@ in @0..15@ and @observation@ in @0..1@ (32
-- selectors). Observation 0 returns the CAS witness (pre-CAS lane value,
-- zero-extended); observation 1 returns the case-specific second
-- observation (lane contents, or the neighbor lane for @nbr@ rows).
-- Out-of-contract @caseIdx@ values return @-987654321#@.
--
-- Selector rows (observation 1 in parentheses):
--
-- * 0: size 1, 8-bit offset 0 win (lane contents).
-- * 1: size 1, 8-bit offset 0 loss (sole byte, unchanged: preservation of
--   the whole span; a 1-byte owner has no neighbor byte).
-- * 2: size 2, 16-bit token 0 win: the exact 2-byte owner (lane contents).
-- * 3: size 2, 16-bit token 0 loss (lane contents, unchanged).
-- * 4: size 2, 8-bit offset 1 win (neighbor byte 0).
-- * 5: size 2, 8-bit offset 0 loss (neighbor byte 1).
-- * 6: size 5, 8-bit offset 4 win: size % 4 == 1 remainder tail
--   (lane contents).
-- * 7: size 5, 8-bit offset 4 loss (lane contents, unchanged).
-- * 8: size 5, 8-bit offset 4 win (neighbor byte 3).
-- * 9: size 6, 16-bit token 2 win: exact 2-byte tail, bytes 4-5
--   (lane contents).
-- * 10: size 6, 16-bit token 2 loss (lane contents, unchanged).
-- * 11: size 6, 16-bit token 2 win (neighbor 16-bit lane, token 1).
-- * 12: size 7, 8-bit offset 6 win: last-byte remainder (lane contents).
-- * 13: size 7, 8-bit offset 6 loss (lane contents, unchanged).
-- * 14: size 7, 16-bit token 2 win (neighbor byte 6).
-- * 15: size 5, 16-bit token 1 win: COVER-FITS CONTROL (bytes 2-3 sit
--   inside the 0-3 cover, so this row passes pre-seam and proves the
--   harness live; lane contents).
--
-- Every value is same-width initialized and observed (byte-order free);
-- no row names a cross-width byte. Success holds exactly when the witness
-- equals the expected value with the store applied; failure returns the
-- actual old value with no store.
--
-- Lifetime discipline: every worker allocates its own pinned byte array
-- inside 'runRW#', derives @Addr#@ from 'mutableByteArrayContents#' plus
-- 'plusAddr#', performs exactly one narrow Addr CAS, observes, and returns
-- a pure @Int#@. The @Addr#@ never escapes 'runRW#', never aliases across
-- workers, is never used concurrently, and never outlives its byte array.
-- ByteArray-Pin/native concurrent interop (ADR 0022 D5) is NOT exercised
-- here and stays UNQUALIFIED, explicitly never UB.
--
-- Malformed inputs (NOT in this corpus; JVM-side loud refusals, never UB):
-- lanes outside @[0, size-lane]@, odd-token 16-bit lanes, closed or
-- read-only owners, lifted-cell intersections, and non-NATIVE Addr.
--
-- Seam status: rows 0-14 are positive-acceptance TARGETS. They refuse
-- pre-seam ("no 32-bit atomic cover") and pass once the integrator-owned
-- exact-span envelope/gate seam lands. Row 15 passes pre-seam. This corpus
-- is separate from, and does not alter, the 8-byte Entry/Select corpora.
{-# NOINLINE run8 #-}
run8 :: Int# -> Int# -> Word8# -> Word8# -> Word8# -> Int# -> Int#
run8 size off initial expected update observation =
  case runRW# (\s0 -> case newPinnedByteArray# size s0 of
      (# s1, bytes #) ->
        let base = mutableByteArrayContents# bytes
            address = plusAddr# base off
        in case writeWord8OffAddr# base off initial s1 of
          s2 -> case atomicCasWord8Addr# address expected update s2 of
            (# s3, old #) -> case readWord8OffAddr# base off s3 of
              (# s4, current #) -> case observation of
                0# -> (# s4, old #)
                _# -> (# s4, current #)) of
    (# _, result #) -> word2Int# (word8ToWord# result)

{-# NOINLINE run16 #-}
run16 :: Int# -> Int# -> Word16# -> Word16# -> Word16# -> Int# -> Int#
run16 size tok initial expected update observation =
  case runRW# (\s0 -> case newPinnedByteArray# size s0 of
      (# s1, bytes #) ->
        let base = mutableByteArrayContents# bytes
            address = plusAddr# base (tok *# 2#)
        in case writeWord16OffAddr# base tok initial s1 of
          s2 -> case atomicCasWord16Addr# address expected update s2 of
            (# s3, old #) -> case readWord16OffAddr# base tok s3 of
              (# s4, current #) -> case observation of
                0# -> (# s4, old #)
                _# -> (# s4, current #)) of
    (# _, result #) -> word2Int# (word16ToWord# result)

{-# NOINLINE run8nbr8 #-}
run8nbr8 :: Int# -> Int# -> Word8# -> Word8# -> Word8# -> Int# -> Word8# -> Int# -> Int#
run8nbr8 size off initial expected update nbrOff nbrInit observation =
  case runRW# (\s0 -> case newPinnedByteArray# size s0 of
      (# s1, bytes #) ->
        let base = mutableByteArrayContents# bytes
            address = plusAddr# base off
        in case writeWord8OffAddr# base off initial s1 of
          s2 -> case writeWord8OffAddr# base nbrOff nbrInit s2 of
            s3 -> case atomicCasWord8Addr# address expected update s3 of
              (# s4, old #) -> case readWord8OffAddr# base nbrOff s4 of
                (# s5, neighbor #) -> case observation of
                  0# -> (# s5, old #)
                  _# -> (# s5, neighbor #)) of
    (# _, result #) -> word2Int# (word8ToWord# result)

{-# NOINLINE run16nbr16 #-}
run16nbr16 :: Int# -> Int# -> Word16# -> Word16# -> Word16# -> Int# -> Word16# -> Int# -> Int#
run16nbr16 size tok initial expected update nbrTok nbrInit observation =
  case runRW# (\s0 -> case newPinnedByteArray# size s0 of
      (# s1, bytes #) ->
        let base = mutableByteArrayContents# bytes
            address = plusAddr# base (tok *# 2#)
        in case writeWord16OffAddr# base tok initial s1 of
          s2 -> case writeWord16OffAddr# base nbrTok nbrInit s2 of
            s3 -> case atomicCasWord16Addr# address expected update s3 of
              (# s4, old #) -> case readWord16OffAddr# base nbrTok s4 of
                (# s5, neighbor #) -> case observation of
                  0# -> (# s5, old #)
                  _# -> (# s5, neighbor #)) of
    (# _, result #) -> word2Int# (word16ToWord# result)

{-# NOINLINE run16nbr8 #-}
run16nbr8 :: Int# -> Int# -> Word16# -> Word16# -> Word16# -> Int# -> Word8# -> Int# -> Int#
run16nbr8 size tok initial expected update nbrOff nbrInit observation =
  case runRW# (\s0 -> case newPinnedByteArray# size s0 of
      (# s1, bytes #) ->
        let base = mutableByteArrayContents# bytes
            address = plusAddr# base (tok *# 2#)
        in case writeWord16OffAddr# base tok initial s1 of
          s2 -> case writeWord8OffAddr# base nbrOff nbrInit s2 of
            s3 -> case atomicCasWord16Addr# address expected update s3 of
              (# s4, old #) -> case readWord8OffAddr# base nbrOff s4 of
                (# s5, neighbor #) -> case observation of
                  0# -> (# s5, old #)
                  _# -> (# s5, wordToWord16# (word8ToWord# neighbor) #)) of
    (# _, result #) -> word2Int# (word16ToWord# result)

{-# NOINLINE exactSpanEntry #-}
exactSpanEntry :: Int# -> Int#
exactSpanEntry n0 =
  let caseIdx = n0 `quotInt#` 2#
      observation = n0 `remInt#` 2#
  in case caseIdx of
    0# -> run8 1# 0# (wordToWord8# 0x12##) (wordToWord8# 0x12##) (wordToWord8# 0x34##) observation
    1# -> run8 1# 0# (wordToWord8# 0xFF##) (wordToWord8# 0x00##) (wordToWord8# 0x00##) observation
    2# -> run16 2# 0# (wordToWord16# 0x1234##) (wordToWord16# 0x1234##) (wordToWord16# 0x5678##) observation
    3# -> run16 2# 0# (wordToWord16# 0xFFFF##) (wordToWord16# 0x0000##) (wordToWord16# 0x0000##) observation
    4# -> run8nbr8 2# 1# (wordToWord8# 0x12##) (wordToWord8# 0x12##) (wordToWord8# 0x34##) 0# (wordToWord8# 0x5A##) observation
    5# -> run8nbr8 2# 0# (wordToWord8# 0xFF##) (wordToWord8# 0x00##) (wordToWord8# 0x00##) 1# (wordToWord8# 0x5A##) observation
    6# -> run8 5# 4# (wordToWord8# 0x12##) (wordToWord8# 0x12##) (wordToWord8# 0x34##) observation
    7# -> run8 5# 4# (wordToWord8# 0xFF##) (wordToWord8# 0x00##) (wordToWord8# 0x00##) observation
    8# -> run8nbr8 5# 4# (wordToWord8# 0x12##) (wordToWord8# 0x12##) (wordToWord8# 0x34##) 3# (wordToWord8# 0x5A##) observation
    9# -> run16 6# 2# (wordToWord16# 0x1234##) (wordToWord16# 0x1234##) (wordToWord16# 0x5678##) observation
    10# -> run16 6# 2# (wordToWord16# 0xFFFF##) (wordToWord16# 0x0000##) (wordToWord16# 0x0000##) observation
    11# -> run16nbr16 6# 2# (wordToWord16# 0x1234##) (wordToWord16# 0x1234##) (wordToWord16# 0x5678##) 1# (wordToWord16# 0x5A5A##) observation
    12# -> run8 7# 6# (wordToWord8# 0x12##) (wordToWord8# 0x12##) (wordToWord8# 0x34##) observation
    13# -> run8 7# 6# (wordToWord8# 0xFF##) (wordToWord8# 0x00##) (wordToWord8# 0x00##) observation
    14# -> run16nbr8 7# 2# (wordToWord16# 0x1234##) (wordToWord16# 0x1234##) (wordToWord16# 0x5678##) 6# (wordToWord8# 0x5A##) observation
    15# -> run16 5# 1# (wordToWord16# 0x1234##) (wordToWord16# 0x1234##) (wordToWord16# 0x5678##) observation
    _# -> (-987654321#)
