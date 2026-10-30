-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module PinnedLifecycleSlice (heapEntry, pinnedEntry) where

import GHC.Exts

-- Pinned lifecycle slice mirroring the bytearray-atomic fixture layout:
-- heapEntry and pinnedEntry run the same value flow over heap and
-- 64-byte aligned-pinned storage respectively and must print the same
-- fingerprint. Flow: pinned/heap write, forward same-array overlap copy,
-- zero-length copy boundary, freeze readback, backward overlap copy on a
-- second array, resize readback with size check, all packed base-8 into one
-- integer.
--
-- Contract notes (Root hold 2026-10-30, verified against pinned GHC
-- primops.txt.pp 2118): resizeMutableByteArray# may grow in place or return a
-- fresh UNPINNED array, and the pre-resize binding must not be read after
-- resize. The frozen array fr is never mutated after unsafeFreezeByteArray#,
-- and fwd is never resized after freezing: the resize input is a SEPARATE
-- caller-supplied mutable allocation grow (same storage kind as fwd/rev),
-- filled by copyByteArray# from the frozen fr (different arrays/states,
-- explicitly legal) and then resized to 10. Only fr (frozen readback), the
-- rev overlap scalars, and the RETURNED big binding enter the fingerprint.
-- The same-array overlap checks use only copyMutableByteArray# (which
-- explicitly allows same-array overlap); the fr-to-grow transfer uses
-- copyByteArray#. Requested-alignment preservation across resize is NOT
-- asserted (minimum alignment only, target-defined). Qualification status:
-- UNRUN; no run-based RED/GREEN is claimed.
--
-- Boundary/refusal notes: the zero-length copy is the only refusal-adjacent
-- case expressible as a native value (it is a no-op). Invalid alignments and
-- sizes are GHC precondition violations, not observable native values, so
-- they are refused by the RTS layer and covered by
-- PinnedByteArrayLifecycleCheck, not here. Use-after-resize is UNSUPPORTED:
-- after resizeMutableByteArray# only the resized binding is ever read, and
-- the pre-resize grow binding is never touched again.
{-# NOINLINE exercise #-}
exercise :: MutableByteArray# RealWorld -> MutableByteArray# RealWorld -> MutableByteArray# RealWorld -> State# RealWorld -> (# State# RealWorld, Int# #)
exercise fwd rev grow s0 =
  case writeWord8Array# fwd 0# (wordToWord8# 1##) s0 of
    s1 ->
      case writeWord8Array# fwd 1# (wordToWord8# 2##) s1 of
        s2 ->
          case writeWord8Array# fwd 2# (wordToWord8# 3##) s2 of
            s3 ->
              case writeWord8Array# fwd 3# (wordToWord8# 4##) s3 of
                s4 ->
                  case writeWord8Array# fwd 4# (wordToWord8# 5##) s4 of
                    -- Boundary: a zero-length same-array copy is a no-op.
                    s5 ->
                      case copyMutableByteArray# fwd 0# fwd 0# 0# s5 of
                        -- Overlap forward: [1,2,3,4,5] copy 0->1 n=4
                        -- gives [1,1,2,3,4].
                        s6 ->
                          case copyMutableByteArray# fwd 0# fwd 1# 4# s6 of
                            s7 ->
                              case unsafeFreezeByteArray# fwd s7 of
                                (# s8, fr #) ->
                                  case writeWord8Array# rev 0# (wordToWord8# 1##) s8 of
                                    s9 ->
                                      case writeWord8Array# rev 1# (wordToWord8# 2##) s9 of
                                        s10 ->
                                          case writeWord8Array# rev 2# (wordToWord8# 3##) s10 of
                                            s11 ->
                                              case writeWord8Array# rev 3# (wordToWord8# 4##) s11 of
                                                s12 ->
                                                  case writeWord8Array# rev 4# (wordToWord8# 5##) s12 of
                                                    -- Overlap backward: [1,2,3,4,5] copy 1->0 n=4
                                                    -- gives [2,3,4,5,5].
                                                    s13 ->
                                                      case copyMutableByteArray# rev 1# rev 0# 4# s13 of
                                                        s14 ->
                                                          case readWord8Array# rev 0# s14 of
                                                            (# s15, v0 #) ->
                                                              case readWord8Array# rev 1# s15 of
                                                                (# s16, v1 #) ->
                                                                  case readWord8Array# rev 2# s16 of
                                                                    (# s17, v2 #) ->
                                                                      case readWord8Array# rev 3# s17 of
                                                                        (# s18, v3 #) ->
                                                                          case readWord8Array# rev 4# s18 of
                                                                            (# s19, v4 #) ->
                                                                              -- Separate-allocation resize input (Root hold 2026-10-30):
                                                                              -- fr is frozen and is never mutated after
                                                                              -- unsafeFreezeByteArray#, and fwd is never resized after
                                                                              -- freezing. Copy the frozen bytes into the FRESH caller-
                                                                              -- supplied grow via copyByteArray# (different
                                                                              -- arrays/states, legal per primops.txt.pp 2118), resize
                                                                              -- grow, and read ONLY the RETURNED big below.
                                                                              case copyByteArray# fr 0# grow 0# 5# s19 of
                                                                                s20 ->
                                                                                  case resizeMutableByteArray# grow 10# s20 of
                                                                                    (# s21, big #) ->
                                                                                      case writeWord8Array# big 9# (wordToWord8# 6##) s21 of
                                                                                        s22 ->
                                                                                          case getSizeofMutableByteArray# big s22 of
                                                                                            (# s23, n #) ->
                                                                                              case readWord8Array# big 0# s23 of
                                                                                                (# s24, w0 #) ->
                                                                                                  case readWord8Array# big 9# s24 of
                                                                                                    (# s25, w9 #) ->
                                                                                                      case touch# fr s25 of
                                                                                                        s26 ->
                                                                                                          case touch# rev s26 of
                                                                                                            s27 ->
                                                                                                              case touch# big s27 of
                                                                                                                s28 ->
                                                                                                                  let f0i = word2Int# (word8ToWord# (indexWord8Array# fr 0#))
                                                                                                                      f1i = word2Int# (word8ToWord# (indexWord8Array# fr 1#))
                                                                                                                      f2i = word2Int# (word8ToWord# (indexWord8Array# fr 2#))
                                                                                                                      f3i = word2Int# (word8ToWord# (indexWord8Array# fr 3#))
                                                                                                                      f4i = word2Int# (word8ToWord# (indexWord8Array# fr 4#))
                                                                                                                      v0i = word2Int# (word8ToWord# v0)
                                                                                                                      v1i = word2Int# (word8ToWord# v1)
                                                                                                                      v2i = word2Int# (word8ToWord# v2)
                                                                                                                      v3i = word2Int# (word8ToWord# v3)
                                                                                                                      v4i = word2Int# (word8ToWord# v4)
                                                                                                                      w0i = word2Int# (word8ToWord# w0)
                                                                                                                      w9i = word2Int# (word8ToWord# w9)
                                                                                                                      okN = n ==# 10#
                                                                                                                      fp = f0i +# (f1i *# 8#) +# (f2i *# 64#) +# (f3i *# 512#) +# (f4i *# 4096#)
                                                                                                                        +# (v0i *# 32768#) +# (v1i *# 262144#) +# (v2i *# 2097152#)
                                                                                                                        +# (v3i *# 16777216#) +# (v4i *# 134217728#)
                                                                                                                        +# (w0i *# 1073741824#) +# (w9i *# 8589934592#) +# (okN *# 68719476736#)
                                                                                                                  in (# s28, fp #)

{-# NOINLINE heapEntry #-}
heapEntry :: Int# -> Int#
heapEntry salt = case runRW# (\s0 -> case newByteArray# 5# s0 of
  (# s1, fwd #) -> case newByteArray# 5# s1 of
    (# s2, rev #) -> case newByteArray# 5# s2 of
      (# s3, grow #) -> case exercise fwd rev grow s3 of
        (# s4, result #) -> case touch# fwd s4 of
          s5 -> case touch# rev s5 of
            _ -> result *# (salt ==# 101#)) of
    (# _, r #) -> r

{-# NOINLINE pinnedEntry #-}
pinnedEntry :: Int# -> Int#
pinnedEntry salt = case runRW# (\s0 -> case newAlignedPinnedByteArray# 5# 64# s0 of
  (# s1, fwd #) -> case newAlignedPinnedByteArray# 5# 64# s1 of
    (# s2, rev #) -> case newAlignedPinnedByteArray# 5# 64# s2 of
      (# s3, grow #) -> case exercise fwd rev grow s3 of
        (# s4, result #) -> case touch# fwd s4 of
          s5 -> case touch# rev s5 of
            _ -> result *# (salt ==# 101#)) of
    (# _, r #) -> r
