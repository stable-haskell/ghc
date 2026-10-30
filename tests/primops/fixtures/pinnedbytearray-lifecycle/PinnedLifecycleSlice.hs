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
-- Boundary/refusal notes: the zero-length copy is the only refusal-adjacent
-- case expressible as a native value (it is a no-op). Invalid alignments and
-- sizes are GHC precondition violations, not observable native values, so
-- they are refused by the RTS layer and covered by
-- PinnedByteArrayLifecycleCheck, not here. Use-after-resize is UNSUPPORTED:
-- after resizeMutableByteArray# only the resized binding is ever read.
{-# NOINLINE exercise #-}
exercise :: MutableByteArray# RealWorld -> MutableByteArray# RealWorld -> State# RealWorld -> (# State# RealWorld, Int# #)
exercise fwd rev s0 =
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
                                                                              case resizeMutableByteArray# fwd 10# s19 of
                                                                                (# s20, big #) ->
                                                                                  case writeWord8Array# big 9# (wordToWord8# 6##) s20 of
                                                                                    s21 ->
                                                                                      case getSizeofMutableByteArray# big s21 of
                                                                                        (# s22, n #) ->
                                                                                          case readWord8Array# big 0# s22 of
                                                                                            (# s23, w0 #) ->
                                                                                              case readWord8Array# big 9# s23 of
                                                                                                (# s24, w9 #) ->
                                                                                                  case touch# fr s24 of
                                                                                                    s25 ->
                                                                                                      case touch# rev s25 of
                                                                                                        s26 ->
                                                                                                          case touch# big s26 of
                                                                                                            s27 ->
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
                                                                                                               in (# s27, fp #)

{-# NOINLINE heapEntry #-}
heapEntry :: Int# -> Int#
heapEntry salt = case runRW# (\s0 -> case newByteArray# 5# s0 of
  (# s1, fwd #) -> case newByteArray# 5# s1 of
    (# s2, rev #) -> case exercise fwd rev s2 of
      (# s3, result #) -> case touch# fwd s3 of
        s4 -> case touch# rev s4 of
          _ -> result *# (salt ==# 101#)) of
    (# _, r #) -> r

{-# NOINLINE pinnedEntry #-}
pinnedEntry :: Int# -> Int#
pinnedEntry salt = case runRW# (\s0 -> case newAlignedPinnedByteArray# 5# 64# s0 of
  (# s1, fwd #) -> case newAlignedPinnedByteArray# 5# 64# s1 of
    (# s2, rev #) -> case exercise fwd rev s2 of
      (# s3, result #) -> case touch# fwd s3 of
        s4 -> case touch# rev s4 of
          _ -> result *# (salt ==# 101#)) of
    (# _, r #) -> r
