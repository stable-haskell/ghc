-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
-- | Pinned lifecycle slice: aligned-pinned write, same-array overlap copy in
-- both directions, freeze readback, and resize readback packed into one
-- integer. JVM entry mirrors Main: the same primop sequence must print the
-- same integer. Only valid 64-byte aligned-pinned inputs enter native code.
--
-- Contract notes (Root hold 2026-10-30, verified against pinned GHC
-- primops.txt.pp 2118): resizeMutableByteArray# may grow in place or return a
-- fresh UNPINNED array; after it, the old binding must not be read
-- (use-after-resize is UNSUPPORTED and never exercised: only the RETURNED
-- big binding is read). The frozen array fr is never mutated after
-- unsafeFreezeByteArray#, and fwd is never resized after freezing: the resize
-- input is a SEPARATE mutable allocation grow, filled by copyByteArray# from
-- the frozen fr (different arrays/states, explicitly legal) and then resized
-- to 10. Only fr (frozen readback), the rev overlap scalars, and the RETURNED
-- big binding enter the fingerprint. The same-array overlap checks use only
-- copyMutableByteArray# (which explicitly allows same-array overlap); the
-- fr-to-grow transfer uses copyByteArray#. Requested-alignment preservation
-- across resize is NOT asserted (minimum alignment only, target-defined);
-- alias/native-view expectations are target-defined, not native oracles.
-- Qualification status: UNRUN.
module PinnedLifecycle (entry) where
import GHC.Exts

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newAlignedPinnedByteArray# 5# 64# s0 of
      (# s1, fwd #) ->
        case writeWord8Array# fwd 0# (wordToWord8# 1##) s1 of
          s2 ->
            case writeWord8Array# fwd 1# (wordToWord8# 2##) s2 of
              s3 ->
                case writeWord8Array# fwd 2# (wordToWord8# 3##) s3 of
                  s4 ->
                    case writeWord8Array# fwd 3# (wordToWord8# 4##) s4 of
                      s5 ->
                        case writeWord8Array# fwd 4# (wordToWord8# 5##) s5 of
                          -- Boundary: a zero-length same-array copy is a no-op.
                          s6 ->
                            case copyMutableByteArray# fwd 0# fwd 0# 0# s6 of
                              -- Overlap forward: [1,2,3,4,5] copy 0->1 n=4
                              -- gives [1,1,2,3,4].
                              s7 ->
                                case copyMutableByteArray# fwd 0# fwd 1# 4# s7 of
                                  s8 ->
                                    case unsafeFreezeByteArray# fwd s8 of
                                      (# s9, fr #) ->
                                        case newAlignedPinnedByteArray# 5# 64# s9 of
                                          (# s10, rev #) ->
                                            case writeWord8Array# rev 0# (wordToWord8# 1##) s10 of
                                              s11 ->
                                                case writeWord8Array# rev 1# (wordToWord8# 2##) s11 of
                                                  s12 ->
                                                    case writeWord8Array# rev 2# (wordToWord8# 3##) s12 of
                                                      s13 ->
                                                        case writeWord8Array# rev 3# (wordToWord8# 4##) s13 of
                                                          s14 ->
                                                            case writeWord8Array# rev 4# (wordToWord8# 5##) s14 of
                                                              -- Overlap backward: [1,2,3,4,5] copy 1->0 n=4
                                                              -- gives [2,3,4,5,5].
                                                              s15 ->
                                                                case copyMutableByteArray# rev 1# rev 0# 4# s15 of
                                                                  s16 ->
                                                                    case readWord8Array# rev 0# s16 of
                                                                      (# s17, v0 #) ->
                                                                        case readWord8Array# rev 1# s17 of
                                                                          (# s18, v1 #) ->
                                                                            case readWord8Array# rev 2# s18 of
                                                                              (# s19, v2 #) ->
                                                                                case readWord8Array# rev 3# s19 of
                                                                                  (# s20, v3 #) ->
                                                                                    case readWord8Array# rev 4# s20 of
                                                                                      (# s21, v4 #) ->
                                                                                        -- Separate-allocation resize input: fr is frozen and is never
                                                                                        -- mutated after unsafeFreezeByteArray#, and fwd is never
                                                                                        -- resized after freezing. Copy the frozen bytes into a FRESH
                                                                                        -- mutable grow via copyByteArray# (different arrays/states,
                                                                                        -- legal per primops.txt.pp 2118), resize grow, and read ONLY
                                                                                        -- the RETURNED big below.
                                                                                        case newAlignedPinnedByteArray# 5# 64# s21 of
                                                                                          (# s22, grow #) ->
                                                                                            case copyByteArray# fr 0# grow 0# 5# s22 of
                                                                                              s23 ->
                                                                                                case resizeMutableByteArray# grow 10# s23 of
                                                                                                  (# s24, big #) ->
                                                                                                    case writeWord8Array# big 9# (wordToWord8# 6##) s24 of
                                                                                                      s25 ->
                                                                                                        case getSizeofMutableByteArray# big s25 of
                                                                                                          (# s26, n #) ->
                                                                                                            case readWord8Array# big 0# s26 of
                                                                                                              (# s27, w0 #) ->
                                                                                                                case readWord8Array# big 9# s27 of
                                                                                                                  (# s28, w9 #) ->
                                                                                                                    case touch# fr s28 of
                                                                                                                      s29 ->
                                                                                                                        case touch# rev s29 of
                                                                                                                          s30 ->
                                                                                                                            case touch# big s30 of
                                                                                                                              s31 ->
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
                                                                                                                                in (# s31, fp #)) of
    (# _, r #) -> r
