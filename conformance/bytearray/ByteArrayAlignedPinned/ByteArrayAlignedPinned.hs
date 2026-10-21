-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
-- Contract-derived expectation: entry returns zero mismatches, NOT a captured
-- native result. All O0/O1/native/JVM runs are UNRUN in this source slice.
module ByteArrayAlignedPinned (entry) where

import GHC.Exts

bad :: Int# -> Int# -> Int#
bad actual expected = 1# -# (actual ==# expected)

-- Each actual allocation is observed through mutableByteArrayContents# and,
-- after unsafeFreezeByteArray#, byteArrayContents# (the pinned GHC spelling).
-- Only valid power-of-two alignments enter native code. No addr2Int# is used.
{-# NOINLINE probe #-}
probe :: Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
probe alignment s0 =
  case newAlignedPinnedByteArray# 17# alignment s0 of
    (# s1, mba #) ->
      case writeWord8Array# mba 0# (wordToWord8# 85##) s1 of
        s2 -> case writeWord8Array# mba 16# (wordToWord8# 170##) s2 of
          s3 -> case readWord8Array# mba 0# s3 of
            (# s4, first #) -> case readWord8Array# mba 16# s4 of
              (# s5, lastByte #) ->
                case mutableByteArrayContents# mba of
                  mutableAddr ->
                    case bad (remAddr# mutableAddr alignment) 0#
                         +# bad (remAddr# mutableAddr 8#) 0#
                         +# bad (isMutableByteArrayPinned# mba) 1#
                         +# bad (word2Int# (word8ToWord# first)) 85#
                         +# bad (word2Int# (word8ToWord# lastByte)) 170# of
                      mutableFailures ->
                        case unsafeFreezeByteArray# mba s5 of
                          (# s6, frozen #) ->
                            case byteArrayContents# frozen of
                              frozenAddr ->
                                case mutableFailures
                                     +# bad (remAddr# frozenAddr alignment) 0#
                                     +# bad (remAddr# frozenAddr 8#) 0#
                                     +# bad (eqAddr# mutableAddr frozenAddr) 1#
                                     +# bad (isByteArrayPinned# frozen) 1#
                                     +# bad (sizeofByteArray# frozen) 17#
                                     +# bad (word2Int# (word8ToWord#
                                          (indexWord8Array# frozen 0#))) 85#
                                     +# bad (word2Int# (word8ToWord#
                                          (indexWord8Array# frozen 16#))) 170# of
                                  failures ->
                                    -- Keep both array carriers alive until
                                    -- after their address/payload observations.
                                    case touch# frozen s6 of
                                      s7 -> case touch# mba s7 of
                                        s8 -> (# s8, failures #)

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case probe 8# s0 of
      (# s1, a #) -> case probe 64# s1 of
        (# s2, b #) -> case probe 4096# s2 of
          (# s3, c #) -> (# s3, a +# b +# c #)) of
    (# _, failures #) -> failures
