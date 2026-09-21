-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
-- | BB-2: unsigned compare with byte≥0x80 and non-zero offsets (signed /
-- offset-ignoring mutants fail).
module ByteArrayCompare (entry) where
import GHC.Exts

signumI# :: Int# -> Int#
signumI# x =
  case x <# 0# of
    1# -> -1#
    _  ->
      case x ># 0# of
        1# -> 1#
        _  -> 0#

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newByteArray# 8# s0 of
      (# s1, a #) ->
        case newByteArray# 8# s1 of
          (# s2, b #) ->
            case newByteArray# 8# s2 of
              (# s3, c #) ->
                case newByteArray# 8# s3 of
                  (# s4, d #) ->
                    case setByteArray# a 0# 8# 5# s4 of
                      s5 ->
                        case setByteArray# b 0# 8# 5# s5 of
                          s6 ->
                            case setByteArray# c 0# 8# 5# s6 of
                              s7 ->
                                case setByteArray# d 0# 8# 5# s7 of
                                  s8 ->
                                    -- High-bit discriminate: 0x05 vs 0x80 at offset 3.
                                    case writeWord8Array# b 3# (wordToWord8# 0x80##) s8 of
                                      s9 ->
                                        -- Offset discriminate: differ at 0, equal at 3.
                                        case writeWord8Array# c 0# (wordToWord8# 1##) s9 of
                                          s10 ->
                                            case writeWord8Array# c 3# (wordToWord8# 0x80##) s10 of
                                              s11 ->
                                                case writeWord8Array# d 0# (wordToWord8# 2##) s11 of
                                                  s12 ->
                                                    case writeWord8Array# d 3# (wordToWord8# 0x80##) s12 of
                                                      s13 ->
                                                        case unsafeFreezeByteArray# a s13 of
                                                          (# s14, fa #) ->
                                                            case unsafeFreezeByteArray# b s14 of
                                                              (# s15, fb #) ->
                                                                case unsafeFreezeByteArray# c s15 of
                                                                  (# s16, fc #) ->
                                                                    case unsafeFreezeByteArray# d s16 of
                                                                      (# s17, fd #) ->
                                                                        case compareByteArrays# fa 0# fa 0# 4# of
                                                                          eq ->
                                                                            case compareByteArrays# fa 3# fb 3# 1# of
                                                                              lessHi ->
                                                                                case compareByteArrays# fb 3# fa 3# 1# of
                                                                                  greaterHi ->
                                                                                    case compareByteArrays# fc 3# fd 3# 1# of
                                                                                      eqOff ->
                                                                                        (# s17,
                                                                                           signumI# eq
                                                                                           +# (signumI# lessHi `uncheckedIShiftL#` 2#)
                                                                                           +# (signumI# greaterHi `uncheckedIShiftL#` 4#)
                                                                                           +# (signumI# eqOff `uncheckedIShiftL#` 6#) #)) of
    (# _, r #) -> r
