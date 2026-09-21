-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
-- | BC-4: unsigned compare with high-bit byte, equal offsets, unequal offsets
-- (cmp-bo-uses-ao), and length-2 equal / length-3 differ (cmp-len-plus1).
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
                    case newByteArray# 8# s4 of
                      (# s5, e #) ->
                        case setByteArray# a 0# 8# 5# s5 of
                          s6 ->
                            case setByteArray# b 0# 8# 5# s6 of
                              s7 ->
                                case setByteArray# c 0# 8# 5# s7 of
                                  s8 ->
                                    case setByteArray# d 0# 8# 5# s8 of
                                      s9 ->
                                        case setByteArray# e 0# 8# 5# s9 of
                                          s10 ->
                                            -- High-bit: 0x05 vs 0x80 at offset 3.
                                            case writeWord8Array# b 3# (wordToWord8# 0x80##) s10 of
                                              s11 ->
                                                -- Offset-ignore: differ at 0, equal at 3.
                                                case writeWord8Array# c 0# (wordToWord8# 1##) s11 of
                                                  s12 ->
                                                    case writeWord8Array# c 3# (wordToWord8# 0x80##) s12 of
                                                      s13 ->
                                                        case writeWord8Array# d 0# (wordToWord8# 2##) s13 of
                                                          s14 ->
                                                            case writeWord8Array# d 3# (wordToWord8# 0x80##) s14 of
                                                              s15 ->
                                                                -- Unequal offsets: c[3]==e[4]==0x80; e[3] stays 5.
                                                                case writeWord8Array# e 4# (wordToWord8# 0x80##) s15 of
                                                                  s16 ->
                                                                    -- Length: e[2]=9 so n=2 equal vs a, n=3 differs.
                                                                    case writeWord8Array# e 2# (wordToWord8# 9##) s16 of
                                                                      s17 ->
                                                                        finish a b c d e s17) of
    (# _, r #) -> r

finish ::
  MutableByteArray# RealWorld ->
  MutableByteArray# RealWorld ->
  MutableByteArray# RealWorld ->
  MutableByteArray# RealWorld ->
  MutableByteArray# RealWorld ->
  State# RealWorld ->
  (# State# RealWorld, Int# #)
finish a b c d e s0 =
  case unsafeFreezeByteArray# a s0 of
    (# s1, fa #) ->
      case unsafeFreezeByteArray# b s1 of
        (# s2, fb #) ->
          case unsafeFreezeByteArray# c s2 of
            (# s3, fc #) ->
              case unsafeFreezeByteArray# d s3 of
                (# s4, fd #) ->
                  case unsafeFreezeByteArray# e s4 of
                    (# s5, fe #) ->
                      case compareByteArrays# fa 0# fa 0# 4# of
                        eq ->
                          case compareByteArrays# fa 3# fb 3# 1# of
                            lessHi ->
                              case compareByteArrays# fb 3# fa 3# 1# of
                                greaterHi ->
                                  case compareByteArrays# fc 3# fd 3# 1# of
                                    eqOff ->
                                      case compareByteArrays# fc 3# fe 4# 1# of
                                        uneqOff ->
                                          case compareByteArrays# fe 0# fa 0# 2# of
                                            len2 ->
                                              (# s5,
                                                 signumI# eq
                                                 +# (signumI# lessHi `uncheckedIShiftL#` 2#)
                                                 +# (signumI# greaterHi `uncheckedIShiftL#` 4#)
                                                 +# (signumI# eqOff `uncheckedIShiftL#` 6#)
                                                 +# (signumI# uneqOff `uncheckedIShiftL#` 8#)
                                                 +# (signumI# len2 `uncheckedIShiftL#` 10#) #)
