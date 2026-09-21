-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
-- | freeze copies vs unsafeFreeze aliases; freeze at non-zero offset (AS-4).
-- Path A: unsafeFreeze then write through mut → frozen sees 2.
-- Path B: freezeArray# mut 1# 1# on length 3 → frozen stays 1.
-- Fingerprint: unsafeSeen*10 + freezeSeen → 21.
module ArrayFreezeVsUnsafe (entry) where
import GHC.Exts

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newArray# 1# (I# 0#) s0 of
      (# s1, mutA #) ->
        case writeArray# mutA 0# (I# 1#) s1 of
          s2 ->
            case unsafeFreezeArray# mutA s2 of
              (# s3, frozA #) ->
                case writeArray# mutA 0# (I# 2#) s3 of
                  s4 ->
                    case indexArray# frozA 0# of
                      (# I# ua #) ->
                        case newArray# 3# (I# 0#) s4 of
                          (# s5, mutB #) ->
                            case writeArray# mutB 0# (I# 7#) s5 of
                              s6 ->
                                case writeArray# mutB 1# (I# 1#) s6 of
                                  s7 ->
                                    case writeArray# mutB 2# (I# 8#) s7 of
                                      s8 ->
                                        -- non-zero offset + partial length
                                        case freezeArray# mutB 1# 1# s8 of
                                          (# s9, frozB #) ->
                                            case writeArray# mutB 1# (I# 2#) s9 of
                                              s10 ->
                                                case indexArray# frozB 0# of
                                                  (# I# fb #) ->
                                                    (# s10, ua *# 10# +# fb #)) of
    (# _, r #) -> r
