-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM entry: tryReadMVar# empty fail + full success without emptying. → 1112
module MVarTryRead (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newMVar# s0 of
      (# s1, m #) ->
        case tryReadMVar# m s1 of
          (# s2, f0, _ #) ->
            case putMVar# m (I# 7#) s2 of
              s3 ->
                case tryReadMVar# m s3 of
                  (# s4, f1, I# v1 #) ->
                    case tryReadMVar# m s4 of
                      (# s5, f2, I# v2 #) ->
                        case takeMVar# m s5 of
                          (# s6, I# took #) ->
                            case tryReadMVar# m s6 of
                              (# s7, f3, _ #) ->
                                let emptyFail = case f0 of { 0# -> 1#; _ -> 0# }
                                    fullOk = case f1 of
                                      1# -> case v1 of { 7# -> 1#; _ -> 0# }
                                      _ -> 0#
                                    stillFull = case f2 of
                                      1# -> case v2 of { 7# -> 1#; _ -> 0# }
                                      _ -> 0#
                                    tookOk = case took of { 7# -> 1#; _ -> 0# }
                                    afterEmpty = case f3 of { 0# -> 1#; _ -> 0# }
                                in (# s7, emptyFail *# 1000# +# fullOk *# 100# +# stillFull *# 10# +# tookOk +# afterEmpty #)) of
    (# _, r #) -> r
