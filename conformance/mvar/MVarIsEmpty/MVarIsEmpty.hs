-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM: isEmptyMVar# empty→full→empty. Fingerprint 101.
module MVarIsEmpty (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newMVar# s0 of
      (# s1, m #) ->
        case isEmptyMVar# m s1 of
          (# s2, e0 #) ->
            case putMVar# m (I# 3#) s2 of
              s3 ->
                case isEmptyMVar# m s3 of
                  (# s4, e1 #) ->
                    case takeMVar# m s4 of
                      (# s5, _ #) ->
                        case isEmptyMVar# m s5 of
                          (# s6, e2 #) ->
                            (# s6, e0 *# 100# +# e1 *# 10# +# e2 #)) of
    (# _, r #) -> r
