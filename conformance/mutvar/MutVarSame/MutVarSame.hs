-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM entry: reallyUnsafePtrEquality# on MutVar# (sameMutVar# desugars here).
-- Fingerprint: same*10 + diff → (True,False) ≡ 10.
module MutVarSame (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newMutVar# (I# 1#) s0 of
      (# s1, a #) ->
        case newMutVar# (I# 2#) s1 of
          (# s2, b #) ->
            let same = reallyUnsafePtrEquality# a a
                diff = reallyUnsafePtrEquality# a b
            in (# s2, same *# 10# +# diff #)) of
    (# _, r #) -> r
