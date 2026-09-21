-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM entry: casMutVar# success then fail (pointer equality on boxed Int).
-- Fingerprint: ok*10000 + succ*1000 + no*100 + fin → 9109
-- (GHC: 0# = swapped, 1# = no swap; success returns the *new* value).
-- Shared boxes required (PE3/casMutVar#).
module MutVarCas (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry _ =
  let x = I# 1#
      y = I# 9#
      z = I# 7#
  in case runRW# (\s0 ->
        case newMutVar# x s0 of
          (# s1, mv #) ->
            case casMutVar# mv x y s1 of
              (# s2, ok, I# succ #) ->
                case casMutVar# mv x z s2 of
                  (# s3, no, I# fin #) ->
                    (# s3, ok *# 10000# +# succ *# 1000# +# no *# 100# +# fin #)) of
        (# _, r #) -> r
