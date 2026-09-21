-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
-- | JVM entry: casArray# identity. Separate NOINLINE CAFs keep boxes
-- distinct under frontend -O1 (CSE cannot merge two differently-named CAFs).
-- Failure path prints the returned witness payload (AS-4). Fingerprint 1019.
module ArrayCasIdentity (entry) where
import GHC.Exts

data Box = Box Int

{-# NOINLINE boxA #-}
boxA :: Box
boxA = Box (I# 1#)

{-# NOINLINE boxB #-}
boxB :: Box
-- Distinct payload from boxA so a failure-path witness of 1 cannot be
-- confused with the expected-box value (AS-4).
boxB = Box (I# 2#)

{-# NOINLINE boxZ #-}
boxZ :: Box
boxZ = Box (I# 9#)

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newArray# 1# boxA s0 of
      (# s1, arr #) ->
        case casArray# arr 0# boxB boxZ s1 of
          (# s2, no, Box (I# witness) #) ->
            case casArray# arr 0# boxA boxZ s2 of
              (# s3, ok, Box (I# fin) #) ->
                (# s3, no *# 1000# +# ok *# 100# +# witness *# 10# +# fin #)) of
    (# _, r #) -> r
