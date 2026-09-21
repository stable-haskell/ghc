-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM entry: distinct-box CAS (equal payloads, non-identical expected).
-- Fingerprint: no*1000 + (cur-100000)*100 + ok*10 + fin → 1309
-- Fail path: flag 1#, current value; success path: flag 0#, *new* value.
-- Case binders force both equal-payload boxes before CAS (payload outside
-- small-Int sharing, e.g. 100003). Separate NOINLINE Box CAFs keep boxes
-- distinct under -O1 without IO (unsafePerformIO refused by ghc-jvm).
module MutVarCasDistinct (entry) where

import GHC.Exts

data Box = Box Int#

{-# NOINLINE boxA #-}
boxA :: Box
boxA = Box 100003#

{-# NOINLINE boxB #-}
boxB :: Box
boxB = Box 100003#

{-# NOINLINE boxNew #-}
boxNew :: Box
boxNew = Box 9#

unbox :: Box -> Int
unbox (Box n) = I# n

entry :: Int# -> Int#
entry _ =
  case unbox boxA of
    a@(I# _) ->
      case unbox boxB of
        b@(I# _) ->
          case unbox boxNew of
            new@(I# _) ->
              case runRW# (\s0 ->
                    case newMutVar# a s0 of
                      (# s1, mv #) ->
                        case casMutVar# mv b new s1 of
                          (# s2, no, I# cur #) ->
                            case casMutVar# mv a new s2 of
                              (# s3, ok, I# fin #) ->
                                (# s3
                                 , no *# 1000#
                                   +# (cur -# 100000#) *# 100#
                                   +# ok *# 10#
                                   +# fin #)) of
                (# _, r #) -> r
