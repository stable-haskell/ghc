-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Native: distinct boxes equal payloads; CAS fail then success → 1309.
-- Case binders force both equal-payload boxes before CAS (payload 100003
-- outside small-Int sharing). Separate NOINLINE Box CAFs keep boxes distinct
-- under -O1 without IO (JVM entry cannot call unsafePerformIO).
module Main (main) where

import GHC.Exts
import GHC.IO (IO (..), unIO)
import Prelude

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

main :: IO ()
main = IO $ \s0 ->
  case unbox boxA of
    a@(I# _) ->
      case unbox boxB of
        b@(I# _) ->
          case unbox boxNew of
            new@(I# _) ->
              case newMutVar# a s0 of
                (# s1, mv #) ->
                  -- CAS with non-identical expected (b) must FAIL; return current (a)
                  case casMutVar# mv b new s1 of
                    (# s2, no, I# cur #) ->
                      -- then success with identical a; success result is new (9)
                      case casMutVar# mv a new s2 of
                        (# s3, ok, I# fin #) ->
                          -- no*1000 + (cur-100000)*100 + ok*10 + fin
                          -- → 1*1000 + 3*100 + 0*10 + 9 = 1309
                          unIO (print (I# (no *# 1000#
                                           +# (cur -# 100000#) *# 100#
                                           +# ok *# 10#
                                           +# fin))) s3
