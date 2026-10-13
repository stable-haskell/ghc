-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedDatatypes #-}

module Main where

import GHC.Exts
import GHC.IO

type U :: UnliftedType
data U = U Int# Int#

lazyPayload :: Int
lazyPayload = error "makeStablePtr# or deRefStablePtr# entered its payload"

main :: IO ()
main = do
  result <- IO $ \s0 ->
    case makeStablePtr# lazyPayload s0 of
      (# s1, lazyPtr #) ->
        case deRefStablePtr# lazyPtr s1 of
          (# s2, _ #) ->
            let payload = U 97# 3#
            in case makeStablePtr# payload s2 of
              (# s3, ptr #) ->
                case makeStablePtr# payload s3 of
                  (# s4, other #) ->
                    case deRefStablePtr# ptr s4 of
                      (# s5, U a b #) ->
                        (# s5, [ I# (a +# b)
                               , I# (eqStablePtr# ptr ptr)
                               , I# (eqStablePtr# ptr other)
                               ] #)
  mapM_ print result
