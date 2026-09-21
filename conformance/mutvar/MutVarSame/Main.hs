-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Native harness: sameMutVar# identity fingerprint → 10.
module Main (main) where

import GHC.Exts
import GHC.IO (IO (..), unIO)
import Prelude

main :: IO ()
main = IO $ \s0 ->
  case newMutVar# (1 :: Int) s0 of
    (# s1, a #) ->
      case newMutVar# (2 :: Int) s1 of
        (# s2, b #) ->
          let same = isTrue# (sameMutVar# a a)
              diff = isTrue# (sameMutVar# a b)
          in unIO (print (fromEnum same * 10 + fromEnum diff)) s2
