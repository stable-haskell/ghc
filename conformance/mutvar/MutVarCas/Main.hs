-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Native harness: casMutVar# success then fail; success result observed → 9109.
module Main (main) where

import GHC.Exts
import GHC.IO (IO (..), unIO)
import Prelude

main :: IO ()
main = IO $ \s0 ->
  let x = I# 1#
      y = I# 9#
      z = I# 7#
  in case newMutVar# x s0 of
       (# s1, mv #) ->
         case casMutVar# mv x y s1 of
           (# s2, ok, I# succ #) ->
             case casMutVar# mv x z s2 of
               (# s3, no, I# fin #) ->
                 -- ok*10000 + succ*1000 + no*100 + fin
                 -- 0*10000 + 9*1000 + 1*100 + 9 = 9109
                 unIO (print (I# (ok *# 10000# +# succ *# 1000# +# no *# 100# +# fin))) s3
