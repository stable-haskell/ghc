-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.Magic (runRW#)
import ArrayViewEntry

arrayViewLengths :: (Int, Int, Int, Int, Int, Int)
arrayViewLengths = case runRW# (\s0 ->
  case newArray# 4# (I# 11#) s0 of { (# s1, mutable #) ->
  case unsafeFreezeArray# mutable s1 of { (# s2, frozen #) ->
  case cloneArrayView frozen 1# 2# of { cloneLen# ->
  case thawArrayView frozen 1# 2# s2 of { (# s3, thawLen# #) ->
  case unsafeThawArrayView frozen s3 of { (# s4, unsafeLen# #) ->
  case newSmallArray# 4# (I# 13#) s4 of { (# s5, smallMutable #) ->
  case unsafeFreezeSmallArray# smallMutable s5 of { (# s6, smallFrozen #) ->
  case cloneSmallArrayView smallFrozen 1# 2# of { smallCloneLen# ->
  case thawSmallArrayView smallFrozen 1# 2# s6 of { (# s7, smallThawLen# #) ->
  case unsafeThawSmallArrayView smallFrozen s7 of { (# s8, smallUnsafeLen# #) ->
  (# s8, (I# cloneLen#, I# thawLen#, I# unsafeLen#,
      I# smallCloneLen#, I# smallThawLen#, I# smallUnsafeLen#) #) } } } } } } } } } }) of
  (# _, result #) -> result

main :: IO ()
main = putStrLn ("arrayView " ++ show arrayViewLengths)
