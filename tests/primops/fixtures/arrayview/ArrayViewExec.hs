-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- | JVM-leg closed entry for the arrayview differential (Goal 0024
-- Luna arrayview): @entry@ builds a frozen 4-element array (boxed
-- Ints) and observes one of the six view lengths per index.
-- Uses @realWorld#@ state threading (CcsClearExec precedent); no
-- @runRW#@. Expected: 0->2, 1->2, 2->4, 3->2, 4->2, 5->4.
module ArrayViewExec (entry) where

import ArrayViewEntry
import GHC.Exts (I# (I#), Int#, State#, realWorld#)

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  0# -> case newArray# 4# (I# 11#) realWorld# of { (# s1, m #) ->
        case unsafeFreezeArray# m s1 of { (# _, f #) ->
        cloneArrayView f 1# 2# } }
  1# -> case newArray# 4# (I# 11#) realWorld# of { (# s1, m #) ->
        case unsafeFreezeArray# m s1 of { (# s2, f #) ->
        case thawArrayView f 1# 2# s2 of { (# _, l #) -> l } } }
  2# -> case newArray# 4# (I# 11#) realWorld# of { (# s1, m #) ->
        case unsafeFreezeArray# m s1 of { (# s2, f #) ->
        case unsafeThawArrayView f s2 of { (# _, l #) -> l } } }
  3# -> case newSmallArray# 4# (I# 13#) realWorld# of { (# s1, m #) ->
        case unsafeFreezeSmallArray# m s1 of { (# _, f #) ->
        cloneSmallArrayView f 1# 2# } }
  4# -> case newSmallArray# 4# (I# 13#) realWorld# of { (# s1, m #) ->
        case unsafeFreezeSmallArray# m s1 of { (# s2, f #) ->
        case thawSmallArrayView f 1# 2# s2 of { (# _, l #) -> l } } }
  _ -> case newSmallArray# 4# (I# 13#) realWorld# of { (# s1, m #) ->
        case unsafeFreezeSmallArray# m s1 of { (# s2, f #) ->
        case unsafeThawSmallArrayView f s2 of { (# _, l #) -> l } } }
