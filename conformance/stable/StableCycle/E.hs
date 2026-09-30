-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
-- | HELLO-STABLENAME AC8: @eqStableName@ of @tail xs@ vs @xs@ through the
-- linked cycle. E reaches D's cyclic CAF through the link; the entry
-- names tails and wholes with the raw primops and compares stable-name
-- equality through @stableNameToInt#@ (the library @eqStableName@ lowers
-- to @reallyUnsafePtrEquality#@, so it would bypass the int projection;
-- the native-only StableSelf twin pins that the two comparisons agree).
-- Fingerprint 1110: a fresh object differs (0), @tail e1@ equals @xs@
-- (1, through the link cell: the backend shorts the scrutinised @t@ to
-- the entered Con, so this bit requires the mkName IND chase), @tail
-- ys@ equals @xs@ (1), and the as-pattern Con equals @xs@ (1, likewise
-- chase-bearing). Scratch mutants removing the chase print 100.
module E (entry) where
import GHC.Exts
import D
{-# NOINLINE mkE #-}
mkE :: Int# -> C
mkE k = C k xs
{-# NOINLINE snEq #-}
snEq :: C -> C -> Int#
snEq a b =
  case makeStableName# a realWorld# of
    (# _, sna #) ->
      case makeStableName# b realWorld# of
        (# _, snb #) ->
          stableNameToInt# sna ==# stableNameToInt# snb
entry :: Int# -> Int#
entry n = case mkE 3# of { C _ t ->
  case getYs n of { C _ t2 ->
  case t of { c@(C _ _) ->
    snEq (mkE 5#) xs +# (10# *# snEq t xs) +# (100# *# snEq t2 xs) +# (1000# *# snEq c xs) ;
    N -> 0# } ; N -> 0# } ; N -> 0# }
