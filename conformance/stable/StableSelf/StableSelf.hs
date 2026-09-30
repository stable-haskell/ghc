-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
-- | HELLO-STABLENAME library-agreement differential: the same object
-- named twice agrees on both the pointer path (the exact desugar of
-- library @eqStableName@: @eqStableName# = unsafePtrEquality#@,
-- GHC.Internal.Prim.PtrEq) and the int path (@stableNameToInt#@), while
-- two same-payload lists disagree on both. The NOINLINE builder defeats
-- CSE so @ys@ stays a distinct object at -O0 and -O1; the trailing
-- length sum keeps both lists (and hence their live entries) reachable
-- through every comparison. Fingerprint 61111: same-ptr 1, distinct-ptr
-- 0 (inverted digit), same-int 1, distinct-int 0 (inverted digit),
-- keep-alive sum 6.
module StableSelf (entry) where
import GHC.Exts
{-# NOINLINE mkY #-}
mkY :: [Int]
mkY = I# 1# : I# 2# : I# 3# : []
len :: [Int] -> Int# -> Int#
len [] acc = acc
len (_ : rest) acc = len rest (acc +# 1#)
{-# NOINLINE len #-}
entry :: Int# -> Int#
entry _ =
  let xs = I# 1# : I# 2# : I# 3# : []
      ys = mkY
  in case makeStableName# xs realWorld# of
       (# s0#, snX1 #) ->
         case makeStableName# xs s0# of
           (# s1#, snX2 #) ->
             case makeStableName# ys s1# of
               (# _, snY #) ->
                 let ePS = reallyUnsafePtrEquality# snX1 snX2
                     ePD = reallyUnsafePtrEquality# snX1 snY
                     eIS = stableNameToInt# snX1 ==# stableNameToInt# snX2
                     eID = stableNameToInt# snX1 ==# stableNameToInt# snY
                     keep = len xs 0# +# len ys 0#
                 in ePS +# (10# *# (1# -# ePD)) +# (100# *# eIS)
                      +# (1000# *# (1# -# eID)) +# (10000# *# keep)
