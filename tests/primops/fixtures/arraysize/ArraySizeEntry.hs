-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module ArraySizeEntry (entry) where

import GHC.Exts
import GHC.Magic (runRW#)
import ArraySizeSlice
  (sizeofArr, sizeofMut, sizeofSmall, sizeofSmallMut, getSizeofSmallMut,
   copyArr, copySmall)

-- Entry-style differential corpus for the W2-R2 array-size/copy slice plus
-- the W2-SHRINK small-array shrink. Each arm recomputes one corpus case
-- purely (runRW# inside, no IO/Show) and returns its Int# value; the
-- launcher prints it. Arms mirror ArraySizeSliceNativeMain line for line,
-- including the shrunkSmall arm block (shrinkSmallMutableArray# is now
-- implemented; the primop is applied directly as in the native block, so no
-- ArraySizeSlice wrapper is needed). Native corpus (42 lines) stays
-- unchanged; the differential compares all 42 case values. A --io Main
-- cannot link yet either: Show/putStrLn need ghc-internal units outside
-- the program (startup-hello scope).
--
-- Arms 0-5/6-11/12-17/18-23/24-29: the five size queries over lengths
-- [0,1,2,3,7,100]. Arms 30-52: copy destination elements in corpus order
-- (copyArrFull x3, copyArrSlice x5, copyArrOverlap x5, copyArrZero x3,
-- copySmallFull x3, copySmallSlice x4). Arms 53-58: the shrunkSmall queried
-- sizes over lengths [0,1,2,3,7,100] (n = 0 shrinks 1 to 0, else n to n-1).

{-# NOINLINE lenOf #-}
lenOf :: Int# -> Int#
lenOf i = case i of
  0# -> 0#
  1# -> 1#
  2# -> 2#
  3# -> 3#
  _ -> case i of
    4# -> 7#
    _ -> 100#

{-# NOINLINE frozenArrI #-}
frozenArrI :: Int# -> Int#
frozenArrI n# = case runRW# (\s0 ->
  case newArray# n# (0 :: Int) s0 of
    (# s1, marr #) -> case unsafeFreezeArray# marr s1 of
      (# s2, arr #) -> case sizeofArr arr of
        sz# -> (# s2, sz# #)) of
  (# _, r# #) -> r#

{-# NOINLINE mutableArrI #-}
mutableArrI :: Int# -> Int#
mutableArrI n# = case runRW# (\s0 ->
  case newArray# n# (0 :: Int) s0 of
    (# s1, marr #) -> case sizeofMut marr of
      sz# -> (# s1, sz# #)) of
  (# _, r# #) -> r#

{-# NOINLINE frozenSmallI #-}
frozenSmallI :: Int# -> Int#
frozenSmallI n# = case runRW# (\s0 ->
  case newSmallArray# n# (0 :: Int) s0 of
    (# s1, marr #) -> case unsafeFreezeSmallArray# marr s1 of
      (# s2, arr #) -> case sizeofSmall arr of
        sz# -> (# s2, sz# #)) of
  (# _, r# #) -> r#

{-# NOINLINE mutableSmallI #-}
mutableSmallI :: Int# -> Int#
mutableSmallI n# = case runRW# (\s0 ->
  case newSmallArray# n# (0 :: Int) s0 of
    (# s1, marr #) -> case sizeofSmallMut marr of
      sz# -> (# s1, sz# #)) of
  (# _, r# #) -> r#

{-# NOINLINE getSmallI #-}
getSmallI :: Int# -> Int#
getSmallI n# = case runRW# (\s0 ->
  case newSmallArray# n# (0 :: Int) s0 of
    (# s1, marr #) -> case getSizeofSmallMut marr s1 of
      (# s2, sz# #) -> (# s2, sz# #)) of
  (# _, r# #) -> r#

{-# NOINLINE copyArrFullAt #-}
copyArrFullAt :: Int# -> Int#
copyArrFullAt j# = case runRW# (\s0 ->
  case newArray# 3# (10 :: Int) s0 of { (# s1, smut #) ->
  case unsafeFreezeArray# smut s1 of { (# s2, sarr #) ->
  case newArray# 3# (0 :: Int) s2 of { (# s3, dmut #) ->
  case copyArr sarr 0# dmut 0# 3# s3 of { s4 ->
  case readArray# dmut j# s4 of { (# s5, a #) ->
  case a of I# v# -> (# s5, v# #) } } } } }) of
  (# _, r# #) -> r#

{-# NOINLINE copyArrSliceAt #-}
copyArrSliceAt :: Int# -> Int#
copyArrSliceAt j# = case runRW# (\s0 ->
  case newArray# 5# (10 :: Int) s0 of { (# s1, smut #) ->
  case unsafeFreezeArray# smut s1 of { (# s2, sarr #) ->
  case newArray# 5# (0 :: Int) s2 of { (# s3, dmut #) ->
  case copyArr sarr 1# dmut 2# 2# s3 of { s4 ->
  case readArray# dmut j# s4 of { (# s5, a #) ->
  case a of I# v# -> (# s5, v# #) } } } } }) of
  (# _, r# #) -> r#

{-# NOINLINE copyArrOverlapAt #-}
copyArrOverlapAt :: Int# -> Int#
copyArrOverlapAt j# = case runRW# (\s0 ->
  case newArray# 5# (10 :: Int) s0 of { (# s1, smut #) ->
  case unsafeFreezeArray# smut s1 of { (# s2, sarr #) ->
  case newArray# 5# (0 :: Int) s2 of { (# s3, dmut #) ->
  case copyArr sarr 0# dmut 2# 3# s3 of { s4 ->
  case readArray# dmut j# s4 of { (# s5, a #) ->
  case a of I# v# -> (# s5, v# #) } } } } }) of
  (# _, r# #) -> r#

{-# NOINLINE copyArrZeroAt #-}
copyArrZeroAt :: Int# -> Int#
copyArrZeroAt j# = case runRW# (\s0 ->
  case newArray# 3# (10 :: Int) s0 of { (# s1, smut #) ->
  case unsafeFreezeArray# smut s1 of { (# s2, sarr #) ->
  case newArray# 3# (7 :: Int) s2 of { (# s3, dmut #) ->
  case copyArr sarr 1# dmut 1# 0# s3 of { s4 ->
  case readArray# dmut j# s4 of { (# s5, a #) ->
  case a of I# v# -> (# s5, v# #) } } } } }) of
  (# _, r# #) -> r#

{-# NOINLINE copySmallFullAt #-}
copySmallFullAt :: Int# -> Int#
copySmallFullAt j# = case runRW# (\s0 ->
  case newSmallArray# 3# (10 :: Int) s0 of { (# s1, smut #) ->
  case unsafeFreezeSmallArray# smut s1 of { (# s2, sarr #) ->
  case newSmallArray# 3# (0 :: Int) s2 of { (# s3, dmut #) ->
  case copySmall sarr 0# dmut 0# 3# s3 of { s4 ->
  case readSmallArray# dmut j# s4 of { (# s5, a #) ->
  case a of I# v# -> (# s5, v# #) } } } } }) of
  (# _, r# #) -> r#

{-# NOINLINE copySmallSliceAt #-}
copySmallSliceAt :: Int# -> Int#
copySmallSliceAt j# = case runRW# (\s0 ->
  case newSmallArray# 4# (10 :: Int) s0 of { (# s1, smut #) ->
  case unsafeFreezeSmallArray# smut s1 of { (# s2, sarr #) ->
  case newSmallArray# 4# (0 :: Int) s2 of { (# s3, dmut #) ->
  case copySmall sarr 1# dmut 1# 2# s3 of { s4 ->
  case readSmallArray# dmut j# s4 of { (# s5, a #) ->
  case a of I# v# -> (# s5, v# #) } } } } }) of
  (# _, r# #) -> r#

{-# NOINLINE shrunkTo #-}
shrunkTo :: Int# -> Int# -> Int#
shrunkTo start# newLen# = case runRW# (\s0 ->
  case newSmallArray# start# (0 :: Int) s0 of
    (# s1, marr #) -> case shrinkSmallMutableArray# marr newLen# s1 of
      s2 -> case getSizeofSmallMut marr s2 of
        (# s3, sz# #) -> (# s3, sz# #)) of
  (# _, r# #) -> r#

{-# NOINLINE shrunkSmallI #-}
shrunkSmallI :: Int# -> Int#
shrunkSmallI n# = case n# of
  0# -> shrunkTo 1# 0#
  _ -> shrunkTo n# (n# -# 1#)

entry :: Int# -> Int#
entry n = case n of
  0# -> frozenArrI (lenOf 0#)
  1# -> frozenArrI (lenOf 1#)
  2# -> frozenArrI (lenOf 2#)
  3# -> frozenArrI (lenOf 3#)
  4# -> frozenArrI (lenOf 4#)
  5# -> frozenArrI (lenOf 5#)
  6# -> mutableArrI (lenOf 0#)
  7# -> mutableArrI (lenOf 1#)
  8# -> mutableArrI (lenOf 2#)
  9# -> mutableArrI (lenOf 3#)
  10# -> mutableArrI (lenOf 4#)
  11# -> mutableArrI (lenOf 5#)
  12# -> frozenSmallI (lenOf 0#)
  13# -> frozenSmallI (lenOf 1#)
  14# -> frozenSmallI (lenOf 2#)
  15# -> frozenSmallI (lenOf 3#)
  16# -> frozenSmallI (lenOf 4#)
  17# -> frozenSmallI (lenOf 5#)
  18# -> mutableSmallI (lenOf 0#)
  19# -> mutableSmallI (lenOf 1#)
  20# -> mutableSmallI (lenOf 2#)
  21# -> mutableSmallI (lenOf 3#)
  22# -> mutableSmallI (lenOf 4#)
  23# -> mutableSmallI (lenOf 5#)
  24# -> getSmallI (lenOf 0#)
  25# -> getSmallI (lenOf 1#)
  26# -> getSmallI (lenOf 2#)
  27# -> getSmallI (lenOf 3#)
  28# -> getSmallI (lenOf 4#)
  29# -> getSmallI (lenOf 5#)
  30# -> copyArrFullAt 0#
  31# -> copyArrFullAt 1#
  32# -> copyArrFullAt 2#
  33# -> copyArrSliceAt 0#
  34# -> copyArrSliceAt 1#
  35# -> copyArrSliceAt 2#
  36# -> copyArrSliceAt 3#
  37# -> copyArrSliceAt 4#
  38# -> copyArrOverlapAt 0#
  39# -> copyArrOverlapAt 1#
  40# -> copyArrOverlapAt 2#
  41# -> copyArrOverlapAt 3#
  42# -> copyArrOverlapAt 4#
  43# -> copyArrZeroAt 0#
  44# -> copyArrZeroAt 1#
  45# -> copyArrZeroAt 2#
  46# -> copySmallFullAt 0#
  47# -> copySmallFullAt 1#
  48# -> copySmallFullAt 2#
  49# -> copySmallSliceAt 0#
  50# -> copySmallSliceAt 1#
  51# -> copySmallSliceAt 2#
  52# -> copySmallSliceAt 3#
  53# -> shrunkSmallI (lenOf 0#)
  54# -> shrunkSmallI (lenOf 1#)
  55# -> shrunkSmallI (lenOf 2#)
  56# -> shrunkSmallI (lenOf 3#)
  57# -> shrunkSmallI (lenOf 4#)
  58# -> shrunkSmallI (lenOf 5#)
  _ -> -1#
