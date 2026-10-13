-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.Magic (runRW#)
import ArraySizeSlice

-- W2-R2 differential corpus for the array-size slice. Each line is
-- "<entry> <length> <got>" (shrink lines carry the shrunk length:
-- "<entry> <length> <newLen> <got>"); every got must equal the expected
-- logical length. The integrator compiles this natively with the pinned
-- GHC and diffs the output against the JVM run at wiring time.
--
-- W2-R2 copy continuation: full, slice, overlapping-in-spirit nonalias,
-- and zero-length frozen-source copies. Each copy line prints the full
-- destination tuple; src is uniform 10 (dest init 0, zero-case dest 7).
-- Distinct src/dest objects only (no cross-state alias: native UB).

lengths :: [Int]
lengths = [0, 1, 2, 3, 7, 100]

frozenArr :: Int -> Int
frozenArr (I# n#) = case runRW# (\s0 ->
  case newArray# n# (0 :: Int) s0 of
    (# s1, marr #) -> case unsafeFreezeArray# marr s1 of
      (# s2, arr #) -> case sizeofArr arr of
        sz# -> (# s2, I# sz# #)) of
  (# _, r #) -> r

mutableArr :: Int -> Int
mutableArr (I# n#) = case runRW# (\s0 ->
  case newArray# n# (0 :: Int) s0 of
    (# s1, marr #) -> case sizeofMut marr of
      sz# -> (# s1, I# sz# #)) of
  (# _, r #) -> r

frozenSmall :: Int -> Int
frozenSmall (I# n#) = case runRW# (\s0 ->
  case newSmallArray# n# (0 :: Int) s0 of
    (# s1, marr #) -> case unsafeFreezeSmallArray# marr s1 of
      (# s2, arr #) -> case sizeofSmall arr of
        sz# -> (# s2, I# sz# #)) of
  (# _, r #) -> r

mutableSmall :: Int -> Int
mutableSmall (I# n#) = case runRW# (\s0 ->
  case newSmallArray# n# (0 :: Int) s0 of
    (# s1, marr #) -> case sizeofSmallMut marr of
      sz# -> (# s1, I# sz# #)) of
  (# _, r #) -> r

getSmall :: Int -> Int
getSmall (I# n#) = case runRW# (\s0 ->
  case newSmallArray# n# (0 :: Int) s0 of
    (# s1, marr #) -> case getSizeofSmallMut marr s1 of
      (# s2, sz# #) -> (# s2, I# sz# #)) of
  (# _, r #) -> r

-- Post-shrink logical length via the state-threaded query: shrink an
-- n-array to n-1 (n >= 1), then query. n = 0 shrinks 1 to 0 instead so
-- every corpus length still exercises the shrink path.
shrunkSmall :: Int -> (Int, Int)
shrunkSmall n = (newLen, got)
  where
    (I# start#, I# newLen#) = if n <= 0 then (I# 1#, I# 0#) else case n of I# x# -> (I# x#, I# (x# -# 1#))
    newLen = I# newLen#
    got = case runRW# (\s0 ->
      case newSmallArray# start# (0 :: Int) s0 of
        (# s1, marr #) -> case shrinkSmallMutableArray# marr newLen# s1 of
          s2 -> case getSizeofSmallMut marr s2 of
            (# s3, sz# #) -> (# s3, I# sz# #)) of
      (# _, r #) -> r

copyArrFull :: (Int, Int, Int)
copyArrFull = case runRW# (\s0 ->
  case newArray# 3# (10 :: Int) s0 of { (# s1, smut #) ->
  case unsafeFreezeArray# smut s1 of { (# s2, sarr #) ->
  case newArray# 3# (0 :: Int) s2 of { (# s3, dmut #) ->
  case copyArr sarr 0# dmut 0# 3# s3 of { s4 ->
  case readArray# dmut 0# s4 of { (# s5, a0 #) ->
  case readArray# dmut 1# s5 of { (# s6, a1 #) ->
  case readArray# dmut 2# s6 of { (# s7, a2 #) ->
  (# s7, (a0, a1, a2) #) } } } } } } }) of
  (# _, r #) -> r

copyArrSlice :: (Int, Int, Int, Int, Int)
copyArrSlice = case runRW# (\s0 ->
  case newArray# 5# (10 :: Int) s0 of { (# s1, smut #) ->
  case unsafeFreezeArray# smut s1 of { (# s2, sarr #) ->
  case newArray# 5# (0 :: Int) s2 of { (# s3, dmut #) ->
  case copyArr sarr 1# dmut 2# 2# s3 of { s4 ->
  case readArray# dmut 0# s4 of { (# s5, a0 #) ->
  case readArray# dmut 1# s5 of { (# s6, a1 #) ->
  case readArray# dmut 2# s6 of { (# s7, a2 #) ->
  case readArray# dmut 3# s7 of { (# s8, a3 #) ->
  case readArray# dmut 4# s8 of { (# s9, a4 #) ->
  (# s9, (a0, a1, a2, a3, a4) #) } } } } } } } } }) of
  (# _, r #) -> r

copyArrOverlap :: (Int, Int, Int, Int, Int)
copyArrOverlap = case runRW# (\s0 ->
  case newArray# 5# (10 :: Int) s0 of { (# s1, smut #) ->
  case unsafeFreezeArray# smut s1 of { (# s2, sarr #) ->
  case newArray# 5# (0 :: Int) s2 of { (# s3, dmut #) ->
  case copyArr sarr 0# dmut 2# 3# s3 of { s4 ->
  case readArray# dmut 0# s4 of { (# s5, a0 #) ->
  case readArray# dmut 1# s5 of { (# s6, a1 #) ->
  case readArray# dmut 2# s6 of { (# s7, a2 #) ->
  case readArray# dmut 3# s7 of { (# s8, a3 #) ->
  case readArray# dmut 4# s8 of { (# s9, a4 #) ->
  (# s9, (a0, a1, a2, a3, a4) #) } } } } } } } } }) of
  (# _, r #) -> r

copyArrZero :: (Int, Int, Int)
copyArrZero = case runRW# (\s0 ->
  case newArray# 3# (10 :: Int) s0 of { (# s1, smut #) ->
  case unsafeFreezeArray# smut s1 of { (# s2, sarr #) ->
  case newArray# 3# (7 :: Int) s2 of { (# s3, dmut #) ->
  case copyArr sarr 1# dmut 1# 0# s3 of { s4 ->
  case readArray# dmut 0# s4 of { (# s5, a0 #) ->
  case readArray# dmut 1# s5 of { (# s6, a1 #) ->
  case readArray# dmut 2# s6 of { (# s7, a2 #) ->
  (# s7, (a0, a1, a2) #) } } } } } } }) of
  (# _, r #) -> r

copySmallFull :: (Int, Int, Int)
copySmallFull = case runRW# (\s0 ->
  case newSmallArray# 3# (10 :: Int) s0 of { (# s1, smut #) ->
  case unsafeFreezeSmallArray# smut s1 of { (# s2, sarr #) ->
  case newSmallArray# 3# (0 :: Int) s2 of { (# s3, dmut #) ->
  case copySmall sarr 0# dmut 0# 3# s3 of { s4 ->
  case readSmallArray# dmut 0# s4 of { (# s5, a0 #) ->
  case readSmallArray# dmut 1# s5 of { (# s6, a1 #) ->
  case readSmallArray# dmut 2# s6 of { (# s7, a2 #) ->
  (# s7, (a0, a1, a2) #) } } } } } } }) of
  (# _, r #) -> r

copySmallSlice :: (Int, Int, Int, Int)
copySmallSlice = case runRW# (\s0 ->
  case newSmallArray# 4# (10 :: Int) s0 of { (# s1, smut #) ->
  case unsafeFreezeSmallArray# smut s1 of { (# s2, sarr #) ->
  case newSmallArray# 4# (0 :: Int) s2 of { (# s3, dmut #) ->
  case copySmall sarr 1# dmut 1# 2# s3 of { s4 ->
  case readSmallArray# dmut 0# s4 of { (# s5, a0 #) ->
  case readSmallArray# dmut 1# s5 of { (# s6, a1 #) ->
  case readSmallArray# dmut 2# s6 of { (# s7, a2 #) ->
  case readSmallArray# dmut 3# s7 of { (# s8, a3 #) ->
  (# s8, (a0, a1, a2, a3) #) } } } } } } } }) of
  (# _, r #) -> r

main :: IO ()
main = do
  mapM_ (\n -> putStrLn ("sizeofArr " ++ show n ++ " " ++ show (frozenArr n))) lengths
  mapM_ (\n -> putStrLn ("sizeofMut " ++ show n ++ " " ++ show (mutableArr n))) lengths
  mapM_ (\n -> putStrLn ("sizeofSmall " ++ show n ++ " " ++ show (frozenSmall n))) lengths
  mapM_ (\n -> putStrLn ("sizeofSmallMut " ++ show n ++ " " ++ show (mutableSmall n))) lengths
  mapM_ (\n -> putStrLn ("getSizeofSmallMut " ++ show n ++ " " ++ show (getSmall n))) lengths
  mapM_ (\n -> let (newLen, got) = shrunkSmall n
               in putStrLn ("shrunkSmall " ++ show n ++ " " ++ show newLen ++ " " ++ show got))
    lengths
  putStrLn ("copyArrFull " ++ show copyArrFull)
  putStrLn ("copyArrSlice " ++ show copyArrSlice)
  putStrLn ("copyArrOverlap " ++ show copyArrOverlap)
  putStrLn ("copyArrZero " ++ show copyArrZero)
  putStrLn ("copySmallFull " ++ show copySmallFull)
  putStrLn ("copySmallSlice " ++ show copySmallSlice)
