-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
module Main (main) where

import GHC.Exts (Int8#, Int16#, Int32#, quotInt8#, remInt8#,
                 quotInt16#, remInt16#, quotInt32#, remInt32#)
import GHC.Int (Int8 (I8#), Int16 (I16#), Int32 (I32#))

-- Actual direct primop workers; NOINLINE is not captured-shape or routing
-- evidence. Native/JAR/exports remain UNRUN. All raw zero and min/-1 cases
-- are excluded from this fixture, independently at each width.
{-# NOINLINE rawQuotInt8 #-}
rawQuotInt8 :: Int8# -> Int8# -> Int8#
rawQuotInt8 x y = quotInt8# x y

{-# NOINLINE observeQuot8 #-}
observeQuot8 :: Int8 -> Int8 -> Int8
observeQuot8 (I8# x) (I8# y) = I8# (rawQuotInt8 x y)

{-# NOINLINE rawRemInt8 #-}
rawRemInt8 :: Int8# -> Int8# -> Int8#
rawRemInt8 x y = remInt8# x y

{-# NOINLINE observeRem8 #-}
observeRem8 :: Int8 -> Int8 -> Int8
observeRem8 (I8# x) (I8# y) = I8# (rawRemInt8 x y)

{-# NOINLINE rawQuotInt16 #-}
rawQuotInt16 :: Int16# -> Int16# -> Int16#
rawQuotInt16 x y = quotInt16# x y

{-# NOINLINE observeQuot16 #-}
observeQuot16 :: Int16 -> Int16 -> Int16
observeQuot16 (I16# x) (I16# y) = I16# (rawQuotInt16 x y)

{-# NOINLINE rawRemInt16 #-}
rawRemInt16 :: Int16# -> Int16# -> Int16#
rawRemInt16 x y = remInt16# x y

{-# NOINLINE observeRem16 #-}
observeRem16 :: Int16 -> Int16 -> Int16
observeRem16 (I16# x) (I16# y) = I16# (rawRemInt16 x y)

{-# NOINLINE rawQuotInt32 #-}
rawQuotInt32 :: Int32# -> Int32# -> Int32#
rawQuotInt32 x y = quotInt32# x y

{-# NOINLINE observeQuot32 #-}
observeQuot32 :: Int32 -> Int32 -> Int32
observeQuot32 (I32# x) (I32# y) = I32# (rawQuotInt32 x y)

{-# NOINLINE rawRemInt32 #-}
rawRemInt32 :: Int32# -> Int32# -> Int32#
rawRemInt32 x y = remInt32# x y

{-# NOINLINE observeRem32 #-}
observeRem32 :: Int32 -> Int32 -> Int32
observeRem32 (I32# x) (I32# y) = I32# (rawRemInt32 x y)

pairs :: (Bounded a, Num a) => [(a,a)]
pairs = [(0,1), (7,3), (-7,3), (7,-3), (-7,-3), (3,7),
         (minBound,1), (minBound,3), (minBound,-3), (maxBound,1),
         (maxBound,-1), (maxBound,3), (minBound,minBound), (maxBound,minBound)]

main :: IO ()
main = do
  mapM_ (\(x,y) -> print ("int8", x,y,observeQuot8 x y,observeRem8 x y))
    (pairs :: [(Int8,Int8)])
  mapM_ (\(x,y) -> print ("int16", x,y,observeQuot16 x y,observeRem16 x y))
    (pairs :: [(Int16,Int16)])
  mapM_ (\(x,y) -> print ("int32", x,y,observeQuot32 x y,observeRem32 x y))
    (pairs :: [(Int32,Int32)])
