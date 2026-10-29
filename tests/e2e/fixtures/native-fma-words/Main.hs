-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Exercise direct three-word FMA workers with the fmadd rows from the
-- independent Goal 0024 FloatingFmaSlice oracle. NaNs are class-only.
module Main (main) where

import GHC.Exts

{-# NOINLINE fmaFloatWord #-}
fmaFloatWord :: Float# -> Float# -> Float# -> Float#
fmaFloatWord x# y# z# = fmaddFloat# x# y# z#

{-# NOINLINE fmaDoubleWord #-}
fmaDoubleWord :: Double# -> Double# -> Double# -> Double#
fmaDoubleWord x# y# z# = fmaddDouble# x# y# z#

floatRows :: [(Int, Word, Word, Word)]
floatRows =
  [ (0, 0x40000000, 0x40400000, 0x40800000)
  , (1, 0x3f800001, 0x3f7ffffe, 0xbf800000)
  , (2, 0x00000000, 0x3f800000, 0x80000000)
  , (3, 0x80000000, 0x3f800000, 0x80000000)
  , (4, 0x00800000, 0x3f000000, 0x00000000)
  , (5, 0x00000001, 0x3f000000, 0x00000001)
  , (6, 0x00000001, 0x3f000000, 0x00000000)
  , (7, 0x7f7fffff, 0x40000000, 0xff7fffff)
  , (8, 0x7f800000, 0x3f800000, 0x00000000)
  , (9, 0xff800000, 0x3f800000, 0x00000000)
  , (10, 0x7f800000, 0x00000000, 0x3f800000)
  , (11, 0x7fc12345, 0x3f800000, 0x00000000)
  , (12, 0x3f800000, 0x3f800000, 0xbf800000)
  ]

doubleRows :: [(Int, Word, Word, Word)]
doubleRows =
  [ (26, 0x4000000000000000, 0x4008000000000000, 0x4010000000000000)
  , (27, 0x3ff0000000000001, 0x3feffffffffffffe, 0xbff0000000000000)
  , (28, 0x0000000000000000, 0x3ff0000000000000, 0x8000000000000000)
  , (29, 0x8000000000000000, 0x3ff0000000000000, 0x8000000000000000)
  , (30, 0x0010000000000000, 0x3fe0000000000000, 0x0000000000000000)
  , (31, 0x0000000000000001, 0x3fe0000000000000, 0x0000000000000001)
  , (32, 0x0000000000000001, 0x3fe0000000000000, 0x0000000000000000)
  , (33, 0x7fefffffffffffff, 0x4000000000000000, 0xffefffffffffffff)
  , (34, 0x7ff0000000000000, 0x3ff0000000000000, 0x0000000000000000)
  , (35, 0xfff0000000000000, 0x3ff0000000000000, 0x0000000000000000)
  , (36, 0x7ff0000000000000, 0x0000000000000000, 0x3ff0000000000000)
  , (37, 0x7ff8123456789abc, 0x3ff0000000000000, 0x0000000000000000)
  , (38, 0x3ff0000000000000, 0x3ff0000000000000, 0xbff0000000000000)
  ]

observeFloat :: (Int, Word, Word, Word) -> IO ()
observeFloat (index, W# x#, W# y#, W# z#) =
  case fmaFloatWord (castWord32ToFloat# (wordToWord32# x#))
                    (castWord32ToFloat# (wordToWord32# y#))
                    (castWord32ToFloat# (wordToWord32# z#)) of
    result# -> if isTrue# (neFloat# result# result#)
      then putStrLn (show index ++ " NaN")
      else putStrLn (show index ++ " " ++ show
        (I# (word2Int# (word32ToWord# (castFloatToWord32# result#)))))

observeDouble :: (Int, Word, Word, Word) -> IO ()
observeDouble (index, W# x#, W# y#, W# z#) =
  case fmaDoubleWord (castWord64ToDouble# (wordToWord64# x#))
                     (castWord64ToDouble# (wordToWord64# y#))
                     (castWord64ToDouble# (wordToWord64# z#)) of
    result# -> if isTrue# (result# /=## result#)
      then putStrLn (show index ++ " NaN")
      else putStrLn (show index ++ " " ++ show
        (I# (word2Int# (word64ToWord# (castDoubleToWord64# result#)))))

main :: IO ()
main = do
  mapM_ observeFloat floatRows
  mapM_ observeDouble doubleRows
