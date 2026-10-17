-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where

import GHC.Exts
import GHC.IO (IO (..))

-- Addr/index parameters and NOINLINE keep the actual seven primops observable
-- at both optimization levels; no native pointer, write, or FFI is involved.
{-# NOINLINE observe #-}
observe :: Addr# -> Int# -> IO [Int]
observe addr ix = IO $ \s0 ->
  case readInt8OffAddr# addr ix s0 of
    (# s1, i #) -> case readWord8OffAddr# addr ix s1 of
      (# s2, w #) -> case readCharOffAddr# addr ix s2 of
        (# s3, c #) -> case readWord8OffAddrAsChar# addr ix s3 of
          (# s4, wc #) ->
            (# s4, [ I# (int8ToInt# i)
                   , I# (word2Int# (word8ToWord# w))
                   , I# (ord# c)
                   , I# (ord# wc)
                   , I# (int8ToInt# (indexInt8OffAddr# addr ix))
                   , I# (word2Int# (word8ToWord# (indexWord8OffAddr# addr ix)))
                   , I# (ord# (indexWord8OffAddrAsChar# addr ix))
                   ] #)

main :: IO ()
main = mapM_ sample [(0,0), (0,1), (0,2), (0,3), (0,4), (1,1), (3,1), (2,2), (2,-1)]
  where
    sample (I# base, I# ix) =
      observe (plusAddr# "\x00\x7f\x80\xff"# base) ix >>= print
