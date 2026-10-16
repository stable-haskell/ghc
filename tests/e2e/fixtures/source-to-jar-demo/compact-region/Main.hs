-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO (..))

-- Empty-region compact predicates through the real primops (the
-- CompactRegionEntry discipline in tests/primops/fixtures/compact-region/):
-- NOINLINE helpers plus literal Word# sizes keep every size a runtime
-- compactNew#/compactResize#/compactSize# call at -O0 and -O1. Only the
-- three empty-region primops appear here; graph operations
-- (add/contains/fixup/sharing, block walks, allocation) are outside
-- this acceptance (their own compact-graph slice) and not exercised here.
{-# NOINLINE newSize #-}
newSize :: Word# -> IO Int
newSize req = IO $ \s0 -> case compactNew# req s0 of
  (# s1, c #) -> case compactSize# c s1 of
    (# s2, w #) -> (# s2, I# (word2Int# w) #)

-- Size after one resize of a fresh new0 region.
{-# NOINLINE resizeSize #-}
resizeSize :: Word# -> IO Int
resizeSize req = IO $ \s0 -> case compactNew# 0## s0 of
  (# s1, c #) -> case compactResize# c req s1 of
    s2 -> case compactSize# c s2 of
      (# s3, w #) -> (# s3, I# (word2Int# w) #)

-- Pinned chain: new0 -> resize0 -> resize0.
{-# NOINLINE chainSize #-}
chainSize :: IO Int
chainSize = IO $ \s0 -> case compactNew# 0## s0 of
  (# s1, c #) -> case compactResize# c 0## s1 of
    s2 -> case compactResize# c 0## s2 of
      s3 -> case compactSize# c s3 of
        (# s4, w #) -> (# s4, I# (word2Int# w) #)

-- Independence: two fresh regions, resize the first, size both.
{-# NOINLINE indepSizes #-}
indepSizes :: IO (Int, Int)
indepSizes = IO $ \s0 -> case compactNew# 0## s0 of
  (# s1, a #) -> case compactNew# 0## s1 of
    (# s2, b #) -> case compactResize# a 0## s2 of
      s3 -> case compactSize# a s3 of
        (# s4, wa #) -> case compactSize# b s4 of
          (# s5, wb #) -> (# s5, (I# (word2Int# wa), I# (word2Int# wb)) #)

-- Shrink still appends: a clamped region plus one 2-block group.
{-# NOINLINE shrinkSize #-}
shrinkSize :: IO Int
shrinkSize = IO $ \s0 -> case compactNew# 10000000## s0 of
  (# s1, c #) -> case compactResize# c 4073## s1 of
    s2 -> case compactSize# c s2 of
      (# s3, w #) -> (# s3, I# (word2Int# w) #)

main :: IO ()
main = do
  sNew0 <- newSize 0##
  sResize0 <- resizeSize 0##
  sChain <- chainSize
  (sIndepA, sIndepB) <- indepSizes
  sNewDown <- newSize 3992##
  sNewUp <- newSize 3993##
  sResizeDown <- resizeSize 4072##
  sResizeUp <- resizeSize 4073##
  sClampNew <- newSize 10000000##
  sClampResize <- resizeSize 50000000##
  sShrink <- shrinkSize
  sUnused <- newSize 100##
  -- Pinned empty-region values: the CompactRegionCheck chain and the
  -- differential CompactRegionEntry arms. Each failed predicate has a
  -- distinct error label and must fail the run.
  if sNew0 /= 4096
    then error "compact:new0-size"
    else if sResize0 /= 8192
      then error "compact:resize0-size"
      else if sChain /= 12288
        then error "compact:chain-size"
        else if sIndepA /= 8192
          then error "compact:indep-resized"
          else if sIndepB /= 4096
            then error "compact:indep-untouched"
            else if sNewDown /= 4096
              then error "compact:new-round-down"
              else if sNewUp /= 8192
                then error "compact:new-round-up"
                else if sResizeDown /= 8192
                  then error "compact:resize-round-down"
                  else if sResizeUp /= 12288
                    then error "compact:resize-round-up"
                    else if sClampNew /= 1032192
                      then error "compact:new-clamp"
                      else if sClampResize /= 1036288
                        then error "compact:resize-clamp"
                        else if sShrink /= 1040384
                          then error "compact:shrink-appends"
                          else if sUnused /= 4096
                            then error "compact:allocator-not-used"
                            else putStrLn "compact:ok"
