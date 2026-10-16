-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Pinned compact size/resize acceptance mirror (Goal 0028 bounded slice).
--
-- Pure Haskell mirror of the exact pinned allocation-size/resize algorithm
-- ('CompactBlockAccounting' on the JVM side) for LATER leased native/JVM
-- qualification. Pinned inputs: @rts/sm/CNF.c:367-527@ (new/resize/autosize),
-- @rts/sm/BlockAlloc.c:528-541@ (megablock-group path),
-- @rts/include/rts/storage/Block.h:234-245@ (group sizing macros).
--
-- Contract: 4096-byte blocks; new overhead 104; resize overhead 24; 252-block
-- clamp; allocator size (blocks * 4096), never used bytes; resize always
-- appends. Overflow and heap-bound (@>= 2147483647@ blocks) refusals are
-- encoded as @-1@ (the JVM helper throws instead). Out of range 'entry'
-- indices return @-2@.
--
-- Full compact graph copy, static provenance, publication/import lifetimes,
-- and nursery placement stay explicit out-of-scope dependencies. Never claim
-- compact primops implemented from size checks.
module CompactSizeEntry
  ( entry
  , blockSize
  , blockRoundUp
  , newOverhead
  , resizeOverhead
  , blocksPerMblock
  , maxAligned
  , maxAutoWords
  , newAligned
  , newBlocks
  , resizeAligned
  , resizeBlocks
  , autoNext
  , mblocksFor
  , groupFor
  , allocatedFor
  , inventoryFor
  ) where

import GHC.Exts

blockSize :: Int
blockSize = 4096

newOverhead :: Int
newOverhead = 104

resizeOverhead :: Int
resizeOverhead = 24

blocksPerMblock :: Int
blocksPerMblock = 252

maxAligned :: Int
maxAligned = 1032192

maxAutoWords :: Int
maxAutoWords = 129024

heapBound :: Integer
heapBound = 2147483647

intMax :: Integer
intMax = toInteger (maxBound :: Int)

roundUp :: Integer -> Integer
roundUp n = ((n + 4095) `quot` 4096) * 4096

clampMax :: Integer -> Int
clampMax r = if r >= 1032192 then 1032192 else fromInteger r

-- | Block round-up with fail-closed overflow encoded as @-1@.
blockRoundUp :: Int -> Int
blockRoundUp n
  | n < 0 = -1
  | toInteger n > intMax - 4095 = -1
  | otherwise = fromInteger (roundUp (toInteger n))

-- | Pinned @compactNew@ request size with 252-block clamp.
newAligned :: Int -> Int
newAligned n
  | n < 0 = -1
  | toInteger n > intMax - 104 = -1
  | otherwise = clampMax (roundUp (toInteger n + 104))

newBlocks :: Int -> Int
newBlocks n = case newAligned n of
  -1 -> -1
  a -> a `quot` 4096

-- | Pinned @compactResize@ request size with 252-block clamp.
resizeAligned :: Int -> Int
resizeAligned n
  | n < 0 = -1
  | toInteger n > intMax - 24 = -1
  | otherwise = clampMax (roundUp (toInteger n + 24))

resizeBlocks :: Int -> Int
resizeBlocks n = case resizeAligned n of
  -1 -> -1
  a -> a `quot` 4096

-- | Pinned autosize @max(auto*8, round(sizeW*8+24))@, unclamped.
autoNext :: Int -> Int -> Int
autoNext autoW sizeW
  | autoW < 0 || sizeW < 0 = -1
  | autoW `rem` 512 /= 0 = -1
  | toInteger autoW > intMax `quot` 8 = -1
  | toInteger sizeW > intMax `quot` 8 = -1
  | toInteger sizeW * 8 + 24 > intMax = -1
  | otherwise =
      let autoB = toInteger autoW * 8
          need = roundUp (toInteger sizeW * 8 + 24)
      in fromInteger (if autoB >= need then autoB else need)

mblockRoundUp :: Integer -> Integer
mblockRoundUp n = ((n + 1048575) `quot` 1048576) * 1048576

-- | Pinned @BLOCKS_TO_MBLOCKS@ with heap-bound refusal as @-1@.
mblocksFor :: Int -> Int
mblocksFor n
  | n <= 0 = -1
  | toInteger n >= heapBound = -1
  | n <= 252 = 1
  | otherwise =
      let excess = (toInteger n - 252) * 4096
      in fromInteger (1 + mblockRoundUp excess `quot` 1048576)

groupFor :: Int -> Int
groupFor m
  | m <= 0 = -1
  | otherwise = 252 + (m - 1) * 256

-- | Raw @bd->blocks@ after @allocGroup(n)@.
allocatedFor :: Int -> Int
allocatedFor n = case mblocksFor n of
  -1 -> -1
  m -> if n <= 252 then n else groupFor m

-- | Adjusted inventory count (@mblocks * 252@ past one megablock).
inventoryFor :: Int -> Int
inventoryFor n = case mblocksFor n of
  -1 -> -1
  m -> if n <= 252 then n else m * 252

-- | Acceptance vector for later leased native/JVM qualification.
-- Indices 0..19 cover positive, boundary, clamp, megablock-group,
-- repeated zero-resize, allocator-not-used, and refusal sentinels.
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  0# -> case newAligned 0 of a -> intToInt# a
  1# -> case newBlocks 3993 of a -> intToInt# a
  2# -> case newAligned 1032089 of a -> intToInt# a
  3# -> case resizeAligned 0 of a -> intToInt# a
  4# -> case resizeBlocks 4073 of a -> intToInt# a
  5# -> case resizeAligned 1032169 of a -> intToInt# a
  6# -> case autoNext 512 1000 of a -> intToInt# a
  7# -> case autoNext 512 200000 of a -> intToInt# a
  8# -> case mblocksFor 253 of a -> intToInt# a
  9# -> case groupFor 2 of a -> intToInt# a
  10# -> case allocatedFor 253 of a -> intToInt# a
  11# -> case inventoryFor 253 of a -> intToInt# a
  12# -> case inventoryFor 509 of a -> intToInt# a
  13# -> case newBlocks 0 + 5 * resizeBlocks 0 of a -> intToInt# a
  14# -> case newBlocks 10000000 + resizeBlocks 0 of a -> intToInt# a
  15# -> case newBlocks 0 + allocatedFor (autoNext 512 200000 `quot` 4096) of a -> intToInt# a
  16# -> case newBlocks 0 + inventoryFor (autoNext 512 200000 `quot` 4096) of a -> intToInt# a
  17# -> case newAligned maxBound of a -> intToInt# a
  18# -> case mblocksFor 2147483647 of a -> intToInt# a
  19# -> case newBlocks 100 * 4096 of a -> intToInt# a
  _# -> -2#

intToInt# :: Int -> Int#
intToInt# (I# i) = i
