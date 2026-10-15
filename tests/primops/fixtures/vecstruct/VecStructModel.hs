-- SPDX-License-Identifier: Apache-2.0
-- | Hand scalar model of the SIMD struct primops (Goal 0024 SIMD-S1).
--
-- Pure Haskell reference for the 5 struct templates over the 30
-- @ALL_VECTOR_TYPES@: broadcast, pack, unpack, insert, shuffle. Integer
-- and word lanes are unbounded 'Integer's with explicit truncation
-- (low @elemBits@ kept, then sign- or zero-extended); float lanes are
-- 'Float' widened exactly to 'Double', double lanes 'Double'.
--
-- The 30 observers mirror @VecStructSlice@ observer-for-observer (same
-- lane-value functions of the input, same shuffle mask, same checksum
-- combination), so the coordinator differential
-- model-vs-native-slice validates this model against GHC itself, and
-- slice-vs-JVM validates the emitters. Shuffle select rule (pinned GHC
-- rev @2c2ebfa8@, @primops.txt.pp@ concatenation wording, @doShuffleOp@,
-- LLVM @shufflevector@, executable @int64x2_shuffle@): result lane @i@
-- is @(x ++ y) !! idx[i]@.
module VecStructModel
  ( VecKind(..)
  , allKinds
  , canon
  , wrap64
  , shuffleMask
  , insertIndex
  , obsModel
  , obsModelF
  , entryModel
  ) where

import Data.Bits ((.&.), testBit)

-- | One vector type: lane count, element width, signedness, float-ness.
data VecKind = VecKind
  { kindName :: String
  , lanes :: Int
  , elemBits :: Int
  , signed :: Bool
  , isFloat :: Bool
  } deriving (Show, Eq)

-- | The 30 pinned @ALL_VECTOR_TYPES@ in order.
allKinds :: [VecKind]
allKinds =
  [ VecKind "Int8X16" 16 8 True False
  , VecKind "Int16X8" 8 16 True False
  , VecKind "Int32X4" 4 32 True False
  , VecKind "Int64X2" 2 64 True False
  , VecKind "Int8X32" 32 8 True False
  , VecKind "Int16X16" 16 16 True False
  , VecKind "Int32X8" 8 32 True False
  , VecKind "Int64X4" 4 64 True False
  , VecKind "Int8X64" 64 8 True False
  , VecKind "Int16X32" 32 16 True False
  , VecKind "Int32X16" 16 32 True False
  , VecKind "Int64X8" 8 64 True False
  , VecKind "Word8X16" 16 8 False False
  , VecKind "Word16X8" 8 16 False False
  , VecKind "Word32X4" 4 32 False False
  , VecKind "Word64X2" 2 64 False False
  , VecKind "Word8X32" 32 8 False False
  , VecKind "Word16X16" 16 16 False False
  , VecKind "Word32X8" 8 32 False False
  , VecKind "Word64X4" 4 64 False False
  , VecKind "Word8X64" 64 8 False False
  , VecKind "Word16X32" 32 16 False False
  , VecKind "Word32X16" 16 32 False False
  , VecKind "Word64X8" 8 64 False False
  , VecKind "FloatX4" 4 32 True True
  , VecKind "DoubleX2" 2 64 True True
  , VecKind "FloatX8" 8 32 True True
  , VecKind "DoubleX4" 4 64 True True
  , VecKind "FloatX16" 16 32 True True
  , VecKind "DoubleX8" 8 64 True True
  ]

-- | Canonical lane value: low @elemBits@ kept, then sign/zero-extended.
canon :: VecKind -> Integer -> Integer
canon k v
  | elemBits k == 64 = v
  | otherwise =
      let m = v .&. ((2 ^ elemBits k) - 1)
      in if signed k && testBit m (elemBits k - 1)
         then m - 2 ^ elemBits k
         else m

-- | Signed 64-bit wrap (the 'Int#' arithmetic model).
wrap64 :: Integer -> Integer
wrap64 v =
  let m = v .&. 0xFFFFFFFFFFFFFFFF
  in if testBit m 63 then m - 2 ^ (64 :: Int) else m

-- | Shuffle mask shared by model and slice: @(2*i+1) mod 2N@, a
-- deterministic spread hitting both halves for every N.
shuffleMask :: VecKind -> [Int]
shuffleMask k = [ (2 * i + 1) `mod` (2 * lanes k) | i <- [0 .. lanes k - 1] ]

-- | Insert position shared by model and slice (a compile-time literal
-- in the slice).
insertIndex :: VecKind -> Int
insertIndex k = if lanes k > 3 then 3 else lanes k - 1

broadcastM :: VecKind -> Integer -> [Integer]
broadcastM k s = replicate (lanes k) (canon k s)

packM :: VecKind -> [Integer] -> [Integer]
packM k xs = map (canon k) (take (lanes k) xs)

insertM :: VecKind -> [Integer] -> Integer -> Int -> [Integer]
insertM k v s i =
  let (pre, _: post) = splitAt i v
  in pre ++ [canon k s] ++ post

shuffleM :: VecKind -> [Integer] -> [Integer] -> [Int] -> [Integer]
shuffleM k x y idx = map (\s -> (x ++ y) !! s) idx

-- | Integer/word observer chain for input @n@: broadcast, insert, pack,
-- unpack-sums, shuffle-sum, combined checksum. Mirrors the slice.
obsModel :: VecKind -> Integer -> Integer
obsModel k n =
  let s j = canon k (wrap64 (n + fromIntegral j))
      b = broadcastM k (s 0)
      i = insertM k b (s 1) (insertIndex k)
      p = packM k [s j | j <- [0 .. lanes k - 1]]
      sb = sum b
      si = sum i
      sp = sum p
      h = shuffleM k b p (shuffleMask k)
      sh = sum h
  in wrap64 (sb + 3 * si + 5 * sp + 7 * sh)

-- Float model: lanes computed in the lane type, sums folded left in the
-- lane type (the exact slice evaluation order), converted by C-style
-- truncation (in range: small exact values only).
narrowF :: VecKind -> Double -> Double
narrowF k v
  | kindName k `elem` ["FloatX4", "FloatX8", "FloatX16"] =
      realToFrac (realToFrac v :: Float)
  | otherwise = v

obsModelF :: VecKind -> Integer -> Integer
obsModelF k n =
  let s j = narrowF k (fromInteger n + fromIntegral j + 0.5)
      b = replicate (lanes k) (s 0)
      (pre, _: post) = splitAt (insertIndex k) b
      i = pre ++ [s 1] ++ post
      p = [s j | j <- [0 .. lanes k - 1]]
      sb = foldl (+) 0 b
      si = foldl (+) 0 i
      sp = foldl (+) 0 p
      h = map (\s_ -> (b ++ p) !! s_) (shuffleMask k)
      sh = foldl (+) 0 h
      c x = toInteger (truncate x :: Integer)
  in wrap64 (c sb + 3 * c si + 5 * c sp + 7 * c sh)

-- | Combined entry checksum over all 30 observers.
entryModel :: Integer -> Integer
entryModel n = wrap64 (sum [ obs k n | k <- allKinds ])
  where
    obs k = if isFloat k then obsModelF k else obsModel k
