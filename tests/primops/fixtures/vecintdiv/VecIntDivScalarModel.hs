-- SPDX-License-Identifier: Apache-2.0
-- | Width-aware scalar oracle for the SIMD integral quot/rem slice.
--
-- Sources only: the pinned native backend rejects vector quot/rem on AArch64,
-- so this pure model (exact 'Integer' arithmetic, no vector primops) is the
-- differential baseline for the JVM vector outputs on decided defined rows.
-- Lane values are exact integers in canonical range (signed or unsigned).
module VecIntDivScalarModel
  ( Kind(..)
  , kinds
  , canonical
  , laneMin
  , laneMax
  , inputRows
  , expectQuotRem
  , checkIdentity
  , basePairs
  ) where

-- | One concrete integral vector kind.
data Kind = Kind
  { kName :: String
  , kWidth :: Int
  , kSigned :: Bool
  , kLanes :: Int
  } deriving (Show, Eq)

-- | The 24 INT_VECTOR_TYPES kinds (128/256/512-bit lane counts).
kinds :: [Kind]
kinds =
  [ Kind "Int8X16" 8 True 16, Kind "Int8X32" 8 True 32, Kind "Int8X64" 8 True 64
  , Kind "Int16X8" 16 True 8, Kind "Int16X16" 16 True 16, Kind "Int16X32" 16 True 32
  , Kind "Int32X4" 32 True 4, Kind "Int32X8" 32 True 8, Kind "Int32X16" 32 True 16
  , Kind "Int64X2" 64 True 2, Kind "Int64X4" 64 True 4, Kind "Int64X8" 64 True 8
  , Kind "Word8X16" 8 False 16, Kind "Word8X32" 8 False 32, Kind "Word8X64" 8 False 64
  , Kind "Word16X8" 16 False 8, Kind "Word16X16" 16 False 16, Kind "Word16X32" 16 False 32
  , Kind "Word32X4" 32 False 4, Kind "Word32X8" 32 False 8, Kind "Word32X16" 32 False 16
  , Kind "Word64X2" 64 False 2, Kind "Word64X4" 64 False 4, Kind "Word64X8" 64 False 8
  ]

-- | Canonical value in lane range (modular wrap, sign per kind).
canonical :: Kind -> Integer -> Integer
canonical k v =
  let m = 2 ^ kWidth k
      r = v `mod` m
  in if kSigned k && r >= 2 ^ (kWidth k - 1) then r - m else r

-- | Canonical lane minimum (signed MIN, unsigned 0).
laneMin :: Kind -> Integer
laneMin k = if kSigned k then -(2 ^ (kWidth k - 1)) else 0

-- | Canonical lane maximum.
laneMax :: Kind -> Integer
laneMax k = if kSigned k then 2 ^ (kWidth k - 1) - 1 else 2 ^ kWidth k - 1

-- | Input rows for bases (a,b). Shared row contract (see VecIntDivVector):
-- lane 0 is MIN/1; lanes 1..min(3,N-1) continue [MIN/2, MAX/-1 signed |
-- MAX/MAX unsigned, 0/1]; lane N-1 is always varying; every other lane i is
-- x = wrap(3a+7i+(odd?0x51:0)), y = nz(wrap(3b+5i+1+(odd?0x23:0))), nz(0) = 1.
-- No zero-divisor lane is ever produced here.
inputRows :: Kind -> Integer -> Integer -> ([Integer], [Integer])
inputRows k a b = (map fst lanes, map snd lanes)
  where
    n = kLanes k
    nb = min 4 (n - 1)
    boundary =
      [ (laneMin k, 1)
      , (laneMin k, 2)
      , (laneMax k, if kSigned k then -1 else laneMax k)
      , (0, 1)
      ]
    lanes = [ if i < nb then boundary !! i else varying i | i <- [0 .. n - 1] ]
    varying i =
      let oddC c = if odd i then c else 0
          x = canonical k (3 * a + 7 * fromIntegral i + oddC 0x51)
          y0 = canonical k (3 * b + 5 * fromIntegral i + 1 + oddC 0x23)
      in (x, if y0 == 0 then 1 else y0)

-- | Truncated quot/rem per lane, wrapped to the lane width. 'quot'/'rem'
-- round toward zero with a dividend-signed remainder, matching the frozen
-- JVM lane semantics (including signed MIN/-1 width wrap).
expectQuotRem :: Kind -> [Integer] -> [Integer] -> ([Integer], [Integer])
expectQuotRem k xs ys = (qs, rs)
  where
    qs = [ canonical k (x `quot` y) | (x, y) <- zip xs ys ]
    rs = [ canonical k (x `rem` y) | (x, y) <- zip xs ys ]

-- | True when q*y+r == x holds modulo 2^w on every lane.
checkIdentity :: Kind -> [Integer] -> [Integer] -> [Integer] -> [Integer] -> Bool
checkIdentity k xs ys qs rs =
  and [ (q * y + r) `mod` m == x `mod` m
      | (x, y, q, r) <- zip4 xs ys qs rs
      ]
  where
    m = 2 ^ kWidth k
    zip4 (a:as) (b:bs) (c:cs) (d:ds) = (a, b, c, d) : zip4 as bs cs ds
    zip4 _ _ _ _ = []

-- | Committed base pairs. All arithmetic here is unbounded 'Integer'; the
-- pairs are small enough that the Java check's identical int64 pattern
-- formula agrees bit-for-bit (no 64-bit wrap in 3a+7i+0x51 terms).
basePairs :: [(Integer, Integer)]
basePairs = [(29, -11), (-517, 104729), (0, 1), (-1, -1)]
