-- SPDX-License-Identifier: Apache-2.0
-- | Edge-case row oracle for the SIMD integral quot/rem slice.
--
-- Base-only ('Integer' arithmetic, no vector primops): runnable on any
-- native target. This is the normative definition of the frozen edge
-- row contract shared with 'VecIntDivEdgeVector' (vector probes,
-- blocked-on-producer-adoption) and 'VecIntDivEntry' (febuild entry,
-- blocked-on-producer-adoption):
--
-- * 'MinNeg1': every lane is the extreme quotient (signed @(MIN,-1)@,
--   unsigned @(MAX,1)@, the unsigned extreme-quotient analog: unsigned
--   types have no @MIN/-1@).
-- * 'Trunc': lane @(i,salt)@ cycles a 12-pair truncation table
--   (index @(i+salt) mod 12@; salt rotates the table so every lane
--   pattern stays runtime-varying). Pairs pin truncated division:
--   @7/(-3) == (-2,1)@, @(-7)/3 == (-2,-1)@, remainder takes the
--   dividend sign, @|r| < |y|@.
-- * 'LaneIso': lane @(i,salt)@ is a pure function of @(i,salt)@ with
--   per-lane distinct signs and magnitudes, so any cross-lane
--   contamination changes the lane result the differ compares.
-- * 'Singleton': all lanes are @(0,1)@ except probe lane
--   @j = salt mod N@, which carries a salt-derived pair.
--
-- Zero-divisor rows never appear as @(x,y)@ lanes here: that edge is
-- INTDIV-EDGE-001, a refusal probe ('refusalProbes'). The frozen order
-- (exact-kind rejection before the divisor scan, scan of every divisor
-- lane before any result, synchronous 'ArithmeticException' naming the
-- lane) is pinned JVM-side by @VecIntegralCheck@; this module records
-- the expected refusal shape per probe for the future differ.
--
-- Differ wiring: the febuild entry scalar is the position-sensitive
-- rolling tag 'entryChecksum' over the dense 2*N @(q, r)@ lanes
-- (mirrored @Int#@-side by the @tag*@ folds via @tagStep#@);
-- 'tagObserved' recomputes that same tag from raw JVM-observed lanes
-- ('normalizeJvmLane' first), and 'diffEdge' (oracle rebuild +
-- 'normalizeJvmLane' + 'diffLanes') localizes any tag disagreement
-- to exact lanes and ops.
module VecIntDivEdgeModel
  ( EdgeSet(..)
  , edgeSets
  , edgeSetName
  , edgeSetFromInt
  , maskSalt
  , edgeSalts
  , truncTable
  , edgeFill
  , edgeRows
  , singletonLane
  , refusalProbes
  , refusalDivisors
  , refusalDividend
  , checkExactIdentity
  , checkTruncProps
  , entrySplit
  , entryChecksum
  , tagObserved
  , LaneDiff(..)
  , diffLanes
  , diffEdge
  , expectEdgeLane
  , normalizeJvmLane
  , toSigned64
  ) where

import Data.Bits ((.&.))
import VecIntDivScalarModel

-- | One edge row-set. Order is frozen: it is the @(set :: Int#)@
-- selector shared with the vector probes and 'entrySplit'.
data EdgeSet = MinNeg1 | Trunc | LaneIso | Singleton
  deriving (Show, Eq, Enum, Bounded)

-- | All edge sets in frozen selector order.
edgeSets :: [EdgeSet]
edgeSets = [MinNeg1 .. Singleton]

-- | TSV spelling of an edge set.
edgeSetName :: EdgeSet -> String
edgeSetName MinNeg1 = "minm1"
edgeSetName Trunc = "trunc"
edgeSetName LaneIso = "laneiso"
edgeSetName Singleton = "singleton"

-- | Inverse of the frozen selector order (index taken @mod 4@).
edgeSetFromInt :: Integer -> EdgeSet
edgeSetFromInt i = toEnum (fromIntegral (i `mod` 4))

-- | Salt mask shared with the vector probes (@salt .&. 0x7FFFFFFF@,
-- mirroring @andI# 0x7FFFFFFF#@). Every salt is masked before use so
-- model 'mod' and probe @remInt#@ agree (all operands non-negative).
maskSalt :: Integer -> Integer
maskSalt s = s .&. 0x7FFFFFFF

-- | Committed salts. @0@ is the unrotated baseline; @5@ rotates the
-- truncation table, shifts the lane-isolation pattern, and moves the
-- singleton probe lane.
edgeSalts :: [Integer]
edgeSalts = [0, 5]

-- | Width-independent signed truncation pairs (all fit Int8, hence
-- canonical for every signed width).
signedPairs :: [(Integer, Integer)]
signedPairs =
  [ (7, -3), (-7, 3), (7, 3), (-7, -3)
  , (1, -1), (-1, 1), (5, -2), (-5, 2)
  , (6, -4), (-6, 4)
  ]

-- | Width-independent unsigned truncation pairs.
unsignedPairs :: [(Integer, Integer)]
unsignedPairs =
  [ (7, 3), (5, 2), (1, 7), (0, 5)
  , (6, 4), (3, 7), (9, 2), (4, 9)
  , (8, 3), (2, 8)
  ]

-- | Frozen 12-pair truncation table per kind: 10 shared pairs plus a
-- width tail. MUST MATCH the per-class tables in VecIntDivEdgeVector
-- (@truncS8@/@truncS16@/@truncS32@/@truncS64@/@truncW8@/@truncW16@/
-- @truncW32@/@truncW64@), entry for entry, in order.
truncTable :: Kind -> [(Integer, Integer)]
truncTable k
  | kSigned k = signedPairs ++ [(laneMin k, 1), (laneMax k, -1)]
  | otherwise = unsignedPairs ++ [(laneMax k, 1), (laneMax k, laneMax k)]

-- | Singleton probe lane for a salt: @salt mod N@ (salt masked first).
singletonLane :: Kind -> Integer -> Int
singletonLane k salt =
  fromIntegral (maskSalt salt `mod` fromIntegral (kLanes k))

-- | The frozen edge fill: @(x, y)@ for one lane. Normative for the
-- vector probes; every arithmetic step below has a line-for-line
-- @Int#@ mirror there (see module header of VecIntDivEdgeVector).
-- The salt is masked on entry. No zero divisor is ever produced.
edgeFill :: Kind -> EdgeSet -> Integer -> Int -> (Integer, Integer)
edgeFill k set salt0 i = case set of
  MinNeg1
    | kSigned k -> (laneMin k, -1)
    | otherwise -> (laneMax k, 1)
  Trunc ->
    let tab = truncTable k
        idx = fromIntegral ((fromIntegral i + salt) `mod` 12)
    in tab !! idx
  LaneIso ->
    let x = canonical k (fromIntegral i * 131
              + (if even i then 17 + salt else -(17 + salt)))
        y0 = canonical k (fromIntegral i * 37
              + (if even i then 5 else -5) + salt)
    in (x, if y0 == 0 then 1 else y0)
  Singleton
    | i == singletonLane k salt ->
        let d = canonical k (7 * salt + 3)
            e0 = canonical k (5 * salt + 2)
        in (d, if e0 == 0 then 1 else e0)
    | otherwise -> (0, 1)
  where
    salt = maskSalt salt0

-- | Full @(xs, ys)@ row-set for a kind, set, and salt.
edgeRows :: Kind -> EdgeSet -> Integer -> ([Integer], [Integer])
edgeRows k set salt =
  unzip [ edgeFill k set salt i | i <- [0 .. kLanes k - 1] ]

-- | Zero-divisor refusal probes per kind: @(probe name, zero lane)@,
-- where lane @-1@ means every divisor lane is zero. Mirrors the
-- @VecIntegralCheck.zeroDivisor@ sweep (lane 0, middle, last, all).
refusalProbes :: Kind -> [(String, Int)]
refusalProbes k =
  [("zero-0", 0)]
    ++ [("zero-mid", kLanes k `div` 2) | kLanes k > 2]
    ++ [("zero-last", kLanes k - 1), ("zero-all", -1)]

-- | Divisor lanes for a refusal probe: all ones with a zero at the
-- probe lane, or all zero when the probe lane is negative.
refusalDivisors :: Kind -> Int -> [Integer]
refusalDivisors k j
  | j < 0 = replicate (kLanes k) 0
  | otherwise = [ if i == j then 0 else 1 | i <- [0 .. kLanes k - 1] ]

-- | Dividend lane for a refusal probe, mirroring the Java sweep
-- (@canonical(i + 3)@: divisor-independent, since refusal precedes
-- lane division).
refusalDividend :: Kind -> Int -> Integer
refusalDividend k i = canonical k (fromIntegral i + 3)

-- | True when @q*y+r == x@ holds EXACTLY on every lane except signed
-- @MIN/-1@ lanes (where it holds only modulo @2^w@). Mirrors the
-- exact-identity assertion in @VecIntegralCheck.verifyRows@.
checkExactIdentity :: Kind -> [Integer] -> [Integer] -> [Integer] -> [Integer] -> Bool
checkExactIdentity k xs ys qs rs =
  and [ q * y + r == x | (x, y, q, r) <- zip4 xs ys qs rs
      , not (isMinNeg1 x y) ]
  where
    isMinNeg1 x y = kSigned k && x == laneMin k && y == -1
    zip4 (a:as) (b:bs) (c:cs) (d:ds) = (a, b, c, d) : zip4 as bs cs ds
    zip4 _ _ _ _ = []

-- | Truncation-direction properties per lane: exact identity except
-- @MIN/-1@, remainder @|r| < |y|@, and (signed) remainder sign
-- follows the dividend (@r == 0@ is neutral, matching the Java
-- @rem-sign@ assertion).
checkTruncProps :: Kind -> [Integer] -> [Integer] -> [Integer] -> [Integer] -> Bool
checkTruncProps k xs ys qs rs =
  checkExactIdentity k xs ys qs rs
    && and (zipWith4 laneOk xs ys qs rs)
  where
    zipWith4 _ [] _ _ _ = []
    zipWith4 _ _ [] _ _ = []
    zipWith4 _ _ _ [] _ = []
    zipWith4 _ _ _ _ [] = []
    zipWith4 f (a:as) (b:bs) (c:cs) (d:ds) = f a b c d : zipWith4 f as bs cs ds
    laneOk x y _ r =
      abs r < abs y
        && (not (kSigned k) || r == 0 || x == 0 || (r < 0) == (x < 0))

-- | Wrap to signed 64-bit (the entry checksum lane widening).
toSigned64 :: Integer -> Integer
toSigned64 v =
  let r = v `mod` 2 ^ (64 :: Int)
  in if r >= 2 ^ (63 :: Int) then r - 2 ^ (64 :: Int) else r

-- | Tag multiplier shared with the 'Int#' probes ('tagStep#').
-- Odd, hence invertible mod 2^64; small for readable mirrors.
tagMult :: Integer
tagMult = 131

-- | One rolling-tag step: @acc * tagMult + v@ wrapped to signed
-- 64-bit. MUST MATCH 'tagStep#' (@*#@/@+#@ wrap mod 2^64 on the
-- 64-bit machine; @Int#@ is two's complement there).
--
-- Precondition: @acc@ is a signed 64-bit tag state and @v@ is a
-- canonical lane 'Integer' in 'canonical' range for the kind (the
-- 'toSigned64' widening mirrors the probe's sign-/zero-extension to
-- the native word: signed lanes keep their value, unsigned lanes
-- reinterpret bit-for-bit).
tagStep :: Integer -> Integer -> Integer
tagStep acc v = toSigned64 (acc * tagMult + toSigned64 v)

-- | Entry tag: position-sensitive rolling checksum of the dense 2*N
-- @(q, r)@ lanes. The febuild entry folds its output lanes in dense
-- order (@q_0..q_{N-1}@, @r_0..r_{N-1}@) with 'tagStep' (@acc * 131 +
-- v@, seed 0, wrapping mod 2^64); the differ recomputes this from
-- the TSV @(q, r)@ columns (oracle side) or from raw JVM-observed
-- lanes via 'tagObserved' (observed side, normalized first). Lane
-- order and q/r slots feed the accumulation order, so a lane
-- permutation or q/r swap changes the tag -- up to a 2^-64 accidental
-- collision -- where the former equal-weight sum was invariant by
-- construction. A tag disagreement is localized to exact lanes and
-- ops by 'diffEdge' over these same dense lanes.
--
-- Precondition: BOTH lane lists are canonical 'Integer's already in
-- 'canonical' range for the kind (oracle lanes). Raw JVM-observed
-- lanes MUST pass through 'normalizeJvmLane' first -- see
-- 'tagObserved', which is the normative entry point for the
-- observed-side tag recomputation.
entryChecksum :: Kind -> [Integer] -> [Integer] -> Integer
entryChecksum _ qs rs = foldl tagStep 0 (qs ++ rs)

-- | Observed-side tag recomputation: the same rolling tag the entry
-- emits, rebuilt from raw JVM-observed dense @(q, r)@ lanes. Each
-- lane passes through 'normalizeJvmLane' BEFORE the fold, so the
-- result agrees with the native entry scalar and the oracle
-- 'entryChecksum' exactly when the observed lanes match the oracle
-- lane-for-lane and op-for-op (compare 'diffEdge', which localizes
-- any disagreement to exact lanes and ops instead of a scalar).
--
-- Precondition: the inputs are raw JVM @long@ lane values as signed
-- 64-bit 'Integer's (the 'normalizeJvmLane' precondition: low @w@
-- bits zero- or sign-extended). In particular a raw @-1@ lane folds
-- as unsigned @2^64-1@ for @Word64@, never as @-1@.
tagObserved :: Kind -> [Integer] -> [Integer] -> Integer
tagObserved k gotQ gotR =
  entryChecksum k (map (normalizeJvmLane k) gotQ) (map (normalizeJvmLane k) gotR)

-- | One mismatch found by 'diffLanes': either a lane whose observed
-- value differs from the oracle at its own position and op
-- ('LaneMismatch', with @dQuot@ selecting the quot (@True@) or rem
-- (@False@) lanes), or a quot/rem lane-list length disagreement
-- ('LaneCountMismatch'), which never silently truncates.
data LaneDiff
  = LaneMismatch
      { dLane :: Int
      , dQuot :: Bool
      , dWant :: Integer
      , dGot :: Integer
      }
  | LaneCountMismatch
      { dQuot :: Bool
      , dWantCount :: Int
      , dGotCount :: Int
      }
  deriving (Show, Eq)

-- | Raw-lane differ: per-lane, per-op comparison of oracle @(q, r)@
-- lanes against observed lanes. Every lane of each op is compared at
-- its own position, so cross-lane contamination, lane swaps, and
-- swapped quot/rem slots all surface as 'LaneMismatch'; an empty
-- result means lane-identical.
--
-- Precondition: BOTH sides are canonical lane Integers already in
-- 'canonical' range for the kind (this is the sound core; it performs
-- no normalization itself). JVM-observed lanes MUST pass through
-- 'normalizeJvmLane' first -- see 'diffEdge', which is the normative
-- entry point for the edge-probe differ. Dense-op transport stays
-- coordinator-owned (no dense transport claim here).
diffLanes :: [Integer] -> [Integer] -> [Integer] -> [Integer] -> [LaneDiff]
diffLanes wantQ wantR gotQ gotR =
  countDiff True wantQ gotQ
    ++ countDiff False wantR gotR
    ++ zipDiff True (zip3 [0 ..] wantQ gotQ)
    ++ zipDiff False (zip3 [0 ..] wantR gotR)
  where
    countDiff isQuot want got
      | length want == length got = []
      | otherwise = [LaneCountMismatch isQuot (length want) (length got)]
    zipDiff isQuot lanes =
      [ LaneMismatch i isQuot w g | (i, w, g) <- lanes, w /= g ]

-- | Width-normalization boundary: map one raw JVM lane to the
-- canonical 'Integer' the oracle speaks, BEFORE any comparison.
--
-- Precondition: the input is the raw JVM @long@ lane value read as a
-- signed 64-bit 'Integer' (range @-2^63..2^63-1@), carrying the
-- lane's low @w@ bits zero- or sign-extended (high bits above @w@
-- are all 0, or all copies of bit @w-1@). Normalization reduces
-- @mod 2^w@ into canonical lane range (two's complement when
-- 'kSigned', @0..2^w-1@ otherwise), so it is insensitive to which
-- extension the JVM transport used for narrow lanes. Comparing raw
-- JVM longs directly against canonical model 'Integer's
-- misclassifies every unsigned high-bit lane, hence this step is
-- mandatory on the observed side of 'diffLanes'.
--
-- Boundary examples (@-1@ is the all-bits-set @long@):
--
-- * @Word64@: @-1@ -> @18446744073709551615@ (@2^64-1@, unsigned MAX);
-- * @Int64@: @-1@ -> @-1@ (signed identity on 64-bit lanes);
-- * unsigned narrow: @-1@ -> @255@/@65535@/@4294967295@;
-- * signed narrow: @-1@ (or its zero-extended spelling) -> @-1@.
normalizeJvmLane :: Kind -> Integer -> Integer
normalizeJvmLane k v = canonical k v

-- | Normative edge-row differ: the q/r+lane discriminator wired into
-- 'VecIntDivEdgeVector' and 'VecIntDivEntry'. Rebuilds the oracle
-- @(q, r)@ lanes for @(kind, set, salt)@ via 'edgeRows' plus the
-- scalar oracle ('VecIntDivScalarModel.expectQuotRem', preserved
-- exactly), normalizes each JVM-observed lane with
-- 'normalizeJvmLane', and compares with 'diffLanes'. Empty means the
-- observed 2*N dense @(q, r)@ lanes match the oracle lane-for-lane
-- and op-for-op; any cross-lane contamination, lane swap, q/r slot
-- swap, or single-lane value error surfaces as 'LaneDiff'. A tag
-- disagreement on 'entryChecksum'/'tagObserved' is localized by this
-- discriminator to exact lanes and ops.
diffEdge :: Kind -> EdgeSet -> Integer -> [Integer] -> [Integer] -> [LaneDiff]
diffEdge k set salt gotQ gotR =
  let (xs, ys) = edgeRows k set salt
      (wantQ, wantR) = expectQuotRem k xs ys
      norm = map (normalizeJvmLane k)
  in diffLanes wantQ wantR (norm gotQ) (norm gotR)

-- | Selected-lane scalar observation: the exact expected output lane
-- value for @(kind, set, salt, op, lane)@, threading the scalar oracle
-- ('VecIntDivScalarModel.expectQuotRem', preserved exactly) over
-- 'edgeRows'. @True@ selects the quot lanes, @False@ the rem lanes
-- (mirroring the 'dQuot' convention); @lane@ is the dense 0-based
-- lane index. This is the tag-independent scalar the differ compares
-- against the JVM-observed lane at the SAME position and op, so
-- native-vs-JVM agreement on the selected scalar is observable
-- without trusting 'entryChecksum'/'tagObserved'.
--
-- Precondition: @0 <= lane < kLanes k@. An out-of-range lane aborts
-- loudly ('error'), never a default; the spine projection is total
-- (no partial list functions). The observed-side counterpart MUST
-- pass through 'normalizeJvmLane' first -- raw @-1@ is unsigned
-- @2^64-1@ for @Word64@ and signed @-1@ for @Int64@ -- exactly like
-- 'tagObserved'/'diffEdge'. Zero/MIN policy is inherited unchanged:
-- 'edgeRows' never produces a zero divisor and 'expectQuotRem'
-- width-wraps (including signed @MIN/-1@).
--
-- The selector is position-pinned: an observed-side lane permutation
-- carries a different lane's value under a fixed @(op, lane)@
-- selector, so agreement fails exactly at the selected scalar
-- (whenever the row-set gives those lanes distinct values, as
-- 'LaneIso' does by construction) -- where the former equal-weight
-- sum tag was permutation-invariant and the rolling tag moves only
-- opaquely. A q/r slot swap likewise surfaces by selecting the
-- swapped op.
expectEdgeLane :: Kind -> EdgeSet -> Integer -> Bool -> Int -> Integer
expectEdgeLane k set salt isQuot lane
  | lane < 0 = outOfRange
  | otherwise =
      let (xs, ys) = edgeRows k set salt
          (qs, rs) = expectQuotRem k xs ys
          want = if isQuot then qs else rs
      in case drop lane want of
        (v : _) -> v
        [] -> outOfRange
  where
    outOfRange =
      error ("expectEdgeLane: lane " ++ show lane
        ++ " out of range 0.." ++ show (kLanes k - 1)
        ++ " (" ++ kName k ++ "/" ++ edgeSetName set ++ ")")

-- | Split a febuild entry argument into @(kind index, set, salt)@.
-- The entry masks its @Int#@ argument to 31 bits, then dispatches
-- @kindIdx = n mod 24@ (index into 'kinds'), @set = (n div 24) mod 4@
-- ('edgeSetFromInt'), @salt = n div 96@. All operands are
-- non-negative, so @Int#@ @quotInt#@/@remInt#@ agree with 'div'/'mod'.
entrySplit :: Integer -> (Int, EdgeSet, Integer)
entrySplit n0 =
  let n = maskSalt n0
  in ( fromIntegral (n `mod` 24)
     , edgeSetFromInt ((n `div` 24) `mod` 4)
     , n `div` 96
     )
