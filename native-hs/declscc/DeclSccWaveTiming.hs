{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic wave-timing receipts and cold-vs-warm rebuild cost
-- helpers over the Boot-207 declaration wave plan.
--
-- 'DeclSccBootWaveBridge' plans 111 canonical waves over the 207-node
-- boot corpus while 'DeclSccPkgCasHandoff' binds every SCC into
-- content keys with CAS zero-copy reuse. This module adds the reusable
-- benchmark plumbing one wave-bench slice needs: a 'WaveTimingReceipt'
-- seals one measured schedule (wave depth, canonical manifest digest,
-- driver stamp) behind a tamper-evident seal hashed once through
-- 'MstgCasHasher' (OS crypto), and a 'WaveBenchReport' records the
-- deterministic cold-vs-warm cost model (critical-path waves, touched
-- waves, exact reuse counts, cache-hit ratio) without ever observing
-- wall-clock time, so every figure is bit-for-bit reproducible across
-- machines and schedules.
--
-- Only @base@, @bytestring@ and @containers@ are used (INV-COMP-006):
-- hashing goes only through 'MstgCasHasher' (OS crypto), never
-- hand-written cryptography.
--
-- See Note [Wave Timing Receipts].
--
-- Note [Wave Timing Receipts]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Receipt soundness rests on three cut-point facts. First, seals are
-- tamper-evident: the seal hashes exactly the rendered @(waves,
-- digest, stamp)@ triple under a version tag, so flipping one seal
-- character, one wave count, or one digest character breaks the seal
-- and fails closed loudly; no tampered receipt ever authenticates a
-- schedule. Second, costs are deterministic: cold cost is the
-- critical-path wave depth and warm cost counts touched waves and
-- recompiled SCCs, so a leaf-body edit always reports the same
-- @206/207@ hit ratio on every machine. Third, parsing fails closed:
-- truncated renderings, bad tags, non-hex digests, bad seals, and
-- trailing bytes never parse into a trusted receipt.
module DeclSccWaveTiming
  ( WaveTimingReceipt (..)
  , WaveBenchReport (..)
  , sealWaveTiming
  , verifyWaveTimingReceipt
  , renderWaveTimingReceipt
  , parseWaveTimingReceipt
  , coldWaveCost
  , touchedWaves
  , cacheHits
  , cacheHitMeetsFloor
  , benchWarm
  , stableReuseLines
  ) where

import Data.Char (isDigit, isHexDigit)
import Data.List (stripPrefix)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as BSC

import qualified MstgCasHasher as Cas
import DeclSccWaveScheduler (WavePlan, waveCount, waveLevels)

-- ------------------------------------------------------------ hashing

-- | Hash one canonical string once through 'MstgCasHasher' (OS
-- crypto). See Note [Wave Timing Receipts].
hashHex :: String -> String
hashHex content = Cas.hashToHex (Cas.hashRaw (BSC.pack content))

-- ------------------------------------------------------------ receipts

-- | One sealed wave-timing receipt: the scheduled wave depth, the
-- canonical manifest digest it timed, the driver stamp, and the
-- tamper-evident seal over the triple.
-- See Note [Wave Timing Receipts].
data WaveTimingReceipt = WaveTimingReceipt
  { wtrWaves :: Int
  , wtrDigest :: String
  , wtrStamp :: Int
  , wtrSeal :: String
  } deriving (Eq, Show)

-- | One deterministic cold-vs-warm benchmark report: the cold
-- critical-path wave depth, the sealed digest, the exact reuse and
-- recompile sets, the touched wave count, and the cache-hit ratio
-- numerator and denominator.
-- See Note [Wave Timing Receipts].
data WaveBenchReport = WaveBenchReport
  { wbrColdWaves :: Int
  , wbrDigest :: String
  , wbrReuse :: Set String
  , wbrRecompile :: Set String
  , wbrTouchedWaves :: Int
  , wbrHitNum :: Int
  , wbrHitDen :: Int
  } deriving (Eq, Show)

-- | Seal input of one receipt: the version tag plus the rendered
-- triple. See Note [Wave Timing Receipts].
sealInputOf :: Int -> String -> Int -> String
sealInputOf waves digest stamp =
  "wave-timing:v1:" ++ show waves ++ ":" ++ digest ++ ":" ++ show stamp

-- | Seal one wave-timing receipt: the digest must be well-formed hex
-- and both counters non-negative. Any tamper fails closed loudly.
-- See Note [Wave Timing Receipts].
sealWaveTiming :: Int -> String -> Int -> Either String WaveTimingReceipt
sealWaveTiming waves digest stamp = do
  case waves >= 0 of
    False -> Left "wave timing: wave depth is negative"
    True -> Right ()
  case stamp >= 0 of
    False -> Left "wave timing: stamp is negative"
    True -> Right ()
  checkHex digest
  Right (WaveTimingReceipt waves digest stamp (hashHex (sealInputOf waves digest stamp)))

-- | Require a lowercase 64-hex SHA-256 digest, refusing tampered or
-- truncated digests loudly. See Note [Wave Timing Receipts].
checkHex :: String -> Either String ()
checkHex hex
  | length hex /= 64 =
      Left "wave timing: digest has wrong length"
  | all isHexDigit hex = Right ()
  | otherwise =
      Left "wave timing: digest is not hex"

-- | Re-check one sealed receipt: the seal must recompute bit-for-bit
-- from the @(waves, digest, stamp)@ triple. A tampered seal, wave
-- count, digest, or stamp fails closed loudly.
-- See Note [Wave Timing Receipts].
verifyWaveTimingReceipt :: WaveTimingReceipt -> Either String ()
verifyWaveTimingReceipt receipt = do
  checkHex (wtrDigest receipt)
  case wtrWaves receipt >= 0 of
    False -> Left "wave timing: wave depth is negative"
    True -> Right ()
  case wtrStamp receipt >= 0 of
    False -> Left "wave timing: stamp is negative"
    True -> Right ()
  expected <- case sealWaveTiming (wtrWaves receipt) (wtrDigest receipt) (wtrStamp receipt) of
    Left msg -> Left msg
    Right sealed -> Right (wtrSeal sealed)
  case wtrSeal receipt == expected of
    True -> Right ()
    False -> Left "wave timing: receipt seal mismatch"

-- | Canonical single-line rendering of one receipt.
-- See Note [Wave Timing Receipts].
renderWaveTimingReceipt :: WaveTimingReceipt -> String
renderWaveTimingReceipt receipt =
  "wave-timing:v1 waves=" ++ show (wtrWaves receipt)
    ++ " digest=" ++ wtrDigest receipt
    ++ " stamp=" ++ show (wtrStamp receipt)
    ++ " seal=" ++ wtrSeal receipt ++ "\n"

-- | Require a literal prefix, failing closed with a truncation
-- diagnostic. See Note [Wave Timing Receipts].
expectLit :: String -> String -> Either String String
expectLit want input = case stripPrefix want input of
  Nothing -> Left "wave timing: truncated receipt: expected prefix"
  Just rest -> Right rest

-- | Parse one non-negative decimal integer at the head of the input.
-- See Note [Wave Timing Receipts].
parseInt :: String -> Either String (Int, String)
parseInt input = case span isDigit input of
  ([], _rest) -> Left "wave timing: truncated receipt: expected number"
  -- Total: explicit strict recursion over the digits (no bare 'foldl').
  (digits, rest) -> Right (goDigits 0 digits, rest)
  where
    goDigits !acc [] = acc
    goDigits !acc (d : ds) = goDigits (acc * 10 + fromEnum d - fromEnum '0') ds

-- | Parse one 64-hex digest at the head of the input.
-- See Note [Wave Timing Receipts].
parseHex :: String -> Either String (String, String)
parseHex input = case span isHexDigit input of
  (hex, rest) -> case length hex == 64 of
    True -> Right (hex, rest)
    False -> Left "wave timing: truncated receipt: expected 64-hex digest"

-- | Parse one canonical receipt rendering, failing closed on
-- truncation, bad tags, malformed numbers, non-hex digests, bad
-- seals, and trailing bytes. A parsed receipt is seal-verified
-- before it is trusted. See Note [Wave Timing Receipts].
parseWaveTimingReceipt :: String -> Either String WaveTimingReceipt
parseWaveTimingReceipt input = do
  r1 <- expectLit "wave-timing:v1 waves=" input
  (waves, r2) <- parseInt r1
  r3 <- expectLit " digest=" r2
  (digest, r4) <- parseHex r3
  r5 <- expectLit " stamp=" r4
  (stamp, r6) <- parseInt r5
  r7 <- expectLit " seal=" r6
  (seal, r8) <- parseHex r7
  case r8 of
    "\n" -> Right ()
    _other -> Left "wave timing: receipt carries trailing bytes"
  let receipt = WaveTimingReceipt waves digest stamp seal
  verifyWaveTimingReceipt receipt
  Right receipt

-- ------------------------------------------------------------ cost model

-- | Deterministic cold cost of one wave plan: the critical-path wave
-- depth. Parallel workers barrier on every wave, so 111 waves is the
-- 207-node Boot-207 cold latency in wave units.
-- See Note [Wave Timing Receipts].
coldWaveCost :: WavePlan -> Int
coldWaveCost = waveCount

-- | Number of canonical waves holding at least one recompiled SCC:
-- the warm incremental barrier cost.
-- See Note [Wave Timing Receipts].
touchedWaves :: WavePlan -> Set String -> Int
touchedWaves plan recompile =
  length [wave | wave <- waveLevels plan, any (`Set.member` recompile) wave]

-- | Cache-hit observation of one incremental cutover: the reuse count
-- and the total declaration count.
-- See Note [Wave Timing Receipts].
cacheHits :: Set String -> Int -> (Int, Int)
cacheHits reuse total = (Set.size reuse, total)

-- | Require the hit ratio to clear an exact @num/den@ floor without
-- floating point: @hits * den >= num * total@. A missed floor fails
-- closed loudly. See Note [Wave Timing Receipts].
cacheHitMeetsFloor :: Set String -> Int -> Int -> Int -> Either String ()
cacheHitMeetsFloor reuse total num den = do
  case den > 0 of
    False -> Left "wave timing: hit floor has a non-positive denominator"
    True -> Right ()
  case Set.size reuse * den >= num * total of
    True -> Right ()
    False ->
      Left "wave timing: cache-hit ratio misses its floor"

-- | Seal one deterministic warm benchmark report over an incremental
-- cutover: cold waves, the sealed digest, exact reuse and recompile
-- sets, touched waves, and the hit-ratio observation.
-- See Note [Wave Timing Receipts].
benchWarm ::
  WavePlan
  -> String
  -> Set String
  -> Set String
  -> Int
  -> WaveBenchReport
benchWarm plan digest reuse recompile total =
  WaveBenchReport (waveCount plan) digest reuse recompile
    (touchedWaves plan recompile) (Set.size reuse) total

-- | True when every reuse label keeps its manifest line across two
-- snapshots keyed by label. See Note [Wave Timing Receipts].
stableReuseLines ::
  Map String String -> Map String String -> Set String -> Bool
stableReuseLines oldKeys newKeys reuse =
  all stableOne (Set.toList reuse)
  where
    stableOne label = case (Map.lookup label oldKeys, Map.lookup label newKeys) of
      (Just oldKey, Just newKey) -> oldKey == newKey
      (_missingOld, _missingNew) -> False
