-- SPDX-License-Identifier: Apache-2.0
-- | INV-COMP-008 triad for w286-g07 daemon epoch hardening.
-- Regression: newline seals and weak SHARD1 summaries accepted pre-fix.
-- Positive: matching SHA-256 epochs bind, seal, and plan cached.
-- Negative: stale/malformed/forged/duplicate/non-canonical fail closed.
module Main (main) where

import Data.IORef (IORef, newIORef, modifyIORef', readIORef)
import Data.List (isPrefixOf)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import DaemonWarmCache
import GHC.Driver.Daemon (DaemonEpochInputs (..), daemonEpochFingerprint)
import IncrementalChecker (HSig (..), Hash256 (..), ModSymIdx (..),
                           NameSpaceTag (..), OccStrIdx (..), SymId (..),
                           UnitIdHash (..), buildModGraph)
import SidecarShard

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok then putStrLn ("ok - " ++ name)
        else hPutStrLn stderr ("FAIL - " ++ name)

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

fpA, fpB :: String
fpA = daemonEpochFingerprint (DaemonEpochInputs "ghc-9.14" "rts/v1" "-O1" "aarch64-apple-darwin")
fpB = daemonEpochFingerprint (DaemonEpochInputs "ghc-9.14" "rts/v2" "-O1" "aarch64-apple-darwin")

sig :: (HSig, HSig, HSig)
sig = (HSig (Hash256 1 2 3 4), HSig (Hash256 5 6 7 8), HSig (Hash256 9 10 11 12))

entries :: [(String, HSig, HSig)]
entries = [("A", a1, c1), ("B", a2, c1)]
  where (a1, a2, c1) = sig

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  let t = check ref
      graph = buildModGraph [("A", []), ("B", ["A"])]
      bound = newWarmCacheQ fpA "q1"
      plan c = planWarmRecompileForEpochQG (warmCacheGeneration c) False fpA "q1" graph c entries
  -- Regression legs (fail against pre-w286-g07 code).
  t "R1 newline seal refused at construction" (isLeft (newWarmCacheQ fpA "bad\nseal"))
  t "R2 encoder emits SHA-256 SHARD2, not weak SHARD1"
    (isPrefixOf "SHARD2|" (encodeShardSummary emptyShard))
  t "R3 legacy canonical SHARD1 still decodes"
    (decodeShardSummary "SHARD1|0|0|0|249681728" == Just (0, 0, 0))
  -- Positive legs.
  case bound of
    Left e -> t ("P0 cold cache binds: " ++ e) False
    Right cold -> do
      t "P0 cold cache binds under epoch" (warmCacheEpoch cold == fpA)
      case plan cold of
        Left e -> t ("P1 first plan: " ++ e) False
        Right (d1, c1s, mc1) -> do
          t "P1 first plan all dirty" (d1 == ["A", "B"] && null c1s)
          case plan mc1 of
            Left e -> t ("P2 second plan: " ++ e) False
            Right (d2, c2s, _mc2) ->
              t "P2 second plan all cached" (null d2 && c2s == ["A", "B"])
          t "P3 handshake accepts matching epoch+seal"
            (checkWarmCacheEpochQ mc1 fpA "q1" == Right ())
          t "P4 rebind same epoch keeps sealed modules"
            (fmap warmCacheModules (rebindWarmCacheEpoch mc1 fpA "q1") == Right ["A", "B"])
          case rebindWarmCacheEpoch mc1 fpB "q1" of
            Right coldB -> t "P5 rebind to new epoch is cold, generation monotonic"
              (null (warmCacheModules coldB) && warmCacheGeneration coldB > warmCacheGeneration mc1)
            Left e -> t ("P5 rebind new epoch: " ++ e) False
  t "P6 SHARD2 round-trip" (decodeShardSummary (encodeShardSummary emptyShard) == Just (0, 0, 0))
  t "P7 index epoch self-handshake"
    (checkIndexEpoch emptyIndex (indexEpochFingerprint emptyIndex) == Right ())
  t "P8 index fingerprint changes when epoch bumps"
    (indexEpochFingerprint emptyIndex /= indexEpochFingerprint
       (deleteShard emptyIndex (SymId (UnitIdHash 0) (ModSymIdx 0) (NameSpaceTag 0) (OccStrIdx 7))))
  -- Negative legs: fail closed.
  t "N1 stale epoch handshake refused"
    (isLeft (bound >>= \c -> checkWarmCacheEpochQ c fpB "q1"))
  t "N2 malformed fingerprint refused" (isLeft (newWarmCacheQ "XYZ" "q1"))
  t "N3 uppercase fingerprint refused" (isLeft (newWarmCacheQ (map upHex fpA) "q1"))
  t "N4 seal mismatch refused"
    (isLeft (bound >>= \c -> checkWarmCacheEpochQ c fpA "q2"))
  t "N5 newline seal refused in handshake"
    (isLeft (bound >>= \c -> checkWarmCacheEpochQ c fpA "a\nb"))
  t "N6 duplicate entries refused"
    (isLeft (bound >>= \c -> planWarmRecompileForEpochQG 0 False fpA "q1" graph c (entries ++ entries)))
  t "N7 stale generation refused"
    (isLeft (bound >>= \c -> planWarmRecompileForEpochQG 9 False fpA "q1" graph c entries))
  t "N8 cancelled rebuild refused"
    (isLeft (bound >>= \c -> planWarmRecompileForEpochQG 0 True fpA "q1" graph c entries))
  t "N9 forged SHARD2 summary refused"
    (decodeShardSummary "SHARD2|0|0|0|0000000000000000000000000000000000000000000000000000000000000000" == Nothing)
  t "N10 non-canonical numeral refused"
    (decodeShardSummary "SHARD2|00|0|0|0" == Nothing)
  t "N11 epoch-bound summary verifies only under its epoch"
    (case encodeShardSummaryForEpoch fpA emptyShard of
       Just line -> decodeShardSummaryForEpoch fpA line == Just (0, 0, 0)
                    && decodeShardSummaryForEpoch fpB line == Nothing
       Nothing -> False)
  t "N12 epoch-bound encode refuses malformed epoch"
    (encodeShardSummaryForEpoch "nope" emptyShard == Nothing)
  t "N13 stale index fingerprint refused"
    (isLeft (checkIndexEpoch emptyIndex fpA))
  (p, f) <- readIORef ref
  putStrLn ("passed " ++ show p ++ ", failed " ++ show f)
  if f == 0 then exitSuccess else exitFailure
  where
    upHex c | 'a' <= c && c <= 'f' = toEnum (fromEnum c - 32) :: Char
            | otherwise = c
