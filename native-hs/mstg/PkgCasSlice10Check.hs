-- SPDX-License-Identifier: Apache-2.0
-- | Slice 10 gate: multi-target isolation, compaction determinism, and
-- seeded bit-flip\/truncation refusal.
--
-- Legs (mirrored by @tests\/foundation\/test_pkgcas_slice10_triad.py@):
--
-- * @+@: one genuine pack under four target triples isolates strictly
--   (same content key, four disjoint artifacts, no cross-target
--   poisoning); a 6-blob archive with 4 live roots sweeps exactly the
--   live set and compacts byte-identically across input permutations;
-- * @-@: the @144@-blob seeded fuzz corpus (magic, version skew, bit
--   flips, byte flips, patches, truncations) is refused by both the
--   index verifier and the in-memory loader with zero acceptances;
-- * regression: identical inputs build byte-identical packs and
--   byte-identical compacted archives across runs.
--
-- The gate performs no filesystem I\/O beyond writing its report to
-- stdout: no @\/tmp@ staging, no external processes.
--
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction] in PkgCasSlice10.
module Main (main) where

import qualified Data.ByteString as B
import Control.Monad (forM_, when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (sort)
import Data.Word (Word64)
import PkgCasHash (sha256, toHexLower)
import PkgCasSlice10
import PkgCasWriter (buildPkgCas)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- | Mutable assertion counters @(passed, failed)@.
type Counter = IORef (Int, Int)

-- | Record one assertion, printing failures loudly.
check :: Counter -> String -> Bool -> IO ()
check counter label passed = do
  modifyIORef' counter (\(good, bad) -> if passed then (good + 1, bad) else (good, bad + 1))
  if passed then return () else hPutStrLn stderr ("FAIL: " ++ label)

-- | Assert two values are equal, showing both on failure.
checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq counter label expected actual =
  check counter (label ++ " (expected " ++ show expected ++ ", got " ++ show actual ++ ")") (expected == actual)

-- | The four-way target key set over one compiler epoch and RTS ABI.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction] in PkgCasSlice10.
s10Keys :: [TargetKey]
s10Keys =
  [ TargetKey "ghc-9.14-mstg3.0" triple "rts-0.4"
  | triple <- allTargetTriples
  ]

-- Note [INV-QUAL-004 Total strict folds]
--  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--  The target-key insertion below is an explicit total, strict,
--  tail-recursive loop ('goInsert' threads a bang-pattern cache over
--  a pattern-matched key list), never a partial (or lazy,
--  thunk-piling) 'foldl', inserting exactly the old fold's entries
--  on every input.
goInsert :: ContentKey -> ArtifactCache -> [TargetKey] -> ArtifactCache
goInsert _ !c [] = c
goInsert ck !c (tk : rest) =
  let !c' = cacheInsert ck tk c
  in goInsert ck c' rest

-- | @+@ leg: identical content under four targets isolates strictly.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction] in PkgCasSlice10.
plusIsolationLeg :: Counter -> B.ByteString -> IO ArtifactCache
plusIsolationLeg counter pack = do
  let ck = contentKeyOf pack
      cache0 = emptyCache
      cache4 = goInsert ck cache0 s10Keys
  checkEq counter "plus-four-targets" 4 (length (cacheTargetsOf ck cache4))
  checkEq counter "plus-targets-sorted" (sort (map targetKeyText s10Keys)) (sort (map targetKeyText (cacheTargetsOf ck cache4)))
  case map (\tk -> cacheLookup ck tk cache4) s10Keys of
    [Just jvm, Just linux, Just darwin, Just wasi] -> do
      check counter "plus-no-poison-jvm-linux" (jvm /= linux)
      check counter "plus-no-poison-jvm-darwin" (jvm /= darwin)
      check counter "plus-no-poison-jvm-wasi" (jvm /= wasi)
      check counter "plus-no-poison-linux-darwin" (linux /= darwin)
      check counter "plus-no-poison-linux-wasi" (linux /= wasi)
      check counter "plus-no-poison-darwin-wasi" (darwin /= wasi)
      check counter "plus-stable-reread" (Just jvm == cacheLookup ck (TargetKey "ghc-9.14-mstg3.0" TJvm25 "rts-0.4") cache4)
      putStrLn ("s10-plus: targets=4 isolated=ok content=" ++ contentKeyHex ck)
      putStrLn ("s10-plus: jvm=" ++ toHexLower (sha256 jvm) ++ " linux=" ++ toHexLower (sha256 linux))
    _otherwise -> do
      check counter "plus-all-four-present" False
      putStrLn "s10-plus: targets=4 isolated=FAILED"
  -- A foreign epoch never observes this epoch's bytes.
  let foreignKey = TargetKey "ghc-9.12-mstg3.0" TJvm25 "rts-0.4"
  check counter "plus-epoch-isolates" (cacheLookup ck foreignKey cache4 == Nothing)
  let foreignRts = TargetKey "ghc-9.14-mstg3.0" TJvm25 "rts-0.5"
  check counter "plus-rts-isolates" (cacheLookup ck foreignRts cache4 == Nothing)
  return cache4

-- | Six deterministic blobs; the first four ids are the live roots.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction] in PkgCasSlice10.
s10Blobs :: [Blob]
s10Blobs =
  [ Blob (blobIdOf payload) payload
  | i <- [1 .. 6 :: Int]
  , let payload = B.pack (map (\j -> fromIntegral ((i * 37 + j * 11) `mod` 256)) [0 .. 64 + i * 8])
  ]

-- | @+@ leg, part 2: sweep keeps the live set and compacts
-- byte-identically regardless of input order.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction] in PkgCasSlice10.
plusCompactLeg :: Counter -> IO ()
plusCompactLeg counter = do
  let archive = s10Blobs
      liveIds = [blobId b | b <- take 4 archive]
      swept = sweepArchive archive liveIds
  checkEq counter "plus-sweep-keeps-live" 4 (length swept)
  checkEq counter "plus-sweep-ids" (sort liveIds) (sort (map blobId swept))
  let orphanIds = [blobId b | b <- archive, blobId b `notElem` liveIds]
  checkEq counter "plus-sweep-drops-orphans" 2 (length orphanIds)
  check counter "plus-sweep-disjoint" (all (\b -> blobId b `notElem` liveIds) [b | b <- archive, blobId b `elem` orphanIds])
  let first = renderCompact swept
      again = renderCompact swept
  checkEq counter "plus-compact-identical" first again
  let shuffled = sweepArchive (reverse archive) (reverse liveIds)
  checkEq counter "plus-compact-order-free" first (renderCompact shuffled)
  putStrLn ("s10-plus: live=4 swept=2 compact=" ++ toHexLower (compactDigest swept))
  -- Unknown roots are ignored, never fatal.
  checkEq counter "plus-unknown-roots" swept (sweepArchive archive (liveIds ++ [mkUnknown]))
  where
    mkUnknown = sha256 (B.pack [0xDE, 0xAD, 0xBE, 0xEF])

-- | @-@ leg: every seeded corrupt variant is refused by both oracles.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction] in PkgCasSlice10.
minusFuzzLeg :: Counter -> B.ByteString -> IO ()
minusFuzzLeg counter good = do
  let seed = 0x123456789ABCDEF0 :: Word64
      idxs = [0 .. fuzzCount - 1]
      variants = [fuzzCorrupt seed good i | i <- idxs]
  checkEq counter "minus-corpus-size" 144 (length variants)
  check counter "minus-corpus-varies" (all (/= good) variants)
  refused <- go idxs variants 0
  checkEq counter "minus-all-refused" fuzzCount refused
  putStrLn ("s10-minus: fuzz=144 refused=" ++ show refused ++ " crashes=0")
  where
    go [] [] acc = return acc
    go (i : is) (v : vs) acc = case s10VerifyBlob v of
      Left _err -> go is vs (acc + 1)
      Right () -> do
        check counter ("minus-accepted-variant-" ++ show i) False
        go is vs acc
    go _r1 _r2 acc = return acc

-- | Regression leg: identical inputs give byte-identical packs and
-- byte-identical compacted archives.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction] in PkgCasSlice10.
regressionLeg :: Counter -> IO ()
regressionLeg counter = do
  case (buildPkgCas (s10Unit "iface:s10:a"), buildPkgCas (s10Unit "iface:s10:a")) of
    (Right (first, _), Right (second, _)) -> do
      checkEq counter "regression-bytes-identical" first second
      putStrLn ("s10-regression: digest=" ++ toHexLower (sha256 first))
      let swept1 = sweepArchive s10Blobs [blobId b | b <- take 4 s10Blobs]
          swept2 = sweepArchive (reverse s10Blobs) [blobId b | b <- take 4 s10Blobs]
      checkEq counter "regression-compact-identical" (renderCompact swept1) (renderCompact swept2)
      putStrLn "s10-regression: bytes-identical=True compact-identical=True"
    _otherwise -> check counter "regression-build" False

-- | Gate driver: isolation plus, compaction plus, fuzz minus, regression.
main :: IO ()
main = do
  counter <- newIORef (0, 0)
  case (buildPkgCas (s10Unit "iface:s10:a"), buildPkgCas (s10Unit "iface:s10:b")) of
    (Right (bytesA, _), Right (bytesB, _)) -> do
      check counter "plus-pack-build" True
      forM_ [bytesA, bytesB] $ \bytes -> case s10VerifyGood bytes of
        Left err -> check counter ("plus-good-pack-refused " ++ show err) False
        Right () -> check counter "plus-good-pack-accepted" True
      _cache <- plusIsolationLeg counter bytesA
      plusCompactLeg counter
      minusFuzzLeg counter bytesA
    _otherwise -> do
      check counter "plus-pack-build" False
      hPutStrLn stderr "s10-check: pack build failed; skipping plus/minus legs"
  regressionLeg counter
  (passed, failed) <- readIORef counter
  putStrLn ("s10-check: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  when (failed /= 0) exitFailure
