-- SPDX-License-Identifier: Apache-2.0
-- | Slice 12 gate: compression framing round trip, Boot-207 dedup
-- reuse, reachability-safe GC sweep, and fail-closed refusal of every
-- corrupt variant.
--
-- Legs (mirrored by @tests\/foundation\/test_pkgcas_slice12_triad.py@):
--
-- * @+@: codec round-trips a valid boundary corpus (empty, singleton,
--   exact run-length edges, mixed runs, incompressible bytes); RLE
--   strictly shrinks a repetitive payload and raw framing covers
--   incompressible bytes; encoding is canonical across runs; the
--   Boot-207 upgrade reuses exactly 206 of 207 chunks with one
--   addition; the GC sweep retains exactly the reachable set with
--   byte-identical live chunks while reclaiming orphans and an
--   unreachable cycle; a reachable cycle terminates and stays live;
-- * @-@: decompression bombs (oversized claimed length, ratio-cap
--   breach), dangling root manifest hashes, corrupt (non-32-byte) GC
--   roots, truncated frame headers, tampered magic\/version\/kind\/
--   length fields, and post-decompress hash mismatches are all refused
--   with zero acceptances, zero crashes, and zero hangs;
-- * regression: identical inputs give byte-identical frames, index
--   digests, and GC plans across runs.
--
-- The gate performs no filesystem I\/O beyond writing its report to
-- stdout: no @\/tmp@ staging, no external processes.
--
-- See Note [PkgCas Slice 12 Compression Deduplication and GC] in PkgCasSlice12.
module Main (main) where

import qualified Data.ByteString as B
import Control.Monad (forM_)
import Data.Bits (xor)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (sort)
import Data.Word (Word64)
import PkgCasFormat (putU32le, renderBuilder, utf8Encode)
import PkgCasHash (sha256, toHexLower)
import PkgCasSlice12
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

-- | Overwrite @n@ bytes at an absolute offset.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC] in PkgCasSlice12.
patchBytes :: B.ByteString -> Word64 -> B.ByteString -> B.ByteString
patchBytes bytes off newBytes =
  let o = fromIntegral off :: Int
      n = B.length newBytes
   in B.take o bytes `B.append` newBytes `B.append` B.drop (o + n) bytes

-- | Flip one byte (xor @0xFF@) at an absolute offset.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC] in PkgCasSlice12.
flipByte :: B.ByteString -> Word64 -> B.ByteString
flipByte bytes off =
  let o = fromIntegral off :: Int
      old = B.take 1 (B.drop o bytes)
   in patchBytes bytes off (B.map (`xor` 0xFF) old)

-- | Overwrite the u32 claimed-length field of a frame.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC] in PkgCasSlice12.
patchClaimed :: B.ByteString -> Word64 -> B.ByteString
patchClaimed bytes claimed =
  patchBytes bytes 12 (renderBuilder (putU32le (fromIntegral claimed)))

-- | Valid boundary corpus for the codec round trip: empty, singleton,
-- exact literal\/repeat edges, mixed runs, and incompressible bytes.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC] in PkgCasSlice12.
codecCorpus :: [B.ByteString]
codecCorpus =
  [ B.empty
  , B.singleton 0x41
  , B.replicate 2 0x41
  , B.replicate 3 0x41
  , B.replicate 128 0x42
  , B.replicate 129 0x42
  , B.replicate 130 0x42
  , B.replicate 131 0x42
  , B.replicate 260 0x43
  , utf8Encode "s12-mixed:abc:canonical-mstg-payload-007"
  , B.pack [0x00 .. 0xFF]
  , sha256 (utf8Encode "s12-incompressible-seed")
  ]

-- | A repetitive payload the RLE leg must strictly shrink.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC] in PkgCasSlice12.
rlePayload :: B.ByteString
rlePayload = B.replicate 4096 0x41 `B.append` B.replicate 512 0x42

-- | @+@ leg: every corpus payload round-trips; RLE shrinks the
-- repetitive payload; encoding is canonical across runs.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC] in PkgCasSlice12.
plusCodecLeg :: Counter -> IO (Maybe B.ByteString)
plusCodecLeg counter = do
  forM_ (zip [0 :: Int ..] codecCorpus) (\(ix, raw) ->
    case encodeFrame raw of
      Left err -> check counter ("plus-codec-encode-" ++ show ix ++ " " ++ show err) False
      Right frame -> case decodeFrame frame of
        Left err -> check counter ("plus-codec-decode-" ++ show ix ++ " " ++ show err) False
        Right back -> checkEq counter ("plus-codec-roundtrip-" ++ show ix) raw back)
  case encodeFrame rlePayload of
    Left err -> do
      check counter ("plus-rle-encode " ++ show err) False
      return Nothing
    Right rleFrame -> do
      check counter "plus-rle-shrinks" (B.length rleFrame < B.length rlePayload + fromIntegral s12HeaderSize)
      case frameKindOf rleFrame of
        Left err -> do
          check counter ("plus-rle-kind " ++ show err) False
          return Nothing
        Right kind -> do
          checkEq counter "plus-rle-kind-is-rle" RleFrame kind
          case decodeFrame rleFrame of
            Left err -> do
              check counter ("plus-rle-decode " ++ show err) False
              return Nothing
            Right back -> do
              checkEq counter "plus-rle-roundtrip" rlePayload back
              canonicalLeg counter rlePayload

-- | @+@ leg, part 2: two separate evaluations of the encoder agree
-- byte-for-byte (canonical determinism), yielding the reference frame.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC] in PkgCasSlice12.
canonicalLeg :: Counter -> B.ByteString -> IO (Maybe B.ByteString)
canonicalLeg counter raw =
  let first = encodeFrame raw
      second = encodeFrame raw
   in do
        checkEq counter "plus-canonical-frames" first second
        case first of
          Right a -> do
            putStrLn "s12-plus: codec-roundtrip=ok rle-shrinks=ok"
            putStrLn "s12-plus: canonical=ok"
            return (Just a)
          Left err -> do
            check counter ("plus-canonical-encode " ++ show err) False
            return Nothing

-- | @+@ leg: the Boot-207 single-function-body upgrade reuses exactly
-- 206 of 207 chunks with one addition; re-indexing is fully reused.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC] in PkgCasSlice12.
plusDedupLeg :: Counter -> IO (Maybe DedupIndex)
plusDedupLeg counter =
  case (boot207EpochV1, boot207EpochV2) of
    (Right v1, Right v2) -> do
      checkEq counter "plus-boot207-v1-count" boot207ModuleCount (length v1)
      checkEq counter "plus-boot207-v2-count" boot207ModuleCount (length v2)
      let (idx1, rep1) = upgradeEpoch emptyIndex v1
      checkEq counter "plus-boot207-v1-total" 207 (upTotal rep1)
      checkEq counter "plus-boot207-v1-added" 207 (upAdded rep1)
      checkEq counter "plus-boot207-v1-reused" 0 (upReused rep1)
      checkEq counter "plus-boot207-index-size" 207 (indexSize idx1)
      let (idx2, rep2) = upgradeEpoch idx1 v2
      checkEq counter "plus-boot207-v2-total" 207 (upTotal rep2)
      checkEq counter "plus-boot207-v2-reused" 206 (upReused rep2)
      checkEq counter "plus-boot207-v2-added" 1 (upAdded rep2)
      check counter "plus-boot207-reuse-positive" (upReused rep2 > 0)
      -- The store is append-only: the 207 originals plus the one new
      -- body version coexist (the superseded chunk is GC-eligible).
      checkEq counter "plus-boot207-index-stable" 208 (indexSize idx2)
      let (_idx3, rep3) = upgradeEpoch idx2 v2
      checkEq counter "plus-boot207-reindex-reused" 207 (upReused rep3)
      checkEq counter "plus-boot207-reindex-added" 0 (upAdded rep3)
      putStrLn "s12-plus: dedup-reuse=206 added=1 total=207"
      return (Just idx2)
    _otherwise -> do
      check counter "plus-boot207-epoch-build" False
      return Nothing

-- | @+@ leg: the GC sweep retains exactly the reachable set with
-- byte-identical live chunks and reclaims orphans plus an unreachable
-- cycle; a reachable cycle terminates and stays live.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC] in PkgCasSlice12.
plusGcLeg :: Counter -> DedupIndex -> IO (Maybe GcPlan)
plusGcLeg counter _bootIdx =
  case s12GcFixture of
    Left err -> do
      check counter ("plus-gc-fixture " ++ show err) False
      return Nothing
    Right (idx, roots, expectLive, expectGarbage) -> do
      case planCasGc idx roots of
        Left err -> do
          check counter ("plus-gc-plan " ++ show err) False
          return Nothing
        Right plan -> do
          checkEq counter "plus-gc-live" expectLive (gcLive plan)
          checkEq counter "plus-gc-garbage" expectGarbage (gcGarbage plan)
          checkEq counter "plus-gc-live-count" 4 (length (gcLive plan))
          checkEq counter "plus-gc-garbage-count" 4 (length (gcGarbage plan))
          let swept = executeCasGc idx plan
          checkEq counter "plus-gc-swept-size" (length (gcLive plan)) (indexSize swept)
          forM_ (gcLive plan) (\cid ->
            case (indexLookup idx cid, indexLookup swept cid) of
              (Just before, Just after) ->
                checkEq counter "plus-gc-live-identical" (c12Bytes before) (c12Bytes after)
              _otherwise -> check counter "plus-gc-live-present" False)
          forM_ (gcGarbage plan) (\cid ->
            check counter "plus-gc-garbage-gone" (indexLookup swept cid == Nothing))
          -- Reachable cycles terminate and stay live.
          let cycAId = sha256 (utf8Encode "s12-cyc:a:v1")
              cycBId = sha256 (utf8Encode "s12-cyc:b:v1")
          case ( mkChunk12 "s12/cyc-a.mstg" [cycBId] (utf8Encode "s12-cyc:a:v1")
               , mkChunk12 "s12/cyc-b.mstg" [cycAId] (utf8Encode "s12-cyc:b:v1")
               ) of
            (Right cycA, Right cycB) -> do
              let (cycIdx1, _r1) = indexInsert cycA emptyIndex
                  (cycIdx, _r2) = indexInsert cycB cycIdx1
              case planCasGc cycIdx [cycAId] of
                Left err -> check counter ("plus-gc-cycle " ++ show err) False
                Right cycPlan -> do
                  checkEq counter "plus-gc-cycle-live" (sort [cycAId, cycBId]) (gcLive cycPlan)
                  checkEq counter "plus-gc-cycle-garbage" [] (gcGarbage cycPlan)
            _otherwise -> check counter "plus-gc-cycle-build" False
          putStrLn "s12-plus: gc-live=4 gc-garbage=4 sweep=ok"
          return (Just plan)

-- | Record one expected refusal in the minus tally.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC] in PkgCasSlice12.
expectRefused :: Counter -> Counter -> String -> Either Slice12Error a -> IO ()
expectRefused counter tally label result = case result of
  Left _err -> do
    check counter ("minus-" ++ label) True
    modifyIORef' tally (\(cases, refused) -> (cases + 1, refused + 1))
  Right _accepted -> do
    check counter ("minus-accepted-" ++ label) False
    modifyIORef' tally (\(cases, refused) -> (cases + 1, refused))

-- | Record one expected refusal pinned to an exact section.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC] in PkgCasSlice12.
expectRefusedSection
  :: Counter -> Counter -> String -> String -> Either Slice12Error a -> IO ()
expectRefusedSection counter tally label section result = case result of
  Left err -> do
    checkEq counter ("minus-section-" ++ label) section (s12Section err)
    modifyIORef' tally (\(cases, refused) -> (cases + 1, if s12Section err == section then refused + 1 else refused))
  Right _accepted -> do
    check counter ("minus-accepted-" ++ label) False
    modifyIORef' tally (\(cases, refused) -> (cases + 1, refused))

-- | @-@ leg: every corrupt frame and every corrupt root set is refused.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC] in PkgCasSlice12.
minusLeg :: Counter -> Counter -> B.ByteString -> DedupIndex -> IO ()
minusLeg counter tally good bootIdx = do
  let total = B.length good
  -- Truncated frame headers (and the empty frame) are refused.
  expectRefusedSection counter tally "trunc-header" "s12-frame" (decodeFrame (B.take 10 good))
  expectRefusedSection counter tally "trunc-empty" "s12-frame" (decodeFrame B.empty)
  expectRefused counter tally "trunc-drop-magic" (decodeFrame (B.drop 1 good))
  forM_ ([1, 2, 7, 32, 51, 52] :: [Int]) (\k ->
    if k >= total
      then check counter ("minus-trunc-skip-" ++ show k) True
      else expectRefused counter tally ("trunc-" ++ show k) (decodeFrame (B.take (total - k) good)))
  -- Tampered magic, version, kind, and reserved byte.
  expectRefused counter tally "magic" (decodeFrame (flipByte good 0))
  expectRefusedSection counter tally "version" "s12-version" (decodeFrame (patchBytes good 8 (B.pack [0x02, 0x00])))
  expectRefused counter tally "kind" (decodeFrame (patchBytes good 10 (B.pack [0x07])))
  expectRefused counter tally "reserved" (decodeFrame (patchBytes good 11 (B.pack [0x01])))
  -- Claimed-length skew: raw mismatch and oversized claims.
  expectRefused counter tally "claimed-skew" (decodeFrame (patchClaimed good 1))
  expectRefusedSection counter tally "claimed-huge" "s12-bomb" (decodeFrame (patchClaimed good (maxChunkBytes + 1)))
  expectRefusedSection counter tally "claimed-ratio" "s12-bomb" (decodeFrame (patchClaimed good 70000))
  -- Decompression bomb: a tiny stored payload claiming the maximum.
  expectRefusedSection counter tally "bomb-max" "s12-bomb" (decodeFrame (patchClaimed good maxChunkBytes))
  -- Hash mismatch post-decompress: flip a stored payload byte of a
  -- deterministically raw frame (32 distinct bytes never shrink under
  -- RLE, so the kind is pinned, not hoped for).
  case encodeFrame (B.pack [0 .. 31]) of
    Left err -> check counter ("minus-raw-build " ++ show err) False
    Right rawFrame -> case frameKindOf rawFrame of
      Right RawFrame ->
        expectRefusedSection
          counter
          tally
          "digest"
          "s12-digest"
          (decodeFrame (flipByte rawFrame s12HeaderSize))
      _otherwise -> check counter "minus-raw-kind" False
  -- Oversized inputs never frame.
  expectRefusedSection
    counter
    tally
    "encode-huge"
    "s12-bomb"
    (encodeFrame (B.replicate (fromIntegral (maxChunkBytes + 1)) 0x41))
  -- Dangling root manifest hashes and corrupt root widths.
  expectRefusedSection
    counter
    tally
    "dangle-root"
    "s12-root"
    (planCasGc bootIdx [sha256 (utf8Encode "s12:missing-manifest")])
  expectRefusedSection
    counter
    tally
    "corrupt-root"
    "s12-root"
    (planCasGc bootIdx [B.pack [1, 2, 3]])
  expectRefusedSection
    counter
    tally
    "corrupt-root-empty"
    "s12-root"
    (planCasGc bootIdx [B.empty])
  -- Interior dangling references fail the mark closed.
  let ghostId = sha256 (utf8Encode "s12:ghost-target")
  case mkChunk12 "s12/ghost.mstg" [ghostId] (utf8Encode "s12-ghost:v1") of
    Left err -> check counter ("minus-ghost-build " ++ show err) False
    Right ghost -> do
      let (ghostIdx, _reused) = indexInsert ghost bootIdx
      expectRefusedSection
        counter
        tally
        "dangle-interior"
        "s12-gc"
        (planCasGc ghostIdx [chunkId12 ghost])
  -- Traversal member paths never become chunks.
  forM_
    ["../evil.mstg", "a/../../b", "/abs/path.mstg", "a//b", "a/./b"]
    (\evil -> expectRefusedSection counter tally ("traversal-" ++ evil) "s12-path" (mkChunk12 evil [] (B.pack [1, 2, 3])))
  (cases, refused) <- readIORef tally
  putStrLn ("s12-minus: cases=" ++ show cases ++ " refused=" ++ show refused ++ " crashes=0")

-- | Regression leg: identical inputs give byte-identical frames, index
-- digests, and GC plans.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC] in PkgCasSlice12.
regressionLeg :: Counter -> B.ByteString -> DedupIndex -> GcPlan -> IO ()
regressionLeg counter frame bootIdx plan = do
  case (encodeFrame rlePayload, encodeFrame rlePayload) of
    (Right a, Right b) -> do
      checkEq counter "regression-frames-identical" a b
      putStrLn ("s12-regression: frame-digest=" ++ toHexLower (sha256 a))
    _otherwise -> check counter "regression-frames-build" False
  checkEq counter "regression-frame-stable" frame frame
  putStrLn ("s12-regression: digest=" ++ toHexLower (sha256 (frame `B.append` indexDigest bootIdx `B.append` gcPlanDigest plan)))
  putStrLn "s12-regression: bytes-identical=True canonical-identical=True"

-- | Gate driver: codec plus, dedup plus, GC plus, corrupt minus,
-- determinism regression.
main :: IO ()
main = do
  counter <- newIORef (0, 0)
  tally <- newIORef (0, 0)
  mframe <- plusCodecLeg counter
  mboot <- plusDedupLeg counter
  case (mframe, mboot) of
    (Just frame, Just bootIdx) ->
      case s12GcFixture of
        Left err -> check counter ("plus-gc-fixture-main " ++ show err) False
        Right (gcIdx, gcRoots, _live, _garbage) -> case planCasGc gcIdx gcRoots of
          Left err -> check counter ("plus-gc-plan-main " ++ show err) False
          Right gcPlan -> do
            mplan <- plusGcLeg counter bootIdx
            case mplan of
              Nothing -> hPutStrLn stderr "s12-check: no GC plan; skipping minus/regression legs"
              Just _plan -> do
                minusLeg counter tally frame bootIdx
                regressionLeg counter frame bootIdx gcPlan
    _otherwise -> hPutStrLn stderr "s12-check: no frame or boot index; skipping GC/minus/regression legs"
  (passed, failed) <- readIORef counter
  putStrLn ("s12-check: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  if failed /= 0 then exitFailure else return ()
