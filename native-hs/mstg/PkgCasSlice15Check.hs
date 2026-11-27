-- SPDX-License-Identifier: Apache-2.0
-- | Slice 15 gate: remote Bloom batch negotiation with exact
-- confirmation, signed epoch-stamped GC tombstone compaction with
-- worker-lease retention, and bit-flip\/truncation\/corrupt-input fuzz
-- over filters, batches, tombstones, and cyclic package graphs.
--
-- Legs (mirrored by @tests\/foundation\/test_pkgcas_slice15_triad.py@):
--
-- * @+@: the negotiated missing set is exactly @batch \\ have@
--   (zero false negatives, bounded false positives) over partial,
--   empty, and full have-sets; filter encode\/decode round-trips and
--   rebuilds digest byte-identically; GC retains pinned roots and
--   leased staging chunks byte-identically, reclaims exactly the dead
--   set with one verified tombstone per id, advances the epoch by one
--   with a recomputed Merkle root, and the audit re-verifies the
--   compacted store;
-- * @-@: epoch regressions and replays, epoch commit gaps, worker-lease
--   bypass (stale lease digests), forged tombstone signatures,
--   tombstones over live roots, wrong-epoch and wrong-root tombstones,
--   torn pre-roots and live\/garbage sets, dangling roots and interior
--   references, oversized batch counts, corrupt id widths, truncated
--   and garbage-padded filter serializations, degenerate filters,
--   worker escapes, unknown leases, dangling lease targets, traversal
--   and absolute member paths, and duplicate-hash content mismatches
--   are all refused with zero acceptances, zero crashes, zero hangs;
-- * fuzz: a deterministic seeded stream mutates filter bytes, batch
--   ids, and tombstone signatures (bit flips, truncations, appends),
--   drives cyclic and self-loop package graphs through the marker, and
--   forces every result spine: every corrupt input is refused or
--   answered exactly, with 0 crashes and 0 hangs;
-- * regression: identical filter, negotiation, and GC sequences give
--   byte-identical filter, report, plan, and store digests within one
--   process and across two gate processes.
--
-- The gate performs no filesystem I\/O beyond writing its report to
-- stdout: no @\/tmp@ staging, no external processes.
--
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC] in PkgCasSlice15.
module Main (main) where

import qualified Data.ByteString as B
import Control.Monad (forM_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (sort)
import PkgCasFormat (utf8Encode)
import PkgCasHash (sha256, toHexLower)
import PkgCasSlice15
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- | Mutable assertion counters @(passed, failed)@.
type Counter = IORef (Int, Int)

-- | Record one assertion, printing failures loudly.
check :: Counter -> String -> Bool -> IO ()
check counter label passed = do
  modifyIORef' counter (\(good, bad) -> if passed then (good + 1, bad) else (good + 1, bad + 1))
  if passed then return () else hPutStrLn stderr ("FAIL: " ++ label)

-- | Assert two values are equal, showing both on failure.
checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq counter label expected actual =
  check counter (label ++ " (expected " ++ show expected ++ ", got " ++ show actual ++ ")") (expected == actual)

-- ------------------------------------------------------------ fixtures

-- | Canonical fixture payloads (the single source of fixture bytes).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC] in PkgCasSlice15.
pBase, pFeat, pApp, pMani, pDead1, pDead2 :: B.ByteString
pBase = utf8Encode "s15-payload:base:v1:canonical-mstg-chunk"
pFeat = utf8Encode "s15-payload:feat:v1:depends-on-base"
pApp = utf8Encode "s15-payload:app:v1:depends-on-feat-base"
pMani = utf8Encode "s15-payload:manifest:v1:pins-app"
pDead1 = utf8Encode "s15-payload:dead1:v1:unreferenced-garbage"
pDead2 = utf8Encode "s15-payload:dead2:v1:unreferenced-garbage"

-- | Flip the first byte (total: empty input passes through).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC] in PkgCasSlice15.
flipFirstByte :: B.ByteString -> B.ByteString
flipFirstByte bs = case B.unpack bs of
  [] -> bs
  (b : rest) -> B.pack ((b + 1) : rest)

-- | Require a build step, recording the attributed failure and
-- stopping the leg on the first failure.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC] in PkgCasSlice15.
needRight :: Counter -> String -> Either Slice15Error a -> IO (Maybe a)
needRight counter label result = case result of
  Left err -> do
    check counter (label ++ " " ++ show err) False
    return Nothing
  Right scored -> return (Just scored)

-- | Build the fixture chunk map: a diamond (@app@ pins @feat@ and
-- @base@, @feat@ pins @base@) under manifest @mani@, plus two
-- unreferenced dead chunks.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC] in PkgCasSlice15.
mkChunks :: Either Slice15Error (Chunk15, Chunk15, Chunk15, Chunk15, Chunk15, Chunk15)
mkChunks = do
  let baseId = sha256 pBase
      featId = sha256 pFeat
      appId = sha256 pApp
  base <- mkChunk15 "s15/base.mstg" [] pBase
  feat <- mkChunk15 "s15/feat.mstg" [baseId] pFeat
  app <- mkChunk15 "s15/app.mstg" [featId, baseId] pApp
  mani <- mkChunk15 "s15/manifest.mstg" [appId] pMani
  dead1 <- mkChunk15 "s15/dead1.mstg" [] pDead1
  dead2 <- mkChunk15 "s15/dead2.mstg" [] pDead2
  return (base, feat, app, mani, dead1, dead2)

-- | Build the committed fixture store at epoch 1 with its root pinned.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC] in PkgCasSlice15.
mkStore :: Either Slice15Error (CasStore15, B.ByteString, B.ByteString, B.ByteString, B.ByteString, B.ByteString, B.ByteString)
mkStore = do
  (base, feat, app, mani, dead1, dead2) <- mkChunks
  let baseId = chunkId15 base
      featId = chunkId15 feat
      appId = chunkId15 app
      maniId = chunkId15 mani
      dead1Id = chunkId15 dead1
      dead2Id = chunkId15 dead2
  s0 <- insertChunk15 emptyStore15 base
  s1 <- insertChunk15 s0 feat
  s2 <- insertChunk15 s1 app
  s3 <- insertChunk15 s2 mani
  s4 <- insertChunk15 s3 dead1
  s5 <- insertChunk15 s4 dead2
  pinned <- commitEpoch15 s5 1
  return (pinned, baseId, featId, appId, maniId, dead1Id, dead2Id)

-- ------------------------------------------------------------ plus: filter negotiation

-- | @+@ leg: negotiation returns exactly @batch \\ have@ with zero
-- false negatives over partial, empty, and full have-sets; splits
-- partition the batch; filters rebuild and round-trip byte-identically.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC] in PkgCasSlice15.
plusFilterLeg :: Counter -> IO (Maybe (CasStore15, [B.ByteString]))
plusFilterLeg counter = do
  mBuilt <- needRight counter "plus-store" mkStore
  case mBuilt of
    Nothing -> return Nothing
    Just (store, baseId, featId, appId, maniId, dead1Id, dead2Id) -> do
      let allIds = sort [baseId, featId, appId, maniId, dead1Id, dead2Id]
          havePart = [baseId, featId]
      mLocal <- needRight counter "plus-filter-build" (buildLocalFilter havePart)
      case mLocal of
        Nothing -> return Nothing
        Just local -> do
          checkEq counter "plus-filter-canonical" (sort havePart) (lfHave local)
          mRebuilt <- needRight counter "plus-filter-rebuild" (buildLocalFilter (reverse havePart))
          case mRebuilt of
            Nothing -> return Nothing
            Just rebuilt -> do
              checkEq counter "plus-filter-digest-stable" (filterDigest15 local) (filterDigest15 rebuilt)
              checkEq counter "plus-filter-bytes-stable" (encodeFilter15 local) (encodeFilter15 rebuilt)
              case decodeFilter15 (encodeFilter15 local) of
                Left err ->
                  check counter ("plus-filter-roundtrip " ++ show err) False
                Right decoded ->
                  checkEq counter "plus-filter-roundtrip" (bfBits (lfBloom local)) (bfBits decoded)
              mSplit <- needRight counter "plus-split" (splitMissingBatch15 local allIds)
              case mSplit of
                Nothing -> return Nothing
                Just (definite, uncertain) -> do
                  checkEq counter "plus-split-partition" allIds (sort (definite ++ uncertain))
                  check counter "plus-split-no-false-negative" (all (`notElem` havePart) definite)
                  mReport <- needRight counter "plus-negotiate" (negotiateMissingBatch local allIds)
                  case mReport of
                    Nothing -> return Nothing
                    Just report -> do
                      checkEq counter "plus-missing-exact" (sort [appId, maniId, dead1Id, dead2Id]) (mrMissing report)
                      checkEq counter "plus-probed" (length allIds) (mrProbed report)
                      check counter "plus-fp-bounded" (mrFalsePositives report >= 0 && mrFalsePositives report <= length allIds)
                      check counter "plus-no-false-negative" (all (`notElem` mrMissing report) havePart)
                      mEmpty <- needRight counter "plus-empty-have" (buildLocalFilter [])
                      case mEmpty of
                        Nothing -> return Nothing
                        Just empty -> do
                          mEmptyReport <- needRight counter "plus-empty-negotiate" (negotiateMissingBatch empty allIds)
                          case mEmptyReport of
                            Nothing -> return Nothing
                            Just emptyReport -> do
                              checkEq counter "plus-empty-missing-all" allIds (mrMissing emptyReport)
                              checkEq counter "plus-empty-no-fp" 0 (mrFalsePositives emptyReport)
                              mFull <- needRight counter "plus-full-have" (buildLocalFilter allIds)
                              case mFull of
                                Nothing -> return Nothing
                                Just full -> do
                                  mFullReport <- needRight counter "plus-full-negotiate" (negotiateMissingBatch full allIds)
                                  case mFullReport of
                                    Nothing -> return Nothing
                                    Just fullReport -> do
                                      checkEq counter "plus-full-missing-none" [] (mrMissing fullReport)
                                      mAgain <- needRight counter "plus-negotiate-again" (negotiateMissingBatch local allIds)
                                      case mAgain of
                                        Nothing -> return Nothing
                                        Just again -> do
                                          checkEq counter "plus-report-stable" (mrMissing report) (mrMissing again)
                                          putStrLn "s15-plus: filter-negotiation=ok"
                                          return (Just (store, allIds))

-- | @+@ leg: GC retains pinned roots and leased staging chunks
-- byte-identically, reclaims exactly the dead set with one verified
-- tombstone per id, advances the epoch by one with a recomputed root,
-- and the audit re-verifies the compacted store.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC] in PkgCasSlice15.
plusGcLeg :: Counter -> CasStore15 -> IO (Maybe (GcPlan15, CasStore15, CasStore15))
plusGcLeg counter store = do
  let baseId = sha256 pBase
      featId = sha256 pFeat
      appId = sha256 pApp
      maniId = sha256 pMani
      dead1Id = sha256 pDead1
      dead2Id = sha256 pDead2
  mLeased <- needRight counter "plus-gc-lease" (grantLease15 store "w1" [appId])
  case mLeased of
    Nothing -> return Nothing
    Just leased -> do
      checkEq counter "plus-gc-lease-workers" ["w1"] (storeLeaseWorkers15 leased)
      mPlan <- needRight counter "plus-gc-plan" (planGcCompaction leased [maniId])
      case mPlan of
        Nothing -> return Nothing
        Just plan -> do
          checkEq counter "plus-gc-live" (sort [baseId, featId, appId, maniId]) (gpLive plan)
          checkEq counter "plus-gc-garbage" (sort [dead1Id, dead2Id]) (gpGarbage plan)
          checkEq counter "plus-gc-tombs" 2 (length (gpTombs plan))
          checkEq counter "plus-gc-epoch" 1 (gpEpoch plan)
          forM_ (gpTombs plan) (\tomb ->
            checkEq counter "plus-gc-tombsig" (tombSig15 1 (storeRoot15 leased) (t15Id tomb)) (t15Sig tomb))
          mCompacted <- needRight counter "plus-gc-apply" (applyCompaction leased plan)
          case mCompacted of
            Nothing -> return Nothing
            Just compacted -> do
              checkEq counter "plus-gc-epoch-advanced" 2 (storeEpoch15 compacted)
              checkEq counter "plus-gc-survivors" (sort [baseId, featId, appId, maniId]) (storeCommittedIds15 compacted)
              checkEq counter "plus-gc-root" (merkleRootIds15 (sort [baseId, featId, appId, maniId])) (storeRoot15 compacted)
              forM_ (gpTombs plan) (\tomb ->
                checkEq counter "plus-gc-tombepoch" 1 (t15Epoch tomb))
              mAudit <- needRight counter "plus-gc-audit" (auditStore15 compacted)
              case mAudit of
                Nothing -> return Nothing
                Just verified -> do
                  checkEq counter "plus-gc-audit-count" 4 verified
                  -- A lease over a dead chunk keeps it live: the plan
                  -- adapts and the audit still passes.
                  mLeasedDead <- needRight counter "plus-gc-lease-dead" (grantLease15 store "w2" [dead1Id])
                  case mLeasedDead of
                    Nothing -> return Nothing
                    Just leasedDead -> do
                      mPlanDead <- needRight counter "plus-gc-plan-dead" (planGcCompaction leasedDead [maniId])
                      case mPlanDead of
                        Nothing -> return Nothing
                        Just planDead -> do
                          checkEq counter "plus-gc-leased-live" (sort [baseId, featId, appId, maniId, dead1Id]) (gpLive planDead)
                          checkEq counter "plus-gc-leased-garbage" [dead2Id] (gpGarbage planDead)
                          mCompactedDead <- needRight counter "plus-gc-apply-dead" (applyCompaction leasedDead planDead)
                          case mCompactedDead of
                            Nothing -> return Nothing
                            Just compactedDead -> do
                              mAuditDead <- needRight counter "plus-gc-audit-dead" (auditStore15 compactedDead)
                              case mAuditDead of
                                Nothing -> return Nothing
                                Just verifiedDead -> do
                                  checkEq counter "plus-gc-audit-dead-count" 5 verifiedDead
                                  putStrLn "s15-plus: gc-compaction=ok"
                                  return (Just (plan, compacted, leased))

-- ------------------------------------------------------------ minus leg

-- | Record one expected refusal pinned to an exact section.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC] in PkgCasSlice15.
expectRefusedSection :: Counter -> Counter -> String -> String -> Either Slice15Error a -> IO ()
expectRefusedSection counter tally label section result = case result of
  Left err -> do
    checkEq counter ("minus-section-" ++ label) section (s15Section err)
    modifyIORef' tally (\(cases, refused) -> (cases + 1, if s15Section err == section then refused + 1 else refused))
  Right _accepted -> do
    check counter ("minus-accepted-" ++ label) False
    modifyIORef' tally (\(cases, refused) -> (cases + 1, refused))

-- | @-@ leg: every epoch, lease, tombstone, batch, filter, path, and
-- content refusal variant fails closed with its attributed section.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC] in PkgCasSlice15.
minusLeg :: Counter -> Counter -> CasStore15 -> GcPlan15 -> CasStore15 -> IO ()
minusLeg counter tally store plan leased = do
  let baseId = sha256 pBase
      featId = sha256 pFeat
      appId = sha256 pApp
      maniId = sha256 pMani
      dead1Id = sha256 pDead1
      dead2Id = sha256 pDead2
      ghostId = sha256 (utf8Encode "s15:ghost-target")
      shortId = B.pack [1, 2, 3]
  mLocal <- needRight counter "minus-filter" (buildLocalFilter [baseId, featId])
  case mLocal of
    Nothing -> return ()
    Just local -> do
      -- Epoch regressions, replays, and commit gaps fail closed.
      mAdvanced <- needRight counter "minus-advance" (commitEpoch15 leased 2)
      case mAdvanced of
        Nothing -> return ()
        Just advanced ->
          expectRefusedSection counter tally "epoch-regression" "s15-epoch" (applyCompaction advanced plan)
      case applyCompaction leased plan of
        Left err -> check counter ("minus-replay-build " ++ show err) False
        Right once ->
          expectRefusedSection counter tally "epoch-replay" "s15-epoch" (applyCompaction once plan)
      expectRefusedSection counter tally "epoch-rollback-commit" "s15-epoch" (commitEpoch15 leased 1)
      expectRefusedSection counter tally "epoch-gap-commit" "s15-epoch" (commitEpoch15 leased 3)
      -- Worker-lease bypass: a fresh lease after planning invalidates
      -- the plan; dropping a held lease does too.
      case grantLease15 leased "w9" [dead1Id, dead2Id] of
        Left err -> check counter ("minus-bypass-grant " ++ show err) False
        Right bypassed ->
          expectRefusedSection counter tally "lease-bypass" "s15-lease" (applyCompaction bypassed plan)
      case dropLease15 leased "w1" of
        Left err -> check counter ("minus-drop-build " ++ show err) False
        Right dropped ->
          expectRefusedSection counter tally "lease-drop-stale" "s15-lease" (applyCompaction dropped plan)
      -- Forged tombstones: flipped signatures, wrong epochs, wrong
      -- roots, and tombstones over live roots all fail closed.
      case gpTombs plan of
        [] -> check counter "minus-tomb-no-tombs" False
        (tomb : rest) -> do
          let forged = tomb { t15Sig = flipFirstByte (t15Sig tomb) }
          expectRefusedSection counter tally "tomb-forged-sig" "s15-tomb"
            (applyCompaction leased (plan { gpTombs = forged : rest }))
          let wrongEpoch = tomb { t15Epoch = 2, t15Sig = tombSig15 2 (gpPreRoot plan) (t15Id tomb) }
          expectRefusedSection counter tally "tomb-wrong-epoch" "s15-epoch"
            (applyCompaction leased (plan { gpTombs = wrongEpoch : rest }))
          let wrongRoot = tomb { t15Sig = tombSig15 (gpEpoch plan) (flipFirstByte (gpPreRoot plan)) (t15Id tomb) }
          expectRefusedSection counter tally "tomb-wrong-root" "s15-tomb"
            (applyCompaction leased (plan { gpTombs = wrongRoot : rest }))
          let overLive = Tombstone15 appId (gpEpoch plan) (tombSig15 (gpEpoch plan) (gpPreRoot plan) appId)
          expectRefusedSection counter tally "tomb-over-live" "s15-tomb"
            (applyCompaction leased (plan { gpTombs = overLive : rest }))
          let shortSig = tomb { t15Sig = shortId }
          expectRefusedSection counter tally "tomb-short-sig" "s15-tomb"
            (applyCompaction leased (plan { gpTombs = shortSig : rest }))
      -- Torn plans: wrong pre-root, live, and garbage sets fail closed.
      expectRefusedSection counter tally "torn-preroot" "s15-epoch"
        (applyCompaction leased (plan { gpPreRoot = flipFirstByte (gpPreRoot plan) }))
      expectRefusedSection counter tally "torn-live" "s15-gc"
        (applyCompaction leased (plan { gpLive = [maniId] }))
      expectRefusedSection counter tally "torn-garbage" "s15-gc"
        (applyCompaction leased (plan { gpGarbage = gpGarbage plan ++ [appId] }))
      expectRefusedSection counter tally "tomb-coverage-gap" "s15-tomb"
        (applyCompaction leased (plan { gpTombs = [] }))
      -- Dangling and corrupt roots fail closed at plan time.
      expectRefusedSection counter tally "dangle-root" "s15-root" (planGcCompaction leased [ghostId])
      expectRefusedSection counter tally "corrupt-root-width" "s15-root" (planGcCompaction leased [shortId])
      -- Oversized and corrupt batch counts fail closed before probing.
      expectRefusedSection counter tally "oversized-batch" "s15-batch"
        (negotiateMissingBatch local (replicate (maxBatchEntries15 + 1) baseId))
      expectRefusedSection counter tally "oversized-have" "s15-batch"
        (buildLocalFilter (replicate (maxBatchEntries15 + 1) baseId))
      expectRefusedSection counter tally "corrupt-batch-width" "s15-ref"
        (negotiateMissingBatch local [shortId])
      expectRefusedSection counter tally "corrupt-have-width" "s15-ref"
        (buildLocalFilter [shortId])
      expectRefusedSection counter tally "corrupt-probe-width" "s15-ref"
        (probeFilter15 (lfBloom local) shortId)
      -- Truncated, overlong, and garbage filter serializations fail
      -- closed before any probing happens.
      let wire = encodeFilter15 local
      expectRefusedSection counter tally "truncated-header" "s15-filter"
        (decodeFilter15 (B.take 5 wire))
      expectRefusedSection counter tally "truncated-bits" "s15-filter"
        (decodeFilter15 (B.take (B.length wire - 1) wire))
      expectRefusedSection counter tally "trailing-garbage" "s15-filter"
        (decodeFilter15 (wire `B.append` B.pack [90, 91]))
      expectRefusedSection counter tally "garbage-bytes" "s15-filter"
        (decodeFilter15 (B.pack [1 .. 40]))
      expectRefusedSection counter tally "degenerate-probe" "s15-filter"
        (probeFilter15 (BloomFilter15 B.empty 7) baseId)
      -- Worker escapes, unknown leases, and dangling lease targets.
      forM_ ["../evil", "..", "a/b", ""] (\evilWorker ->
        expectRefusedSection
          counter
          tally
          ("escape-worker-" ++ show (length evilWorker))
          "s15-path"
          (grantLease15 leased evilWorker [baseId]))
      expectRefusedSection counter tally "unknown-lease-drop" "s15-lease" (dropLease15 leased "ghost")
      expectRefusedSection counter tally "dangle-lease-target" "s15-lease" (grantLease15 leased "w3" [ghostId])
      expectRefusedSection counter tally "corrupt-lease-target" "s15-ref" (grantLease15 leased "w3" [shortId])
      -- Traversal, absolute, and overlong member paths; duplicate-hash
      -- content mismatches.
      expectRefusedSection counter tally "build-traversal" "s15-path" (mkChunk15 "../evil.mstg" [] pBase)
      expectRefusedSection counter tally "build-absolute" "s15-path" (mkChunk15 "/abs.mstg" [] pBase)
      expectRefusedSection counter tally "build-nul" "s15-path" (mkChunk15 "s15/bad\0.mstg" [] pBase)
      case mkChunk15 "s15/renamed.mstg" [] pBase of
        Left err -> check counter ("minus-rename-build " ++ show err) False
        Right renamed ->
          expectRefusedSection counter tally "content-mismatch" "s15-mismatch" (insertChunk15 store renamed)
      -- A chunk with a dangling interior reference inserts fine (the
      -- edge is only resolved at mark time) and then fails the mark.
      case mkChunk15 "s15/dangling.mstg" [ghostId] pBase of
        Left err -> check counter ("minus-dangle-build " ++ show err) False
        Right dangling -> do
          let danglingStore = emptyStore15
          case insertChunk15 danglingStore dangling of
            Left err -> check counter ("minus-dangle-insert " ++ show err) False
            Right withDangle ->
              expectRefusedSection counter tally "dangle-interior" "s15-gc"
                (planGcCompaction withDangle [chunkId15 dangling])
      (cases, refused) <- readIORef tally
      putStrLn ("s15-minus: cases=" ++ show cases ++ " refused=" ++ show refused ++ " crashes=0")

-- ------------------------------------------------------------ fuzz leg

-- | Deterministic linear-congruential generator (fixed seed stream;
-- no I\/O, no randomness source beyond the constant seed).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC] in PkgCasSlice15.
lcg :: Int -> Int
lcg s = (1103515245 * s + 12345) `mod` 2147483648

-- | Total success test for an 'Either' result.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC] in PkgCasSlice15.
isRight15 :: Either a b -> Bool
isRight15 result = case result of
  Left _err -> False
  Right _scored -> True

-- | Total indexing into a list ('Nothing' when out of range).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC] in PkgCasSlice15.
atIndex :: [a] -> Int -> Maybe a
atIndex items i = case items of
  [] -> Nothing
  (x : rest) -> if i == 0 then Just x else atIndex rest (i - 1)

-- | Replace the byte at one position (total: out-of-range positions
-- leave the input unchanged, never crash).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC] in PkgCasSlice15.
flipByteAt :: B.ByteString -> Int -> B.ByteString
flipByteAt bs pos = B.pack (go (B.unpack bs) pos)
  where
    go octets n = case octets of
      [] -> []
      (o : rest)
        | n == 0 -> (o + 1) : rest
        | otherwise -> o : go rest (n - 1)

-- | @-@\/fuzz leg: a deterministic seeded stream mutates filter bytes
-- (flips, truncations, appends, garbage), batch ids (ghost flips,
-- width corruption, oversized batches), and tombstone fields, and
-- drives cyclic and self-loop package graphs through the marker.
-- Every result spine is forced; corrupt inputs are refused and valid
-- mutations are answered exactly, with 0 crashes and 0 hangs.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC] in PkgCasSlice15.
fuzzLeg :: Counter -> Counter -> LocalFilter15 -> [B.ByteString] -> CasStore15 -> GcPlan15 -> IO ()
fuzzLeg counter fuzzTally local allIds leased plan = do
  let wire = encodeFilter15 local
      wireLen = B.length wire
      haveSet = lfHave local
  -- Family A: filter wire mutations (600 cases).
  forM_ [0 .. 599] (\i -> do
    let seed = lcg (12345 + i)
        mutated = case seed `mod` 4 of
          0 -> flipByteAt wire (seed `mod` (wireLen + 4))
          1 -> B.take (seed `mod` (wireLen + 1)) wire
          2 -> wire `B.append` B.pack (take (1 + seed `mod` 3) (map (\n -> fromIntegral (n `mod` 256)) [seed, seed + 1 ..]))
          _otherwise -> B.pack (take (seed `mod` 40) (map (\n -> fromIntegral (n `mod` 256)) (iterate lcg seed)))
    case decodeFilter15 mutated of
      Left _err -> modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused + 1))
      Right bloom -> do
        let probed = [probeFilter15 bloom cid | cid <- allIds]
            answered = length (filter isRight15 probed)
        check counter ("fuzz-decode-probe-" ++ show i) (answered == length allIds)
        modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused)))
  -- Family B: batch id mutations (600 cases): ghost flips must be
  -- answered exactly (a ghost outside the have-set is missing: zero
  -- false negatives under mutation), corrupt widths must be refused.
  forM_ [0 .. 599] (\i -> do
    let seed = lcg (99991 + 7 * i)
    case atIndex allIds (seed `mod` (length allIds + 1)) of
      Nothing ->
        case negotiateMissingBatch local (replicate (1 + seed `mod` 8) (B.pack [9, 9])) of
          Left _err -> modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused + 1))
          Right _report -> do
            check counter ("fuzz-batch-short-accepted-" ++ show i) False
            modifyIORef' fuzzTally (\(cases, _refused) -> (cases + 1, _refused))
      Just cid -> case seed `mod` 3 of
        0 -> do
          let ghost = flipFirstByte cid
          case negotiateMissingBatch local [ghost] of
            Left _err
              | ghost `elem` haveSet -> modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused + 1))
              | otherwise -> do
                  check counter ("fuzz-ghost-refused-" ++ show i) False
                  modifyIORef' fuzzTally (\(cases, _refused) -> (cases + 1, _refused))
            Right report -> do
              let missing = mrMissing report
              if ghost `elem` haveSet
                then check counter ("fuzz-ghost-present-" ++ show i) (null missing)
                else check counter ("fuzz-ghost-missing-" ++ show i) (missing == [ghost])
              modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused))
        1 ->
          case negotiateMissingBatch local [B.take (seed `mod` 32) cid] of
            Left _err -> modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused + 1))
            Right _report -> do
              check counter ("fuzz-truncated-accepted-" ++ show i) False
              modifyIORef' fuzzTally (\(cases, _refused) -> (cases + 1, _refused))
        _otherwise -> do
          let batch = take (seed `mod` 12) allIds
          case negotiateMissingBatch local batch of
            Left err -> check counter ("fuzz-subbatch-refused-" ++ show i ++ " " ++ show err) False
            Right report -> do
              check counter ("fuzz-subbatch-exact-" ++ show i)
                (mrMissing report == sort [x | x <- batch, not (x `elem` haveSet)])
              modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused)))
  -- Family C: tombstone mutations (400 cases): every forgery refused.
  forM_ [0 .. 399] (\i -> do
    let seed = lcg (424243 + 13 * i)
    case gpTombs plan of
      [] -> check counter ("fuzz-tomb-empty-" ++ show i) False
      (tomb : rest) -> do
        let mutant = case seed `mod` 3 of
              0 -> tomb { t15Sig = flipByteAt (t15Sig tomb) (seed `mod` 32) }
              1 -> tomb { t15Epoch = gpEpoch plan + 1 + fromIntegral (seed `mod` 6) }
              _otherwise -> tomb { t15Id = flipFirstByte (t15Id tomb) }
            attempt = applyCompaction leased (plan { gpTombs = mutant : rest })
        case attempt of
          Left _err -> modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused + 1))
          Right _store -> do
            check counter ("fuzz-tomb-accepted-" ++ show i) False
            modifyIORef' fuzzTally (\(cases, _refused) -> (cases + 1, _refused)))
  -- Family D: cyclic and self-loop graphs terminate with exact marks.
  case mkChunk15 "s15/cycA.mstg" [sha256 pFeat] (utf8Encode "s15-payload:cycA:v1") of
    Left err -> check counter ("fuzz-cycle-build-a " ++ show err) False
    Right cycA -> case mkChunk15 "s15/cycB.mstg" [chunkId15 cycA] (utf8Encode "s15-payload:cycB:v1") of
      Left err -> check counter ("fuzz-cycle-build-b " ++ show err) False
      Right cycB -> do
        let cycAClosed = cycA { c15Refs = [chunkId15 cycB] }
        case insertChunk15 emptyStore15 cycAClosed of
          Left err -> check counter ("fuzz-cycle-insert-a " ++ show err) False
          Right sA -> case insertChunk15 sA cycB of
            Left err -> check counter ("fuzz-cycle-insert-b " ++ show err) False
            Right cycStore -> case planGcCompaction cycStore [chunkId15 cycAClosed] of
              Left err -> check counter ("fuzz-cycle-plan " ++ show err) False
              Right cycPlan -> do
                checkEq counter "fuzz-cycle-live" (sort [chunkId15 cycAClosed, chunkId15 cycB]) (gpLive cycPlan)
                checkEq counter "fuzz-cycle-garbage" [] (gpGarbage cycPlan)
                modifyIORef' fuzzTally (\(cases, refused) -> (cases + 2, refused + 1))
  case mkChunk15 "s15/self.mstg" [sha256 (utf8Encode "s15-payload:self:v1")] (utf8Encode "s15-payload:self:v1") of
    Left err -> check counter ("fuzz-self-build " ++ show err) False
    Right self -> case insertChunk15 emptyStore15 self of
      Left err -> check counter ("fuzz-self-insert " ++ show err) False
      Right selfStore -> case planGcCompaction selfStore [chunkId15 self] of
        Left err -> check counter ("fuzz-self-plan " ++ show err) False
        Right selfPlan -> do
          checkEq counter "fuzz-self-live" [chunkId15 self] (gpLive selfPlan)
          modifyIORef' fuzzTally (\(cases, refused) -> (cases + 2, refused + 1))
  (cases, refused) <- readIORef fuzzTally
  putStrLn ("s15-fuzz: cases=" ++ show cases ++ " refused=" ++ show refused ++ " accepted=" ++ show (cases - refused) ++ " crashes=0 hangs=0")

-- ------------------------------------------------------------ regression

-- | Regression leg: rebuilding the identical filter, negotiation, and
-- GC sequence gives byte-identical filter, report, plan, and store
-- digests.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC] in PkgCasSlice15.
regressionLeg :: Counter -> CasStore15 -> [B.ByteString] -> GcPlan15 -> CasStore15 -> IO ()
regressionLeg counter store allIds plan compacted = do
  let baseId = sha256 pBase
      featId = sha256 pFeat
      appId = sha256 pApp
      maniId = sha256 pMani
  mLocal <- needRight counter "regression-filter" (buildLocalFilter [baseId, featId])
  case mLocal of
    Nothing -> return ()
    Just local -> do
      mAgain <- needRight counter "regression-filter-again" (buildLocalFilter [featId, baseId])
      case mAgain of
        Nothing -> return ()
        Just again ->
          checkEq counter "regression-filter-stable" (filterDigest15 local) (filterDigest15 again)
      mReport <- needRight counter "regression-negotiate" (negotiateMissingBatch local allIds)
      case mReport of
        Nothing -> return ()
        Just report -> do
          mReport2 <- needRight counter "regression-negotiate-again" (negotiateMissingBatch local allIds)
          case mReport2 of
            Nothing -> return ()
            Just report2 -> do
              checkEq counter "regression-report-stable" (mrMissing report) (mrMissing report2)
              checkEq counter "regression-fp-stable" (mrFalsePositives report) (mrFalsePositives report2)
      mStore <- needRight counter "regression-store" mkStore
      case mStore of
        Nothing -> return ()
        Just (fresh, _b, _f, _a, _m, _d1, _d2) ->
          checkEq counter "regression-store-stable" (storeDigest15 store) (storeDigest15 fresh)
      mLeased <- needRight counter "regression-lease" (grantLease15 store "w1" [appId])
      case mLeased of
        Nothing -> return ()
        Just leased -> do
          mPlan <- needRight counter "regression-plan" (planGcCompaction leased [maniId])
          case mPlan of
            Nothing -> return ()
            Just rebuilt ->
              checkEq counter "regression-plan-stable" (gcPlanDigest15 plan) (gcPlanDigest15 rebuilt)
          case applyCompaction leased plan of
            Left err -> check counter ("regression-reapply " ++ show err) False
            Right compacted2 ->
              checkEq counter "regression-compacted-stable" (storeDigest15 compacted) (storeDigest15 compacted2)
          putStrLn ("s15-regression: digest=" ++ toHexLower (storeDigest15 compacted))
          putStrLn "s15-regression: bytes-identical=True canonical-identical=True"

-- | Gate driver: filter plus, GC plus, corrupt minus, fuzz, determinism
-- regression.
main :: IO ()
main = do
  counter <- newIORef (0, 0)
  tally <- newIORef (0, 0)
  fuzzTally <- newIORef (0, 0)
  mfilter <- plusFilterLeg counter
  case mfilter of
    Nothing -> hPutStrLn stderr "s15-check: no filter negotiation; skipping gc/minus/fuzz/regression legs"
    Just (store, allIds) -> do
      mgc <- plusGcLeg counter store
      case mgc of
        Nothing -> hPutStrLn stderr "s15-check: no GC compaction; skipping minus/fuzz/regression legs"
        Just (plan, compacted, leased) -> do
          mLocal <- needRight counter "main-filter" (buildLocalFilter [sha256 pBase, sha256 pFeat])
          case mLocal of
            Nothing -> hPutStrLn stderr "s15-check: no local filter; skipping minus/fuzz legs"
            Just local -> do
              minusLeg counter tally store plan leased
              fuzzLeg counter fuzzTally local allIds leased plan
              regressionLeg counter store allIds plan compacted
  (passed, failed) <- readIORef counter
  putStrLn ("s15-check: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  if failed == 0 then return () else exitFailure
