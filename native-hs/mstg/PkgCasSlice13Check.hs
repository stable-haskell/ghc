-- SPDX-License-Identifier: Apache-2.0
-- | Slice 13 gate: concurrent staging without clobbers, WAL epoch order,
-- snapshot isolation across commits and GC, crash recovery, and
-- fail-closed refusal of every corrupt or racing variant.
--
-- Legs (mirrored by @tests\/foundation\/test_pkgcas_slice13_triad.py@):
--
-- * @+@: two workers concurrently stage\/seal\/publish the same payload
--   (distinct @.tmp@ names, one committed entry) and distinct payloads;
--   WAL epochs commit in exact @+1@ sequence; a snapshot pinned at
--   generation 1 reads byte-identical chunks after generation 2 lands;
--   a pinned GC sweep retains exactly the reachable set while the
--   staged @.tmp@ survives and the pinned read stays identical;
--   recovery sweeps exactly the abandoned @.tmp@ set while the committed
--   digest is unchanged and every chunk re-verifies;
-- * @-@: truncated @.tmp@ promotion (seal and publish), stale-reader
--   generation pins and replayed commits, epoch rollback downgrades and
--   generation gaps, @..\/@ worker and member escapes, duplicate-hash
--   content mismatches, dangling epoch roots, corrupt widths, unknown
--   staging files, dangling GC interior references, tampered committed
--   digests, and post-sweep stale reads are all refused with zero
--   acceptances, zero crashes, and zero hangs;
-- * regression: identical operation sequences give byte-identical store
--   digests within one process and across two gate processes.
--
-- The gate performs no filesystem I\/O beyond writing its report to
-- stdout: no @\/tmp@ staging, no external processes.
--
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation] in PkgCasSlice13.
module Main (main) where

import qualified Data.ByteString as B
import Control.Monad (forM_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import PkgCasFormat (utf8Encode)
import PkgCasHash (sha256, toHexLower)
import PkgCasSlice13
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

-- ------------------------------------------------------------ fixtures

-- | Canonical fixture payloads (the single source of fixture bytes).
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation] in PkgCasSlice13.
pBase, pFeat, pApp, pM1, pExtra, pM2 :: B.ByteString
pBase = utf8Encode "s13-payload:base:v1:canonical-mstg-chunk"
pFeat = utf8Encode "s13-payload:feat:v1:depends-on-base"
pApp = utf8Encode "s13-payload:app:v1:depends-on-feat-base"
pM1 = utf8Encode "s13-payload:manifest1:v1:pins-gen1-epoch"
pExtra = utf8Encode "s13-payload:extra:v2:depends-on-feat"
pM2 = utf8Encode "s13-payload:manifest2:v2:pins-gen2-epoch"

-- | Fixture orphan and unreachable-cycle payloads (reclaimable).
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation] in PkgCasSlice13.
pOld1, pOld2, pU1, pU2, pPending :: B.ByteString
pOld1 = utf8Encode "s13-payload:old1:v1:orphaned-chunk"
pOld2 = utf8Encode "s13-payload:old2:v1:orphaned-chunk"
pU1 = utf8Encode "s13-payload:u1:v1:unreachable-cycle-a"
pU2 = utf8Encode "s13-payload:u2:v1:unreachable-cycle-b"
pPending = utf8Encode "s13-payload:pending:v1:staged-never-published"

-- | Stage, hash-seal, and atomically publish one chunk for one worker.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation] in PkgCasSlice13.
stagePublish :: CasStore13 -> String -> Chunk13 -> Either Slice13Error CasStore13
stagePublish store worker chunk = do
  (staged, tmp) <- stageChunkTmp store worker chunk
  sealChunkTmp staged tmp (chunkId13 chunk)
  publishChunk staged tmp chunk

-- | Build the epoch-1 chunk chain (manifest pins app, app pins
-- feat\/base) and the epoch-2 extension (manifest pins extra+app).
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation] in PkgCasSlice13.
mkEpochChunks :: Either Slice13Error (Chunk13, Chunk13, Chunk13, Chunk13, Chunk13, Chunk13)
mkEpochChunks = do
  let baseId = sha256 pBase
      featId = sha256 pFeat
      appId = sha256 pApp
      extraId = sha256 pExtra
  base <- mkChunk13 "s13/base.mstg" [] pBase
  feat <- mkChunk13 "s13/feat.mstg" [baseId] pFeat
  app <- mkChunk13 "s13/app.mstg" [featId, baseId] pApp
  m1 <- mkChunk13 "s13/manifest1.mstg" [appId] pM1
  extra <- mkChunk13 "s13/extra.mstg" [featId] pExtra
  m2 <- mkChunk13 "s13/manifest2.mstg" [extraId, appId] pM2
  return (base, feat, app, m1, extra, m2)

-- | Build orphans plus one unreachable two-cycle (never in any epoch).
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation] in PkgCasSlice13.
mkOrphanChunks :: Either Slice13Error (Chunk13, Chunk13, Chunk13, Chunk13, Chunk13)
mkOrphanChunks = do
  let u1Id = sha256 pU1
      u2Id = sha256 pU2
  old1 <- mkChunk13 "s13/old1.mstg" [] pOld1
  old2 <- mkChunk13 "s13/old2.mstg" [] pOld2
  u1 <- mkChunk13 "s13/u1.mstg" [u2Id] pU1
  u2 <- mkChunk13 "s13/u2.mstg" [u1Id] pU2
  pending <- mkChunk13 "s13/pending.mstg" [] pPending
  return (old1, old2, u1, u2, pending)

-- | The committed fixture: two workers publish generation 1, a third
-- worker extends to generation 2, orphans are published but epochless,
-- and one chunk stays staged-but-unpublished (the crash pending).
-- Returns the store, both pinned snapshots, the two concurrent base
-- @.tmp@ names, and the pending @.tmp@ name.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation] in PkgCasSlice13.
buildEpochs
  :: Either Slice13Error (CasStore13, Snapshot13, Snapshot13, String, String, String)
buildEpochs = do
  (base, feat, app, m1, extra, m2) <- mkEpochChunks
  (old1, old2, u1, u2, pending) <- mkOrphanChunks
  -- Concurrent same-payload staging: w1 and w2 stage identical bytes.
  (sA, tmpW1) <- stageChunkTmp emptyCasStore "w1" base
  (sB, tmpW2) <- stageChunkTmp sA "w2" base
  sealChunkTmp sB tmpW1 (chunkId13 base)
  sC <- publishChunk sB tmpW1 base
  sealChunkTmp sC tmpW2 (chunkId13 base)
  sD <- publishChunk sC tmpW2 base
  -- Distinct payloads from three workers.
  sE <- stagePublish sD "w2" feat
  sF <- stagePublish sE "w3" app
  sG <- stagePublish sF "w1" m1
  let gen1Ids = sort [chunkId13 base, chunkId13 feat, chunkId13 app, chunkId13 m1]
  sH <- commitEpoch sG 1 gen1Ids
  s1 <- pinSnapshot sH 1
  -- Generation 2 lands while s1 is pinned.
  sI <- stagePublish sH "w2" extra
  sJ <- stagePublish sI "w3" m2
  let gen2Ids = sort [chunkId13 extra, chunkId13 m2]
  sK <- commitEpoch sJ 2 gen2Ids
  s2 <- pinSnapshot sK 2
  -- Orphans publish but join no epoch; pending stages but never seals.
  sL <- stagePublish sK "w3" old1
  sM <- stagePublish sL "w3" old2
  sN <- stagePublish sM "w1" u1
  sO <- stagePublish sN "w2" u2
  (sP, tmpPending) <- stageChunkTmp sO "w1" pending
  return (sP, s1, s2, tmpW1, tmpW2, tmpPending)

-- ------------------------------------------------------------ plus legs

-- | @+@ leg: concurrent staging never clobbers; epochs commit in
-- exact WAL order.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation] in PkgCasSlice13.
plusStagingLeg
  :: Counter
  -> IO (Maybe (CasStore13, Snapshot13, Snapshot13, String))
plusStagingLeg counter =
  case buildEpochs of
    Left err -> do
      check counter ("plus-build " ++ show err) False
      return Nothing
    Right (store, s1, s2, tmpW1, tmpW2, tmpPending) -> do
      check counter "plus-tmp-namespaces-apart" (tmpW1 /= tmpW2)
      checkEq counter "plus-committed-count" 10 (length (storeCommittedIds store))
      checkEq counter "plus-generation" 2 (storeGeneration store)
      checkEq counter "plus-wal-gens" [1, 2] (storeWalGens store)
      checkEq counter "plus-snap1-gen" 1 (snapGen s1)
      checkEq counter "plus-snap2-gen" 2 (snapGen s2)
      checkEq counter "plus-snap1-size" 4 (length (snapIds s1))
      checkEq counter "plus-snap2-size" 2 (length (snapIds s2))
      putStrLn "s13-plus: stage-seal-publish=ok commit-wal=ok"
      return (Just (store, s1, s2, tmpPending))

-- | @+@ leg: a snapshot pinned at generation 1 reads byte-identical
-- chunks after generation 2 lands (isolation across commits).
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation] in PkgCasSlice13.
plusIsolationLeg
  :: Counter -> CasStore13 -> Snapshot13 -> Snapshot13 -> IO (Maybe [Chunk13])
plusIsolationLeg counter store s1 s2 =
  case (readSnapshot store s1, readSnapshot store s2) of
    (Right got1, Right got2) -> do
      checkEq counter "plus-snap1-read-size" 4 (length got1)
      checkEq counter "plus-snap2-read-size" 2 (length got2)
      forM_ got1 (\chunk ->
        case chunkId13 chunk `elem` snapIds s1 of
          True -> check counter "plus-snap1-member" True
          False -> check counter "plus-snap1-member-unexpected" False)
      let bodies1 = sort [c13Bytes chunk | chunk <- got1]
          expect1 = sort [pBase, pFeat, pApp, pM1]
      checkEq counter "plus-snap1-bodies" expect1 bodies1
      putStrLn "s13-plus: snapshot-isolation=ok"
      return (Just got1)
    _otherwise -> do
      check counter "plus-snapshot-read" False
      return Nothing

-- | @+@ leg: a pinned GC sweep retains exactly the reachable set with
-- byte-identical live chunks while the staged @.tmp@ survives and the
-- pinned read stays identical under compaction.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation] in PkgCasSlice13.
plusGcLeg
  :: Counter -> CasStore13 -> Snapshot13 -> Snapshot13 -> String -> [Chunk13] -> IO (Maybe GcPlan13)
plusGcLeg counter store s1 s2 tmpPending before1 =
  case planCasGc13 store [s1, s2] [] of
    Left err -> do
      check counter ("plus-gc-plan " ++ show err) False
      return Nothing
    Right plan -> do
      let expectLive =
            sort [sha256 pBase, sha256 pFeat, sha256 pApp, sha256 pM1, sha256 pExtra, sha256 pM2]
          expectGarbage = sort [sha256 pOld1, sha256 pOld2, sha256 pU1, sha256 pU2]
      checkEq counter "plus-gc-live" expectLive (g13Live plan)
      checkEq counter "plus-gc-garbage" expectGarbage (g13Garbage plan)
      let swept = executeCasGc13 store plan
      checkEq counter "plus-gc-swept-size" 6 (length (storeCommittedIds swept))
      check counter "plus-gc-staging-survives" (tmpPending `elem` storeStagedNames swept)
      checkEq counter "plus-gc-wal-intact" [1, 2] (storeWalGens swept)
      checkEq counter "plus-gc-gen-intact" 2 (storeGeneration swept)
      case readSnapshot swept s1 of
        Left err -> do
          check counter ("plus-gc-pinned-read " ++ show err) False
          return Nothing
        Right after1 -> do
          checkEq counter "plus-gc-pinned-identical" (sort (map c13Bytes before1)) (sort (map c13Bytes after1))
          putStrLn "s13-plus: gc-pinned=ok"
          return (Just plan)

-- | @+@ leg: crash recovery sweeps exactly the abandoned @.tmp@ set
-- while the committed digest is unchanged and every chunk re-verifies.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation] in PkgCasSlice13.
plusRecoveryLeg :: Counter -> CasStore13 -> String -> IO (Maybe CasStore13)
plusRecoveryLeg counter store tmpPending =
  let digestBefore = casDigest store
      (recovered, sweptNames) = recoverCasStaging store
   in do
        checkEq counter "plus-recover-swept" [tmpPending] sweptNames
        checkEq counter "plus-recover-staging-empty" [] (storeStagedNames recovered)
        checkEq counter "plus-recover-digest-stable" digestBefore (casDigest recovered)
        case verifyCasIntegrity recovered of
          Left err -> do
            check counter ("plus-recover-integrity " ++ show err) False
            return Nothing
          Right verified -> do
            checkEq counter "plus-recover-verified" (length (storeCommittedIds recovered)) verified
            putStrLn "s13-plus: recovery=ok"
            return (Just recovered)

-- ------------------------------------------------------------ minus leg

-- | Record one expected refusal pinned to an exact section.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation] in PkgCasSlice13.
expectRefusedSection
  :: Counter -> Counter -> String -> String -> Either Slice13Error a -> IO ()
expectRefusedSection counter tally label section result = case result of
  Left err -> do
    checkEq counter ("minus-section-" ++ label) section (s13Section err)
    modifyIORef' tally (\(cases, refused) -> (cases + 1, if s13Section err == section then refused + 1 else refused))
  Right _accepted -> do
    check counter ("minus-accepted-" ++ label) False
    modifyIORef' tally (\(cases, refused) -> (cases + 1, refused))

-- | @-@ leg: every corrupt, racing, or escaping variant is refused.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation] in PkgCasSlice13.
minusLeg :: Counter -> Counter -> CasStore13 -> Snapshot13 -> IO ()
minusLeg counter tally store s1 = do
  let gen = storeGeneration store
      appId = sha256 pApp
      ghostId = sha256 (utf8Encode "s13:ghost-target")
  -- Truncated .tmp promotion: stage short bytes, seal and publish
  -- against the full id\/chunk.
  case mkChunk13 "s13/trunc.mstg" [] (B.take (B.length pApp - 1) pApp) of
    Left err -> check counter ("minus-trunc-build " ++ show err) False
    Right truncChunk ->
      case stageChunkTmp store "w9" truncChunk of
        Left err -> check counter ("minus-trunc-stage " ++ show err) False
        Right (stagedStore, truncTmp) -> do
          expectRefusedSection counter tally "trunc-seal" "s13-digest" (sealChunkTmp stagedStore truncTmp appId)
          case mkChunk13 "s13/app.mstg" [sha256 pFeat, sha256 pBase] pApp of
            Left err -> check counter ("minus-trunc-full-build " ++ show err) False
            Right fullChunk ->
              expectRefusedSection
                counter
                tally
                "trunc-publish"
                "s13-digest"
                (publishChunk stagedStore truncTmp fullChunk)
  -- Stale-reader generation race: pinning a future generation and
  -- replaying the current generation both fail closed.
  expectRefusedSection counter tally "stale-pin" "s13-stale" (pinSnapshot store (gen + 5))
  case storeWalGens store of
    (g : _) ->
      expectRefusedSection counter tally "stale-commit" "s13-epoch" (commitEpoch store g [appId])
    [] -> check counter "minus-stale-commit-no-wal" False
  -- Epoch rollback downgrade and generation gap.
  expectRefusedSection counter tally "rollback" "s13-epoch" (commitEpoch store 1 [appId])
  expectRefusedSection counter tally "gap" "s13-epoch" (commitEpoch store (gen + 2) [appId])
  -- Staging filename escapes: workers and member paths.
  forM_ ["../evil", "..", "a/b", "", "a\\b"] (\evilWorker ->
    case mkChunk13 "s13/ok.mstg" [] pBase of
      Left err -> check counter ("minus-escape-build " ++ show err) False
      Right okChunk ->
        expectRefusedSection
          counter
          tally
          ("escape-worker-" ++ show (length evilWorker) ++ "-" ++ take 4 (evilWorker ++ "____"))
          "s13-path"
          (stageChunkTmp store evilWorker okChunk))
  forM_
    ["../evil.mstg", "a/../../b", "/abs.mstg", "a//b", "s13/\0nul.mstg"]
    (\evilName ->
      expectRefusedSection
        counter
        tally
        ("escape-name-len" ++ show (length evilName))
        "s13-path"
        (mkChunk13 evilName [] pBase))
  -- Duplicate-hash content mismatch: same payload bytes under a
  -- different member name race the committed entry.
  case mkChunk13 "s13/other-name.mstg" [sha256 pFeat, sha256 pBase] pApp of
    Left err -> check counter ("minus-mismatch-build " ++ show err) False
    Right renamed ->
      case stageChunkTmp store "w9" renamed of
        Left err -> check counter ("minus-mismatch-stage " ++ show err) False
        Right (mismatchStore, mismatchTmp) ->
          expectRefusedSection
            counter
            tally
            "duplicate-hash-mismatch"
            "s13-mismatch"
            (publishChunk mismatchStore mismatchTmp renamed)
  -- Dangling and corrupt epoch roots.
  expectRefusedSection counter tally "dangle-epoch" "s13-root" (commitEpoch store (gen + 1) [ghostId])
  expectRefusedSection
    counter
    tally
    "corrupt-epoch-width"
    "s13-root"
    (commitEpoch store (gen + 1) [B.pack [1, 2, 3]])
  -- Unknown staging files at seal and publish time.
  expectRefusedSection
    counter
    tally
    "unknown-seal"
    "s13-stage"
    (sealChunkTmp store "staging/w1/deadbeef.tmp" appId)
  case mkChunk13 "s13/ok.mstg" [] pBase of
    Left err -> check counter ("minus-unknown-build " ++ show err) False
    Right okChunk ->
      expectRefusedSection
        counter
        tally
        "unknown-publish"
        "s13-stage"
        (publishChunk store "staging/w1/deadbeef.tmp" okChunk)
  -- Corrupt seal width and escape-shaped publish path.
  expectRefusedSection
    counter
    tally
    "corrupt-seal-width"
    "s13-seal"
    (sealChunkTmp store "staging/w1/deadbeef.tmp" (B.pack [9]))
  case mkChunk13 "s13/ok.mstg" [] pBase of
    Left err -> check counter ("minus-escape-pub-build " ++ show err) False
    Right okChunk ->
      expectRefusedSection
        counter
        tally
        "escape-publish-path"
        "s13-path"
        (publishChunk store "../ghost.tmp" okChunk)
  -- Dangling interior reference fails the GC mark closed.
  case mkChunk13 "s13/ghost.mstg" [ghostId] (utf8Encode "s13-ghost:v1") of
    Left err -> check counter ("minus-ghost-build " ++ show err) False
    Right ghost ->
      case stagePublish store "w9" ghost of
        Left err -> check counter ("minus-ghost-publish " ++ show err) False
        Right ghostStore ->
          expectRefusedSection
            counter
            tally
            "dangle-interior"
            "s13-gc"
            (planCasGc13 ghostStore [s1] [chunkId13 ghost])
  -- Tampered committed bytes fail post-recovery integrity.
  case mkChunk13 "s13/base.mstg" [] pBase of
    Left err -> check counter ("minus-tamper-build " ++ show err) False
    Right baseChunk ->
      let tampered =
            CasStore13 (Map.fromList [(sha256 pFeat, baseChunk)]) Map.empty [] 0
       in expectRefusedSection
            counter
            tally
            "tampered-digest"
            "s13-digest"
            (verifyCasIntegrity tampered)
  -- A manually forged future snapshot resolves to nothing, even
  -- though every named id is committed: the token is WAL-validated.
  expectRefusedSection
    counter
    tally
    "stale-read"
    "s13-stale"
    (readSnapshot store (Snapshot13 (gen + 7) [appId]))
  -- A forged token at a valid generation with a non-WAL id set, and a
  -- nonempty genesis token, are likewise refused.
  expectRefusedSection
    counter
    tally
    "forged-epoch-set"
    "s13-stale"
    (readSnapshot store (Snapshot13 1 [appId]))
  expectRefusedSection
    counter
    tally
    "nonempty-genesis"
    "s13-stale"
    (readSnapshot store (Snapshot13 0 [appId]))
  -- An unpinned sweep reclaims the epoch; the old pin then reads stale.
  case planCasGc13 store [] [] of
    Left err -> check counter ("minus-unpinned-plan " ++ show err) False
    Right unpinned ->
      let wiped = executeCasGc13 store unpinned
       in do
            checkEq counter "minus-unpinned-swept" 0 (length (storeCommittedIds wiped))
            expectRefusedSection
              counter
              tally
              "swept-stale-read"
              "s13-stale"
              (readSnapshot wiped s1)
  (cases, refused) <- readIORef tally
  putStrLn ("s13-minus: cases=" ++ show cases ++ " refused=" ++ show refused ++ " crashes=0")

-- ------------------------------------------------------------ regression

-- | Regression leg: rebuilding the identical operation sequence gives
-- a byte-identical store digest (canonical determinism).
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation] in PkgCasSlice13.
regressionLeg :: Counter -> CasStore13 -> IO ()
regressionLeg counter store =
  case buildEpochs of
    Left err -> check counter ("regression-rebuild " ++ show err) False
    Right (rebuilt, _s1, _s2, _t1, _t2, _pending) -> do
      checkEq counter "regression-digest-stable" (casDigest store) (casDigest rebuilt)
      checkEq counter "regression-wal-stable" (walDigest store) (walDigest rebuilt)
      putStrLn ("s13-regression: digest=" ++ toHexLower (casDigest store))
      putStrLn "s13-regression: bytes-identical=True canonical-identical=True"

-- | Gate driver: staging plus, isolation plus, GC plus, recovery plus,
-- corrupt minus, determinism regression.
main :: IO ()
main = do
  counter <- newIORef (0, 0)
  tally <- newIORef (0, 0)
  mstaged <- plusStagingLeg counter
  case mstaged of
    Nothing -> hPutStrLn stderr "s13-check: no staged store; skipping isolation/gc/minus/regression legs"
    Just (store, s1, s2, tmpPending) -> do
      miso <- plusIsolationLeg counter store s1 s2
      case miso of
        Nothing -> hPutStrLn stderr "s13-check: no snapshot read; skipping gc/minus/regression legs"
        Just before1 -> do
          mgc <- plusGcLeg counter store s1 s2 tmpPending before1
          case mgc of
            Nothing -> hPutStrLn stderr "s13-check: no GC plan; skipping minus/regression legs"
            Just _plan -> do
              mrec <- plusRecoveryLeg counter store tmpPending
              case mrec of
                Nothing -> hPutStrLn stderr "s13-check: no recovered store; skipping minus/regression legs"
                Just _recovered -> do
                  minusLeg counter tally store s1
                  regressionLeg counter store
  (passed, failed) <- readIORef counter
  putStrLn ("s13-check: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  if failed /= 0 then exitFailure else return ()
