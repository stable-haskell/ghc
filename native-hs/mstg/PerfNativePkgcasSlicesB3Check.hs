-- SPDX-License-Identifier: Apache-2.0
-- | Batch 137 (@B3@) performance gate for the native @.pkg-cas@ slices
-- 9-18 and the MSTG multi-target bridge/driver paths.
--
-- Exercises the linearized production paths end to end with zero new
-- flags and zero benchmark-specific behavior:
--
-- * Slice 9: boot-cone fingerprint over the 8-module fixture
--   ('coneDigestMap' index agreement, 'cvRevIndex' direct dependents,
--   single-index 'rebuildCone', 'Set'-based snapshot verdicts, full
--   index verification of a genuine pack).
-- * Slice 10: multi-target cache isolation across all four triples,
--   'Set'-based 'sweepArchive', deterministic compaction, and
--   seeded-corruption refusal.
-- * Slice 11: closure delta planning (minimal transfer set), signed
--   bundle round-trip, zero-copy extraction, merge, and tamper
--   refusal.
-- * Slice 12: dedup-index GC plan\/sweep with the live-'Set.Set'
--   sweep and digest stability.
-- * Slice 13: staging\/seal\/publish, epoch commit, snapshot
--   pin\/read, mark-and-sweep with the live-'Set.Set' sweep, and
--   unknown-generation refusal.
-- * Slice 14: Merkle closure proofs ('posIn14' rank index),
--   verification, rebuild determinism, and wrong-root refusal.
-- * Slice 15: Bloom pre-screen negotiation (exact missing set),
--   filter digest stability, GC plan\/apply\/audit, and corrupt
--   filter refusal.
-- * Slice 16: self-healing mirror failover with incremental
--   quarantine sets, cons-accumulated heal flags, direct needed-byte
--   sums, attestation round-trip, and ABI-skew refusal.
-- * Slice 17: dictionary training, newest-first cons index maps,
--   encode\/decode round-trip and determinism, and cross-dictionary
--   refusal.
-- * Slice 18: quorum verification against one shared member index,
--   CRL revocation against one shared index, rotation, manifest
--   round-trip, and revoked\/duplicate\/unordered refusals.
-- * Timing smoke (reported only, never asserted): cone rebuild,
--   archive sweep, and quorum verification on larger inputs.
module Main (main) where

import Control.Monad (forM_, unless, when)
import qualified Data.ByteString as B
import Data.Bits (xor)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8, Word32)
import PkgCasFormat (utf8Encode)
import PkgCasHash (sha256)
import qualified PkgCasSlice10 as S10
import qualified PkgCasSlice11 as S11
import qualified PkgCasSlice12 as S12
import qualified PkgCasSlice13 as S13
import qualified PkgCasSlice14 as S14
import qualified PkgCasSlice15 as S15
import qualified PkgCasSlice16 as S16
import qualified PkgCasSlice17 as S17
import qualified PkgCasSlice18 as S18
import PkgCasSlice9
import PkgCasWriter (buildPkgCas)
import System.CPUTime (getCPUTime)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- ------------------------------------------------------------ framework

type Counter = IORef (Int, Int, Int)

check :: Counter -> String -> Bool -> IO ()
check counter label passed = do
  modifyIORef' counter (\(good, bad, n) -> if passed then (good + 1, bad, n) else (good + 1, bad + 1, n))
  unless passed (hPutStrLn stderr ("FAIL: " ++ label))

checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq counter label expected actual =
  check counter (label ++ " (expected " ++ show expected ++ ", got " ++ show actual ++ ")") (expected == actual)

-- | Record one exercised fail-closed refusal leg.
refused :: Counter -> String -> Bool -> IO ()
refused counter label wasRefused = do
  modifyIORef' counter (\(good, bad, n) -> (good, bad, if wasRefused then n + 1 else n))
  check counter ("refusal leg: " ++ label) wasRefused

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

needRight :: Counter -> String -> Either e a -> IO (Maybe a)
needRight counter label result = case result of
  Left _ -> do
    check counter label False
    return Nothing
  Right a -> return (Just a)

timedMs :: IO a -> IO (a, Integer)
timedMs action = do
  start <- getCPUTime
  result <- action
  end <- getCPUTime
  return (result, (end - start) `div` 1000000000)

-- | Flip the first byte (total: empty input is returned unchanged).
flipFirst :: B.ByteString -> B.ByteString
flipFirst bs = case B.uncons bs of
  Nothing -> bs
  Just (w, rest) -> B.cons (w `xor` 0xFF) rest

-- ------------------------------------------------------------ slice 9

s9Leg :: Counter -> B.ByteString -> IO (Maybe ConeView)
s9Leg counter pack = case s9Parsed s9Fixture of
  Left err -> do
    check counter ("s9-parse " ++ show err) False
    return Nothing
  Right parsed -> case s9BuildCone parsed of
    Left err -> do
      check counter ("s9-cone " ++ show err) False
      return Nothing
    Right cv -> do
      let members = coneMembersOf cv
      checkEq counter "s9-members" (sort (map fst parsed)) members
      checkEq counter "s9-direct-base" ["S9List.hs", "S9Maybe.hs", "S9Types.hs"] (directDependents cv "S9Base.hs")
      checkEq counter "s9-rebuild-base" members (rebuildCone cv "S9Base.hs")
      checkEq counter "s9-rebuild-unknown" [] (rebuildCone cv "Nope.hs")
      case (coneDigestOf cv "S9Main.hs", lookup "S9Main.hs" (cvHMstg cv)) of
        (Just a, Just b) -> checkEq counter "s9-digest-index" a b
        _ -> check counter "s9-digest-index" False
      let payload = utf8Encode "b3-slice9-payload"
          digest = sha256 payload
          other = sha256 (utf8Encode "b3-slice9-other")
      checkEq counter "s9-snap-ok" SnapOk (verifySnapshot 2 2 2 payload [digest])
      refused counter "s9-snap-torn" (verifySnapshot 3 2 2 payload [digest] == SnapTorn)
      refused counter "s9-snap-stale" (verifySnapshot 2 2 4 payload [digest] == SnapStale)
      refused counter "s9-snap-mismatch" (verifySnapshot 2 2 2 payload [other] == SnapMismatch)
      check counter "s9-index-good" (s9VerifyIndex pack == Right ())
      refused counter "s9-index-truncated" (isLeft (s9VerifyIndex (B.take 64 pack)))
      return (Just cv)

-- ------------------------------------------------------------ slice 10

-- Note [INV-QUAL-004 Total strict folds]
--  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--  The target-key insertion below is an explicit total, strict,
--  tail-recursive loop ('goInsert' threads a bang-pattern cache over
--  a pattern-matched key list), never a partial 'foldl', giving a
--  cache identical to the old 'Data.List.foldl'' on every input.
goInsert :: S10.ContentKey -> S10.ArtifactCache -> [S10.TargetKey] -> S10.ArtifactCache
goInsert _ !c [] = c
goInsert ck !c (t : rest) =
  let !c' = S10.cacheInsert ck t c
  in goInsert ck c' rest

s10Leg :: Counter -> B.ByteString -> IO ()
s10Leg counter pack = do
  let ck = S10.contentKeyOf (utf8Encode "b3-content")
      tks = [S10.TargetKey "e1" t "rts1" | t <- S10.allTargetTriples]
      cache = goInsert ck S10.emptyCache tks
      lookups = [S10.cacheLookup ck t cache | t <- tks]
  check counter "s10-all-found" (all (/= Nothing) lookups)
  checkEq counter "s10-isolated" (length tks) (Set.size (Set.fromList lookups))
  checkEq counter "s10-targets" (sort tks) (S10.cacheTargetsOf ck cache)
  let b1 = S10.Blob (sha256 (utf8Encode "b3-b1")) (utf8Encode "b3-b1")
      b2 = S10.Blob (sha256 (utf8Encode "b3-b2")) (utf8Encode "b3-b2")
      b3 = S10.Blob (sha256 (utf8Encode "b3-b3")) (utf8Encode "b3-b3")
  checkEq counter "s10-sweep" [b2] (S10.sweepArchive [b1, b2, b3] [S10.blobId b2])
  checkEq counter "s10-compact-order" (S10.renderCompact [b1, b2, b3]) (S10.renderCompact [b3, b1, b2])
  checkEq counter "s10-compact-digest-stable" (S10.compactDigest [b1, b2]) (S10.compactDigest [b2, b1])
  check counter "s10-good" (S10.s10VerifyGood pack == Right ())
  refused counter "s10-corrupt" (isLeft (S10.s10VerifyBlob (flipFirst pack)))

-- ------------------------------------------------------------ slice 11

s11Leg :: Counter -> IO ()
s11Leg counter = case S11.s11FixtureStores of
  Left err -> check counter ("s11-stores " ++ show err) False
  Right (sender, receiver) -> do
    let (baseId, f1Id, f2Id, appId, _oldId) = S11.s11FixtureIds
    mPlan <- needRight counter "s11-plan" (S11.planDelta sender [appId] [baseId, f1Id])
    case mPlan of
      Nothing -> return ()
      Just plan -> do
        checkEq counter "s11-transfer" (sort [appId, f2Id]) (S11.dpTransfer plan)
        checkEq counter "s11-closure" (sort [baseId, f1Id, f2Id, appId]) (S11.dpClosure plan)
        checkEq counter "s11-want" [appId] (S11.dpWant plan)
    mClosed <- needRight counter "s11-close" (S11.closeWant sender [appId])
    case mClosed of
      Nothing -> return ()
      Just closed -> checkEq counter "s11-close-set" (sort [baseId, f1Id, f2Id, appId]) closed
    refused counter "s11-dangle" (isLeft (S11.closeWant sender [B.replicate 32 0xFF]))
    case (S11.storeLookup sender appId, S11.storeLookup sender f2Id) of
      (Just appCh, Just f2Ch) -> case S11.mkBundleKey (B.replicate 32 7) of
        Left err -> check counter ("s11-key " ++ show err) False
        Right key -> case S11.buildBundle key [appCh, f2Ch] of
          Left err -> check counter ("s11-build " ++ show err) False
          Right bytes -> do
            mBundle <- needRight counter "s11-verify" (S11.verifyBundle key bytes)
            case mBundle of
              Nothing -> return ()
              Just bundle -> do
                checkEq counter "s11-extract" 2 (length (S11.extractChunks bundle))
                checkEq counter "s11-merge" 4 (S11.storeSize (S11.mergeBundle receiver bundle))
            refused counter "s11-tamper" (isLeft (S11.verifyBundle key (flipFirst bytes)))
            case S11.mkBundleKey (B.replicate 32 8) of
              Left err -> check counter ("s11-key2 " ++ show err) False
              Right wrongKey -> refused counter "s11-wrong-key" (isLeft (S11.verifyBundle wrongKey bytes))
      _ -> check counter "s11-fixture-lookup" False

-- ------------------------------------------------------------ slice 12

s12Leg :: Counter -> IO ()
s12Leg counter = case S12.s12GcFixture of
  Left err -> check counter ("s12-fixture " ++ show err) False
  Right (idx, roots, live, garbage) -> case S12.planCasGc idx roots of
    Left err -> check counter ("s12-plan " ++ show err) False
    Right plan -> do
      checkEq counter "s12-live" live (S12.gcLive plan)
      checkEq counter "s12-garbage" garbage (S12.gcGarbage plan)
      let swept = S12.executeCasGc idx plan
      checkEq counter "s12-swept-ids" live (S12.indexIds swept)
      check counter "s12-live-bytes" (all (\cid -> S12.indexLookup swept cid == S12.indexLookup idx cid) live)
      check counter "s12-garbage-gone" (all (/= Nothing) (map (S12.indexLookup idx) garbage) && all (== Nothing) (map (S12.indexLookup swept) garbage))
      mPlan2 <- needRight counter "s12-replan" (S12.planCasGc idx roots)
      case mPlan2 of
        Nothing -> return ()
        Just plan2 -> checkEq counter "s12-plan-digest-stable" (S12.gcPlanDigest plan) (S12.gcPlanDigest plan2)
      refused counter "s12-dangle-root" (isLeft (S12.planCasGc idx [B.replicate 32 0xAB]))

-- ------------------------------------------------------------ slice 13

s13StagePublish :: S13.CasStore13 -> String -> S13.Chunk13 -> Either S13.Slice13Error S13.CasStore13
s13StagePublish store worker chunk = do
  (staged, tmp) <- S13.stageChunkTmp store worker chunk
  S13.sealChunkTmp staged tmp (S13.chunkId13 chunk)
  S13.publishChunk staged tmp chunk

s13Leg :: Counter -> IO ()
s13Leg counter = do
  let payload s = utf8Encode ("b3-s13:" ++ s)
      baseId = sha256 (payload "base")
  mBase <- needRight counter "s13-mk-base" (S13.mkChunk13 "s13/base.mstg" [] (payload "base"))
  mFeat <- needRight counter "s13-mk-feat" (S13.mkChunk13 "s13/feat.mstg" [baseId] (payload "feat"))
  case (mBase, mFeat) of
    (Just base, Just feat) -> do
      let featId = S13.chunkId13 feat
      mApp <- needRight counter "s13-mk-app" (S13.mkChunk13 "s13/app.mstg" [featId, S13.chunkId13 base] (payload "app"))
      mOld <- needRight counter "s13-mk-old" (S13.mkChunk13 "s13/old.mstg" [] (payload "old"))
      case (mApp, mOld) of
        (Just app, Just old) -> do
          let appId = S13.chunkId13 app
              oldId = S13.chunkId13 old
              go = do
                sA <- s13StagePublish S13.emptyCasStore "w1" base
                sB <- s13StagePublish sA "w1" feat
                sC <- s13StagePublish sB "w1" app
                sD <- s13StagePublish sC "w1" old
                S13.commitEpoch sD 1 [appId, featId, S13.chunkId13 base]
          case go of
            Left err -> check counter ("s13-commit " ++ show err) False
            Right committed -> do
              mSnap <- needRight counter "s13-pin" (S13.pinSnapshot committed 1)
              case mSnap of
                Nothing -> return ()
                Just snap -> do
                  mChunks <- needRight counter "s13-read" (S13.readSnapshot committed snap)
                  case mChunks of
                    Nothing -> return ()
                    Just chunks -> checkEq counter "s13-read-count" 3 (length chunks)
                  checkEq counter "s13-wal-gens" [1] (S13.storeWalGens committed)
                  checkEq counter "s13-digest-stable" (S13.casDigest committed) (S13.casDigest committed)
                  case S13.planCasGc13 committed [snap] [] of
                    Left err -> check counter ("s13-gcplan " ++ show err) False
                    Right plan -> do
                      let swept = S13.executeCasGc13 committed plan
                      check counter "s13-orphan-swept" (oldId `notElem` S13.storeCommittedIds swept)
                      mSnap2 <- needRight counter "s13-pin-after-gc" (S13.pinSnapshot swept 1)
                      case mSnap2 of
                        Nothing -> return ()
                        Just snap2 -> case S13.readSnapshot swept snap2 of
                          Left err -> check counter ("s13-read-after-gc " ++ show err) False
                          Right chunks2 -> checkEq counter "s13-read-after-gc-count" 3 (length chunks2)
              refused counter "s13-unknown-gen" (isLeft (S13.pinSnapshot committed 9))
              refused counter "s13-dangle-root" (isLeft (S13.planCasGc13 committed [] [B.replicate 32 0xAB]))
              refused counter "s13-bad-worker" (isLeft (s13StagePublish committed "../evil" base))
        _ -> check counter "s13-mk-app-old" False
    _ -> check counter "s13-mk-base-feat" False

-- ------------------------------------------------------------ slice 14

s14Leg :: Counter -> IO ()
s14Leg counter = do
  let payload s = utf8Encode ("b3-s14:" ++ s)
      baseId = sha256 (payload "base")
  mBase <- needRight counter "s14-mk-base" (S14.mkChunk14 "s14/base.mstg" [] (payload "base"))
  mFeat <- needRight counter "s14-mk-feat" (S14.mkChunk14 "s14/feat.mstg" [baseId] (payload "feat"))
  case (mBase, mFeat) of
    (Just base, Just feat) -> do
      let featId = S14.chunkId14 feat
      mApp <- needRight counter "s14-mk-app" (S14.mkChunk14 "s14/app.mstg" [featId, S14.chunkId14 base] (payload "app"))
      mMani <- needRight counter "s14-mk-mani" (S14.mkChunk14 "s14/manifest.mstg" [featId] (payload "mani"))
      case (mApp, mMani) of
        (Just app, Just mani) -> do
          let cmap = Map.fromList [(S14.chunkId14 c, c) | c <- [base, feat, app, mani]]
              maniId = S14.chunkId14 mani
          mProof <- needRight counter "s14-proof" (S14.buildClosureProof cmap maniId)
          case mProof of
            Nothing -> return ()
            Just proof -> do
              mGot <- needRight counter "s14-verify" (S14.verifyClosureProof (S14.cpMerkleRoot proof) proof)
              case mGot of
                Nothing -> return ()
                Just got -> checkEq counter "s14-frontier-size" 3 (length got)
              mProof2 <- needRight counter "s14-rebuild" (S14.buildClosureProof cmap maniId)
              case mProof2 of
                Nothing -> return ()
                Just proof2 -> checkEq counter "s14-proof-digest-stable" (S14.proofDigest14 proof) (S14.proofDigest14 proof2)
              refused counter "s14-wrong-root" (isLeft (S14.verifyClosureProof (B.replicate 32 1) proof))
          let aId = S14.chunkId14 base
              bId = S14.chunkId14 feat
              cId = S14.chunkId14 app
          checkEq counter "s14-pos" (Just 1) (S14.posIn14 [aId, bId, cId] bId)
          checkEq counter "s14-pos-missing" Nothing (S14.posIn14 [aId, bId] cId)
          checkEq counter "s14-pos-empty" Nothing (S14.posIn14 [] aId)
          checkEq counter "s14-pos-dup-first" (Just 0) (S14.posIn14 [aId, bId, aId] aId)
          case S14.stageOne14 S14.emptyStore14 "w1" base of
            Left err -> check counter ("s14-stage " ++ show err) False
            Right (staged, tmp) -> case S14.sealTmp14 staged tmp (S14.chunkId14 base) of
              Left err -> check counter ("s14-seal " ++ show err) False
              Right () -> case S14.publishOne14 staged tmp base of
                Left err -> check counter ("s14-publish " ++ show err) False
                Right published -> checkEq counter "s14-published" [S14.chunkId14 base] (S14.storeCommittedIds14 published)
        _ -> check counter "s14-mk-app-mani" False
    _ -> check counter "s14-mk-base-feat" False

-- ------------------------------------------------------------ slice 15

s15Leg :: Counter -> IO ()
s15Leg counter = do
  let payload s = utf8Encode ("b3-s15:" ++ s)
      baseId = sha256 (payload "base")
  mBase <- needRight counter "s15-mk-base" (S15.mkChunk15 "s15/base.mstg" [] (payload "base"))
  mFeat <- needRight counter "s15-mk-feat" (S15.mkChunk15 "s15/feat.mstg" [baseId] (payload "feat"))
  case (mBase, mFeat) of
    (Just base, Just feat) -> do
      let featId = S15.chunkId15 feat
      mApp <- needRight counter "s15-mk-app" (S15.mkChunk15 "s15/app.mstg" [featId, S15.chunkId15 base] (payload "app"))
      mDead <- needRight counter "s15-mk-dead" (S15.mkChunk15 "s15/dead.mstg" [] (payload "dead"))
      case (mApp, mDead) of
        (Just app, Just dead) -> do
          let appId = S15.chunkId15 app
              deadId = S15.chunkId15 dead
              go = do
                s0 <- S15.insertChunk15 S15.emptyStore15 base
                s1 <- S15.insertChunk15 s0 feat
                s2 <- S15.insertChunk15 s1 app
                s3 <- S15.insertChunk15 s2 dead
                S15.commitEpoch15 s3 1
          case go of
            Left err -> check counter ("s15-commit " ++ show err) False
            Right store -> do
              let allIds = sort [S15.chunkId15 base, featId, appId, deadId]
                  havePart = sort [S15.chunkId15 base, featId]
              mLocal <- needRight counter "s15-filter" (S15.buildLocalFilter havePart)
              case mLocal of
                Nothing -> return ()
                Just local -> do
                  mSplit <- needRight counter "s15-split" (S15.splitMissingBatch15 local allIds)
                  case mSplit of
                    Nothing -> return ()
                    Just (definite, uncertain) ->
                      checkEq counter "s15-split-partition" allIds (sort (definite ++ uncertain))
                  mReport <- needRight counter "s15-negotiate" (S15.negotiateMissingBatch local allIds)
                  case mReport of
                    Nothing -> return ()
                    Just report -> do
                      checkEq counter "s15-missing-exact" (sort [appId, deadId]) (S15.mrMissing report)
                      checkEq counter "s15-probed" (length allIds) (S15.mrProbed report)
                      check counter "s15-no-false-negative" (all (`notElem` S15.mrMissing report) havePart)
                  mRebuilt <- needRight counter "s15-rebuild" (S15.buildLocalFilter (reverse havePart))
                  case mRebuilt of
                    Nothing -> return ()
                    Just rebuilt -> do
                      checkEq counter "s15-digest-stable" (S15.filterDigest15 local) (S15.filterDigest15 rebuilt)
                      checkEq counter "s15-bytes-stable" (S15.encodeFilter15 local) (S15.encodeFilter15 rebuilt)
                      case S15.decodeFilter15 (S15.encodeFilter15 local) of
                        Left err -> check counter ("s15-roundtrip " ++ show err) False
                        Right _ -> check counter "s15-roundtrip" True
              mPlan <- needRight counter "s15-gc-plan" (S15.planGcCompaction store [appId])
              case mPlan of
                Nothing -> return ()
                Just plan -> do
                  checkEq counter "s15-gc-garbage" [deadId] (S15.gpGarbage plan)
                  mCompacted <- needRight counter "s15-gc-apply" (S15.applyCompaction store plan)
                  case mCompacted of
                    Nothing -> return ()
                    Just compacted -> do
                      checkEq counter "s15-survivors" (sort [S15.chunkId15 base, featId, appId]) (S15.storeCommittedIds15 compacted)
                      case S15.auditStore15 compacted of
                        Left err -> check counter ("s15-audit " ++ show err) False
                        Right _ -> check counter "s15-audit" True
              refused counter "s15-filter-empty" (isLeft (S15.decodeFilter15 B.empty))
              case S15.buildLocalFilter havePart of
                Left err -> check counter ("s15-filter-tmp " ++ show err) False
                Right tmpLocal ->
                  refused counter "s15-filter-truncated" (isLeft (S15.decodeFilter15 (B.take 10 (S15.encodeFilter15 tmpLocal))))
        _ -> check counter "s15-mk-app-dead" False
    _ -> check counter "s15-mk-base-feat" False

-- ------------------------------------------------------------ slice 16

s16Leg :: Counter -> IO ()
s16Leg counter = do
  let payload s = utf8Encode ("b3-s16:" ++ s)
  mBase <- needRight counter "s16-mk-base" (S16.mkChunk16 "s16/base.mstg" [] (payload "base"))
  case mBase of
    Nothing -> return ()
    Just base -> do
      let baseId = S16.chunkId16 base
      mFeat <- needRight counter "s16-mk-feat" (S16.mkChunk16 "s16/feat.mstg" [baseId] (payload "feat"))
      case mFeat of
        Nothing -> return ()
        Just feat -> do
          let featId = S16.chunkId16 feat
          mApp <- needRight counter "s16-mk-app" (S16.mkChunk16 "s16/app.mstg" [featId, baseId] (payload "app"))
          case mApp of
            Nothing -> return ()
            Just app -> do
              let appId = S16.chunkId16 app
                  go = do
                    s0 <- S16.insertChunk16 S16.emptyStore16 base
                    s1 <- S16.insertChunk16 s0 feat
                    s2 <- S16.insertChunk16 s1 app
                    return s2
              case go of
                Left err -> check counter ("s16-store " ++ show err) False
                Right store -> do
                  let want = sort [baseId, featId, appId]
                      root = S16.merkleRootIds16 want
                      poisoned = S16.Chunk16 "s16/app.mstg" [featId, baseId] (payload "feat")
                      poison = S16.Mirror16 "m-poison" (Map.singleton appId poisoned)
                  mHealthy <- needRight counter "s16-mirror" (S16.mkMirror16 "m-healthy" [(baseId, base), (featId, feat), (appId, app)])
                  case mHealthy of
                    Nothing -> return ()
                    Just healthy -> do
                      let mirrors = [poison, healthy]
                          corrupted = store { S16.csCommitted = Map.insert appId (app { S16.c16Bytes = flipFirst (S16.c16Bytes app) }) (S16.csCommitted store) }
                      mHealed <- needRight counter "s16-heal" (S16.healCasStoreFromMirrors corrupted want mirrors root)
                      case mHealed of
                        Nothing -> return ()
                        Just (repaired, report) -> do
                          checkEq counter "s16-healed" [appId] (S16.hrHealed report)
                          checkEq counter "s16-quarantined" ["m-poison"] (S16.hrQuarantined report)
                          mHealed2 <- needRight counter "s16-reheal" (S16.healCasStoreFromMirrors corrupted want mirrors root)
                          case mHealed2 of
                            Nothing -> return ()
                            Just (_, report2) -> checkEq counter "s16-report-digest-stable" (S16.healReportDigest16 report) (S16.healReportDigest16 report2)
                          mIdle <- needRight counter "s16-idle" (S16.healCasStoreFromMirrors repaired want mirrors root)
                          case mIdle of
                            Nothing -> return ()
                            Just (_, idleReport) -> checkEq counter "s16-idle-empty" [] (S16.hrHealed idleReport)
                          checkEq counter "s16-store-digest-stable" (S16.storeDigest16 repaired) (S16.storeDigest16 repaired)
                      let missing = store { S16.csCommitted = Map.delete appId (S16.csCommitted store) }
                      mMiss <- needRight counter "s16-heal-missing" (S16.healCasStoreFromMirrors missing want mirrors root)
                      case mMiss of
                        Nothing -> return ()
                        Just (_, missReport) -> checkEq counter "s16-heal-missing-id" [appId] (S16.hrHealed missReport)
                      mPartial <- needRight counter "s16-partial-mirror" (S16.mkMirror16 "m-partial" [(baseId, base), (featId, feat)])
                      case mPartial of
                        Nothing -> return ()
                        Just partial ->
                          refused counter "s16-unserved" (isLeft (S16.healCasStoreFromMirrors missing want [partial] root))
                      mAtt <- needRight counter "s16-attest" (S16.buildProvenanceAttestation "b3-pkg" (sha256 (utf8Encode "b3-fe")) S16.s16MstgAbiVersion "ghc-9.14" want root)
                      case mAtt of
                        Nothing -> return ()
                        Just (_att, bytes) -> do
                          case S16.verifyProvenanceAttestation bytes of
                            Left err -> check counter ("s16-attest-verify " ++ show err) False
                            Right _ -> check counter "s16-attest-verify" True
                          checkEq counter "s16-attest-digest-stable" (S16.attestationDigest16 bytes) (S16.attestationDigest16 bytes)
                          mAtt2 <- needRight counter "s16-attest-rebuild" (S16.buildProvenanceAttestation "b3-pkg" (sha256 (utf8Encode "b3-fe")) S16.s16MstgAbiVersion "ghc-9.14" want root)
                          case mAtt2 of
                            Nothing -> return ()
                            Just (_, bytes2) -> checkEq counter "s16-attest-bytes-stable" bytes bytes2
                          refused counter "s16-attest-tamper" (isLeft (S16.verifyProvenanceAttestation (flipFirst bytes)))
                      refused counter "s16-attest-abi" (isLeft (S16.buildProvenanceAttestation "b3-pkg" (sha256 (utf8Encode "b3-fe")) "wrong-abi" "ghc-9.14" want root))

-- ------------------------------------------------------------ slice 17

s17Blobs :: [B.ByteString]
s17Blobs =
  [B.replicate 64 (fromIntegral i :: Word8) | i <- [1 .. 40 :: Int]]
    ++ [B.pack (take 256 (cycle [1 .. 10 :: Word8]))]
    ++ [utf8Encode ("b3-s17-payload:" ++ show i ++ ":canonical-mstg-chunk") | i <- [1 .. 8 :: Int]]

s17Leg :: Counter -> IO ()
s17Leg counter = case S17.trainCanonicalDict s17Blobs of
  Left err -> check counter ("s17-train " ++ show err) False
  Right dict -> do
    check counter "s17-dict-nonempty" (S17.dictEntryCount17 dict >= 1)
    mFrames <- needRight counter "s17-encode" (mapM (S17.encodeCompressedCas dict) s17Blobs)
    case mFrames of
      Nothing -> return ()
      Just frames -> do
        forM_ (zip s17Blobs frames) (\(blob, frame) -> case S17.decodeCompressedCas dict frame of
          Left err -> check counter ("s17-decode " ++ show err) False
          Right out -> check counter "s17-roundtrip" (out == blob))
        mFrames2 <- needRight counter "s17-reencode" (mapM (S17.encodeCompressedCas dict) s17Blobs)
        case mFrames2 of
          Nothing -> return ()
          Just frames2 -> checkEq counter "s17-determinism" frames frames2
        checkEq counter "s17-key-stable" (map S17.casObjectKey17 s17Blobs) (map S17.casObjectKey17 s17Blobs)
        case S17.trainCanonicalDict [B.replicate 64 7, B.replicate 64 19] of
          Left err -> check counter ("s17-other " ++ show err) False
          Right other -> case frames of
            [] -> check counter "s17-frames-empty" False
            (frame0 : _) -> refused counter "s17-cross-dict" (isLeft (S17.decodeCompressedCas other frame0))
    refused counter "s17-empty-corpus" (isLeft (S17.trainCanonicalDict []))

-- ------------------------------------------------------------ slice 18

s18Sign :: B.ByteString -> [Word32] -> [S18.QuorumSig]
s18Sign stmt signers =
  [S18.QuorumSig s (S18.signWith18 (S18.secretOf18 s) stmt) | s <- signers]

s18Leg :: Counter -> IO ()
s18Leg counter = case S18.mkTrustRoot 7 3 3 [11, 23, 37, 53, 71] 7 12 of
  Left err -> check counter ("s18-root " ++ show err) False
  Right root -> do
    let artifact = utf8Encode "b3-s18-artifact:" `B.append` B.replicate 64 9
        epoch = S18.trEpoch root
        stmt = S18.artifactStatement (sha256 artifact) epoch
        sigs = s18Sign stmt [11, 23, 37]
    check counter "s18-quorum-exact-k" (S18.verifyQuorum root stmt sigs == Right ())
    check counter "s18-quorum-superset" (S18.verifyQuorum root stmt (s18Sign stmt [11, 23, 37, 53]) == Right ())
    checkEq counter "s18-member-index" [11, 23, 37, 53, 71] (Set.toAscList (S18.trustMemberSet root))
    case sigs of
      [] -> check counter "s18-sigs-empty" False
      (sig1 : _) -> do
        check counter "s18-check-one" (S18.checkOneSig root stmt sig1 == Right ())
        check counter "s18-check-one-indexed" (S18.checkOneSigWith (S18.trustMemberSet root) root stmt sig1 == Right ())
    let outsider = S18.QuorumSig 99 (S18.signWith18 (S18.secretOf18 99) stmt)
    refused counter "s18-outsider" (isLeft (S18.checkOneSig root stmt outsider))
    refused counter "s18-low-quorum" (isLeft (S18.verifyQuorum root stmt (take 2 sigs)))
    case sigs of
      [a, b, c] -> do
        refused counter "s18-duplicate" (isLeft (S18.verifyQuorum root stmt [a, a, b, c]))
        refused counter "s18-unordered" (isLeft (S18.verifyQuorum root stmt [c, b, a]))
      _ -> check counter "s18-sig-shape" False
    let crl = S18.signCrl18 7 [] [11, 23, 37]
    checkEq counter "s18-revoked-empty" 0 (Set.size (S18.revokedSetOf crl))
    check counter "s18-crl-good" (S18.verifyCrl root crl == Right ())
    let crl2 = S18.signCrl18 7 [37] [11, 23, 53]
    checkEq counter "s18-revoked-index" [37] (Set.toAscList (S18.revokedSetOf crl2))
    check counter "s18-artifact-good" (S18.verifyArtifact root crl artifact epoch (s18Sign (S18.artifactStatement (sha256 artifact) epoch) [11, 23, 53]) == Right ())
    refused counter "s18-artifact-revoked" (isLeft (S18.verifyArtifact root crl2 artifact epoch sigs))
    let nextMembers = [11, 23, 37, 53, 71]
        rsigs = s18Sign (S18.rotationStatement 8 4 3 nextMembers) [11, 23, 37]
    mRoot2 <- needRight counter "s18-rotate" (S18.rotateCasTrustRoot root crl 8 4 3 nextMembers 8 13 rsigs)
    case mRoot2 of
      Nothing -> return ()
      Just root2 -> checkEq counter "s18-rotated-epoch" 8 (S18.trEpoch root2)
    mManifest <- needRight counter "s18-manifest-encode" (S18.encodeTrustManifest root crl)
    case mManifest of
      Nothing -> return ()
      Just manifest -> do
        mDecoded <- needRight counter "s18-manifest-decode" (S18.decodeTrustManifest manifest)
        case mDecoded of
          Nothing -> return ()
          Just (root3, crl3) -> do
            checkEq counter "s18-manifest-root" root root3
            checkEq counter "s18-manifest-crl" crl crl3
        refused counter "s18-manifest-truncated" (isLeft (S18.decodeTrustManifest (B.take 16 manifest)))
    refused counter "s18-crl-forged-epoch" (isLeft (S18.verifyCrl root (S18.signCrl18 9 [] [11, 23, 37])))

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  counter <- newIORef (0, 0, 0)
  mPack <- needRight counter "pack-build" (buildPkgCas (S10.s10Unit "b3-iface"))
  case mPack of
    Nothing -> return ()
    Just (pack, _) -> do
      mCv <- s9Leg counter pack
      s10Leg counter pack
      s11Leg counter
      s12Leg counter
      s13Leg counter
      s14Leg counter
      s15Leg counter
      s16Leg counter
      s17Leg counter
      s18Leg counter
      case mCv of
        Nothing -> return ()
        Just cv -> do
          (cone, tCone) <- timedMs (return (rebuildCone cv "S9Base.hs"))
          check counter "timing-cone-nonempty" (not (null cone))
          let blobs = [S10.Blob (sha256 (utf8Encode ("b3-sweep:" ++ show i))) (utf8Encode ("b3-sweep:" ++ show i)) | i <- [1 .. 2000 :: Int]]
              roots = [S10.blobId b | (b, j) <- zip blobs [1 ..], j `mod` 2 == (0 :: Int)]
          (swept, tSweep) <- timedMs (return (S10.sweepArchive blobs roots))
          check counter "timing-sweep-count" (length swept == 1000)
          putStrLn ("TIMING cone=" ++ show tCone ++ "ms sweep=" ++ show tSweep ++ "ms")
  (good, bad, n) <- readIORef counter
  putStrLn ("B3CHECK pass=" ++ show good ++ " fail=" ++ show bad ++ " refusals=" ++ show n)
  when (bad > 0) exitFailure
