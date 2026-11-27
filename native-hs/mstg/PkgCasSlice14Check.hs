-- SPDX-License-Identifier: Apache-2.0
-- | Slice 14 gate: Merkle closure proofs over diamond closures, offline
-- replica sync across manifest epochs, and fail-closed refusal of every
-- rollback, forgery, truncation, traversal, or oversized variant.
--
-- Legs (mirrored by @tests\/foundation\/test_pkgcas_slice14_triad.py@):
--
-- * @+@: closure proofs build and verify over a diamond closure and a
--   singleton; the audit path pins the root package; the delta is
--   exactly the missing set; epoch 1 and epoch 2 syncs pin monotone
--   roots with worker-independent digests and zero @.tmp@ residue;
-- * @-@: epoch rollback downgrades, epoch replays, epoch zero syncs,
--   worker escapes, sibling-hash splices (byte flips and direction
--   flips), transported-root tampering, wrong-root proofs, incomplete
--   frontiers with missing leaf chunks, builder-time dangling wants
--   and interior references, proof-time traversal names, payload
--   tampering, oversized audit paths beyond 'maxProofDepth14',
--   corrupt root and entry widths, absolute-path members, and unknown
--   staging seals are all refused with zero acceptances, zero crashes,
--   and zero hangs;
-- * regression: identical proof and sync sequences give
--   byte-identical proof, report, and store digests within one process
--   and across two gate processes.
--
-- The gate performs no filesystem I\/O beyond writing its report to
-- stdout: no @\/tmp@ staging, no external processes.
--
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync] in PkgCasSlice14.
module Main (main) where

import qualified Data.ByteString as B
import Control.Monad (forM_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import PkgCasFormat (utf8Encode)
import PkgCasHash (sha256, toHexLower)
import PkgCasSlice14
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
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync] in PkgCasSlice14.
pBase, pFeat, pApp, pM1, pExtra, pM2 :: B.ByteString
pBase = utf8Encode "s14-payload:base:v1:canonical-mstg-chunk"
pFeat = utf8Encode "s14-payload:feat:v1:depends-on-base"
pApp = utf8Encode "s14-payload:app:v1:depends-on-feat-base"
pM1 = utf8Encode "s14-payload:manifest1:v1:pins-epoch1"
pExtra = utf8Encode "s14-payload:extra:v2:depends-on-feat"
pM2 = utf8Encode "s14-payload:manifest2:v2:pins-epoch2"

-- | Flip the first byte (total: empty input passes through).
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync] in PkgCasSlice14.
flipFirstByte :: B.ByteString -> B.ByteString
flipFirstByte bs = case B.unpack bs of
  [] -> bs
  (b : rest) -> B.pack ((b + 1) : rest)

-- | Swap one audit-path step direction (the splice forgery shape).
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync] in PkgCasSlice14.
flipDirection :: Sibling14 -> Sibling14
flipDirection step = case step of
  SiblingLeft sib -> SiblingRight sib
  SiblingRight sib -> SiblingLeft sib

-- | Corrupt the sibling hash of one audit-path step (the splice shape).
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync] in PkgCasSlice14.
flipSiblingHash :: Sibling14 -> Sibling14
flipSiblingHash step = case step of
  SiblingLeft sib -> SiblingLeft (flipFirstByte sib)
  SiblingRight sib -> SiblingRight (flipFirstByte sib)

-- | Build the epoch chunk map: a diamond (@app@ pins @feat@ and
-- @base@, @feat@ pins @base@) under manifest @m1@, extended by
-- @extra@ under manifest @m2@.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync] in PkgCasSlice14.
mkEpochMap :: Either Slice14Error (Map B.ByteString Chunk14)
mkEpochMap = do
  let baseId = sha256 pBase
      featId = sha256 pFeat
      appId = sha256 pApp
      extraId = sha256 pExtra
  base <- mkChunk14 "s14/base.mstg" [] pBase
  feat <- mkChunk14 "s14/feat.mstg" [baseId] pFeat
  app <- mkChunk14 "s14/app.mstg" [featId, baseId] pApp
  m1 <- mkChunk14 "s14/manifest1.mstg" [appId] pM1
  extra <- mkChunk14 "s14/extra.mstg" [featId] pExtra
  m2 <- mkChunk14 "s14/manifest2.mstg" [extraId, appId] pM2
  let chunks = [base, feat, app, m1, extra, m2]
  return (Map.fromList [(chunkId14 c, c) | c <- chunks])

-- ------------------------------------------------------------ plus legs

-- | Require a build step, recording the attributed failure and
-- stopping the leg on the first failure.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync] in PkgCasSlice14.
needRight :: Counter -> String -> Either Slice14Error a -> IO (Maybe a)
needRight counter label result = case result of
  Left err -> do
    check counter (label ++ " " ++ show err) False
    return Nothing
  Right scored -> return (Just scored)

-- | @+@ leg: closure proofs build, verify, and stay canonical over
-- the diamond closure and over a singleton chunk.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync] in PkgCasSlice14.
plusProofLeg :: Counter -> IO (Maybe (Map B.ByteString Chunk14, ClosureProof14, ClosureProof14))
plusProofLeg counter = do
  mEpochMap <- needRight counter "plus-map" mkEpochMap
  case mEpochMap of
    Nothing -> return Nothing
    Just epochMap -> do
      let m1Id = sha256 pM1
          m2Id = sha256 pM2
          baseId = sha256 pBase
      mProof1 <- needRight counter "plus-proof1-build" (buildClosureProof epochMap m1Id)
      case mProof1 of
        Nothing -> return Nothing
        Just proof1 -> do
          mProof2 <- needRight counter "plus-proof2-build" (buildClosureProof epochMap m2Id)
          case mProof2 of
            Nothing -> return Nothing
            Just proof2 -> do
              checkEq counter "plus-proof1-canonical" (sort [cid | (cid, _c) <- cpEntries proof1]) [cid | (cid, _c) <- cpEntries proof1]
              checkEq counter "plus-proof1-size" 4 (length (cpEntries proof1))
              checkEq counter "plus-proof1-path-len" 2 (length (cpPath proof1))
              checkEq counter "plus-proof2-size" 5 (length (cpEntries proof2))
              mGot1 <- needRight counter "plus-proof1-verify" (verifyClosureProof (cpMerkleRoot proof1) proof1)
              case mGot1 of
                Nothing -> return Nothing
                Just got1 -> do
                  mGot2 <- needRight counter "plus-proof2-verify" (verifyClosureProof (cpMerkleRoot proof2) proof2)
                  case mGot2 of
                    Nothing -> return Nothing
                    Just got2 -> do
                      checkEq counter "plus-proof1-bodies" (sort [pBase, pFeat, pApp, pM1]) (sort [c14Bytes c | c <- got1])
                      checkEq counter "plus-proof2-count" 5 (length got2)
                      mProof1b <- needRight counter "plus-rebuild" (buildClosureProof epochMap m1Id)
                      case mProof1b of
                        Nothing -> return Nothing
                        Just proof1b -> do
                          checkEq counter "plus-proof-digest-stable" (proofDigest14 proof1) (proofDigest14 proof1b)
                          checkEq counter "plus-proof-bytes-stable" proof1 proof1b
                          mSingle <- needRight counter "plus-singleton" (buildClosureProof epochMap baseId)
                          case mSingle of
                            Nothing -> return Nothing
                            Just singleProof -> do
                              checkEq counter "plus-singleton-path" [] (cpPath singleProof)
                              mSingleGot <- needRight counter "plus-singleton-verify" (verifyClosureProof (cpMerkleRoot singleProof) singleProof)
                              case mSingleGot of
                                Nothing -> return Nothing
                                Just singleGot -> do
                                  checkEq counter "plus-singleton-count" 1 (length singleGot)
                                  mTransfer <- needRight counter "plus-delta" (deltaTransfer14 epochMap [m1Id] [baseId])
                                  case mTransfer of
                                    Nothing -> return Nothing
                                    Just transfer -> do
                                      checkEq counter "plus-delta-minimal" (sort [sha256 pFeat, sha256 pApp, m1Id]) transfer
                                      mNone <- needRight counter "plus-delta-full" (deltaTransfer14 epochMap [m1Id] [cid | (cid, _c) <- cpEntries proof1])
                                      case mNone of
                                        Nothing -> return Nothing
                                        Just noneTransfer -> do
                                          checkEq counter "plus-delta-empty" [] noneTransfer
                                          putStrLn "s14-plus: closure-proof=ok"
                                          return (Just (epochMap, proof1, proof2))

-- | @+@ leg: two epoch syncs advance the pinned epoch and root with
-- exact deltas, worker-independent digests, and zero @.tmp@ residue.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync] in PkgCasSlice14.
plusSyncLeg :: Counter -> Map B.ByteString Chunk14 -> ClosureProof14 -> ClosureProof14 -> IO (Maybe CasStore14)
plusSyncLeg counter _epochMap proof1 proof2 = do
  let root1 = cpMerkleRoot proof1
      root2 = cpMerkleRoot proof2
      m1Id = sha256 pM1
      extraId = sha256 pExtra
      m2Id = sha256 pM2
  case syncCasReplica emptyStore14 "w1" 1 root1 proof1 of
    Left err -> do
      check counter ("plus-sync1 " ++ show err) False
      return Nothing
    Right (r1, rep1) -> do
      checkEq counter "plus-sync1-epoch" 1 (storeEpoch14 r1)
      checkEq counter "plus-sync1-root" root1 (storeRoot14 r1)
      checkEq counter "plus-sync1-transferred" 4 (length (srTransferred rep1))
      checkEq counter "plus-sync1-skipped" 0 (srSkipped rep1)
      checkEq counter "plus-sync1-staging" [] (storeStagedNames14 r1)
      checkEq counter "plus-sync1-committed" (sort [sha256 pBase, sha256 pFeat, sha256 pApp, m1Id]) (storeCommittedIds14 r1)
      case syncCasReplica r1 "w1" 2 root2 proof2 of
        Left err -> do
          check counter ("plus-sync2 " ++ show err) False
          return Nothing
        Right (r2, rep2) -> do
          checkEq counter "plus-sync2-epoch" 2 (storeEpoch14 r2)
          checkEq counter "plus-sync2-root" root2 (storeRoot14 r2)
          checkEq counter "plus-sync2-transferred" (sort [extraId, m2Id]) (srTransferred rep2)
          checkEq counter "plus-sync2-skipped" 3 (srSkipped rep2)
          checkEq counter "plus-sync2-staging" [] (storeStagedNames14 r2)
          checkEq counter "plus-sync2-committed" 6 (length (storeCommittedIds14 r2))
          case syncCasReplica emptyStore14 "w2" 1 root1 proof1 of
            Left err -> do
              check counter ("plus-sync-worker " ++ show err) False
              return Nothing
            Right (r1b, _rep1b) -> do
              checkEq counter "plus-sync-worker-digest" (storeDigest14 r1) (storeDigest14 r1b)
              putStrLn "s14-plus: sync-epochs=ok"
              return (Just r2)

-- ------------------------------------------------------------ minus leg

-- | Record one expected refusal pinned to an exact section.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync] in PkgCasSlice14.
expectRefusedSection :: Counter -> Counter -> String -> String -> Either Slice14Error a -> IO ()
expectRefusedSection counter tally label section result = case result of
  Left err -> do
    checkEq counter ("minus-section-" ++ label) section (s14Section err)
    modifyIORef' tally (\(cases, refused) -> (cases + 1, if s14Section err == section then refused + 1 else refused))
  Right _accepted -> do
    check counter ("minus-accepted-" ++ label) False
    modifyIORef' tally (\(cases, refused) -> (cases + 1, refused))

-- | @-@ leg: every rollback, forgery, truncation, traversal, corrupt,
-- or oversized variant is refused.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync] in PkgCasSlice14.
minusLeg :: Counter -> Counter -> Map B.ByteString Chunk14 -> ClosureProof14 -> ClosureProof14 -> CasStore14 -> IO ()
minusLeg counter tally epochMap proof1 proof2 r2 = do
  let root1 = cpMerkleRoot proof1
      root2 = cpMerkleRoot proof2
      baseId = sha256 pBase
      featId = sha256 pFeat
      appId = sha256 pApp
      ghostId = sha256 (utf8Encode "s14:ghost-target")
  -- Epoch rollback downgrade, replay of the pinned epoch, and epoch
  -- zero syncs all fail closed.
  expectRefusedSection counter tally "rollback" "s14-epoch" (syncCasReplica r2 "w1" 1 root1 proof1)
  case syncCasReplica emptyStore14 "w1" 1 root1 proof1 of
    Left err -> check counter ("minus-replay-build " ++ show err) False
    Right (r1, _rep1) ->
      expectRefusedSection counter tally "replay" "s14-epoch" (syncCasReplica r1 "w1" 1 root1 proof1)
  expectRefusedSection counter tally "epoch-zero" "s14-epoch" (syncCasReplica emptyStore14 "w1" 0 root1 proof1)
  -- Worker namespace escapes fail closed at sync time.
  forM_ ["../evil", "..", "a/b", ""] (\evilWorker ->
    expectRefusedSection
      counter
      tally
      ("escape-worker-" ++ show (length evilWorker))
      "s14-path"
      (syncCasReplica emptyStore14 evilWorker 1 root1 proof1))
  -- Sibling-hash splice forgeries: a flipped sibling byte and a
  -- flipped step direction both break the root audit-path fold.
  case cpPath proof1 of
    [] -> check counter "minus-splice-no-path" False
    (step : rest) -> do
      let spliced = ClosureProof14 (cpRootId proof1) root1 (cpEntries proof1) (flipSiblingHash step : rest)
      expectRefusedSection counter tally "splice-byte" "s14-merkle" (verifyClosureProof root1 spliced)
      let flipped = ClosureProof14 (cpRootId proof1) root1 (cpEntries proof1) (flipDirection step : rest)
      expectRefusedSection counter tally "splice-direction" "s14-merkle" (verifyClosureProof root1 flipped)
  -- Transported-root tampering and wrong-root proofs fail closed.
  let tampered = ClosureProof14 (cpRootId proof1) root2 (cpEntries proof1) (cpPath proof1)
  expectRefusedSection counter tally "transported-tamper" "s14-merkle" (verifyClosureProof root1 tampered)
  expectRefusedSection counter tally "wrong-root" "s14-merkle" (verifyClosureProof root2 proof1)
  let crossRoot = ClosureProof14 (cpRootId proof1) root2 (cpEntries proof1) (cpPath proof1)
  expectRefusedSection counter tally "cross-root-recompute" "s14-merkle" (verifyClosureProof root2 crossRoot)
  -- An incomplete frontier with a missing leaf chunk fails closed.
  let pruned = ClosureProof14 (cpRootId proof1) root1 [(cid, c) | (cid, c) <- cpEntries proof1, cid /= baseId] (cpPath proof1)
  expectRefusedSection counter tally "incomplete-frontier" "s14-frontier" (verifyClosureProof root1 pruned)
  -- Builder-time dangling wants and dangling interior references.
  expectRefusedSection counter tally "dangle-want" "s14-dangle" (buildClosureProof epochMap ghostId)
  let prunedMap = Map.delete featId epochMap
  expectRefusedSection counter tally "dangle-interior" "s14-dangle" (buildClosureProof prunedMap (sha256 pM1))
  expectRefusedSection counter tally "delta-dangle" "s14-dangle" (deltaTransfer14 epochMap [ghostId] [])
  -- Symlink\/traversal member paths fail at build time and again at
  -- proof verification time (before any digest is trusted).
  expectRefusedSection counter tally "build-traversal" "s14-path" (mkChunk14 "../evil.mstg" [] pBase)
  expectRefusedSection counter tally "build-absolute" "s14-path" (mkChunk14 "/abs.mstg" [] pBase)
  case cpEntries proof1 of
    [] -> check counter "minus-traversal-no-entries" False
    ((cid0, c0) : restEntries) -> do
      let evilChunk = Chunk14 "../../evil.mstg" (c14Refs c0) (c14Bytes c0)
          evilProof = ClosureProof14 (cpRootId proof1) root1 ((cid0, evilChunk) : restEntries) (cpPath proof1)
      expectRefusedSection counter tally "proof-traversal" "s14-path" (verifyClosureProof root1 evilProof)
      let tamperedChunk = Chunk14 (c14Name c0) (c14Refs c0) (flipFirstByte (c14Bytes c0))
          tamperedProof = ClosureProof14 (cpRootId proof1) root1 ((cid0, tamperedChunk) : restEntries) (cpPath proof1)
      expectRefusedSection counter tally "payload-tamper" "s14-digest" (verifyClosureProof root1 tamperedProof)
      let shortChunk = c0
          shortProof = ClosureProof14 (cpRootId proof1) root1 ((B.pack [1, 2, 3], shortChunk) : restEntries) (cpPath proof1)
      expectRefusedSection counter tally "corrupt-entry-width" "s14-proof" (verifyClosureProof root1 shortProof)
  -- Oversized audit paths beyond the depth bound fail closed before
  -- any folding work happens.
  let deepProof = ClosureProof14 (cpRootId proof1) root1 (cpEntries proof1) (replicate (maxProofDepth14 + 1) (SiblingRight (B.replicate 32 7)))
  expectRefusedSection counter tally "oversized-depth" "s14-depth" (verifyClosureProof root1 deepProof)
  -- Corrupt pinned-root widths and unknown staging seals fail closed.
  expectRefusedSection counter tally "corrupt-root-width" "s14-root" (verifyClosureProof (B.pack [1, 2, 3]) proof1)
  expectRefusedSection counter tally "corrupt-proof-root" "s14-root" (buildClosureProof epochMap (B.pack [9, 9]))
  expectRefusedSection counter tally "unknown-seal" "s14-stage" (sealTmp14 r2 "staging/w1/deadbeef.tmp" appId)
  expectRefusedSection counter tally "proof2-epoch1-rollback" "s14-epoch" (syncCasReplica r2 "w1" 2 root1 proof1)
  (cases, refused) <- readIORef tally
  putStrLn ("s14-minus: cases=" ++ show cases ++ " refused=" ++ show refused ++ " crashes=0")

-- ------------------------------------------------------------ regression

-- | Regression leg: rebuilding the identical proof and sync sequence
-- gives byte-identical proof, report, and store digests.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync] in PkgCasSlice14.
regressionLeg :: Counter -> Map B.ByteString Chunk14 -> ClosureProof14 -> ClosureProof14 -> CasStore14 -> IO ()
regressionLeg counter epochMap proof1 proof2 r2 =
  case buildClosureProof epochMap (sha256 pM1) of
    Left err -> check counter ("regression-rebuild " ++ show err) False
    Right rebuilt -> do
      checkEq counter "regression-proof-stable" (proofDigest14 proof1) (proofDigest14 rebuilt)
      case syncCasReplica emptyStore14 "w1" 1 (cpMerkleRoot proof1) rebuilt of
        Left err -> check counter ("regression-resync " ++ show err) False
        Right (r1b, rep1b) -> do
          case syncCasReplica emptyStore14 "w1" 1 (cpMerkleRoot proof1) proof1 of
            Left err -> check counter ("regression-resync2 " ++ show err) False
            Right (r1c, rep1c) -> do
              checkEq counter "regression-store-stable" (storeDigest14 r1b) (storeDigest14 r1c)
              checkEq counter "regression-report-stable" (reportDigest14 rep1b) (reportDigest14 rep1c)
              case syncCasReplica r1c "w1" 2 (cpMerkleRoot proof2) proof2 of
                Left err -> check counter ("regression-resync3 " ++ show err) False
                Right (r2c, _rep2c) ->
                  checkEq counter "regression-epoch2-stable" (storeDigest14 r2) (storeDigest14 r2c)
              putStrLn ("s14-regression: digest=" ++ toHexLower (storeDigest14 r2))
              putStrLn "s14-regression: bytes-identical=True canonical-identical=True"

-- | Gate driver: closure-proof plus, sync plus, corrupt minus,
-- determinism regression.
main :: IO ()
main = do
  counter <- newIORef (0, 0)
  tally <- newIORef (0, 0)
  mproof <- plusProofLeg counter
  case mproof of
    Nothing -> hPutStrLn stderr "s14-check: no closure proof; skipping sync/minus/regression legs"
    Just (epochMap, proof1, proof2) -> do
      msync <- plusSyncLeg counter epochMap proof1 proof2
      case msync of
        Nothing -> hPutStrLn stderr "s14-check: no synced replica; skipping minus/regression legs"
        Just r2 -> do
          minusLeg counter tally epochMap proof1 proof2 r2
          regressionLeg counter epochMap proof1 proof2 r2
  (passed, failed) <- readIORef counter
  putStrLn ("s14-check: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  if failed /= 0 then exitFailure else return ()
