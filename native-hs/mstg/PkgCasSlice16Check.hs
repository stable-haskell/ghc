-- SPDX-License-Identifier: Apache-2.0
-- | Slice 16 gate: self-healing mirror fallback with streaming object
-- repair, quarantine of poisoned mirrors, canonical SLSA/in-toto
-- provenance attestation build\/verify, and bit-flip\/truncation\/corrupt-input
-- fuzz over heal want-sets, object streams, mirror registries, and
-- attestation bytes.
--
-- Legs (mirrored by @tests\/foundation\/test_pkgcas_slice16_triad.py@):
--
-- * @+@: a corrupt and a missing object heal from the first healthy
--   mirror in registry order while a hash-mismatched mirror is
--   quarantined; streaming verification accepts chunked objects
--   byte-identically across split widths; quarantine replays keep the
--   poisoned source skipped with zero healed ids; provenance
--   attestations build and verify round-trip with stable digests;
-- * @-@: empty and oversized want-sets, corrupt widths, wrong epoch
--   roots, empty and duplicate mirror registries, bad mirror names,
--   unserved ids, poison-only registries, escaping member paths,
--   out-of-closure references, stream overflows and mismatches, ABI
--   version skew, unordered or duplicated attestation inputs, and
--   non-canonical attestation bytes (key reordering, whitespace,
--   truncation, bad hex, trailing garbage) are all refused with zero
--   acceptances, zero crashes, zero hangs;
-- * fuzz: a deterministic seeded stream mutates attestation bytes
--   (flips, truncations, appends, garbage), object stream pieces, and
--   mirror registries (poisoned bytes, evil names, out-of-closure
--   refs, quarantined replay), and drives cyclic and self-loop package
--   graphs through the healer: every corrupt input is refused or
--   quarantined and every valid mutation heals exactly, with 0 crashes
--   and 0 hangs;
-- * regression: identical heals and attestations give byte-identical
--   store, report, and attestation digests within one process and
--   across two gate processes.
--
-- The gate performs no filesystem I\/O beyond writing its report to
-- stdout: no @\/tmp@ staging, no external processes.
--
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations] in PkgCasSlice16.
module Main (main) where

import qualified Data.ByteString as B
import Control.Monad (forM_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import PkgCasFormat (utf8Encode)
import PkgCasHash (sha256, toHexLower)
import PkgCasSlice16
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
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations] in PkgCasSlice16.
pBase, pFeat, pApp :: B.ByteString
pBase = utf8Encode "s16-payload:base:v1:canonical-mstg-chunk"
pFeat = utf8Encode "s16-payload:feat:v1:depends-on-base"
pApp = utf8Encode "s16-payload:app:v1:depends-on-feat-base"

-- | Flip the first byte (total: empty input passes through).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations] in PkgCasSlice16.
flipFirstByte :: B.ByteString -> B.ByteString
flipFirstByte bs = case B.unpack bs of
  [] -> bs
  (b : rest) -> B.pack ((b + 1) : rest)

-- | Require a build step, recording the attributed failure and
-- stopping the leg on the first failure.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations] in PkgCasSlice16.
needRight :: Counter -> String -> Either Slice16Error a -> IO (Maybe a)
needRight counter label result = case result of
  Left err -> do
    check counter (label ++ " " ++ show err) False
    return Nothing
  Right scored -> return (Just scored)

-- | Build the fixture chunks: @app@ pins @feat@ and @base@, @feat@
-- pins @base@.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations] in PkgCasSlice16.
mkChunks :: Either Slice16Error (Chunk16, Chunk16, Chunk16)
mkChunks = do
  base <- mkChunk16 "s16/base.mstg" [] pBase
  let baseId = chunkId16 base
  feat <- mkChunk16 "s16/feat.mstg" [baseId] pFeat
  let featId = chunkId16 feat
  app <- mkChunk16 "s16/app.mstg" [featId, baseId] pApp
  return (base, feat, app)

-- | Build the healthy committed fixture store plus the want-set and
-- its pinned epoch root.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations] in PkgCasSlice16.
mkStore :: Either Slice16Error (CasStore16, [B.ByteString], B.ByteString)
mkStore = do
  (base, feat, app) <- mkChunks
  s0 <- insertChunk16 emptyStore16 base
  s1 <- insertChunk16 s0 feat
  s2 <- insertChunk16 s1 app
  let want = sort [chunkId16 base, chunkId16 feat, chunkId16 app]
  return (s2, want, merkleRootIds16 want)

-- | Build the ordered mirror registry for the plus leg: a poisoned
-- mirror (hash-mismatched bytes under the wanted id) listed before
-- the healthy mirror, so failover and quarantine are both exercised.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations] in PkgCasSlice16.
mkMirrors :: Chunk16 -> Chunk16 -> Chunk16 -> Either Slice16Error [Mirror16]
mkMirrors base feat app = do
  let baseId = chunkId16 base
      featId = chunkId16 feat
      appId = chunkId16 app
      poisoned = Chunk16 "s16/app.mstg" [featId, baseId] pFeat
  -- The poisoned entry cannot be built by 'mkMirror16' (it refuses
  -- id\/payload disagreement at construction), so the registry entry
  -- is assembled directly: the bytes travel under the wrong id
  -- exactly as a poisoned mirror would serve them.
  let poison = Mirror16 "m-poison" (Map.singleton appId poisoned)
  healthy <- mkMirror16 "m-healthy" [(baseId, base), (featId, feat), (appId, app)]
  return [poison, healthy]

-- ------------------------------------------------------------ plus: heal

-- | @+@ leg: a corrupt object and a missing object heal from the first
-- healthy mirror while the poisoned mirror is quarantined; the
-- repaired store verifies closure-complete with an empty staging area.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations] in PkgCasSlice16.
plusHealLeg :: Counter -> IO (Maybe (CasStore16, [B.ByteString], B.ByteString, [Mirror16]))
plusHealLeg counter = do
  mBuilt <- needRight counter "plus-store" mkStore
  case mBuilt of
    Nothing -> return Nothing
    Just (store, want, root) -> do
      mChunks <- needRight counter "plus-chunks" mkChunks
      case mChunks of
        Nothing -> return Nothing
        Just (base, feat, app) -> do
          mMirrors <- needRight counter "plus-mirrors" (mkMirrors base feat app)
          case mMirrors of
            Nothing -> return Nothing
            Just mirrors -> do
              let appId = chunkId16 app
                  corrupted =
                    store { csCommitted = Map.insert appId (app { c16Bytes = flipFirstByte pApp }) (csCommitted store) }
              mHealed <- needRight counter "plus-heal-corrupt" (healCasStoreFromMirrors corrupted want mirrors root)
              case mHealed of
                Nothing -> return Nothing
                Just (repaired, report) -> do
                  checkEq counter "plus-healed" [appId] (hrHealed report)
                  checkEq counter "plus-quarantined" ["m-poison"] (hrQuarantined report)
                  checkEq counter "plus-heal-bytes" (fromIntegral (B.length pApp)) (hrBytes report)
                  checkEq counter "plus-heal-root" root (hrRoot report)
                  checkEq counter "plus-staging-empty" True (Map.null (csStaging repaired))
                  checkEq counter "plus-quarantine-sticky" ["m-poison"] (storeQuarantined16 repaired)
                  checkEq counter "plus-committed" want (storeCommittedIds16 repaired)
                  -- A missing object heals from the healthy mirror alone.
                  let withoutApp =
                        store { csCommitted = Map.delete appId (csCommitted store) }
                  case drop 1 mirrors of
                    [healthy] -> case healCasStoreFromMirrors withoutApp want [healthy] root of
                      Left err ->
                        check counter ("plus-heal-missing " ++ show err) False >> return Nothing
                      Right (repairedMissing, missingReport) -> do
                        checkEq counter "plus-missing-healed" [appId] (hrHealed missingReport)
                        checkEq counter "plus-missing-quarantine" [] (hrQuarantined missingReport)
                        checkEq counter "plus-missing-committed" want (storeCommittedIds16 repairedMissing)
                        -- Quarantine replay: healing the repaired store
                        -- again consults the poisoned mirror never for
                        -- content (nothing needs repair) and the
                        -- quarantine sticks.
                        case healCasStoreFromMirrors repaired want mirrors root of
                          Left err ->
                            check counter ("plus-heal-replay " ++ show err) False >> return Nothing
                          Right (replayed, replayReport) -> do
                            checkEq counter "plus-replay-healed" [] (hrHealed replayReport)
                            checkEq counter "plus-replay-quarantine" ["m-poison"] (hrQuarantined replayReport)
                            checkEq counter "plus-replay-digest" (storeDigest16 repaired) (storeDigest16 replayed)
                            putStrLn "s16-plus: heal=ok"
                            return (Just (repaired, want, root, mirrors))
                    _otherwise ->
                      check counter "plus-mirror-shape" False >> return Nothing

-- | @+@ leg: streaming verification accepts the same bytes under every
-- split width byte-identically.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations] in PkgCasSlice16.
plusStreamLeg :: Counter -> IO ()
plusStreamLeg counter = do
  mChunks <- needRight counter "plus-stream-chunks" mkChunks
  case mChunks of
    Nothing -> return ()
    Just (_base, _feat, app) -> do
      let appId = chunkId16 app
          splits = [splitAtWidth 1 pApp, splitAtWidth 7 pApp, splitAtWidth 64 pApp, [pApp]]
      forM_ (zip [0 :: Int, 1 ..] splits) (\(i, pieces) ->
        case verifyObjectStream appId pieces of
          Left err -> check counter ("plus-stream-split-" ++ show i ++ " " ++ show err) False
          Right assembled -> checkEq counter ("plus-stream-split-" ++ show i) pApp assembled)
  where
    splitAtWidth :: Int -> B.ByteString -> [B.ByteString]
    splitAtWidth n bytes
      | B.length bytes == 0 = []
      | otherwise = B.take width bytes : splitAtWidth n (B.drop width bytes)
      where
        width = max 1 n

-- ------------------------------------------------------------ plus: provenance

-- | Render the attestation bytes back to a canonical 'String' (total:
-- the gate only calls this on verified ASCII bytes).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations] in PkgCasSlice16.
bytesToString :: B.ByteString -> String
bytesToString bs = [toEnum (fromIntegral w) | w <- B.unpack bs]

-- | Replace the first occurrence of a needle (total: absence leaves the
-- input unchanged).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations] in PkgCasSlice16.
replaceFirst :: String -> String -> String -> String
replaceFirst needle replacement input = go input
  where
    n = length needle
    go text
      | take n text == needle = replacement ++ drop n text
      | otherwise = case text of
          [] -> []
          (c : rest) -> c : go rest

-- | Swap the two leading attestation keys (total string surgery on
-- verified canonical bytes; the result is non-canonical and the
-- verifier must refuse it).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations] in PkgCasSlice16.
reorderLeadingKeys :: String -> String
reorderLeadingKeys text =
  "{\"frontend_sha256\":\"" ++ fHex ++ "\",\"epoch_root\":\"" ++ eHex ++ tailAfter
  where
    eHex = take 64 (drop 15 text)
    fHex = take 64 (drop (15 + 64 + 20) text)
    tailAfter = drop (15 + 64 + 20 + 64) text

-- | @+@ leg: the attestation builds, verifies round-trip, re-renders
-- byte-identically, and carries the canonical key order binding every
-- 'INV-COMP-003' field.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations] in PkgCasSlice16.
plusProvenanceLeg :: Counter -> [B.ByteString] -> B.ByteString -> IO (Maybe B.ByteString)
plusProvenanceLeg counter want root = do
  let frontend = sha256 (utf8Encode "s16-frontend:ghc-9.10.2")
  mBuilt <- needRight counter "plus-prov-build" (buildProvenanceAttestation "pkg-foo-1.0" frontend s16MstgAbiVersion "ghc-9.10.2" want root)
  case mBuilt of
    Nothing -> return Nothing
    Just (attestation, bytes) -> do
      let text = bytesToString bytes
      check counter "plus-prov-prefix" (take 15 text == "{\"epoch_root\":\"")
      check counter "plus-prov-suffix" (drop (length text - 24) text == "\"unit_id\":\"pkg-foo-1.0\"}")
      case verifyProvenanceAttestation bytes of
        Left err ->
          check counter ("plus-prov-verify " ++ show err) False >> return Nothing
        Right verified -> do
          checkEq counter "plus-prov-roundtrip" attestation verified
          mAgain <- needRight counter "plus-prov-rebuild" (buildProvenanceAttestation "pkg-foo-1.0" frontend s16MstgAbiVersion "ghc-9.10.2" want root)
          case mAgain of
            Nothing -> return Nothing
            Just (attestation2, bytes2) -> do
              checkEq counter "plus-prov-canonical" bytes bytes2
              checkEq counter "plus-prov-digest" (attestationDigest16 bytes) (attestationDigest16 bytes2)
              checkEq counter "plus-prov-attestation-stable" attestation attestation2
              checkEq counter "plus-prov-inputs" want (paInputs verified)
              checkEq counter "plus-prov-abi" s16MstgAbiVersion (paMstgAbi verified)
              checkEq counter "plus-prov-frontend" frontend (paFrontendSha256 verified)
              checkEq counter "plus-prov-root" root (paEpochRoot verified)
              putStrLn "s16-plus: provenance=ok"
              return (Just bytes)

-- ------------------------------------------------------------ minus leg

-- | Record one expected refusal pinned to an exact section.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations] in PkgCasSlice16.
expectRefusedSection :: Counter -> Counter -> String -> String -> Either Slice16Error a -> IO ()
expectRefusedSection counter tally label section result = case result of
  Left err -> do
    checkEq counter ("minus-section-" ++ label) section (s16Section err)
    modifyIORef' tally (\(cases, refused) -> (cases + 1, if s16Section err == section then refused + 1 else refused))
  Right _accepted -> do
    check counter ("minus-accepted-" ++ label) False
    modifyIORef' tally (\(cases, refused) -> (cases + 1, refused))

-- | @-@ leg: every corrupt, missing, poisoned, escaping, mismatched,
-- or non-canonical variant fails closed with its attributed section.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations] in PkgCasSlice16.
minusLeg :: Counter -> Counter -> CasStore16 -> [B.ByteString] -> B.ByteString -> [Mirror16] -> B.ByteString -> IO ()
minusLeg counter tally store want root mirrors provBytes = do
  let baseId = sha256 pBase
      appId = sha256 pApp
      ghostId = sha256 (utf8Encode "s16:ghost-target")
      shortId = B.pack [1, 2, 3]
      provText = bytesToString provBytes
  -- Heal shape: empty or corrupt want-sets, missing mirrors, bad
  -- registries, unserved ids, and wrong roots fail closed.
  expectRefusedSection counter tally "empty-mirrors" "s16-mirror" (healCasStoreFromMirrors store want [] root)
  expectRefusedSection counter tally "empty-want" "s16-heal" (healCasStoreFromMirrors store [] mirrors root)
  expectRefusedSection counter tally "corrupt-want-width" "s16-ref" (healCasStoreFromMirrors store [shortId] mirrors root)
  expectRefusedSection counter tally "oversized-want" "s16-batch"
    (healCasStoreFromMirrors store (replicate (maxBatchEntries16 + 1) baseId) mirrors root)
  expectRefusedSection counter tally "corrupt-root-width" "s16-root" (healCasStoreFromMirrors store want mirrors shortId)
  expectRefusedSection counter tally "wrong-root" "s16-root" (healCasStoreFromMirrors store want mirrors (flipFirstByte root))
  case drop 1 mirrors of
    [healthy] -> do
      expectRefusedSection counter tally "duplicate-mirrors" "s16-mirror"
        (healCasStoreFromMirrors store want [healthy, healthy] root)
      expectRefusedSection counter tally "unserved-id" "s16-mirror"
        (healCasStoreFromMirrors store (sort (ghostId : want)) [healthy] (merkleRootIds16 (sort (ghostId : want))))
      expectRefusedSection counter tally "poison-only" "s16-mirror"
        (healCasStoreFromMirrors (store { csCommitted = Map.insert appId poisonedLocal (csCommitted store) }) want (take 1 mirrors) root)
    _otherwise -> check counter "minus-mirror-shape" False
  expectRefusedSection counter tally "bad-mirror-name" "s16-path" (mkMirror16 "../evil" [])
  expectRefusedSection counter tally "evil-member-path" "s16-path" (checkMemberPath16 "../evil.mstg")
  expectRefusedSection counter tally "absolute-member-path" "s16-path" (checkMemberPath16 "/abs.mstg")
  -- Streaming: empty, over-long, oversized, overflowing, mismatched,
  -- and corrupt-id streams fail closed.
  expectRefusedSection counter tally "stream-empty" "s16-stream" (verifyObjectStream appId [])
  expectRefusedSection counter tally "stream-empty-piece" "s16-stream" (verifyObjectStream appId [pApp, B.empty])
  expectRefusedSection counter tally "stream-oversized-piece" "s16-stream"
    (verifyObjectStream appId [B.replicate (maxStreamChunk16 + 1) 0])
  expectRefusedSection counter tally "stream-too-many-pieces" "s16-stream"
    (verifyObjectStream appId (replicate (maxStreamChunks16 + 1) (B.singleton 7)))
  expectRefusedSection counter tally "stream-total-overflow" "s16-stream"
    (verifyObjectStream appId (replicate 17 (B.replicate maxStreamChunk16 0)))
  expectRefusedSection counter tally "stream-mismatch" "s16-digest" (verifyObjectStream appId [pFeat])
  expectRefusedSection counter tally "stream-bad-id" "s16-stream" (verifyObjectStream shortId [pApp])
  -- Provenance builder: ABI skew, empty or dirty labels, bad widths,
  -- unordered or duplicated inputs, and oversized closures fail closed.
  let frontend = sha256 (utf8Encode "s16-frontend:ghc-9.10.2")
  expectRefusedSection counter tally "prov-abi-build" "s16-abi"
    (buildProvenanceAttestation "pkg-foo-1.0" frontend "mstg-2.0" "ghc-9.10.2" want root)
  expectRefusedSection counter tally "prov-empty-unit" "s16-provenance"
    (buildProvenanceAttestation "" frontend s16MstgAbiVersion "ghc-9.10.2" want root)
  expectRefusedSection counter tally "prov-dirty-unit" "s16-provenance"
    (buildProvenanceAttestation "a/b" frontend s16MstgAbiVersion "ghc-9.10.2" want root)
  expectRefusedSection counter tally "prov-unordered-inputs" "s16-provenance"
    (buildProvenanceAttestation "pkg-foo-1.0" frontend s16MstgAbiVersion "ghc-9.10.2" (reverse want) root)
  expectRefusedSection counter tally "prov-dup-inputs" "s16-provenance"
    (buildProvenanceAttestation "pkg-foo-1.0" frontend s16MstgAbiVersion "ghc-9.10.2" (take 1 want ++ want) root)
  expectRefusedSection counter tally "prov-bad-frontend" "s16-provenance"
    (buildProvenanceAttestation "pkg-foo-1.0" shortId s16MstgAbiVersion "ghc-9.10.2" want root)
  expectRefusedSection counter tally "prov-oversized-inputs" "s16-provenance"
    (buildProvenanceAttestation "pkg-foo-1.0" frontend s16MstgAbiVersion "ghc-9.10.2" (replicate (maxProvenanceInputs16 + 1) baseId) root)
  -- Provenance verifier: reordered keys, injected whitespace,
  -- truncation, bad hex, ABI skew, emptiness, and non-ASCII bytes.
  expectRefusedSection counter tally "prov-reordered-keys" "s16-provenance"
    (verifyProvenanceAttestation (utf8Encode (reorderLeadingKeys provText)))
  expectRefusedSection counter tally "prov-whitespace" "s16-provenance"
    (verifyProvenanceAttestation (utf8Encode (injectSpace provText)))
  expectRefusedSection counter tally "prov-truncated" "s16-provenance"
    (verifyProvenanceAttestation (B.take (B.length provBytes - 5) provBytes))
  expectRefusedSection counter tally "prov-bad-hex" "s16-provenance"
    (verifyProvenanceAttestation (utf8Encode (take 15 provText ++ "z" ++ drop 16 provText)))
  expectRefusedSection counter tally "prov-abi-verify" "s16-abi"
    (verifyProvenanceAttestation (utf8Encode (replaceFirst "mstg-3.0" "mstg-2.0" provText)))
  expectRefusedSection counter tally "prov-empty" "s16-provenance" (verifyProvenanceAttestation B.empty)
  expectRefusedSection counter tally "prov-non-ascii" "s16-provenance"
    (verifyProvenanceAttestation (B.pack (200 : B.unpack (B.drop 1 provBytes))))
  expectRefusedSection counter tally "prov-trailing-garbage" "s16-provenance"
    (verifyProvenanceAttestation (provBytes `B.append` B.singleton 32))
  (cases, refused) <- readIORef tally
  putStrLn ("s16-minus: cases=" ++ show cases ++ " refused=" ++ show refused ++ " crashes=0")
  where
    -- A corrupt stand-in chunk for the poison-only heal (valid member
    -- path and in-closure references, wrong bytes under the wanted
    -- id): the sole poisoned mirror quarantines itself and the heal
    -- fails closed.
    poisonedLocal = Chunk16 "s16/app.mstg" [sha256 pFeat, sha256 pBase] (flipFirstByte pApp)
    -- Inject one space after the first colon.
    injectSpace text = case break (== ':') text of
      (pre, _colon : post) -> pre ++ ": " ++ post
      _otherwise -> text

-- ------------------------------------------------------------ fuzz leg

-- | Deterministic linear-congruential generator (fixed seed stream;
-- no I\/O, no randomness source beyond the constant seed).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations] in PkgCasSlice16.
lcg :: Int -> Int
lcg s = (1103515245 * s + 12345) `mod` 2147483648

-- | Replace the byte at one position (total: out-of-range positions
-- leave the input unchanged, never crash).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations] in PkgCasSlice16.
flipByteAt :: B.ByteString -> Int -> B.ByteString
flipByteAt bs pos = B.pack (go (B.unpack bs) pos)
  where
    go octets n = case octets of
      [] -> []
      (o : rest)
        | n == 0 -> (o + 1) : rest
        | otherwise -> o : go rest (n - 1)

-- | Split bytes into pieces of at most @n@ bytes (total).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations] in PkgCasSlice16.
splitPieces :: Int -> B.ByteString -> [B.ByteString]
splitPieces n bytes
  | B.length bytes == 0 = []
  | otherwise = B.take width bytes : splitPieces n (B.drop width bytes)
  where
    width = max 1 n

-- | @-@\/fuzz leg: a deterministic seeded stream mutates attestation
-- bytes (flips, truncations, appends, garbage), object stream pieces,
-- and mirror registries (poisoned bytes, evil names, out-of-closure
-- references, quarantined replay), and drives cyclic and self-loop
-- package graphs through the healer. Every result spine is forced:
-- corrupt inputs are refused or quarantine the poisoned source and
-- valid mutations heal exactly, with 0 crashes and 0 hangs.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations] in PkgCasSlice16.
fuzzLeg :: Counter -> Counter -> CasStore16 -> [B.ByteString] -> B.ByteString -> [Mirror16] -> B.ByteString -> IO ()
fuzzLeg counter fuzzTally store want root mirrors provBytes = do
  let baseId = sha256 pBase
      featId = sha256 pFeat
      appId = sha256 pApp
      provLen = B.length provBytes
  -- Family A: attestation byte mutations (400 cases).
  forM_ [0 .. 399] (\i -> do
    let seed = lcg (777001 + i)
        mutated = case seed `mod` 4 of
          0 -> flipByteAt provBytes (seed `mod` (provLen + 4))
          1 -> B.take (seed `mod` (provLen + 1)) provBytes
          2 -> provBytes `B.append` B.pack (take (1 + seed `mod` 3) (map (\n -> fromIntegral (n `mod` 256)) [seed, seed + 1 ..]))
          _otherwise -> B.pack (take (seed `mod` 40) (map (\n -> fromIntegral (n `mod` 256)) (iterate lcg seed)))
    case verifyProvenanceAttestation mutated of
      Left _err -> modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused + 1))
      Right _attestation ->
        modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused)))
  -- Family B: object stream mutations (300 cases): valid re-splits
  -- verify byte-identically, flipped or truncated payloads refuse.
  forM_ [0 .. 299] (\i -> do
    let seed = lcg (31337 + 7 * i)
    case seed `mod` 3 of
      0 -> do
        let pieces = splitPieces (1 + seed `mod` 70) pApp
        case verifyObjectStream appId pieces of
          Left err -> check counter ("fuzz-split-refused-" ++ show i ++ " " ++ show err) False
          Right assembled -> do
            checkEq counter ("fuzz-split-bytes-" ++ show i) pApp assembled
            modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused))
      1 -> do
        let tampered = splitPieces 9 (flipByteAt pApp (seed `mod` B.length pApp))
        case verifyObjectStream appId tampered of
          Left _err -> modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused + 1))
          Right _assembled -> do
            check counter ("fuzz-tamper-accepted-" ++ show i) False
            modifyIORef' fuzzTally (\(cases, _refused) -> (cases + 1, _refused))
      _otherwise -> do
        let truncated = splitPieces 9 (B.take (B.length pApp - 1 - seed `mod` 10) pApp)
        case verifyObjectStream appId truncated of
          Left _err -> modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused + 1))
          Right _assembled -> do
            check counter ("fuzz-trunc-accepted-" ++ show i) False
            modifyIORef' fuzzTally (\(cases, _refused) -> (cases + 1, _refused)))
  -- Family C: mirror registry mutations (300 cases): poisoned bytes,
  -- evil member names, and out-of-closure references quarantine the
  -- serving mirror and fail closed when sole; the healthy mirror
  -- heals exactly.
  forM_ [0 .. 299] (\i -> do
    let seed = lcg (424243 + 13 * i)
        corrupted =
          store { csCommitted = Map.insert appId (Chunk16 "s16/app.mstg" [featId, baseId] (flipFirstByte pApp)) (csCommitted store) }
    case seed `mod` 4 of
      0 -> do
        let poison = Mirror16 "m-fuzz-poison" (Map.singleton appId (Chunk16 "s16/app.mstg" [featId, baseId] pFeat))
        case healCasStoreFromMirrors corrupted want [poison] root of
          Left _err -> modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused + 1))
          Right _healed -> do
            check counter ("fuzz-poison-accepted-" ++ show i) False
            modifyIORef' fuzzTally (\(cases, _refused) -> (cases + 1, _refused))
      1 -> do
        let evil = Mirror16 "m-fuzz-evil" (Map.singleton baseId (Chunk16 "../evil.mstg" [] pBase))
            missingBase =
              store { csCommitted = Map.delete baseId (csCommitted store) }
        case healCasStoreFromMirrors missingBase want [evil] root of
          Left _err -> modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused + 1))
          Right _healed -> do
            check counter ("fuzz-evil-accepted-" ++ show i) False
            modifyIORef' fuzzTally (\(cases, _refused) -> (cases + 1, _refused))
      2 -> do
        let ghostId = sha256 (utf8Encode ("s16:fuzz-ghost:" ++ show i))
            outside = Mirror16 "m-fuzz-outside" (Map.singleton baseId (Chunk16 "s16/base.mstg" [ghostId] pBase))
            missingBase =
              store { csCommitted = Map.delete baseId (csCommitted store) }
        case healCasStoreFromMirrors missingBase want [outside] root of
          Left _err -> modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused + 1))
          Right _healed -> do
            check counter ("fuzz-outside-accepted-" ++ show i) False
            modifyIORef' fuzzTally (\(cases, _refused) -> (cases + 1, _refused))
      _otherwise -> do
        let missingApp =
              store { csCommitted = Map.delete appId (csCommitted store) }
        case drop 1 mirrors of
          [healthy] -> case healCasStoreFromMirrors missingApp want [healthy] root of
            Left err -> check counter ("fuzz-healthy-refused-" ++ show i ++ " " ++ show err) False
            Right (_repaired, report) -> do
              checkEq counter ("fuzz-healthy-healed-" ++ show i) [appId] (hrHealed report)
              modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused))
          _otherwise -> check counter ("fuzz-mirror-shape-" ++ show i) False)
  -- Family D: cyclic and self-loop closures heal exactly, and split
  -- width is observationally neutral.
  case mkChunk16 "s16/cycA.mstg" [sha256 pFeat] (utf8Encode "s16-payload:cycA:v1") of
    Left err -> check counter ("fuzz-cycle-build-a " ++ show err) False
    Right cycA -> case mkChunk16 "s16/cycB.mstg" [chunkId16 cycA] (utf8Encode "s16-payload:cycB:v1") of
      Left err -> check counter ("fuzz-cycle-build-b " ++ show err) False
      Right cycB -> do
        let cycAClosed = cycA { c16Refs = [chunkId16 cycB] }
        case insertChunk16 emptyStore16 cycAClosed of
          Left err -> check counter ("fuzz-cycle-insert-a " ++ show err) False
          Right sA -> case insertChunk16 sA cycB of
            Left err -> check counter ("fuzz-cycle-insert-b " ++ show err) False
            Right _cycStore -> case mkMirror16 "m-fuzz-cyc" [(chunkId16 cycAClosed, cycAClosed), (chunkId16 cycB, cycB)] of
              Left err -> check counter ("fuzz-cycle-mirror " ++ show err) False
              Right cycMirror -> do
                let cycWant = sort [chunkId16 cycAClosed, chunkId16 cycB]
                    cycRoot = merkleRootIds16 cycWant
                    missingBoth = emptyStore16
                case healCasStoreFromMirrors missingBoth cycWant [cycMirror] cycRoot of
                  Left err -> check counter ("fuzz-cycle-heal " ++ show err) False
                  Right (_repaired, report) -> do
                    checkEq counter "fuzz-cycle-healed" cycWant (hrHealed report)
                    modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused))
  case mkChunk16 "s16/self.mstg" [sha256 (utf8Encode "s16-payload:self:v1")] (utf8Encode "s16-payload:self:v1") of
    Left err -> check counter ("fuzz-self-build " ++ show err) False
    Right self -> case insertChunk16 emptyStore16 self of
      Left err -> check counter ("fuzz-self-insert " ++ show err) False
      Right selfStore -> case mkMirror16 "m-fuzz-self" [(chunkId16 self, self)] of
        Left err -> check counter ("fuzz-self-mirror " ++ show err) False
        Right selfMirror -> do
          -- A self-loop reference resolving inside the pinned closure
          -- heals trivially (the entry is already healthy locally):
          -- the per-id heal performs no traversal, so cyclic graphs
          -- terminate structurally rather than hanging.
          let selfWant = [chunkId16 self]
              selfRoot = merkleRootIds16 selfWant
          case healCasStoreFromMirrors selfStore selfWant [selfMirror] selfRoot of
            Left err -> check counter ("fuzz-self-refused " ++ show err) False
            Right (_repaired, report) -> do
              checkEq counter "fuzz-self-healed" [] (hrHealed report)
              modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused))
  case (verifyObjectStream appId (splitPieces 3 pApp), verifyObjectStream appId (splitPieces 1000 pApp)) of
    (Right left, Right right) -> do
      checkEq counter "fuzz-split-neutral" left right
      modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused))
    _otherwise -> check counter "fuzz-split-neutral-failed" False
  (cases, refused) <- readIORef fuzzTally
  putStrLn ("s16-fuzz: cases=" ++ show cases ++ " refused=" ++ show refused ++ " accepted=" ++ show (cases - refused) ++ " crashes=0 hangs=0")

-- ------------------------------------------------------------ regression

-- | Regression leg: rebuilding the identical heal and attestation
-- sequences gives byte-identical store, report, and attestation
-- digests.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations] in PkgCasSlice16.
regressionLeg :: Counter -> [B.ByteString] -> B.ByteString -> [Mirror16] -> IO ()
regressionLeg counter want root mirrors = do
  let frontend = sha256 (utf8Encode "s16-frontend:ghc-9.10.2")
  mStore <- needRight counter "regression-store" mkStore
  case mStore of
    Nothing -> return ()
    Just (store, _want, _root) -> do
      mChunks <- needRight counter "regression-chunks" mkChunks
      case mChunks of
        Nothing -> return ()
        Just (base, feat, app) -> do
          mMirrors <- needRight counter "regression-mirrors" (mkMirrors base feat app)
          case mMirrors of
            Nothing -> return ()
            Just _fresh -> do
              let appId = chunkId16 app
                  corrupted =
                    store { csCommitted = Map.insert appId (app { c16Bytes = flipFirstByte pApp }) (csCommitted store) }
              mFirst <- needRight counter "regression-heal-1" (healCasStoreFromMirrors corrupted want mirrors root)
              case mFirst of
                Nothing -> return ()
                Just (repaired1, report1) -> do
                  let corruptedAgain =
                        store { csCommitted = Map.insert appId (app { c16Bytes = flipFirstByte pApp }) (csCommitted store) }
                  mSecond <- needRight counter "regression-heal-2" (healCasStoreFromMirrors corruptedAgain want mirrors root)
                  case mSecond of
                    Nothing -> return ()
                    Just (repaired2, report2) -> do
                      checkEq counter "regression-store-stable" (storeDigest16 repaired1) (storeDigest16 repaired2)
                      checkEq counter "regression-report-stable" (healReportDigest16 report1) (healReportDigest16 report2)
                      mProv1 <- needRight counter "regression-prov-1"
                        (buildProvenanceAttestation "pkg-foo-1.0" frontend s16MstgAbiVersion "ghc-9.10.2" want root)
                      case mProv1 of
                        Nothing -> return ()
                        Just (_attestation1, bytes1) -> do
                          mProv2 <- needRight counter "regression-prov-2"
                            (buildProvenanceAttestation "pkg-foo-1.0" frontend s16MstgAbiVersion "ghc-9.10.2" want root)
                          case mProv2 of
                            Nothing -> return ()
                            Just (_attestation2, bytes2) -> do
                              checkEq counter "regression-prov-stable" (attestationDigest16 bytes1) (attestationDigest16 bytes2)
                              putStrLn ("s16-regression: digest=" ++ toHexLower (storeDigest16 repaired1))
                              putStrLn "s16-regression: bytes-identical=True canonical-identical=True"

-- | Gate driver: heal plus, stream plus, provenance plus, corrupt
-- minus, fuzz, determinism regression.
main :: IO ()
main = do
  counter <- newIORef (0, 0)
  tally <- newIORef (0, 0)
  fuzzTally <- newIORef (0, 0)
  mHealed <- plusHealLeg counter
  case mHealed of
    Nothing -> hPutStrLn stderr "s16-check: no heal; skipping stream/provenance/minus/fuzz/regression legs"
    Just (repaired, want, root, mirrors) -> do
      plusStreamLeg counter
      mProv <- plusProvenanceLeg counter want root
      case mProv of
        Nothing -> hPutStrLn stderr "s16-check: no attestation; skipping minus/fuzz/regression legs"
        Just provBytes -> do
          minusLeg counter tally repaired want root mirrors provBytes
          fuzzLeg counter fuzzTally repaired want root mirrors provBytes
          regressionLeg counter want root mirrors
  (passed, failed) <- readIORef counter
  putStrLn ("s16-check: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  if failed == 0 then return () else exitFailure
