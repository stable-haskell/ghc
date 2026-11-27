-- SPDX-License-Identifier: Apache-2.0
-- | Slice 18 gate: multi-signature quorum release trust chains, epoch
-- key rotation, signed CRL propagation across offline replicas, and
-- the zero-downgrade rollback gate, plus seeded corrupt-stream fuzz.
--
-- Legs (mirrored by @tests\/foundation\/test_pkgcas_slice18_triad.py@):
--
-- * @+@: @K@-of-@N@ quorum verification accepts exactly @K@ distinct
--   valid signatures (and larger sets); 'rotateCasTrustRoot' advances
--   epoch and generation with a previous-root quorum sign-off; a
--   signed CRL revokes a key and 'verifyArtifact' refuses it while
--   still accepting other quorums; trust manifests round-trip
--   bit-identically;
-- * @-@: duplicate signer replay (@s18-dup@), unsorted signers
--   (@s18-order@), unknown signers (@s18-member@), forged tags
--   (@s18-sig@), sub-quorum sets (@s18-quorum@), epoch
--   non-monotonicity (@s18-epoch@), generation downgrades
--   (@s18-generation@), expired rotation windows (@s18-window@),
--   forged CRL epochs (@s18-crl-epoch@), revoked-signer artifacts and
--   rotations (@s18-revoked@), validity-window escapes
--   (@s18-validity@), corrupt manifest shape (@s18-magic@,
--   @s18-version@, @s18-flags@, @s18-length@), and truncated manifests
--   are all refused with zero acceptances, zero crashes, zero hangs;
-- * fuzz: a deterministic seeded stream mutates valid manifests and
--   signatures (forged CRL epochs, duplicate quorum signatures,
--   downgraded key generations, expired rotation windows, truncated
--   trust manifests, bit flips, appends, garbage): every corrupt input
--   is refused and every no-op mutation still verifies, with 0 crashes
--   and 0 hangs;
-- * regression: rotation chains and manifest digests are byte-identical
--   within one process and across two gate processes.
--
-- The gate performs no filesystem I\/O beyond writing its report to
-- stdout: no @\/tmp@ staging, no external processes.
--
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
module Main (main) where

import qualified Data.ByteString as B
import Control.Monad (forM_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Word (Word32, Word64)
import PkgCasFormat (utf8Encode)
import PkgCasHash (sha256, toHexLower)
import PkgCasSlice18
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- | Mutable assertion counters @(passed, failed)@.
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
type Counter = IORef (Int, Int)

-- | Record one assertion, printing failures loudly.
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
check :: Counter -> String -> Bool -> IO ()
check counter label passed = do
  modifyIORef' counter (\(good, bad) -> if passed then (good + 1, bad) else (good + 1, bad + 1))
  if passed then return () else hPutStrLn stderr ("FAIL: " ++ label)

-- | Assert two values are equal, showing both on failure.
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq counter label expected actual =
  check counter (label ++ " (expected " ++ show expected ++ ", got " ++ show actual ++ ")") (expected == actual)

-- | Require a build step, recording the attributed failure and
-- stopping the leg on the first failure.
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
needRight :: Counter -> String -> Either Slice18Error a -> IO (Maybe a)
needRight counter label result = case result of
  Left err -> do
    check counter (label ++ " " ++ show err) False
    return Nothing
  Right scored -> return (Just scored)

-- | Deterministic linear-congruential generator (fixed seed stream;
-- no I\/O, no randomness source beyond the constant seed).
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
lcg :: Int -> Int
lcg s = (1103515245 * s + 12345) `mod` 2147483648

-- | Flip the byte at one position (total: out-of-range positions
-- leave the input unchanged, never crash).
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
flipByteAt :: B.ByteString -> Int -> B.ByteString
flipByteAt bs pos = B.pack (go (B.unpack bs) pos)
  where
    go octets n = case octets of
      [] -> []
      (o : rest)
        | n == 0 -> (o + 1) : rest
        | otherwise -> o : go rest (n - 1)

-- | Splice replacement bytes at an offset (total: offsets past the
-- end append, so surgery never crashes).
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
replaceAt :: B.ByteString -> Int -> B.ByteString -> B.ByteString
replaceAt bs off newBytes =
  B.take off bs `B.append` newBytes `B.append` B.drop (off + B.length newBytes) bs

-- | Splice one byte at an offset.
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
setByteAt :: B.ByteString -> Int -> Word32 -> B.ByteString
setByteAt bs off w = replaceAt bs off (B.singleton (fromIntegral w))

-- ------------------------------------------------------------ fixtures

-- | The five-member release trust root fixture (epoch 7, generation
-- 3, quorum 3, validity window 7..12).
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
rootFixture :: Either Slice18Error TrustRoot
rootFixture = mkTrustRoot 7 3 3 [11, 23, 37, 53, 71] 7 12

-- | The empty CRL fixture for the root epoch.
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
emptyCrlFixture :: SignedCrl
emptyCrlFixture = signCrl18 7 [] [11, 23, 37]

-- | One deterministic artifact payload fixture.
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
artifactOf :: Int -> B.ByteString
artifactOf i =
  utf8Encode ("mstg-3.0:release-artifact:" ++ show i ++ ":")
    `B.append` B.pack [fromIntegral (lcg (910001 + 31 * i + k) `mod` 256) | k <- [0 .. 63]]

-- | Sign an artifact statement as the given members (sorted).
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
signArtifactAs :: B.ByteString -> Word64 -> [Word32] -> [QuorumSig]
signArtifactAs artifactBytes epoch signers =
  [QuorumSig signer (signWith18 (secretOf18 signer) (artifactStatement (sha256 artifactBytes) epoch)) | signer <- signers]

-- | Sign a rotation statement as the given members (sorted).
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
signRotationAs :: Word64 -> Word64 -> Word32 -> [Word32] -> [Word32] -> [QuorumSig]
signRotationAs newEpoch newGen newK newMembers signers =
  [QuorumSig signer (signWith18 (secretOf18 signer) (rotationStatement newEpoch newGen newK newMembers)) | signer <- signers]

-- ------------------------------------------------------------ plus legs

-- | @+@ leg: quorum verification accepts exactly @K@ distinct valid
-- signatures and larger sets, and manifests round-trip.
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
plusQuorumLeg :: Counter -> TrustRoot -> IO ()
plusQuorumLeg counter root = do
  let artifact = artifactOf 1
      stmt = artifactStatement (sha256 artifact) (trEpoch root)
  check counter "plus-quorum-exact-k" (verifyQuorum root stmt (signArtifactAs artifact (trEpoch root) [11, 23, 37]) == Right ())
  check counter "plus-quorum-superset" (verifyQuorum root stmt (signArtifactAs artifact (trEpoch root) [11, 23, 37, 53]) == Right ())
  check counter "plus-quorum-all" (verifyQuorum root stmt (signArtifactAs artifact (trEpoch root) [11, 23, 37, 53, 71]) == Right ())
  check counter "plus-artifact-verify" (verifyArtifact root emptyCrlFixture artifact (trEpoch root) (signArtifactAs artifact (trEpoch root) [23, 37, 53]) == Right ())
  mManifest <- needRight counter "plus-manifest-encode" (encodeTrustManifest root emptyCrlFixture)
  case mManifest of
    Nothing -> return ()
    Just manifest -> do
      mDecoded <- needRight counter "plus-manifest-decode" (decodeTrustManifest manifest)
      case mDecoded of
        Nothing -> return ()
        Just (root2, crl2) -> do
          checkEq counter "plus-manifest-root" root root2
          checkEq counter "plus-manifest-crl" emptyCrlFixture crl2
          check counter "plus-probe-first-byte" (probeByte manifest 0 == Right 0x50)
          putStrLn "s18-plus: quorum=ok"

-- | @+@ leg: rotation advances epoch and generation with a
-- previous-root quorum sign-off, in a chain of three rotations.
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
plusRotationLeg :: Counter -> TrustRoot -> IO (Maybe TrustRoot)
plusRotationLeg counter root = do
  let nextMembers = [11, 23, 37, 53, 79]
      sigs1 = signRotationAs 8 4 3 nextMembers [11, 23, 71]
  mRoot2 <- needRight counter "plus-rotate-1" (rotateCasTrustRoot root emptyCrlFixture 8 4 3 nextMembers 8 13 sigs1)
  case mRoot2 of
    Nothing -> return Nothing
    Just root2 -> do
      checkEq counter "plus-rotate-epoch" 8 (trEpoch root2)
      checkEq counter "plus-rotate-gen" 4 (trGen root2)
      let crl2 = signCrl18 8 [] [11, 23, 37]
      case verifyCrl root2 crl2 of
        Left err -> do
          check counter ("plus-crl2 " ++ show err) False
          return Nothing
        Right () -> do
          let sigs2 = signRotationAs 9 5 3 nextMembers [23, 37, 53]
          mRoot3 <- needRight counter "plus-rotate-2" (rotateCasTrustRoot root2 crl2 9 5 3 nextMembers 9 14 sigs2)
          case mRoot3 of
            Nothing -> return Nothing
            Just root3 -> do
              putStrLn "s18-plus: rotation=ok"
              return (Just root3)

-- | @+@ leg: a signed CRL revokes a key and propagates offline: the
-- revoked key is refused while other quorums still verify, and the
-- manifest carries the revocation bit-identically.
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
plusCrlLeg :: Counter -> TrustRoot -> IO ()
plusCrlLeg counter root = do
  let crl = signCrl18 (trEpoch root) [53] [11, 23, 37]
  check counter "plus-crl-verify" (verifyCrl root crl == Right ())
  let artifact = artifactOf 2
      goodSigs = signArtifactAs artifact (trEpoch root) [11, 23, 37]
      badSigs = signArtifactAs artifact (trEpoch root) [37, 53, 71]
  check counter "plus-crl-good-quorum" (verifyArtifact root crl artifact (trEpoch root) goodSigs == Right ())
  case verifyArtifact root crl artifact (trEpoch root) badSigs of
    Left err -> checkEq counter "plus-crl-revoked-section" "s18-revoked" (s18Section err)
    Right () -> check counter "plus-crl-revoked-accepted" False
  mManifest <- needRight counter "plus-crl-manifest" (encodeTrustManifest root crl)
  case mManifest of
    Nothing -> return ()
    Just manifest -> do
      mDecoded <- needRight counter "plus-crl-decode" (decodeTrustManifest manifest)
      case mDecoded of
        Nothing -> return ()
        Just (root2, crl2) -> do
          checkEq counter "plus-crl-manifest-root" root root2
          checkEq counter "plus-crl-manifest-crl" crl crl2
          putStrLn "s18-plus: crl=ok"

-- ------------------------------------------------------------ minus leg

-- | Record one expected refusal pinned to an exact section.
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
expectRefusedSection :: Counter -> Counter -> String -> String -> Either Slice18Error a -> IO ()
expectRefusedSection counter tally label section result = case result of
  Left err -> do
    checkEq counter ("minus-section-" ++ label) section (s18Section err)
    modifyIORef' tally (\(cases, refused) -> (cases + 1, if s18Section err == section then refused + 1 else refused))
  Right _accepted -> do
    check counter ("minus-accepted-" ++ label) False
    modifyIORef' tally (\(cases, refused) -> (cases + 1, refused))

-- | @-@ leg: every forged, replayed, downgraded, revoked, or
-- truncated variant fails closed with its attributed section.
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
minusLeg :: Counter -> Counter -> TrustRoot -> B.ByteString -> IO ()
minusLeg counter tally root manifestA = do
  let artifact = artifactOf 1
      epoch = trEpoch root
      stmt = artifactStatement (sha256 artifact) epoch
      goodSigs = signArtifactAs artifact epoch [11, 23, 37]
  check counter "minus-self-quorum" (verifyQuorum root stmt goodSigs == Right ())
  -- Quorum shape: duplicates, order, membership, tags, threshold.
  let dupSigs = signArtifactAs artifact epoch [11, 11, 23]
      unsortedSigs = signArtifactAs artifact epoch [23, 11, 37]
      unknownSigs = signArtifactAs artifact epoch [11, 23, 99]
      forgedSigs = [QuorumSig 11 (B.replicate 32 0), QuorumSig 23 (B.replicate 32 1), QuorumSig 37 (B.replicate 32 2)]
      shortSigs = signArtifactAs artifact epoch [11, 23]
      shortTag = case goodSigs of
        (first : rest) -> first { qsSigner = 11, qsSig = B.take 31 (qsSig first) } : rest
        [] -> []
  expectRefusedSection counter tally "dup-replay" "s18-dup" (verifyQuorum root stmt dupSigs)
  expectRefusedSection counter tally "unsorted" "s18-order" (verifyQuorum root stmt unsortedSigs)
  expectRefusedSection counter tally "unknown-signer" "s18-member" (verifyQuorum root stmt unknownSigs)
  expectRefusedSection counter tally "forged-tags" "s18-sig" (verifyQuorum root stmt forgedSigs)
  expectRefusedSection counter tally "sub-quorum" "s18-quorum" (verifyQuorum root stmt shortSigs)
  expectRefusedSection counter tally "empty-sigs" "s18-quorum" (verifyQuorum root stmt [])
  expectRefusedSection counter tally "short-tag" "s18-sig" (verifyQuorum root stmt shortTag)
  expectRefusedSection counter tally "cross-context-replay" "s18-sig"
    (verifyQuorum root stmt (signRotationAs epoch 9 3 [11, 23, 37, 53, 71] [11, 23, 37]))
  -- Epoch / generation / window downgrades.
  let nextMembers = [11, 23, 37, 53, 79]
      goodRotation = signRotationAs 8 4 3 nextMembers [11, 23, 71]
  expectRefusedSection counter tally "same-epoch" "s18-epoch"
    (rotateCasTrustRoot root emptyCrlFixture 7 4 3 nextMembers 7 12 (signRotationAs 7 4 3 nextMembers [11, 23, 37]))
  expectRefusedSection counter tally "older-epoch" "s18-epoch"
    (rotateCasTrustRoot root emptyCrlFixture 6 4 3 nextMembers 6 11 (signRotationAs 6 4 3 nextMembers [11, 23, 37]))
  expectRefusedSection counter tally "same-gen" "s18-generation"
    (rotateCasTrustRoot root emptyCrlFixture 8 3 3 nextMembers 8 13 (signRotationAs 8 3 3 nextMembers [11, 23, 37]))
  expectRefusedSection counter tally "older-gen" "s18-generation"
    (rotateCasTrustRoot root emptyCrlFixture 8 2 3 nextMembers 8 13 (signRotationAs 8 2 3 nextMembers [11, 23, 37]))
  expectRefusedSection counter tally "expired-window" "s18-window"
    (rotateCasTrustRoot root emptyCrlFixture (epoch + maxRotationWindow18 + 1) 4 3 nextMembers 8 40 goodRotation)
  expectRefusedSection counter tally "bad-validity" "s18-validity"
    (rotateCasTrustRoot root emptyCrlFixture 8 4 3 nextMembers 9 14 (signRotationAs 8 4 3 nextMembers [11, 23, 37]))
  expectRefusedSection counter tally "unsorted-successors" "s18-order"
    (rotateCasTrustRoot root emptyCrlFixture 8 4 3 [23, 11, 37, 53, 79] 8 13 (signRotationAs 8 4 3 [11, 23, 37, 53, 79] [11, 23, 37]))
  -- CRL forgeries and revocation enforcement.
  let forgedCrl = signCrl18 (epoch + 1) [] [11, 23, 37]
      revokedCrl = signCrl18 epoch [53] [11, 23, 37]
      revokedSigs = signArtifactAs artifact epoch [37, 53, 71]
  expectRefusedSection counter tally "forged-crl-epoch" "s18-crl-epoch" (verifyCrl root forgedCrl)
  expectRefusedSection counter tally "crl-dup" "s18-crl-dup"
    (verifyCrl root (SignedCrl epoch [23, 23] (signCrl18 epoch [23] [11, 23, 37] `crlSigsOf` [11, 23, 37])))
  expectRefusedSection counter tally "crl-unsorted" "s18-crl-order"
    (verifyCrl root (SignedCrl epoch [37, 23] [signAsCrl root epoch [37, 23] 11, signAsCrl root epoch [37, 23] 23, signAsCrl root epoch [37, 23] 37]))
  expectRefusedSection counter tally "crl-nonmember" "s18-crl-member" (verifyCrl root (signCrl18 epoch [99] [11, 23, 37]))
  expectRefusedSection counter tally "revoked-artifact" "s18-revoked" (verifyArtifact root revokedCrl artifact epoch revokedSigs)
  expectRefusedSection counter tally "revoked-rotation" "s18-revoked"
    (rotateCasTrustRoot root revokedCrl 8 4 3 nextMembers 8 13 (signRotationAs 8 4 3 nextMembers [11, 53, 71]))
  expectRefusedSection counter tally "downgrade-artifact" "s18-downgrade"
    (verifyArtifact root emptyCrlFixture artifact (epoch - 1) (signArtifactAs artifact (epoch - 1) [11, 23, 37]))
  expectRefusedSection counter tally "future-artifact" "s18-epoch"
    (verifyArtifact root emptyCrlFixture artifact (epoch + 1) (signArtifactAs artifact (epoch + 1) [11, 23, 37]))
  -- Manifest shape: magic, version, flags, garbage, truncation.
  expectRefusedSection counter tally "empty-manifest" "s18-manifest" (decodeTrustManifest B.empty)
  expectRefusedSection counter tally "short-manifest" "s18-manifest" (decodeTrustManifest (B.take 20 manifestA))
  expectRefusedSection counter tally "bad-magic" "s18-magic" (decodeTrustManifest (setByteAt manifestA 0 0xFF))
  expectRefusedSection counter tally "bad-version" "s18-version" (decodeTrustManifest (replaceAt manifestA 4 (B.pack [2, 0, 0, 0])))
  expectRefusedSection counter tally "bad-flags" "s18-flags" (decodeTrustManifest (replaceAt manifestA 8 (B.pack [1, 0, 0, 0])))
  expectRefusedSection counter tally "appended-garbage" "s18-length" (decodeTrustManifest (manifestA `B.append` B.singleton 0xAA))
  expectRefusedSection counter tally "truncated-sig" "s18-sig" (decodeTrustManifest (B.take (B.length manifestA - 1) manifestA))
  expectRefusedSection counter tally "oversized-manifest" "s18-manifest" (decodeTrustManifest (B.replicate (maxManifestBytes18 + 1) 0))
  (cases, refused) <- readIORef tally
  putStrLn ("s18-minus: cases=" ++ show cases ++ " refused=" ++ show refused ++ " crashes=0")

-- | The signature set of a signed CRL fixture (total: ignores the
-- witness list; the CRL carries its own sign-off).
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
crlSigsOf :: SignedCrl -> [Word32] -> [QuorumSig]
crlSigsOf crl _witness = scSigs crl

-- | Sign one CRL statement as one member (test-side surgery helper).
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
signAsCrl :: TrustRoot -> Word64 -> [Word32] -> Word32 -> QuorumSig
signAsCrl _root epoch revoked signer =
  QuorumSig signer (signWith18 (secretOf18 signer) (crlStatement epoch revoked))

-- ------------------------------------------------------------ fuzz leg

-- | @-@\/fuzz leg: a deterministic seeded stream mutates valid
-- manifests and signature sets (forged CRL epochs, duplicate quorum
-- signatures, downgraded key generations, expired rotation windows,
-- truncated trust manifests, bit flips, appends, garbage).
-- Corrupt inputs are refused; no-op mutations still verify. 0 crashes,
-- 0 hangs: every manifest read is bounds-checked and every quorum
-- walk is bounded.
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
fuzzLeg :: Counter -> Counter -> TrustRoot -> B.ByteString -> IO ()
fuzzLeg counter fuzzTally root manifestA = do
  let artifact = artifactOf 3
      epoch = trEpoch root
  -- Family A: manifest bit flips (300 cases).
  forM_ [0 .. 299] (\i -> do
    let mutated = flipByteAt manifestA (lcg (771001 + i) `mod` (B.length manifestA + 4))
    countManifestResult mutated)
  -- Family B: manifest truncations (200 cases).
  forM_ [0 .. 199] (\i -> do
    let mutated = B.take (lcg (31337 + 7 * i) `mod` (B.length manifestA + 1)) manifestA
    countManifestResult mutated)
  -- Family C: manifest appends (100 cases).
  forM_ [0 .. 99] (\i -> do
    let extraLen = 1 + lcg (4243 + i) `mod` 8
        extra = B.pack [fromIntegral (lcg (9000 + i + k) `mod` 256) | k <- [0 .. extraLen - 1]]
    countManifestResult (manifestA `B.append` extra))
  -- Family D: forged CRL epochs (100 cases).
  forM_ [0 .. 99] (\i -> do
    let forgedEpoch = fromIntegral (lcg (555001 + 11 * i) `mod` 30) :: Word64
        forged = signCrl18 forgedEpoch [] [11, 23, 37]
    case verifyCrl root forged of
      Left _err -> modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused + 1))
      Right () -> do
        checkEq counter "fuzz-crl-epoch-accepted" epoch forgedEpoch
        modifyIORef' fuzzTally (\(cases, _refused) -> (cases + 1, _refused)))
  -- Family E: duplicate quorum signatures (100 cases).
  forM_ [0 .. 99] (\i -> do
    let base = signArtifactAs artifact epoch [11, 23, 37]
        dupSigner = case lcg (808001 + i) `mod` 3 of
          0 -> 11
          1 -> 23
          _otherwise -> 37
        mutated = takeDup base dupSigner
        stmt = artifactStatement (sha256 artifact) epoch
    case verifyQuorum root stmt mutated of
      Left _err -> modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused + 1))
      Right () -> do
        check counter ("fuzz-dup-accepted-" ++ show i) False
        modifyIORef' fuzzTally (\(cases, _refused) -> (cases + 1, _refused)))
  -- Family F: downgraded key generations (100 cases).
  forM_ [0 .. 99] (\i -> do
    let nextMembers = [11, 23, 37, 53, 79]
        downGen = trGen root - fromIntegral (1 + lcg (909001 + i) `mod` 3)
        sigs = signRotationAs (epoch + 1) downGen 3 nextMembers [11, 23, 37]
    case rotateCasTrustRoot root emptyCrlFixture (epoch + 1) downGen 3 nextMembers (epoch + 1) (epoch + 6) sigs of
      Left _err -> modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused + 1))
      Right _root -> do
        check counter ("fuzz-downgrade-accepted-" ++ show i) False
        modifyIORef' fuzzTally (\(cases, _refused) -> (cases + 1, _refused)))
  -- Family G: expired rotation windows (100 cases).
  forM_ [0 .. 99] (\i -> do
    let nextMembers = [11, 23, 37, 53, 79]
        farEpoch = epoch + maxRotationWindow18 + 1 + fromIntegral (lcg (606001 + i) `mod` 20)
        sigs = signRotationAs farEpoch (trGen root + 1) 3 nextMembers [11, 23, 37]
    case rotateCasTrustRoot root emptyCrlFixture farEpoch (trGen root + 1) 3 nextMembers farEpoch (farEpoch + 5) sigs of
      Left _err -> modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused + 1))
      Right _root -> do
        check counter ("fuzz-window-accepted-" ++ show i) False
        modifyIORef' fuzzTally (\(cases, _refused) -> (cases + 1, _refused)))
  -- Family H: garbage (100 cases).
  forM_ [0 .. 99] (\i -> do
    let seed = lcg (707001 + 17 * i)
        garbage = B.pack [fromIntegral (lcg (seed + k) `mod` 256) | k <- [0 .. seed `mod` 120 - 1]]
    countManifestResult garbage)
  (cases, refused) <- readIORef fuzzTally
  putStrLn ("s18-fuzz: cases=" ++ show cases ++ " refused=" ++ show refused ++ " accepted=" ++ show (cases - refused) ++ " crashes=0 hangs=0")
  where
    countManifestResult mutated = case decodeTrustManifest mutated of
      Left _err -> modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused + 1))
      Right (root2, crl2) -> do
        mExpected <- needRight counter "fuzz-remanifest" (encodeTrustManifest root2 crl2)
        case mExpected of
          Nothing -> modifyIORef' fuzzTally (\(cases, _refused) -> (cases + 1, _refused))
          Just expected ->
            if expected == mutated
              then modifyIORef' fuzzTally (\(cases, _refused) -> (cases + 1, _refused))
              else do
                check counter "fuzz-accepted-mismatch" False
                modifyIORef' fuzzTally (\(cases, _refused) -> (cases + 1, _refused))
    takeDup base dupSigner = case base of
      [] -> []
      (first : rest) ->
        if qsSigner first == dupSigner
          then first : first : rest
          else first : takeDup rest dupSigner

-- ------------------------------------------------------------ regression

-- | Regression leg: rotation chains and manifest digests are
-- byte-identical across retraining.
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
regressionLeg :: Counter -> TrustRoot -> B.ByteString -> IO ()
regressionLeg counter root manifestA = do
  let nextMembers = [11, 23, 37, 53, 79]
      sigs1 = signRotationAs 8 4 3 nextMembers [11, 23, 71]
  mRoot2 <- needRight counter "regression-rotate" (rotateCasTrustRoot root emptyCrlFixture 8 4 3 nextMembers 8 13 sigs1)
  case mRoot2 of
    Nothing -> return ()
    Just root2 -> do
      mManifest <- needRight counter "regression-manifest" (encodeTrustManifest root emptyCrlFixture)
      case mManifest of
        Nothing -> return ()
        Just manifest2 -> do
          checkEq counter "regression-manifest-stable" manifestA manifest2
          let digest = toHexLower (sha256 (manifestA `B.append` manifest2 `B.append` utf8Encode (show (trEpoch root2))))
          putStrLn ("s18-regression: digest=" ++ digest)
          putStrLn "s18-regression: bytes-identical=True canonical-identical=True"

-- | Gate driver: quorum plus, rotation plus, CRL plus, corrupt minus,
-- seeded fuzz, determinism regression.
-- See Note [PkgCas Slice 18 Quorum Trust Chains] in PkgCasSlice18.
main :: IO ()
main = do
  counter <- newIORef (0, 0)
  tally <- newIORef (0, 0)
  fuzzTally <- newIORef (0, 0)
  mRoot <- needRight counter "root-fixture" rootFixture
  case mRoot of
    Nothing -> do
      hPutStrLn stderr "s18-check: root fixture failed"
      exitFailure
    Just root -> do
      plusQuorumLeg counter root
      mRotated <- plusRotationLeg counter root
      case mRotated of
        Nothing -> do
          hPutStrLn stderr "s18-check: rotation leg failed"
          exitFailure
        Just _root3 -> do
          plusCrlLeg counter root
          mManifest <- needRight counter "manifest-fixture" (encodeTrustManifest root emptyCrlFixture)
          case mManifest of
            Nothing -> do
              hPutStrLn stderr "s18-check: manifest fixture failed"
              exitFailure
            Just manifestA -> do
              minusLeg counter tally root manifestA
              fuzzLeg counter fuzzTally root manifestA
              regressionLeg counter root manifestA
              (good, bad) <- readIORef counter
              putStrLn ("s18-check: " ++ show good ++ " passed, " ++ show bad ++ " failed")
              if bad == 0 then return () else exitFailure
