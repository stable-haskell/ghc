-- SPDX-License-Identifier: Apache-2.0
-- | Verification suite for end-to-end signed @.pkg-cas@ replica pull
-- with SLSA v1.0 provenance\/attestation verification.
--
-- Coverage: the failing-first regression oracle ('naiveAccept'
-- links any well-formed bundle with no attestation, builder,
-- signature, digest, or rollback leg) accepts exactly the bundles
-- the canonical pull ('pullReplica') refuses; valid pulls seal
-- identical digests on repeated runs and across mirror schedules;
-- mirror fallback quarantines poisoned mirrors deterministically;
-- and every tamper class (signature tamper, untrusted builder,
-- digest mismatch, rollback epoch\/generation, corrupt or truncated
-- archives, non-canonical attestations, empty or all-poisoned mirror
-- lists) fails closed loudly with zero linked bytes.
--
-- See Note [PkgCasV2 Remote E2E Signed Pull] in 'PkgCasRemoteE2E'
-- and See Note [Deterministic PkgCas -jN Bundle] in 'PkgCasBundle'.
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Word (Word64)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BSC
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import PkgCasBundle
import PkgCasRemoteE2E
import qualified MstgCasHasher as Cas

-- ------------------------------------------------------------ harness

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(passed, failed) -> if ok then (passed + 1, failed) else (passed, failed + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq ref name want got = do
  check ref name (want == got)
  if want == got
    then return ()
    else hPutStrLn stderr ("  want: " ++ show want ++ "\n  got:  " ++ show got)

mustFail :: Counter -> String -> Either String a -> (String -> Bool) -> IO ()
mustFail ref name result isExpected = case result of
  Left err ->
    if isExpected err
      then check ref name True
      else do
        check ref name False
        hPutStrLn stderr ("  wrong error: " ++ err)
  Right _value -> check ref name False

-- ------------------------------------------------------------ fixtures

-- | Pinned trusted builders for the suite policy.
-- See Note [PkgCasV2 Remote E2E Signed Pull] in 'PkgCasRemoteE2E'.
trustedBuilder :: String
trustedBuilder = "https://trusted-builder.example.com/builder@v1"

-- | Second pinned trusted builder for the suite policy.
-- See Note [PkgCasV2 Remote E2E Signed Pull] in 'PkgCasRemoteE2E'.
secondBuilder :: String
secondBuilder = "https://trusted-builder.example.com/builder@v2"

-- | Untrusted builder: never pinned in the suite policy.
-- See Note [PkgCasV2 Remote E2E Signed Pull] in 'PkgCasRemoteE2E'.
evilBuilder :: String
evilBuilder = "https://evil.example.com/builder@v9"

-- | First replica mirror name.
-- See Note [PkgCasV2 Remote E2E Signed Pull] in 'PkgCasRemoteE2E'.
mirrorA :: String
mirrorA = "https://mirror-a.example.com/replica@v1"

-- | Second replica mirror name.
-- See Note [PkgCasV2 Remote E2E Signed Pull] in 'PkgCasRemoteE2E'.
mirrorB :: String
mirrorB = "https://mirror-b.example.com/replica@v1"

-- | Canonical source digest bound into every suite attestation.
-- See Note [PkgCasV2 Remote E2E Signed Pull] in 'PkgCasRemoteE2E'.
testSource :: String
testSource = Cas.hashToHex (Cas.hashRaw (BSC.pack "pkgcas-e2e-source:v1"))

-- | Canonical subject name bound into suite attestations.
-- See Note [PkgCasV2 Remote E2E Signed Pull] in 'PkgCasRemoteE2E'.
testSubject :: String
testSubject = "pkgcas-bundle:e2e-wide"

-- | Suite rollback floor: epoch 7, generation 3.
-- See Note [PkgCasV2 Remote E2E Signed Pull] in 'PkgCasRemoteE2E'.
floorEpoch :: Word64
floorEpoch = 7

-- | Suite rollback floor generation.
-- See Note [PkgCasV2 Remote E2E Signed Pull] in 'PkgCasRemoteE2E'.
floorGen :: Word64
floorGen = 3

-- | Schedule-blind content key of one synthetic entry.
-- See Note [Deterministic PkgCas -jN Bundle] in 'PkgCasBundle'.
synKeyE2E :: String -> String
synKeyE2E label =
  Cas.hashToHex (Cas.hashRaw (BSC.pack ("pkgcas-e2e-syn:v1:" ++ label)))

-- | One synthetic bundle entry over a closed-form key and payload.
-- See Note [Deterministic PkgCas -jN Bundle] in 'PkgCasBundle'.
synEntryE2E :: String -> Either String BundleEntry
synEntryE2E label =
  mkBundleEntry label (synKeyE2E label) (BSC.pack ("payload-of:" ++ label))

-- | Zero-padded synthetic labels in reverse canonical order.
-- See Note [Deterministic PkgCas -jN Bundle] in 'PkgCasBundle'.
synLabelsE2E :: Int -> [String]
synLabelsE2E n = ["scc:e2e" ++ pad i | i <- reverse [1 .. n]]
  where
    pad i = case i < 10 of
      True -> "0" ++ show i
      False -> show i

-- | N synthetic bundle entries (fails the leg when synthesis fails).
-- See Note [Deterministic PkgCas -jN Bundle] in 'PkgCasBundle'.
synEntriesE2E :: Counter -> Int -> IO [BundleEntry]
synEntriesE2E ref n = case mapM synEntryE2E (synLabelsE2E n) of
  Left err -> do
    check ref "synthetic entries synthesize" False
    hPutStrLn stderr ("  " ++ err)
    return []
  Right entries -> do
    check ref "synthetic entries synthesize" True
    return entries

-- | Suite trust policy: two pinned builders plus the floor.
-- See Note [PkgCasV2 Remote E2E Signed Pull] in 'PkgCasRemoteE2E'.
suitePolicy :: Either String TrustPolicy
suitePolicy = mkTrustPolicy [trustedBuilder, secondBuilder] floorEpoch floorGen

-- | Seal one bundle for the suite: the attestation binds the bundle
-- digest, the named builder, the canonical source, and the floor
-- epoch\/generation, then signs as that builder.
-- See Note [PkgCasV2 Remote E2E Signed Pull] in 'PkgCasRemoteE2E'.
sealFor :: B.ByteString -> String -> String -> Word64 -> Word64 -> Either String String
sealFor bundle subject builder epoch gen = do
  att <- buildSlsaAttestation subject (bundleDigestOf bundle) builder testSource epoch gen
  sealed <- signAttestation builder att
  Right (renderSealed sealed)

-- | Serve one mirror (fails the leg when construction fails).
-- See Note [PkgCasV2 Remote E2E Signed Pull] in 'PkgCasRemoteE2E'.
serveMirror :: Counter -> String -> String -> B.ByteString -> String -> IO (Maybe ReplicaMirror)
serveMirror ref name tag bundle sealed = case mkReplicaMirror name bundle sealed of
  Left err -> do
    check ref tag False
    hPutStrLn stderr ("  " ++ err)
    return Nothing
  Right mirror -> do
    check ref tag True
    return (Just mirror)

-- | Replace the first occurrence of one needle (needles here are
-- non-empty by construction).
-- See Note [PkgCasV2 Remote E2E Signed Pull] in 'PkgCasRemoteE2E'.
replaceFirst :: String -> String -> String -> String
replaceFirst needle replacement input = case needle of
  [] -> input
  _wanted : _more -> go input
  where
    go remaining =
      let (prefix, after) = splitAt (length needle) remaining
      in case prefix == needle of
        True -> replacement ++ after
        False -> case remaining of
          [] -> []
          (c : rest) -> c : go rest

-- | Flip the first signature hex digit into a different hex digit,
-- so the seal must fail closed on integrity rather than drift.
-- See Note [PkgCasV2 Remote E2E Signed Pull] in 'PkgCasRemoteE2E'.
spoilSig :: String -> String
spoilSig input = go input
  where
    go remaining =
      let (prefix, after) = splitAt (length ("signature:" :: String)) remaining
      in case prefix == "signature:" of
        True -> case after of
          [] -> remaining
          (c : rest) -> case c == 'a' of
            True -> prefix ++ "b" ++ rest
            False -> prefix ++ "a" ++ rest
        False -> case remaining of
          [] -> []
          (c : rest) -> c : go rest

-- ------------------------------------------------------------ regression

-- | The committed failing-first oracle: the pre-fix unsigned pull
-- ('naiveAccept') links any well-formed bundle with no attestation,
-- builder, signature, digest, or rollback leg, so it accepts an
-- untrusted-builder bundle the canonical pull refuses. The hazard
-- is real (naive accepts) and now guarded (pull refuses).
testRegressionUnsignedHazard :: Counter -> IO ()
testRegressionUnsignedHazard ref = do
  entries <- synEntriesE2E ref 6
  case entries of
    [] -> return ()
    _present : _rest -> do
      let bundle = renderBundle entries
      case sealFor bundle testSubject evilBuilder floorEpoch floorGen of
        Left _err -> check ref "regression: unsigned hazard seals" False
        Right sealed -> do
          checkEq ref "regression: unsigned pull accepts without attestation"
            (fmap (map beLabel) (naiveAccept bundle))
            (Right (map beLabel (sortBundleEntries entries)))
          case suitePolicy of
            Left _err -> check ref "regression: suite policy seals" False
            Right policy -> case mkReplicaMirror mirrorA bundle sealed of
              Left _err -> check ref "regression: hazard mirror serves" False
              Right mirror ->
                mustFail ref "regression: canonical pull refuses the unsigned bundle"
                  (pullReplica policy [mirror])
                  ("untrusted" `isInfixOf`)

-- | Rollback blindness of the pre-fix oracle: the naive pull links
-- a stale-epoch bundle while the canonical pull refuses the
-- rollback, proving the zero-downgrade gate is load-bearing.
testRegressionRollbackBlindness :: Counter -> IO ()
testRegressionRollbackBlindness ref = do
  entries <- synEntriesE2E ref 4
  case entries of
    [] -> return ()
    _present : _rest -> do
      let bundle = renderBundle entries
      case sealFor bundle testSubject trustedBuilder 6 floorGen of
        Left _err -> check ref "regression: stale seal builds" False
        Right sealed -> do
          check ref "regression: naive pull links the stale bundle"
            (case naiveAccept bundle of
              Right _got -> True
              Left _err -> False)
          case suitePolicy of
            Left _err -> check ref "regression: suite policy seals" False
            Right policy -> case mkReplicaMirror mirrorA bundle sealed of
              Left _err -> check ref "regression: stale mirror serves" False
              Right mirror ->
                mustFail ref "regression: canonical pull refuses the rollback"
                  (pullReplica policy [mirror])
                  ("rollback" `isInfixOf`)

-- | Seal and pull determinism: identical inputs seal byte-identical
-- attestations and repeated pulls report identical digests.
testRegressionSealDeterminism :: Counter -> IO ()
testRegressionSealDeterminism ref = do
  entries <- synEntriesE2E ref 8
  case entries of
    [] -> return ()
    _present : _rest -> do
      let bundle = renderBundle entries
      case (sealFor bundle testSubject trustedBuilder floorEpoch floorGen,
            sealFor bundle testSubject trustedBuilder floorEpoch floorGen) of
        (Right first, Right second) -> do
          checkEq ref "regression: repeated seals are byte-identical" first second
          case suitePolicy of
            Left _err -> check ref "regression: suite policy seals" False
            Right policy ->
              case (mkReplicaMirror mirrorA bundle first, mkReplicaMirror mirrorB bundle second) of
                (Right mA, Right mB) ->
                  case (pullReplica policy [mA], pullReplica policy [mB]) of
                    (Right (reportA, _x), Right (reportB, _y)) ->
                      checkEq ref "regression: repeated pulls seal identical digests"
                        (prDigest reportA) (prDigest reportB)
                    _otherwise -> check ref "regression: repeated pulls verify" False
                _otherwise -> check ref "regression: determinism mirrors serve" False
        _otherwise -> check ref "regression: determinism seals build" False

-- ------------------------------------------------------------ positive

-- | Valid single-mirror pull: the report carries the winning
-- mirror, the bundle digest, the attested epoch\/generation, and
-- the entry count, and the entries match the strict parse.
testPositiveSinglePull :: Counter -> IO ()
testPositiveSinglePull ref = do
  entries <- synEntriesE2E ref 10
  case entries of
    [] -> return ()
    _present : _rest -> do
      let bundle = renderBundle entries
      case sealFor bundle testSubject trustedBuilder floorEpoch floorGen of
        Left _err -> check ref "positive: single pull seals" False
        Right sealed -> do
          served <- serveMirror ref mirrorA "positive: single mirror serves" bundle sealed
          case (served, suitePolicy) of
            (Just mirror, Right policy) ->
              case pullReplica policy [mirror] of
                Left err -> do
                  check ref "positive: single pull verifies" False
                  hPutStrLn stderr ("  " ++ err)
                Right (report, got) -> do
                  checkEq ref "positive: single pull names its mirror" mirrorA (prMirror report)
                  checkEq ref "positive: single pull reports the bundle digest"
                    (bundleDigestOf bundle) (prDigest report)
                  checkEq ref "positive: single pull reports the epoch" floorEpoch (prEpoch report)
                  checkEq ref "positive: single pull reports the generation" floorGen (prGen report)
                  checkEq ref "positive: single pull reports ten entries" 10 (prEntries report)
                  checkEq ref "positive: single pull keeps canonical entries"
                    (sortBundleEntries entries) got
                  checkEq ref "positive: single pull quarantines nothing"
                    ([] :: [String]) (prQuarantined report)
            _otherwise -> check ref "positive: single pull verifies" False

-- | Mirror fallback: the first mirror serves a tampered seal, the
-- second serves the intact bundle; the pull wins the second and
-- quarantines the first by name.
testPositiveFallback :: Counter -> IO ()
testPositiveFallback ref = do
  entries <- synEntriesE2E ref 6
  case entries of
    [] -> return ()
    _present : _rest -> do
      let bundle = renderBundle entries
      case sealFor bundle testSubject trustedBuilder floorEpoch floorGen of
        Left _err -> check ref "positive: fallback seals" False
        Right sealed -> do
          let poisoned = spoilSig sealed
          case (mkReplicaMirror mirrorA bundle poisoned,
                mkReplicaMirror mirrorB bundle sealed, suitePolicy) of
            (Right bad, Right good, Right policy) ->
              case pullReplica policy [bad, good] of
                Left err -> do
                  check ref "positive: fallback pull heals" False
                  hPutStrLn stderr ("  " ++ err)
                Right (report, _got) -> do
                  checkEq ref "positive: fallback pull wins the healthy mirror"
                    mirrorB (prMirror report)
                  checkEq ref "positive: fallback pull quarantines the poisoned mirror"
                    [mirrorA] (prQuarantined report)
            _otherwise -> check ref "positive: fallback mirrors serve" False

-- | First-healthy-wins: two intact mirrors serve the same bundle and
-- the pull deterministically wins the first with no quarantines.
testPositiveFirstWins :: Counter -> IO ()
testPositiveFirstWins ref = do
  entries <- synEntriesE2E ref 6
  case entries of
    [] -> return ()
    _present : _rest -> do
      let bundle = renderBundle entries
      case sealFor bundle testSubject trustedBuilder floorEpoch floorGen of
        Left _err -> check ref "positive: first-wins seals" False
        Right sealed ->
          case (mkReplicaMirror mirrorA bundle sealed,
                mkReplicaMirror mirrorB bundle sealed, suitePolicy) of
            (Right first, Right second, Right policy) ->
              case pullReplica policy [first, second] of
                Left err -> do
                  check ref "positive: first healthy mirror wins" False
                  hPutStrLn stderr ("  " ++ err)
                Right (report, _got) -> do
                  checkEq ref "positive: first healthy mirror wins" mirrorA (prMirror report)
                  checkEq ref "positive: healthy pull quarantines nothing"
                    ([] :: [String]) (prQuarantined report)
            _otherwise -> check ref "positive: first-wins mirrors serve" False

-- | Boundary: the header-only empty bundle pulls end to end with
-- zero entries and a stable digest.
testPositiveEmptyBundle :: Counter -> IO ()
testPositiveEmptyBundle ref = do
  let bundle = renderBundle []
  case sealFor bundle testSubject trustedBuilder floorEpoch floorGen of
    Left _err -> check ref "positive: empty bundle seals" False
    Right sealed ->
      case (mkReplicaMirror mirrorA bundle sealed, suitePolicy) of
        (Right mirror, Right policy) ->
          case pullReplica policy [mirror] of
            Left err -> do
              check ref "positive: empty bundle pulls" False
              hPutStrLn stderr ("  " ++ err)
            Right (report, got) -> do
              checkEq ref "positive: empty bundle pulls zero entries" 0 (prEntries report)
              checkEq ref "positive: empty bundle verifies to no entries"
                (Right [] :: Either String [BundleEntry]) (Right got)
              checkEq ref "positive: empty bundle digest is 64 hex digits"
                64 (length (prDigest report))
        _otherwise -> check ref "positive: empty bundle serves" False

-- | Epoch advance: an attestation above the floor clears the
-- zero-downgrade gate and the report carries the new epoch.
testPositiveEpochAdvance :: Counter -> IO ()
testPositiveEpochAdvance ref = do
  entries <- synEntriesE2E ref 4
  case entries of
    [] -> return ()
    _present : _rest -> do
      let bundle = renderBundle entries
      case sealFor bundle testSubject secondBuilder 9 5 of
        Left _err -> check ref "positive: advanced seal builds" False
        Right sealed ->
          case (mkReplicaMirror mirrorA bundle sealed, suitePolicy) of
            (Right mirror, Right policy) ->
              case pullReplica policy [mirror] of
                Left err -> do
                  check ref "positive: advanced epoch clears the floor" False
                  hPutStrLn stderr ("  " ++ err)
                Right (report, _got) -> do
                  checkEq ref "positive: advanced epoch clears the floor" 9 (prEpoch report)
                  checkEq ref "positive: advanced generation clears the floor" 5 (prGen report)
                  checkEq ref "positive: advanced pull names its mirror" mirrorA (prMirror report)
            _otherwise -> check ref "positive: advanced mirror serves" False

-- | The pulled entries bind a stable manifest digest end to end.
testPositiveManifestBinding :: Counter -> IO ()
testPositiveManifestBinding ref = do
  entries <- synEntriesE2E ref 8
  case entries of
    [] -> return ()
    _present : _rest -> do
      let bundle = renderBundle entries
      case sealFor bundle testSubject trustedBuilder floorEpoch floorGen of
        Left _err -> check ref "positive: manifest seal builds" False
        Right sealed ->
          case (mkReplicaMirror mirrorA bundle sealed, suitePolicy) of
            (Right mirror, Right policy) ->
              case pullReplica policy [mirror] of
                Left err -> do
                  check ref "positive: manifest pull verifies" False
                  hPutStrLn stderr ("  " ++ err)
                Right (_report, got) -> do
                  let pairs = [(beLabel entry, beKey entry) | entry <- got]
                  case (manifestDigestOf pairs, manifestDigestOf (reverse pairs)) of
                    (Right first, Right second) -> do
                      checkEq ref "positive: pulled manifest ignores pair order" first second
                      checkEq ref "positive: pulled manifest seals 64 hex digits" 64 (length first)
                    _otherwise -> check ref "positive: pulled manifest seals" False
            _otherwise -> check ref "positive: manifest mirror serves" False

-- | Boundary: a single entry round-trips through pull with its
-- payload intact.
testPositiveSingleEntry :: Counter -> IO ()
testPositiveSingleEntry ref = case synEntryE2E "scc:only" of
  Left _err -> check ref "positive: single entry pulls" False
  Right entry -> do
    let bundle = renderBundle [entry]
    case sealFor bundle testSubject trustedBuilder floorEpoch floorGen of
      Left _err -> check ref "positive: single entry pulls" False
      Right sealed ->
        case (mkReplicaMirror mirrorA bundle sealed, suitePolicy) of
          (Right mirror, Right policy) ->
            case pullReplica policy [mirror] of
              Left err -> do
                check ref "positive: single entry pulls" False
                hPutStrLn stderr ("  " ++ err)
              Right (_report, got) -> case got of
                [one] -> do
                  checkEq ref "positive: single entry pulls" (beLabel entry) (beLabel one)
                  checkEq ref "positive: single entry keeps its payload"
                    (bePayload entry) (bePayload one)
                _otherwise -> check ref "positive: single entry pulls" False
          _otherwise -> check ref "positive: single entry serves" False

-- ------------------------------------------------------------ negative

-- | Pull helper: seal the bundle, serve one mirror, and pull.
-- See Note [PkgCasV2 Remote E2E Signed Pull] in 'PkgCasRemoteE2E'.
pullOne :: B.ByteString -> String -> String -> Word64 -> Word64
  -> Either String (PullReport, [BundleEntry])
pullOne bundle subject builder epoch gen = do
  sealed <- sealFor bundle subject builder epoch gen
  mirror <- mkReplicaMirror mirrorA bundle sealed
  policy <- suitePolicy
  pullReplica policy [mirror]

testNegativeSignatureTamper :: Counter -> IO ()
testNegativeSignatureTamper ref = do
  entries <- synEntriesE2E ref 6
  case entries of
    [] -> return ()
    _present : _rest -> do
      let bundle = renderBundle entries
      case sealFor bundle testSubject trustedBuilder floorEpoch floorGen of
        Left _err -> check ref "negative: intact seal builds" False
        Right sealed -> do
          check ref "negative: intact seal builds" True
          let tampered = spoilSig sealed
          case (mkReplicaMirror mirrorA bundle tampered, suitePolicy) of
            (Right mirror, Right policy) ->
              mustFail ref "negative: signature tamper refused"
                (pullReplica policy [mirror])
                ("signature" `isInfixOf`)
            _otherwise -> check ref "negative: signature tamper refused" False
          case (mkReplicaMirror mirrorA bundle (replaceFirst testSubject "pkgcas-bundle:e2e-tamp" sealed),
                suitePolicy) of
            (Right mirror, Right policy) ->
              mustFail ref "negative: canonical tamper refused"
                (pullReplica policy [mirror])
                ("signature" `isInfixOf`)
            _otherwise -> check ref "negative: canonical tamper refused" False

testNegativeUntrustedBuilder :: Counter -> IO ()
testNegativeUntrustedBuilder ref = do
  entries <- synEntriesE2E ref 4
  case entries of
    [] -> return ()
    _present : _rest -> do
      let bundle = renderBundle entries
      case sealFor bundle testSubject evilBuilder floorEpoch floorGen of
        Left _err -> check ref "negative: evil seal builds" False
        Right sealed ->
          case (mkReplicaMirror mirrorA bundle sealed, suitePolicy) of
            (Right mirror, Right policy) ->
              mustFail ref "negative: untrusted builder refused"
                (pullReplica policy [mirror])
                ("untrusted" `isInfixOf`)
            _otherwise -> check ref "negative: untrusted builder refused" False
      mustFail ref "negative: cross-builder sign-off refused"
        (do
          att <- buildSlsaAttestation testSubject (bundleDigestOf bundle)
            trustedBuilder testSource floorEpoch floorGen
          signAttestation evilBuilder att)
        ("differs" `isInfixOf`)

testNegativeDigestMismatch :: Counter -> IO ()
testNegativeDigestMismatch ref = do
  entries <- synEntriesE2E ref 6
  case entries of
    [] -> return ()
    first : rest -> case rest of
      [] -> check ref "negative: mismatch corpus has two entries" False
      second : _more -> do
        let bundleA = renderBundle [first]
            bundleB = renderBundle [second]
        case sealFor bundleA testSubject trustedBuilder floorEpoch floorGen of
          Left _err -> check ref "negative: mismatch seal builds" False
          Right sealedForA ->
            case (mkReplicaMirror mirrorA bundleB sealedForA, suitePolicy) of
              (Right mirror, Right policy) ->
                mustFail ref "negative: digest mismatch refused"
                  (pullReplica policy [mirror])
                  ("mismatch" `isInfixOf`)
              _otherwise -> check ref "negative: digest mismatch refused" False

testNegativeRollback :: Counter -> IO ()
testNegativeRollback ref = do
  entries <- synEntriesE2E ref 4
  case entries of
    [] -> return ()
    _present : _rest -> do
      let bundle = renderBundle entries
      mustFail ref "negative: rollback epoch refused"
        (pullOne bundle testSubject trustedBuilder 6 floorGen)
        ("rollback" `isInfixOf`)
      mustFail ref "negative: rollback generation refused"
        (pullOne bundle testSubject trustedBuilder floorEpoch 2)
        ("rollback" `isInfixOf`)
      mustFail ref "negative: double rollback refused"
        (pullOne bundle testSubject trustedBuilder 1 1)
        ("rollback" `isInfixOf`)

testNegativeCorruptArchive :: Counter -> IO ()
testNegativeCorruptArchive ref = do
  entries <- synEntriesE2E ref 6
  case entries of
    [] -> return ()
    first : rest -> case rest of
      [] -> check ref "negative: corrupt corpus has two entries" False
      second : _more -> do
        let bundle = renderBundle entries
            text = BSC.unpack bundle
        case sealFor bundle testSubject trustedBuilder floorEpoch floorGen of
          Left _err -> check ref "negative: corrupt seal builds" False
          Right sealed -> do
            check ref "negative: corrupt seal builds" True
            let truncated = B.take 40 bundle
            case (mkReplicaMirror mirrorA truncated sealed, suitePolicy) of
              (Right mirror, Right policy) ->
                mustFail ref "negative: truncated archive refused"
                  (pullReplica policy [mirror])
                  ("truncat" `isInfixOf`)
              _otherwise -> check ref "negative: truncated archive refused" False
            let unsorted =
                  BSC.pack "pkgcas-bundle:v1\ncount:2\n"
                    `B.append` renderEntryFrame first
                    `B.append` renderEntryFrame second
            case sealFor unsorted testSubject trustedBuilder floorEpoch floorGen of
              Left _err -> check ref "negative: unsorted seal builds" False
              Right sealedUnsorted ->
                case (mkReplicaMirror mirrorA unsorted sealedUnsorted, suitePolicy) of
                  (Right mirror, Right policy) ->
                    mustFail ref "negative: unsorted archive refused"
                      (pullReplica policy [mirror])
                      ("canonical order" `isInfixOf`)
                  _otherwise -> check ref "negative: unsorted archive refused" False
            let trailing = bundle `B.append` BSC.pack "EXTRA"
            case (mkReplicaMirror mirrorA trailing sealed, suitePolicy) of
              (Right mirror, Right policy) ->
                mustFail ref "negative: trailing bytes refused"
                  (pullReplica policy [mirror])
                  ("trailing" `isInfixOf`)
              _otherwise -> check ref "negative: trailing bytes refused" False
            case (mkReplicaMirror mirrorA
                    (BSC.pack (replaceFirst "mode:0" "mode:7" text)) sealed,
                  suitePolicy) of
              (Right mirror, Right policy) ->
                mustFail ref "negative: non-zero mode metadata refused"
                  (pullReplica policy [mirror])
                  ("mode" `isInfixOf`)
              _otherwise -> check ref "negative: non-zero mode metadata refused" False

testNegativeAttestationShape :: Counter -> IO ()
testNegativeAttestationShape ref = do
  entries <- synEntriesE2E ref 4
  case entries of
    [] -> return ()
    _present : _rest -> do
      let bundle = renderBundle entries
      case sealFor bundle testSubject trustedBuilder floorEpoch floorGen of
        Left _err -> check ref "negative: shape seal builds" False
        Right sealed -> do
          check ref "negative: shape seal builds" True
          let noSig = case break (== '\n') sealed of
                (canonical, _rest) -> canonical ++ "\n"
          case suitePolicy of
            Left _err -> check ref "negative: suite policy seals" False
            Right policy -> do
              mustFail ref "negative: missing signature refused"
                (verifySealed policy noSig)
                ("signature" `isInfixOf`)
              mustFail ref "negative: trailing garbage refused"
                (verifySealed policy (sealed ++ "EXTRA"))
                ("trailing" `isInfixOf`)
              mustFail ref "negative: whitespace attestation refused"
                (verifySealed policy (replaceFirst "\"epoch\":" "\"epoch\": " sealed))
                ("whitespace" `isInfixOf`)
              let segs = splitComma (takeWhile (/= '\n') sealed)
              case segs of
                (first : second : third : rest) -> do
                  let reordered = joinComma (first : third : second : rest)
                        ++ dropWhile (/= '\n') sealed
                  mustFail ref "negative: reordered keys refused"
                    (verifySealed policy reordered)
                    ("ascending" `isInfixOf`)
                _missing -> check ref "negative: reordered keys refused" False
  where
    splitComma body = case break (== ',') body of
      (first, remaining) -> case remaining of
        [] -> [first]
        (_comma : after) -> first : splitComma after
    joinComma pieces = case pieces of
      [] -> []
      [only] -> only
      (first : rest) -> first ++ "," ++ joinComma rest

testNegativeAttestationFields :: Counter -> IO ()
testNegativeAttestationFields ref = do
  entries <- synEntriesE2E ref 4
  case entries of
    [] -> return ()
    _present : _rest -> do
      let bundle = renderBundle entries
          digest = bundleDigestOf bundle
      mustFail ref "negative: empty builder refused"
        (buildSlsaAttestation testSubject digest "" testSource floorEpoch floorGen)
        ("empty" `isInfixOf`)
      mustFail ref "negative: bad-hex digest refused"
        (buildSlsaAttestation testSubject ('Z' : drop 1 digest)
          trustedBuilder testSource floorEpoch floorGen)
        ("lowercase" `isInfixOf`)
      mustFail ref "negative: absolute-path subject refused"
        (buildSlsaAttestation "/tmp/evil" digest trustedBuilder testSource floorEpoch floorGen)
        ("unsafe" `isInfixOf`)
      mustFail ref "negative: dotdot builder refused"
        (buildSlsaAttestation testSubject digest "scc:a..b" testSource floorEpoch floorGen)
        (".." `isInfixOf`)
      case sealFor bundle testSubject trustedBuilder floorEpoch floorGen of
        Left _err -> check ref "negative: forged SLSA predicate refused" False
        Right sealed ->
          let forged = replaceFirst
                "https://slsa.dev/provenance/v1" "https://slsa.dev/forged/v9" sealed
          in case suitePolicy of
            Left _err -> check ref "negative: forged SLSA predicate refused" False
            Right policy ->
              mustFail ref "negative: forged SLSA predicate refused"
                (verifySealed policy forged)
                ("SLSA" `isInfixOf`)

testNegativeMirrorList :: Counter -> IO ()
testNegativeMirrorList ref = do
  entries <- synEntriesE2E ref 4
  case entries of
    [] -> return ()
    _present : _rest -> do
      let bundle = renderBundle entries
      case suitePolicy of
        Left _err -> check ref "negative: suite policy seals" False
        Right policy -> do
          mustFail ref "negative: empty mirror list refused"
            (pullReplica policy [])
            ("no replica mirrors" `isInfixOf`)
          case sealFor bundle testSubject trustedBuilder floorEpoch floorGen of
            Left _err -> check ref "negative: mirror seal builds" False
            Right sealed -> do
              let poisoned = spoilSig sealed
              case (mkReplicaMirror mirrorA bundle poisoned,
                    mkReplicaMirror mirrorB bundle poisoned) of
                (Right badA, Right badB) ->
                  mustFail ref "negative: all mirrors poisoned refused"
                    (pullReplica policy [badA, badB])
                    ("quarantined" `isInfixOf`)
                _otherwise -> check ref "negative: all mirrors poisoned refused" False
              case (mkReplicaMirror mirrorA bundle sealed,
                    mkReplicaMirror mirrorA bundle sealed) of
                (Right first, Right second) ->
                  mustFail ref "negative: duplicate mirror names refused"
                    (pullReplica policy [first, second])
                    ("duplicate" `isInfixOf`)
                _otherwise -> check ref "negative: duplicate mirror names refused" False

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  testRegressionUnsignedHazard ref
  testRegressionRollbackBlindness ref
  testRegressionSealDeterminism ref
  testPositiveSinglePull ref
  testPositiveFallback ref
  testPositiveFirstWins ref
  testPositiveEmptyBundle ref
  testPositiveEpochAdvance ref
  testPositiveManifestBinding ref
  testPositiveSingleEntry ref
  testNegativeSignatureTamper ref
  testNegativeUntrustedBuilder ref
  testNegativeDigestMismatch ref
  testNegativeRollback ref
  testNegativeCorruptArchive ref
  testNegativeAttestationShape ref
  testNegativeAttestationFields ref
  testNegativeMirrorList ref
  (passed, failed) <- readIORef ref
  let total = passed + failed
  putStrLn ("passed " ++ show passed ++ "/" ++ show total ++ " checks")
  case failed of
    0 -> exitSuccess
    _otherwise -> exitFailure
