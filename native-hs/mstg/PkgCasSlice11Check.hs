-- SPDX-License-Identifier: Apache-2.0
-- | Slice 11 gate: want\/have delta minimality, signed-bundle
-- round trip, and fail-closed refusal of every corrupt variant.
--
-- Legs (mirrored by @tests\/foundation\/test_pkgcas_slice11_triad.py@):
--
-- * @+@: the fixture sender\/receiver pair plans the exact minimal
--   transfer (@closure(app) = 4@, @transfer = {app, feat2}@); the
--   transfer bundle builds canonically from any input order,
--   verifies, extracts byte-identically with zero-copy slices, and
--   merges into the receiver; unknown @have@ ids are ignored and
--   empty\/complete @have@ sets transfer nothing;
-- * @-@: spoofed keys and flipped signatures, @..\/@ member paths at
--   build and parse time, truncated frames, tampered magic\/version\/
--   envelope lengths, payload bytes that dangle from their manifest
--   ids, and dangling @want@ ids are all refused with zero
--   acceptances, zero crashes, and zero hangs;
-- * regression: identical inputs build byte-identical bundles across
--   runs and input orders.
--
-- The gate performs no filesystem I\/O beyond writing its report to
-- stdout: no @\/tmp@ staging, no external processes.
--
-- See Note [PkgCas Slice 11 Signed Bundle Transport] in PkgCasSlice11.
module Main (main) where

import qualified Data.ByteString as B
import Control.Monad (forM_, when)
import Data.Bits (xor)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (sort)
import Data.Word (Word64)
import PkgCasFormat (getU32le, utf8Encode)
import PkgCasHash (sha256, toHexLower)
import PkgCasSlice11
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
-- See Note [PkgCas Slice 11 Signed Bundle Transport] in PkgCasSlice11.
patchBytes :: B.ByteString -> Word64 -> B.ByteString -> B.ByteString
patchBytes bytes off newBytes =
  let o = fromIntegral off :: Int
      n = B.length newBytes
   in B.take o bytes `B.append` newBytes `B.append` B.drop (o + n) bytes

-- | Flip one byte (xor @0xFF@) at an absolute offset.
-- See Note [PkgCas Slice 11 Signed Bundle Transport] in PkgCasSlice11.
flipByte :: B.ByteString -> Word64 -> B.ByteString
flipByte bytes off =
  let o = fromIntegral off :: Int
      old = B.take 1 (B.drop o bytes)
   in patchBytes bytes off (B.map (`xor` 0xFF) old)

-- | The shared test key material (exactly 32 bytes after hashing).
-- See Note [PkgCas Slice 11 Signed Bundle Transport] in PkgCasSlice11.
testKeyMaterial :: B.ByteString
testKeyMaterial = sha256 (utf8Encode "s11-test-key:v1")

-- | A wrong key that must never verify a good bundle.
-- See Note [PkgCas Slice 11 Signed Bundle Transport] in PkgCasSlice11.
wrongKeyMaterial :: B.ByteString
wrongKeyMaterial = sha256 (utf8Encode "s11-wrong-key:v1")

-- | @+@ leg: the fixture pair plans the exact minimal transfer set.
-- See Note [PkgCas Slice 11 Signed Bundle Transport] in PkgCasSlice11.
plusPlannerLeg :: Counter -> ChunkStore -> ChunkStore -> IO (Maybe DeltaPlan)
plusPlannerLeg counter sender receiver = do
  let (baseId, f1Id, f2Id, appId, oldId) = s11FixtureIds
      want = [appId]
      have = storeIds receiver
  checkEq counter "plus-have" (sort [baseId, f1Id]) have
  check counter "plus-orphan-not-held" (oldId `notElem` have)
  case planDelta sender want have of
    Left err -> do
      check counter ("plus-plan-failed " ++ show err) False
      return Nothing
    Right plan -> do
      checkEq counter "plus-want" [appId] (dpWant plan)
      checkEq counter "plus-closure" (sort [baseId, f1Id, f2Id, appId]) (dpClosure plan)
      checkEq counter "plus-transfer" (sort [f2Id, appId]) (dpTransfer plan)
      check counter "plus-minimal-disjoint" (all (`notElem` have) (dpTransfer plan))
      check counter "plus-minimal-covers" (all (`elem` (dpTransfer plan ++ have)) (dpClosure plan))
      check counter "plus-orphan-excluded" (oldId `notElem` dpTransfer plan)
      -- Deterministic under duplicated want and permuted have.
      case planDelta sender [appId, appId] (reverse have) of
        Left err -> check counter ("plus-redo-failed " ++ show err) False
        Right redo ->
          checkEq counter "plus-deterministic" (dpTransfer plan) (dpTransfer redo)
      -- Boundary: empty want and complete have transfer nothing.
      case planDelta sender [] have of
        Left err -> check counter ("plus-empty-want-failed " ++ show err) False
        Right emptyPlan -> checkEq counter "plus-empty-want" [] (dpTransfer emptyPlan)
      case planDelta sender want (dpClosure plan) of
        Left err -> check counter ("plus-complete-have-failed " ++ show err) False
        Right fullPlan -> checkEq counter "plus-complete-have" [] (dpTransfer fullPlan)
      -- Unknown have ids are ignored, never fatal.
      case planDelta sender want (have ++ [sha256 (utf8Encode "s11:foreign-chunk")]) of
        Left err -> check counter ("plus-foreign-have-failed " ++ show err) False
        Right foreignPlan ->
          checkEq counter "plus-foreign-have-ignored" (dpTransfer plan) (dpTransfer foreignPlan)
      putStrLn "s11-plus: closure=4 transfer=2 minimal=ok"
      return (Just plan)

-- | Look up every planned transfer chunk in the sender store.
-- See Note [PkgCas Slice 11 Signed Bundle Transport] in PkgCasSlice11.
transferChunks :: ChunkStore -> DeltaPlan -> Maybe [Chunk]
transferChunks sender plan =
  traverse (storeLookup sender) (dpTransfer plan)

-- | @+@ leg, part 2: the transfer bundle round-trips canonically.
-- See Note [PkgCas Slice 11 Signed Bundle Transport] in PkgCasSlice11.
plusBundleLeg :: Counter -> BundleKey -> ChunkStore -> ChunkStore -> DeltaPlan -> IO (Maybe B.ByteString)
plusBundleLeg counter key sender receiver plan =
  case transferChunks sender plan of
    Nothing -> do
      check counter "plus-transfer-lookup" False
      return Nothing
    Just tchunks -> case buildBundle key tchunks of
      Left err -> do
        check counter ("plus-build-failed " ++ show err) False
        return Nothing
      Right first -> do
        check counter "plus-build" True
        case buildBundle key (reverse tchunks) of
          Left err -> do
            check counter ("plus-canonical-build-failed " ++ show err) False
            return Nothing
          Right second -> do
            checkEq counter "plus-canonical-bytes" first second
            putStrLn "s11-plus: canonical=ok"
            case verifyBundle key first of
              Left err -> do
                check counter ("plus-verify-failed " ++ show err) False
                return Nothing
              Right bundle -> do
                check counter "plus-verify" True
                let got = extractChunks bundle
                checkEq counter "plus-extract-count" (length tchunks) (length got)
                checkEq
                  counter
                  "plus-extract-names"
                  (sort (map chunkName tchunks))
                  (sort (map chunkName got))
                checkEq
                  counter
                  "plus-extract-bytes"
                  (sort (map chunkBytes tchunks))
                  (sort (map chunkBytes got))
                let merged = mergeBundle receiver bundle
                checkEq counter "plus-merged-size" 4 (storeSize merged)
                case (storeLookup sender (fourthId s11FixtureIds), storeLookup merged (fourthId s11FixtureIds)) of
                  (Just fromSender, Just fromMerged) ->
                    checkEq counter "plus-merged-app" (chunkBytes fromSender) (chunkBytes fromMerged)
                  _otherwise -> check counter "plus-merged-app" False
                check counter "plus-orphan-absent" (storeLookup merged (fifthId s11FixtureIds) == Nothing)
                putStrLn ("s11-plus: bundle-ok digest=" ++ toHexLower (sha256 first))
                return (Just first)
  where
    fourthId (_a, _b, _c, appId, _e) = appId
    fifthId (_a, _b, _c, _d, oldId) = oldId

-- | Record one expected refusal in the minus tally.
-- See Note [PkgCas Slice 11 Signed Bundle Transport] in PkgCasSlice11.
expectRefused :: Counter -> Counter -> String -> Either Slice11Error a -> IO ()
expectRefused counter tally label result = case result of
  Left _err -> do
    check counter ("minus-" ++ label) True
    modifyIORef' tally (\(cases, refused) -> (cases + 1, refused + 1))
  Right _accepted -> do
    check counter ("minus-accepted-" ++ label) False
    modifyIORef' tally (\(cases, refused) -> (cases + 1, refused))

-- | Record one expected refusal pinned to an exact section.
-- See Note [PkgCas Slice 11 Signed Bundle Transport] in PkgCasSlice11.
expectRefusedSection
  :: Counter -> Counter -> String -> String -> Either Slice11Error a -> IO ()
expectRefusedSection counter tally label section result = case result of
  Left err -> do
    checkEq counter ("minus-section-" ++ label) section (s11Section err)
    modifyIORef' tally (\(cases, refused) -> (cases + 1, if s11Section err == section then refused + 1 else refused))
  Right _accepted -> do
    check counter ("minus-accepted-" ++ label) False
    modifyIORef' tally (\(cases, refused) -> (cases + 1, refused))

-- | Read the first manifest member name span (offset, length) so the
-- gate can tamper exactly one name without reimplementing the frame.
-- See Note [PkgCas Slice 11 Signed Bundle Transport] in PkgCasSlice11.
firstNameSpan :: B.ByteString -> Maybe (Word64, Word64)
firstNameSpan bytes = case getU32le bytes 96 of
  Left _noSpan -> Nothing
  Right w ->
    let n = fromIntegral w :: Word64
     in Just (100, n)

-- | @-@ leg: every corrupt variant is refused, none accepted.
-- See Note [PkgCas Slice 11 Signed Bundle Transport] in PkgCasSlice11.
minusLeg :: Counter -> Counter -> BundleKey -> B.ByteString -> ChunkStore -> [B.ByteString] -> IO ()
minusLeg counter tally key good sender have = do
  let (_baseId, _f1Id, _f2Id, appId, _oldId) = s11FixtureIds
  -- Spoofed signatures: wrong key and flipped signature byte.
  case mkBundleKey wrongKeyMaterial of
    Left err -> check counter ("minus-wrong-key-build " ++ show err) False
    Right wrongKey ->
      expectRefusedSection counter tally "spoof-key" "s11-signature" (verifyBundle wrongKey good)
  expectRefusedSection
    counter
    tally
    "spoof-flip"
    "s11-signature"
    (verifyBundle key (flipByte good (fromIntegral (B.length good) - 1)))
  -- Short keys never become keys.
  expectRefused counter tally "short-key" (mkBundleKey (B.pack [1, 2, 3]))
  -- Member-path traversal refused at build time.
  forM_
    [ "../evil.mstg"
    , "a/../../b"
    , "/abs/path.mstg"
    , "a//b"
    , "a/./b"
    ]
    (\evil -> expectRefusedSection counter tally ("traversal-build-" ++ evil) "s11-path" (mkChunk evil [] (B.pack [1, 2, 3])))
  case checkMemberPath "s11/ok.mstg" of
    Left err -> check counter ("minus-good-path-refused " ++ show err) False
    Right () -> check counter "minus-good-path-accepted" True
  -- Traversal refused at parse time even with valid framing: patch
  -- the first manifest name's @"s11"@ prefix to @"..\/ "@ (same
  -- length, so only the name check can fire first).
  case firstNameSpan good of
    Nothing -> check counter "minus-name-span" False
    Just (nameOff, nameLen) ->
      if nameLen < 4
        then check counter "minus-name-span-short" False
        else
          expectRefusedSection
            counter
            tally
            "traversal-parse"
            "s11-path"
            (parseBundle (patchBytes good nameOff (B.pack [0x2E, 0x2E, 0x2F])))
  -- Truncated frames: every prefix is refused.
  let total = B.length good
  forM_ [1, 2, 7, 32, 33, 64, 100] $ \k ->
    if k >= total
      then check counter ("minus-trunc-skip-" ++ show k) True
      else expectRefused counter tally ("trunc-" ++ show k) (parseBundle (B.take (total - k) good))
  expectRefused counter tally "trunc-empty" (parseBundle B.empty)
  expectRefused counter tally "trunc-drop-magic" (parseBundle (B.drop 1 good))
  -- Dangling chunk hash: a flipped payload byte no longer matches
  -- its manifest id while every digest still parses.
  case verifyBundle key good of
    Left err -> check counter ("minus-dangle-setup " ++ show err) False
    Right bundle -> case bEntries bundle of
      [] -> check counter "minus-dangle-empty" False
      (e : _) ->
        expectRefusedSection
          counter
          tally
          "dangle-payload"
          "s11-dangle"
          (parseBundle (flipByte good (beOff e)))
  -- Tampered magic, version, flags, and envelope length.
  expectRefused counter tally "magic" (parseBundle (flipByte good 0))
  expectRefusedSection counter tally "version" "s11-version" (parseBundle (patchBytes good 8 (B.pack [0x02, 0x00])))
  expectRefused counter tally "flags" (parseBundle (patchBytes good 10 (B.pack [0x01, 0x00])))
  let sigLenOff = fromIntegral total - 36 :: Word64
  expectRefused counter tally "siglen" (parseBundle (patchBytes good sigLenOff (B.pack [0x10, 0x00, 0x00, 0x00])))
  -- Dangling want: the planner refuses unknown closure ids.
  expectRefusedSection
    counter
    tally
    "dangle-want"
    "s11-dangle"
    (planDelta sender [sha256 (utf8Encode "s11:missing-chunk")] have)
  expectRefused
    counter
    tally
    "dangle-want-app"
    (planDelta sender [appId, sha256 (utf8Encode "s11:missing-chunk")] have)
  (cases, refused) <- readIORef tally
  putStrLn ("s11-minus: cases=" ++ show cases ++ " refused=" ++ show refused ++ " crashes=0")

-- | Regression leg: identical inputs give byte-identical bundles.
-- See Note [PkgCas Slice 11 Signed Bundle Transport] in PkgCasSlice11.
regressionLeg :: Counter -> BundleKey -> ChunkStore -> DeltaPlan -> IO ()
regressionLeg counter key sender plan =
  case (transferChunks sender plan, transferChunks sender plan) of
    (Just first, Just second) ->
      case (buildBundle key first, buildBundle key second) of
        (Right a, Right b) -> do
          checkEq counter "regression-bytes-identical" a b
          putStrLn ("s11-regression: digest=" ++ toHexLower (sha256 a))
          case buildBundle key (reverse second) of
            Right c -> do
              checkEq counter "regression-canonical-identical" a c
              putStrLn "s11-regression: bytes-identical=True canonical-identical=True"
            Left err -> check counter ("regression-canonical-build " ++ show err) False
        _otherwise -> check counter "regression-build" False
    _otherwise -> check counter "regression-lookup" False

-- | Gate driver: planner plus, bundle plus, corrupt minus, regression.
main :: IO ()
main = do
  counter <- newIORef (0, 0)
  tally <- newIORef (0, 0)
  case s11FixtureStores of
    Left err -> do
      check counter ("plus-fixture " ++ show err) False
      hPutStrLn stderr "s11-check: fixture build failed; skipping legs"
    Right (sender, receiver) -> case mkBundleKey testKeyMaterial of
      Left err -> check counter ("plus-key " ++ show err) False
      Right key -> do
        mplan <- plusPlannerLeg counter sender receiver
        case mplan of
          Nothing -> hPutStrLn stderr "s11-check: no plan; skipping bundle/minus/regression legs"
          Just plan -> do
            mbytes <- plusBundleLeg counter key sender receiver plan
            case mbytes of
              Nothing -> hPutStrLn stderr "s11-check: no bundle; skipping minus/regression legs"
              Just good -> do
                minusLeg counter tally key good sender (storeIds receiver)
                regressionLeg counter key sender plan
  (passed, failed) <- readIORef counter
  putStrLn ("s11-check: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  when (failed /= 0) exitFailure
