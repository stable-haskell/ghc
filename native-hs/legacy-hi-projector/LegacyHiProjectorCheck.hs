-- SPDX-License-Identifier: Apache-2.0
-- | Verification suite for the @-dynamic-too@ \/ @WayDyn@ abolition shim
-- and the on-demand legacy @.hi@ projector.
--
-- Covers 'WayErasure' (WayDyn erasure, profile tags, way compatibility,
-- @-dynamic-too@ acceptance), 'WayDynShim' (@.dyn_o -> .o@ \/
-- @.dyn_hi -> .hi@ symlink semantics, @1x@-codegen evidence, second-pass
-- refusal) and 'LegacyHiProjector' (byte-identical determinism, canonical
-- ordering, mutation sensitivity, round-trip, fail-closed decoding, zero
-- codegen side effects).
--
-- Build:
--
-- @
-- ghc --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
--   -package base -package bytestring -package directory -package filepath \
--   -package unix \
--   -inative-hs/legacy-hi-projector -inative-hs/artifact-abi \
--   -main-is Main native-hs/legacy-hi-projector/LegacyHiProjectorCheck.hs \
--   -outputdir .build/native-cli/legacy-hi-projector-obj \
--   -o .build/native-cli/bin/legacy-hi-projector-check
-- @
module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, when)
import qualified Data.ByteString as B
import Data.Word (Word8)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified LegacyHiProjector as Proj
import System.Directory
  ( createDirectoryIfMissing
  , getSymbolicLinkTarget
  , getTemporaryDirectory
  , listDirectory
  , pathIsSymbolicLink
  , removeDirectoryRecursive
  )
import System.Exit (exitFailure)
import System.FilePath (takeExtension, (</>))
import qualified System.Posix.Files as Posix
import System.IO (hPutStrLn, stderr)
import qualified WayDynShim as Shim
import qualified WayErasure as Way

-- ------------------------------------------------------------ framework

-- | Mutable assertion counters: @(passed, failed)@.
type Counter = IORef (Int, Int)

-- | Record one assertion, printing failures loudly.
check :: Counter -> String -> Bool -> IO ()
check counter label passed = do
  modifyIORef' counter (\(good, bad) -> if passed then (good + 1, bad) else (good, bad + 1))
  unless passed (hPutStrLn stderr ("FAIL: " ++ label))

-- | Assert two values are equal, showing both on failure.
checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq counter label expected actual =
  check counter (label ++ " (expected " ++ show expected ++ ", got " ++ show actual ++ ")") (expected == actual)

-- | Assert a decode refuses loudly.
checkRefused :: Counter -> String -> Either String a -> IO ()
checkRefused counter label result = case result of
  Left _ -> check counter label True
  Right _ -> check counter (label ++ " (unexpectedly accepted)") False

-- ------------------------------------------------------------ sample records

-- | Three canonical records plus one non-ASCII record exercising the
-- UTF-8 codec (2-byte @\xE9@ and 4-byte @\x1F600@ fields).
sampleRecords :: [Proj.IfaceRecord]
sampleRecords =
  [ Proj.IfaceRecord
      { Proj.irModule = "GHC.Base"
      , Proj.irOccName = "map"
      , Proj.irNameSpace = "v"
      , Proj.irTypeRepr = "(a -> b) -> [a] -> [b]"
      , Proj.irRoles = []
      , Proj.irStrictness = "top"
      , Proj.irDemand = "C(S)"
      , Proj.irFixity = Proj.NoFixity
      , Proj.irHSig = B.pack [1 .. 32]
      , Proj.irHSem = B.pack [33 .. 64]
      }
  , Proj.IfaceRecord
      { Proj.irModule = "GHC.Types"
      , Proj.irOccName = "List"
      , Proj.irNameSpace = "tc"
      , Proj.irTypeRepr = "TYPE LiftedRep"
      , Proj.irRoles = [Proj.RoleRepresentational]
      , Proj.irStrictness = ""
      , Proj.irDemand = ""
      , Proj.irFixity = Proj.NoFixity
      , Proj.irHSig = B.pack [65 .. 96]
      , Proj.irHSem = B.pack [97 .. 128]
      }
  , Proj.IfaceRecord
      { Proj.irModule = "GHC.Base"
      , Proj.irOccName = "++"
      , Proj.irNameSpace = "v"
      , Proj.irTypeRepr = "[a] -> [a] -> [a]"
      , Proj.irRoles = []
      , Proj.irStrictness = "STRICT3"
      , Proj.irDemand = "DEM3"
      , Proj.irFixity = Proj.FixitySpec Proj.AssocRight 5
      , Proj.irHSig = B.pack (map (fromIntegral :: Int -> Word8) [129 .. 160])
      , Proj.irHSem = B.pack (map (fromIntegral :: Int -> Word8) [161 .. 192])
      }
  , Proj.IfaceRecord
      { Proj.irModule = "Caf\xE9"
      , Proj.irOccName = "op\x1F600"
      , Proj.irNameSpace = "v"
      , Proj.irTypeRepr = "Int -> Int"
      , Proj.irRoles = [Proj.RoleNominal, Proj.RolePhantom]
      , Proj.irStrictness = "str"
      , Proj.irDemand = "dem"
      , Proj.irFixity = Proj.FixitySpec Proj.AssocLeft 9
      , Proj.irHSig = B.pack (map (fromIntegral :: Int -> Word8) [193 .. 224])
      , Proj.irHSem = B.pack (map (fromIntegral :: Int -> Word8) [225 .. 256])
      }
  ]

-- ------------------------------------------------------------ section: projector

-- | Find the first offset of a needle, if present.
findSub :: B.ByteString -> B.ByteString -> Maybe Int
findSub needle hay = go 0
  where
    width = B.length needle
    go :: Int -> Maybe Int
    go i
      | i + width > B.length hay = Nothing
      | B.take width (B.drop i hay) == needle = Just i
      | otherwise = go (i + 1)

-- | Overwrite one byte (index must be in range).
patchByte :: Int -> Word8 -> B.ByteString -> B.ByteString
patchByte index value bytes =
  B.take index bytes `B.append` B.singleton value `B.append` B.drop (index + 1) bytes

-- | Determinism, canonical ordering, mutation sensitivity, round-trip and
-- fail-closed decoding of the legacy @.hi@ projection.
sectionProjector :: Counter -> IO ()
sectionProjector counter = do
  let first = Proj.projectLegacyHi sampleRecords
      second = Proj.projectLegacyHi sampleRecords
      third = Proj.projectLegacyHi sampleRecords
  -- Byte-identical determinism across repeated runs.
  checkEq counter "project-deterministic-1-2" first second
  checkEq counter "project-deterministic-1-3" first third
  check counter "project-nonempty" (not (B.null first))
  -- Canonical ordering: input permutation never changes the bytes.
  checkEq counter "project-order-reverse" first (Proj.projectLegacyHi (reverse sampleRecords))
  checkEq counter "project-order-rotate" first (Proj.projectLegacyHi (drop 2 sampleRecords ++ take 2 sampleRecords))
  -- Every field is load-bearing: mutating exactly one field changes bytes.
  let base = case sampleRecords of
        (firstRecord : _) -> firstRecord
        [] -> error "sectionProjector: sampleRecords is empty"
      mutate label update =
        check
          counter
          ("project-mutation:" ++ label)
          (Proj.projectLegacyHi [update base] /= Proj.projectLegacyHi [base])
  mutate "module" (\r -> r { Proj.irModule = "Other" })
  mutate "occ" (\r -> r { Proj.irOccName = "foldr" })
  mutate "namespace" (\r -> r { Proj.irNameSpace = "tc" })
  mutate "type" (\r -> r { Proj.irTypeRepr = "[a] -> Int" })
  mutate "roles" (\r -> r { Proj.irRoles = [Proj.RolePhantom] })
  mutate "strictness" (\r -> r { Proj.irStrictness = "bot" })
  mutate "demand" (\r -> r { Proj.irDemand = "A" })
  mutate "fixity" (\r -> r { Proj.irFixity = Proj.FixitySpec Proj.AssocLeft 9 })
  mutate "hsig" (\r -> r { Proj.irHSig = B.pack [0 .. 31] })
  mutate "hsem" (\r -> r { Proj.irHSem = B.pack [0 .. 31] })
  -- Empty input projects to a valid header-only blob.
  let empty = Proj.projectLegacyHi []
  case Proj.decodeLegacyHi empty of
    Left err -> check counter ("project-empty-decodes " ++ err) False
    Right blob -> do
      checkEq counter "project-empty-count" 0 (length (Proj.blobRecords blob))
      checkEq counter "project-empty-version" 1 (Proj.blobVersion blob)
  -- Round-trip: decode recovers the canonically sorted records.
  case Proj.decodeLegacyHi first of
    Left err -> check counter ("project-roundtrip " ++ err) False
    Right blob -> do
      checkEq counter "project-roundtrip-version" 1 (Proj.blobVersion blob)
      checkEq counter "project-roundtrip-records" (sortRecords sampleRecords) (Proj.blobRecords blob)
  -- Fail-closed decoding: every corruption class refuses.
  checkRefused counter "project-refuses-bad-magic" (Proj.decodeLegacyHi (B.pack [0, 1, 2, 3]))
  checkRefused counter "project-refuses-empty" (Proj.decodeLegacyHi B.empty)
  checkRefused counter "project-refuses-truncated-1" (Proj.decodeLegacyHi (B.take (B.length first - 1) first))
  checkRefused counter "project-refuses-truncated-half" (Proj.decodeLegacyHi (B.take (B.length first `div` 2) first))
  checkRefused counter "project-refuses-trailing" (Proj.decodeLegacyHi (first `B.append` B.pack [0]))
  checkRefused
    counter
    "project-refuses-tampered-payload"
    (Proj.decodeLegacyHi (patchByte (B.length Proj.legacyHiMagic + 3) 0xFF first))
  checkRefused
    counter
    "project-refuses-tampered-checksum"
    (Proj.decodeLegacyHi (patchByte (B.length first - 1) 0xFF first))
  -- Truncated record count claims more records than the bytes carry.
  let countOff = B.length Proj.legacyHiMagic + 2
      hugeCount = patchByte (countOff + 3) 0x7F (patchByte countOff 0xFF first)
  checkRefused counter "project-refuses-huge-count" (Proj.decodeLegacyHi hugeCount)
  -- Unknown role tag: patch the Representational byte of the List record.
  -- Parsing fails before the checksum check, isolating the role branch.
  case findSub (B.pack [1, 0, 0, 0, 0x52]) first of
    Nothing -> check counter "project-role-needle-found" False
    Just roleOff ->
      checkRefused
        counter
        "project-refuses-unknown-role"
        (Proj.decodeLegacyHi (patchByte (roleOff + 4) 0x58 first))
  -- Unknown fixity associativity: anchor on the unique STRICT3 marker.
  case findSub (B.pack [0x53, 0x54, 0x52, 0x49, 0x43, 0x54, 0x33]) first of
    Nothing -> check counter "project-fixity-needle-found" False
    Just strictOff -> do
      let assocOff = strictOff + 4 + 7 + 4 + 4
      checkRefused
        counter
        "project-refuses-unknown-fixity"
        (Proj.decodeLegacyHi (patchByte assocOff 0x58 first))
  where
    sortRecords :: [Proj.IfaceRecord] -> [Proj.IfaceRecord]
    sortRecords = foldr insertSorted []
    insertSorted record [] = [record]
    insertSorted record (x : xs)
      | record <= x = record : x : xs
      | otherwise = x : insertSorted record xs

-- ------------------------------------------------------------ section: shim

-- | Symlink shim semantics over a real temporary output directory.
sectionShim :: Counter -> FilePath -> IO ()
sectionShim counter workDir = do
  let outDir = workDir </> "shim-out"
  createDirectoryIfMissing True outDir
  B.writeFile (outDir </> "Foo.o") (B.pack [1, 2, 3, 4])
  B.writeFile (outDir </> "Foo.hi") (B.pack [5, 6, 7])
  let plan = Shim.planDynTooShim outDir "Foo"
  -- The plan names exactly the two legacy compatibility links.
  checkEq counter "shim-plan-count" 2 (length plan)
  case plan of
    [dynO, dynHi] -> do
      checkEq counter "shim-plan-dyno" (outDir </> "Foo.dyn_o") (Shim.shimLink dynO)
      checkEq counter "shim-plan-dynhi" (outDir </> "Foo.dyn_hi") (Shim.shimLink dynHi)
    _ -> check counter "shim-plan-shape" False
  -- Before shimming, only the two single-pass outputs are materialized.
  before <- Shim.countMaterializedArtifacts plan
  checkEq counter "shim-materialized-before" 2 before
  -- Applying the shim succeeds and verifies.
  applied <- Shim.applyDynTooShim plan
  case applied of
    Left err -> check counter ("shim-apply-ok " ++ err) False
    Right () -> check counter "shim-apply-ok" True
  verified <- Shim.verifyDynTooShim plan
  case verified of
    Left err -> check counter ("shim-verify-ok " ++ err) False
    Right () -> check counter "shim-verify-ok" True
  -- Still exactly two materialized artifacts: 1x codegen evidence.
  after <- Shim.countMaterializedArtifacts plan
  checkEq counter "shim-materialized-after" 2 after
  -- The legacy paths resolve to the single-pass bytes through symlinks.
  forM_ plan $ \entry -> do
    isLink <- pathIsSymbolicLink (Shim.shimLink entry)
    check counter ("shim-is-link:" ++ Shim.shimLink entry) isLink
    target <- getSymbolicLinkTarget (Shim.shimLink entry)
    checkEq counter ("shim-target:" ++ Shim.shimLink entry) (takeFileNameOf (Shim.shimSource entry)) target
    srcBytes <- B.readFile (Shim.shimSource entry)
    linkBytes <- B.readFile (Shim.shimLink entry)
    checkEq counter ("shim-bytes:" ++ Shim.shimLink entry) srcBytes linkBytes
  -- Re-applying is idempotent, never a second pass.
  reapplied <- Shim.applyDynTooShim plan
  case reapplied of
    Left err -> check counter ("shim-idempotent " ++ err) False
    Right () -> check counter "shim-idempotent" True
  -- A regular .dyn_o file proves a forbidden second pass: refuse it.
  B.writeFile (outDir </> "Bar.o") (B.pack [9])
  B.writeFile (outDir </> "Bar.hi") (B.pack [8])
  B.writeFile (outDir </> "Bar.dyn_o") (B.pack [7, 7, 7])
  let barPlan = Shim.planDynTooShim outDir "Bar"
  barApplied <- Shim.applyDynTooShim barPlan
  case barApplied of
    Left _ -> check counter "shim-refuses-second-pass" True
    Right () -> check counter "shim-refuses-second-pass (overwrote a regular .dyn_o)" False
  barVerified <- Shim.verifyDynTooShim barPlan
  case barVerified of
    Left _ -> check counter "shim-verify-refuses-regular" True
    Right () -> check counter "shim-verify-refuses-regular (accepted a regular .dyn_o)" False
  barCount <- Shim.countMaterializedArtifacts barPlan
  check counter "shim-count-exposes-second-pass" (barCount > 2)
  -- Missing codegen output refuses instead of linking nowhere.
  missingApplied <- Shim.applyDynTooShim (Shim.planDynTooShim outDir "Baz")
  case missingApplied of
    Left _ -> check counter "shim-refuses-missing-source" True
    Right () -> check counter "shim-refuses-missing-source (linked a missing .o)" False
  -- A link hijacked to another target refuses on apply.
  B.writeFile (outDir </> "Qux.o") (B.pack [1])
  B.writeFile (outDir </> "Qux.hi") (B.pack [2])
  B.writeFile (outDir </> "elsewhere.o") (B.pack [3])
  _ <- try (Posix.createSymbolicLink "elsewhere.o" (outDir </> "Qux.dyn_o")) :: IO (Either SomeException ())
  hijacked <- Shim.applyDynTooShim (Shim.planDynTooShim outDir "Qux")
  case hijacked of
    Left _ -> check counter "shim-refuses-hijacked-link" True
    Right () -> check counter "shim-refuses-hijacked-link (accepted a foreign target)" False
  where
    takeFileNameOf :: FilePath -> FilePath
    takeFileNameOf path = reverse (takeWhile (/= '/') (reverse path))

-- ------------------------------------------------------------ section: no codegen

-- | Projection performs zero codegen passes: running the pure projector
-- inside a scratch directory creates no artifact files.
sectionNoCodegen :: Counter -> FilePath -> IO ()
sectionNoCodegen counter workDir = do
  let scratch = workDir </> "no-codegen"
  createDirectoryIfMissing True scratch
  before <- listDirectory scratch
  let bytes = Proj.projectLegacyHi sampleRecords
  case Proj.decodeLegacyHi bytes of
    Left err -> check counter ("no-codegen-roundtrip " ++ err) False
    Right blob -> checkEq counter "no-codegen-record-count" (length sampleRecords) (length (Proj.blobRecords blob))
  after <- listDirectory scratch
  checkEq counter "no-codegen-no-artifacts-created" before after
  let rhythms = [file | file <- after, takeExtension file `elem` [".o", ".dyn_o", ".hi", ".dyn_hi"]]
  checkEq counter "no-codegen-no-object-files" ([] :: [FilePath]) rhythms

-- ------------------------------------------------------------ section: WayDyn

-- | WayDyn erasure at the projector boundary: legacy ways collapse to one
-- unified PIC way, profile tags stay vanilla, and way compatibility can
-- no longer fail, so legacy @-dynamic-too@ invocations neither crash nor
-- trigger a second pass.
sectionWayDyn :: Counter -> IO ()
sectionWayDyn counter = do
  checkEq counter "waydyn-erased" Way.UnifiedPicWay (Way.eraseWay Way.WayDyn)
  let ways =
        [ Way.WayVanilla
        , Way.WayDyn
        , Way.WayProf
        , Way.WayThreaded
        , Way.WayUnknown "debug"
        ]
  forM_ ways $ \way ->
    checkEq counter ("waydyn-erasure:" ++ show way) Way.UnifiedPicWay (Way.eraseWay way)
  forM_ ways $ \way ->
    checkEq counter ("waydyn-tag:" ++ show way) "" (Way.profileBuildTag way)
  checkEq counter "waydyn-ways" ["cas"] Way.compilerWays
  forM_ ways $ \first ->
    forM_ ways $ \second ->
      case Way.checkWayCompatible first second of
        Right () -> check counter ("waydyn-compatible:" ++ show first ++ ":" ++ show second) True
        Left err -> check counter ("waydyn-compatible " ++ err) False
  checkEq
    counter
    "waydyn-dyntoo-noop"
    (["-O2", "Foo.hs"], True)
    (Way.acceptDynamicToo ["-O2", "-dynamic-too", "Foo.hs"])

-- ------------------------------------------------------------ main

-- | Run every section in an isolated scratch directory; fail on any red
-- assertion or a suspiciously small suite.
main :: IO ()
main = do
  counter <- newIORef (0, 0)
  tmp <- getTemporaryDirectory
  let workDir = tmp </> "legacy-hi-projector-check"
  _ <- try (removeDirectoryRecursive workDir) :: IO (Either SomeException ())
  createDirectoryIfMissing True workDir
  sectionProjector counter
  sectionShim counter workDir
  sectionNoCodegen counter workDir
  sectionWayDyn counter
  _ <- try (removeDirectoryRecursive workDir) :: IO (Either SomeException ())
  (good, bad) <- readIORef counter
  let total = good + bad
  putStrLn ("assertions: " ++ show total ++ " passed: " ++ show good ++ " failed: " ++ show bad)
  when (total < 40) $ do
    hPutStrLn stderr ("too few assertions: " ++ show total)
    check counter "at-least-40-assertions" False
  (goodFinal, badFinal) <- readIORef counter
  putStrLn ("final: " ++ show (goodFinal + badFinal) ++ " passed: " ++ show goodFinal ++ " failed: " ++ show badFinal)
  when (badFinal > 0) exitFailure
