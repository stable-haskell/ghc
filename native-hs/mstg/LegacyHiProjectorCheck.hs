-- SPDX-License-Identifier: Apache-2.0
-- | Verification suite for the @-dynamic-too@ \/ @WayDyn@ abolition shim
-- and the on-demand legacy @.hi@ projector.
--
-- Covers 'WayErasure' (WayDyn erasure, profile tags, way compatibility,
-- @-dynamic-too@ acceptance), 'WayDynShim' (@.dyn_o -> .o@ \/
-- @.dyn_hi -> .hi@ symlink semantics, @1x@-codegen evidence, second-pass
-- refusal, split @-odir@\/@-hidir@ layouts, custom suffixes) and
-- 'LegacyHiProjector' (byte-identical determinism, canonical ordering,
-- mutation sensitivity, round-trip, fail-closed decoding, strict UTF-8,
-- fixity bounds, zero codegen side effects), plus the corrupt-input
-- fuzzer (500+ deterministic cases, zero exceptions) and real GHC 9.14
-- @.hi@ emission verified by the pinned @ghc --show-iface@
-- ('RealGhcHi').
--
-- Build:
--
-- @
-- ghc --make -O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns \\
--   -Wincomplete-record-updates -Widentities -Wredundant-constraints \\
--   -Wmissing-export-lists -threaded -rtsopts -hide-all-packages \\
--   -package base -package bytestring -package containers -package directory \\
--   -package filepath -package process -package unix \\
--   -package ghc -package ghc-boot \\
--   -inative-hs/mstg \\
--   -main-is Main native-hs/mstg/LegacyHiProjectorCheck.hs \\
--   -outputdir .build/native-cli/legacy-hi-projector-obj \\
--   -o .build/native-cli/bin/legacy-hi-projector-check
-- @
--
-- Run with @PINNED_GHC@ pointing at the pinned GHC 9.14 @ghc@ binary
-- (used for @--print-libdir@ and @--show-iface@ verification).
module Main (main) where

import Control.Exception (IOException, SomeException, evaluate, try)
import Control.Monad (forM_, unless, when)
import Data.Bits (shiftL, xor)
import qualified Data.ByteString as B
import Data.Char (ord)
import Data.List (isInfixOf, isPrefixOf, sort)
import Data.Word (Word8)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified LegacyHiProjector as Proj
import qualified RealGhcHi as Real
import System.Directory
  ( createDirectoryIfMissing
  , findExecutable
  , getSymbolicLinkTarget
  , getTemporaryDirectory
  , listDirectory
  , pathIsSymbolicLink
  , removeDirectoryRecursive
  )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (ExitFailure, ExitSuccess), exitFailure)
import System.FilePath (isAbsolute, takeExtension, takeFileName, (</>))
import qualified System.Posix.Files as Posix
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)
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

-- | Assert a GHC projection fails with exactly the expected error.
-- ('ModIface' has neither 'Eq' nor 'Show', so success is reported
-- without rendering the projected value.)
checkProjectFails :: Counter -> String -> Real.GhcIfaceError -> Either Real.GhcIfaceError a -> IO ()
checkProjectFails counter label expected result = case result of
  Left err -> checkEq counter label expected err
  Right _ -> check counter (label ++ " (unexpectedly projected)") False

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

-- | Total field setters by full reconstruction (no partial record-update
-- syntax, keeping the suite clean under @-Wincomplete-record-updates@).
setIrModule :: String -> Proj.IfaceRecord -> Proj.IfaceRecord
setIrModule field record =
  Proj.IfaceRecord
    field
    (Proj.irOccName record)
    (Proj.irNameSpace record)
    (Proj.irTypeRepr record)
    (Proj.irRoles record)
    (Proj.irStrictness record)
    (Proj.irDemand record)
    (Proj.irFixity record)
    (Proj.irHSig record)
    (Proj.irHSem record)

setIrOccName :: String -> Proj.IfaceRecord -> Proj.IfaceRecord
setIrOccName field record =
  Proj.IfaceRecord
    (Proj.irModule record)
    field
    (Proj.irNameSpace record)
    (Proj.irTypeRepr record)
    (Proj.irRoles record)
    (Proj.irStrictness record)
    (Proj.irDemand record)
    (Proj.irFixity record)
    (Proj.irHSig record)
    (Proj.irHSem record)

setIrNameSpace :: String -> Proj.IfaceRecord -> Proj.IfaceRecord
setIrNameSpace field record =
  Proj.IfaceRecord
    (Proj.irModule record)
    (Proj.irOccName record)
    field
    (Proj.irTypeRepr record)
    (Proj.irRoles record)
    (Proj.irStrictness record)
    (Proj.irDemand record)
    (Proj.irFixity record)
    (Proj.irHSig record)
    (Proj.irHSem record)

setIrTypeRepr :: String -> Proj.IfaceRecord -> Proj.IfaceRecord
setIrTypeRepr field record =
  Proj.IfaceRecord
    (Proj.irModule record)
    (Proj.irOccName record)
    (Proj.irNameSpace record)
    field
    (Proj.irRoles record)
    (Proj.irStrictness record)
    (Proj.irDemand record)
    (Proj.irFixity record)
    (Proj.irHSig record)
    (Proj.irHSem record)

setIrRoles :: [Proj.Role] -> Proj.IfaceRecord -> Proj.IfaceRecord
setIrRoles field record =
  Proj.IfaceRecord
    (Proj.irModule record)
    (Proj.irOccName record)
    (Proj.irNameSpace record)
    (Proj.irTypeRepr record)
    field
    (Proj.irStrictness record)
    (Proj.irDemand record)
    (Proj.irFixity record)
    (Proj.irHSig record)
    (Proj.irHSem record)

setIrStrictness :: String -> Proj.IfaceRecord -> Proj.IfaceRecord
setIrStrictness field record =
  Proj.IfaceRecord
    (Proj.irModule record)
    (Proj.irOccName record)
    (Proj.irNameSpace record)
    (Proj.irTypeRepr record)
    (Proj.irRoles record)
    field
    (Proj.irDemand record)
    (Proj.irFixity record)
    (Proj.irHSig record)
    (Proj.irHSem record)

setIrDemand :: String -> Proj.IfaceRecord -> Proj.IfaceRecord
setIrDemand field record =
  Proj.IfaceRecord
    (Proj.irModule record)
    (Proj.irOccName record)
    (Proj.irNameSpace record)
    (Proj.irTypeRepr record)
    (Proj.irRoles record)
    (Proj.irStrictness record)
    field
    (Proj.irFixity record)
    (Proj.irHSig record)
    (Proj.irHSem record)

setIrFixity :: Proj.FixitySpec -> Proj.IfaceRecord -> Proj.IfaceRecord
setIrFixity field record =
  Proj.IfaceRecord
    (Proj.irModule record)
    (Proj.irOccName record)
    (Proj.irNameSpace record)
    (Proj.irTypeRepr record)
    (Proj.irRoles record)
    (Proj.irStrictness record)
    (Proj.irDemand record)
    field
    (Proj.irHSig record)
    (Proj.irHSem record)

setIrHSig :: B.ByteString -> Proj.IfaceRecord -> Proj.IfaceRecord
setIrHSig field record =
  Proj.IfaceRecord
    (Proj.irModule record)
    (Proj.irOccName record)
    (Proj.irNameSpace record)
    (Proj.irTypeRepr record)
    (Proj.irRoles record)
    (Proj.irStrictness record)
    (Proj.irDemand record)
    (Proj.irFixity record)
    field
    (Proj.irHSem record)

setIrHSem :: B.ByteString -> Proj.IfaceRecord -> Proj.IfaceRecord
setIrHSem field record =
  Proj.IfaceRecord
    (Proj.irModule record)
    (Proj.irOccName record)
    (Proj.irNameSpace record)
    (Proj.irTypeRepr record)
    (Proj.irRoles record)
    (Proj.irStrictness record)
    (Proj.irDemand record)
    (Proj.irFixity record)
    (Proj.irHSig record)
    field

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

-- | Overwrite one byte (out-of-range indices leave the input unchanged).
patchByte :: Int -> Word8 -> B.ByteString -> B.ByteString
patchByte index value bytes
  | index < 0 || index >= B.length bytes = bytes
  | otherwise =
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
  case sampleRecords of
    [] -> check counter "project-sample-nonempty" False
    (base : _) -> do
      let mutate label update =
            check
              counter
              ("project-mutation:" ++ label)
              (Proj.projectLegacyHi [update base] /= Proj.projectLegacyHi [base])
      mutate "module" (setIrModule "Other")
      mutate "occ" (setIrOccName "foldr")
      mutate "namespace" (setIrNameSpace "tc")
      mutate "type" (setIrTypeRepr "[a] -> Int")
      mutate "roles" (setIrRoles [Proj.RolePhantom])
      mutate "strictness" (setIrStrictness "bot")
      mutate "demand" (setIrDemand "A")
      mutate "fixity" (setIrFixity (Proj.FixitySpec Proj.AssocLeft 9))
      mutate "hsig" (setIrHSig (B.pack [0 .. 31]))
      mutate "hsem" (setIrHSem (B.pack [0 .. 31]))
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
      checkEq counter "project-roundtrip-records" (sort sampleRecords) (Proj.blobRecords blob)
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
  -- Fixity bounds: out-of-range precedence bytes refuse; a nonzero
  -- precedence on the absent-fixity tag refuses.
  case findSub (B.pack [0x53, 0x54, 0x52, 0x49, 0x43, 0x54, 0x33]) first of
    Nothing -> check counter "project-fixity-needle-found-2" False
    Just strictOff -> do
      let precOff = strictOff + 4 + 7 + 4 + 4 + 1
      checkRefused
        counter
        "project-refuses-fixity-prec-10"
        (Proj.decodeLegacyHi (patchByte precOff 10 first))
      checkRefused
        counter
        "project-refuses-fixity-prec-255"
        (Proj.decodeLegacyHi (patchByte precOff 255 first))
      let assocOff = precOff - 1
          noFixity = patchByte assocOff 0x00 (patchByte precOff 0x01 first)
      checkRefused counter "project-refuses-nofixity-nonzero-prec" (Proj.decodeLegacyHi noFixity)

-- ------------------------------------------------------------ section: shim

-- | Symlink shim semantics over a real temporary output directory, in the
-- standard single-directory layout, in split @-odir@\/@-hidir@ layouts
-- with custom suffixes, and against dangling-link edge cases.
sectionShim :: Counter -> FilePath -> IO ()
sectionShim counter workDir = do
  let outDir = workDir </> "shim-out"
  createDirectoryIfMissing True outDir
  B.writeFile (outDir </> "Foo.o") (B.pack [1, 2, 3, 4])
  B.writeFile (outDir </> "Foo.hi") (B.pack [5, 6, 7])
  let paths = Shim.standardDynTooPaths outDir "Foo"
  checkEq counter "shim-standard-obj" (outDir </> "Foo.o") (Shim.dtObjPath paths)
  checkEq counter "shim-standard-dynobj" (outDir </> "Foo.dyn_o") (Shim.dtDynObjPath paths)
  checkEq counter "shim-standard-hi" (outDir </> "Foo.hi") (Shim.dtHiPath paths)
  checkEq counter "shim-standard-dynhi" (outDir </> "Foo.dyn_hi") (Shim.dtDynHiPath paths)
  let plan = Shim.planDynTooShim paths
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
  -- The legacy paths resolve to the single-pass bytes through relative
  -- (never absolute) symlinks.
  forM_ plan $ \entry -> do
    isLink <- pathIsSymbolicLink (Shim.shimLink entry)
    check counter ("shim-is-link:" ++ Shim.shimLink entry) isLink
    target <- getSymbolicLinkTarget (Shim.shimLink entry)
    checkEq counter ("shim-target:" ++ Shim.shimLink entry) (takeFileName (Shim.shimSource entry)) target
    check counter ("shim-target-relative:" ++ Shim.shimLink entry) (not (isAbsolute target))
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
  let barPlan = Shim.planDynTooShim (Shim.standardDynTooPaths outDir "Bar")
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
  missingApplied <- Shim.applyDynTooShim (Shim.planDynTooShim (Shim.standardDynTooPaths outDir "Baz"))
  case missingApplied of
    Left _ -> check counter "shim-refuses-missing-source" True
    Right () -> check counter "shim-refuses-missing-source (linked a missing .o)" False
  -- A link hijacked to another target refuses on apply.
  B.writeFile (outDir </> "Qux.o") (B.pack [1])
  B.writeFile (outDir </> "Qux.hi") (B.pack [2])
  B.writeFile (outDir </> "elsewhere.o") (B.pack [3])
  _ <- try (Posix.createSymbolicLink "elsewhere.o" (outDir </> "Qux.dyn_o")) :: IO (Either IOException ())
  hijacked <- Shim.applyDynTooShim (Shim.planDynTooShim (Shim.standardDynTooPaths outDir "Qux"))
  case hijacked of
    Left _ -> check counter "shim-refuses-hijacked-link" True
    Right () -> check counter "shim-refuses-hijacked-link (accepted a foreign target)" False
  -- Split -odir/-hidir layout with custom suffixes: each pair is planned
  -- from its own explicit paths and stays relative.
  let odir = workDir </> "shim-odir"
      hidir = workDir </> "shim-hidir"
  createDirectoryIfMissing True odir
  createDirectoryIfMissing True hidir
  B.writeFile (odir </> "Split.o") (B.pack [11])
  B.writeFile (hidir </> "Split.hi") (B.pack [12])
  let splitPaths =
        Shim.DynTooPaths
          { Shim.dtObjPath = odir </> "Split.o"
          , Shim.dtDynObjPath = odir </> "Split.custom_dyn_o"
          , Shim.dtHiPath = hidir </> "Split.hi"
          , Shim.dtDynHiPath = hidir </> "Split.custom_dyn_hi"
          }
      splitPlan = Shim.planDynTooShim splitPaths
  checkEq counter "shim-split-count" 2 (length splitPlan)
  splitApplied <- Shim.applyDynTooShim splitPlan
  case splitApplied of
    Left err -> check counter ("shim-split-apply-ok " ++ err) False
    Right () -> check counter "shim-split-apply-ok" True
  splitVerified <- Shim.verifyDynTooShim splitPlan
  case splitVerified of
    Left err -> check counter ("shim-split-verify-ok " ++ err) False
    Right () -> check counter "shim-split-verify-ok" True
  forM_ splitPlan $ \entry -> do
    target <- getSymbolicLinkTarget (Shim.shimLink entry)
    checkEq counter ("shim-split-target:" ++ Shim.shimLink entry) (takeFileName (Shim.shimSource entry)) target
  -- A missing source behind an existing link refuses instead of crashing,
  -- and a dangling link to a foreign name refuses as hijacked.
  -- (Regression cover for the old 'doesFileExist' link checks, which
  -- misread dangling symlinks.)
  B.writeFile (outDir </> "Gone.o") (B.pack [13])
  B.writeFile (outDir </> "Gone.hi") (B.pack [14])
  let gonePlan = Shim.planDynTooShim (Shim.standardDynTooPaths outDir "Gone")
  goneApplied <- Shim.applyDynTooShim gonePlan
  case goneApplied of
    Left err -> check counter ("shim-gone-first-apply-ok " ++ err) False
    Right () -> check counter "shim-gone-first-apply-ok" True
  _ <- try (Posix.removeLink (outDir </> "Gone.o")) :: IO (Either IOException ())
  goneReapplied <- Shim.applyDynTooShim gonePlan
  case goneReapplied of
    Left _ -> check counter "shim-refuses-deleted-source" True
    Right () -> check counter "shim-refuses-deleted-source (relinked a deleted .o)" False
  _ <- try (Posix.createSymbolicLink "nowhere.o" (outDir </> "Dangle.dyn_o")) :: IO (Either IOException ())
  B.writeFile (outDir </> "Dangle.o") (B.pack [15])
  B.writeFile (outDir </> "Dangle.hi") (B.pack [16])
  dangleApplied <- Shim.applyDynTooShim (Shim.planDynTooShim (Shim.standardDynTooPaths outDir "Dangle"))
  case dangleApplied of
    Left _ -> check counter "shim-refuses-dangling-hijack" True
    Right () -> check counter "shim-refuses-dangling-hijack (accepted a dangling foreign link)" False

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

-- ------------------------------------------------------------ section: fuzz

-- | Fully evaluate a decode result to a checksum-like fold, forcing every
-- character and byte. Any lurking partiality (an exception hiding inside
-- a lazily-held field) surfaces here instead of escaping the harness.
-- See Note [Corrupt-input fuzzing].
scoreDecode :: B.ByteString -> IO (Either String Int)
scoreDecode bs = do
  -- Totality (INV-QUAL-004): intentionally 'SomeException' (pinned,
  -- never narrowed): 'evaluate' reifies pure exceptions, which are
  -- not 'IOException'. Every file\/process\/symlink site above is
  -- narrowed to 'IOException'.
  result <- try (evaluate (score (Proj.decodeLegacyHi bs))) :: IO (Either SomeException (Either String Int))
  case result of
    Left err -> return (Left ("threw exception: " ++ show err))
    Right scored -> return scored
  where
    score :: Either String Proj.LegacyHiBlob -> Either String Int
    score (Left msg) = Left msg
    score (Right blob) = Right (Proj.blobVersion blob + sum (map scoreRecord (Proj.blobRecords blob)))
    scoreRecord :: Proj.IfaceRecord -> Int
    scoreRecord record =
      sumOrd (Proj.irModule record)
        + sumOrd (Proj.irOccName record)
        + sumOrd (Proj.irNameSpace record)
        + sumOrd (Proj.irTypeRepr record)
        + sumOrd (Proj.irStrictness record)
        + sumOrd (Proj.irDemand record)
        + length (Proj.irRoles record)
        + precScore (Proj.irFixity record)
        + B.length (Proj.irHSig record)
        + B.length (Proj.irHSem record)
    sumOrd :: String -> Int
    -- Totality (INV-QUAL-004): explicit strict tail recursion over
    -- the record text (identical sum to the retired unqualified
    -- left fold on every input, which is also why this module no
    -- longer needs a partial-Prelude import).
    sumOrd text = goB3 0 text
      where
        goB3 total [] = total
        goB3 total (c : cs) =
          let total' = total + ord c
           in total' `seq` goB3 total' cs
    precScore :: Proj.FixitySpec -> Int
    precScore Proj.NoFixity = 0
    precScore (Proj.FixitySpec _ prec) = prec

-- | Deterministic corrupt-input fuzzer: bit-flips and truncations of a
-- valid blob plus targeted overlong\/surrogate\/out-of-range\/length-bomb
-- cases. Every case must refuse ('Left') without throwing or hanging.
-- See Note [Corrupt-input fuzzing].
sectionFuzz :: Counter -> IO ()
sectionFuzz counter = do
  let base = Proj.projectLegacyHi sampleRecords
      len = B.length base
  -- 380 deterministic single-bit flips at pseudo-random positions.
  forM_ ([0 .. 379] :: [Int]) $ \i -> do
    let state = lcg (i * 2654435761 + 11)
        pos = state `mod` len
        bit = state `mod` 8
    scored <- scoreDecode (flipByteAt pos bit base)
    case scored of
      Left _ -> check counter ("fuzz-flip-refuses:" ++ show i) True
      Right _ -> check counter ("fuzz-flip-refuses:" ++ show i ++ " (unexpectedly accepted)") False
  -- 140 deterministic truncations to proper prefixes.
  forM_ ([0 .. 139] :: [Int]) $ \i -> do
    let n = (i * 7919 + 13) `mod` len
    scored <- scoreDecode (B.take n base)
    case scored of
      Left _ -> check counter ("fuzz-trunc-refuses:" ++ show i) True
      Right _ -> check counter ("fuzz-trunc-refuses:" ++ show i ++ " (unexpectedly accepted)") False
  -- Targeted UTF-8 classes: patch the UTF-8 bytes of the type-repr text
  -- field in a single-record blob (framing intact) and demand the exact
  -- UTF-8 refusal, proving the failure comes from strict decoding rather
  -- than a checksum trip.
  let utf8Base marker =
        Proj.projectLegacyHi
          [ Proj.IfaceRecord
              { Proj.irModule = "M"
              , Proj.irOccName = "e"
              , Proj.irNameSpace = "v"
              , Proj.irTypeRepr = marker
              , Proj.irRoles = []
              , Proj.irStrictness = ""
              , Proj.irDemand = ""
              , Proj.irFixity = Proj.NoFixity
              , Proj.irHSig = B.empty
              , Proj.irHSem = B.empty
              }
          ]
      -- The marker's UTF-8 bytes are the only non-ASCII bytes in the blob;
      -- locate them instead of hardcoding offsets.
      patchContent needle replacement blob = case findSub needle blob of
        Nothing -> Nothing
        Just off -> Just (B.take off blob `B.append` replacement `B.append` B.drop (off + B.length needle) blob)
      expectUtf8 label patched = case patched of
        Nothing -> check counter (label ++ "-needle-found") False
        Just bytes -> do
          scored <- scoreDecode bytes
          checkEq counter label (Left "LegacyHi: field is not valid UTF-8") (fmap (const ()) scored)
  expectUtf8 "fuzz-overlong-c0" (patchContent (B.pack [0xC3, 0xA9]) (B.pack [0xC0, 0xA9]) (utf8Base "\xE9"))
  expectUtf8 "fuzz-overlong-c1" (patchContent (B.pack [0xC3, 0xA9]) (B.pack [0xC1, 0xA9]) (utf8Base "\xE9"))
  expectUtf8 "fuzz-overlong-3byte" (patchContent (B.pack [0xE2, 0x82, 0xAC]) (B.pack [0xE0, 0x82, 0xAC]) (utf8Base "\x20AC"))
  expectUtf8 "fuzz-surrogate-low" (patchContent (B.pack [0xE2, 0x82, 0xAC]) (B.pack [0xED, 0xA0, 0x80]) (utf8Base "\x20AC"))
  expectUtf8 "fuzz-surrogate-high" (patchContent (B.pack [0xE2, 0x82, 0xAC]) (B.pack [0xED, 0xBF, 0xBF]) (utf8Base "\x20AC"))
  expectUtf8 "fuzz-out-of-range-f4" (patchContent (B.pack [0xF0, 0x9F, 0x98, 0x80]) (B.pack [0xF4, 0x90, 0x80, 0x80]) (utf8Base "\x1F600"))
  expectUtf8 "fuzz-bad-leader-f5" (patchContent (B.pack [0xF0, 0x9F, 0x98, 0x80]) (B.pack [0xF5, 0x9F, 0x98, 0x80]) (utf8Base "\x1F600"))
  expectUtf8 "fuzz-lone-continuation" (patchContent (B.pack [0xC3, 0xA9]) (B.pack [0x80, 0xA9]) (utf8Base "\xE9"))
  -- Length bombs: absurd counts and field lengths refuse fast, never hang.
  let countOff = B.length Proj.legacyHiMagic + 2
      bombCount = patchByte (countOff + 3) 0xFF (patchByte countOff 0xFF base)
  bombed <- scoreDecode bombCount
  case bombed of
    Left _ -> check counter "fuzz-length-bomb-count" True
    Right _ -> check counter "fuzz-length-bomb-count (unexpectedly accepted)" False
  let fieldOff = countOff + 4
      bombField = patchByte (fieldOff + 3) 0xFF (patchByte fieldOff 0xFF base)
  bombedField <- scoreDecode bombField
  case bombedField of
    Left _ -> check counter "fuzz-length-bomb-field" True
    Right _ -> check counter "fuzz-length-bomb-field (unexpectedly accepted)" False
  where
    -- | Minimal deterministic generator (LCG over 2^31); the suite must
    -- not gain a @random@ dependency for fuzz inputs.
    lcg :: Int -> Int
    lcg s = (1103515245 * s + 12345) `mod` 2147483648
    -- | Flip one bit at a byte position (total: out-of-range positions
    -- leave the input unchanged, so every fuzz case is well-defined).
    flipByteAt :: Int -> Int -> B.ByteString -> B.ByteString
    flipByteAt pos bit bs
      | pos < 0 || pos >= B.length bs = bs
      | otherwise = case B.uncons (B.drop pos bs) of
          Nothing -> bs
          Just (byte, suffix) ->
            B.take pos bs `B.append` B.cons (byte `xor` shiftL 1 bit) suffix

{-
Note [Corrupt-input fuzzing]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The decoder is attacked with 500+ deterministic corrupt inputs: 380
single-bit flips, 140 truncations, 8 strict-UTF-8 classes (overlong
@0xC0..0xC1@, overlong 3-byte, low\/high surrogates, out-of-range
@0xF4 0x90 0x80 0x80@, bad @0xF5@ leader, lone continuation), and 2
length bombs. Every case is fully evaluated under 'try', so an escaping
exception (the old @Prelude.chr: bad argument@ crash) fails the case
instead of the suite; every case must end in 'Left'. The UTF-8 classes
assert the exact refusal message, proving strict decoding (not the
checksum) rejects them.
-}

-- ------------------------------------------------------------ section: real GHC .hi

-- | Records projected through the real GHC 9.14 interface writer.
-- 'ShimDemo' covers a value export, a type-constructor export, and an
-- operator with a fixity, mirroring the sample-record classes above.
shimDemoRecords :: [Proj.IfaceRecord]
shimDemoRecords =
  [ Proj.IfaceRecord
      { Proj.irModule = "ShimDemo"
      , Proj.irOccName = "foo"
      , Proj.irNameSpace = "v"
      , Proj.irTypeRepr = "(a -> b) -> [a] -> [b]"
      , Proj.irRoles = []
      , Proj.irStrictness = "top"
      , Proj.irDemand = "C(S)"
      , Proj.irFixity = Proj.NoFixity
      , Proj.irHSig = B.pack [1 .. 8]
      , Proj.irHSem = B.pack [9 .. 16]
      }
  , Proj.IfaceRecord
      { Proj.irModule = "ShimDemo"
      , Proj.irOccName = "Bar"
      , Proj.irNameSpace = "tc"
      , Proj.irTypeRepr = "TYPE LiftedRep"
      , Proj.irRoles = []
      , Proj.irStrictness = ""
      , Proj.irDemand = ""
      , Proj.irFixity = Proj.NoFixity
      , Proj.irHSig = B.pack [17 .. 24]
      , Proj.irHSem = B.pack [25 .. 32]
      }
  , Proj.IfaceRecord
      { Proj.irModule = "ShimDemo"
      , Proj.irOccName = "++"
      , Proj.irNameSpace = "v"
      , Proj.irTypeRepr = "[a] -> [a] -> [a]"
      , Proj.irRoles = []
      , Proj.irStrictness = ""
      , Proj.irDemand = ""
      , Proj.irFixity = Proj.FixitySpec Proj.AssocRight 5
      , Proj.irHSig = B.pack [33 .. 40]
      , Proj.irHSem = B.pack [41 .. 48]
      }
  ]

-- | Resolve the pinned GHC binary: @PINNED_GHC@ wins, otherwise the first
-- @ghc@ on @PATH@. Records a failure when neither exists.
resolvePinnedGhc :: Counter -> IO (Maybe FilePath)
resolvePinnedGhc counter = do
  envPinned <- lookupEnv "PINNED_GHC"
  case envPinned of
    Just path
      | not (null path) -> return (Just path)
      | otherwise -> fallback
    Nothing -> fallback
  where
    fallback :: IO (Maybe FilePath)
    fallback = do
      found <- findExecutable "ghc"
      case found of
        Just path -> return (Just path)
        Nothing -> do
          check counter "pinned-ghc-available (set PINNED_GHC or put ghc on PATH)" False
          return Nothing

-- | Ask the pinned GHC for its library directory.
pinnedLibDir :: Counter -> FilePath -> IO (Maybe FilePath)
pinnedLibDir counter ghcBin = do
  result <- try (readProcessWithExitCode ghcBin ["--print-libdir"] "") :: IO (Either IOException (ExitCode, String, String))
  case result of
    Left err -> do
      check counter ("pinned-ghc-print-libdir threw: " ++ show err) False
      return Nothing
    Right (exit, out, _) -> case exit of
      ExitSuccess ->
        let dir = takeWhile (/= '\n') out
         in if null dir
              then do
                check counter "pinned-ghc-print-libdir-empty" False
                return Nothing
              else return (Just dir)
      ExitFailure code -> do
        check counter ("pinned-ghc-print-libdir-exit-" ++ show code) False
        return Nothing

-- | Run @ghc --show-iface@ on one file, returning its exit code and dump.
runShowIface :: FilePath -> FilePath -> IO (ExitCode, String)
runShowIface ghcBin path = do
  result <- try (readProcessWithExitCode ghcBin ["--show-iface", path] "") :: IO (Either IOException (ExitCode, String, String))
  case result of
    Left err -> return (ExitFailure 127, "threw: " ++ show err)
    Right (exit, out, errOut) -> return (exit, out ++ errOut)

-- | Real GHC 9.14 @.hi@ emission ('RealGhcHi') verified by the pinned
-- @ghc --show-iface@: the projected file and its @.dyn_hi@ shim must both
-- exit 0 and name the exact module, exported symbols, and fixity.
-- See Note [Real --show-iface verification].
sectionRealGhcHi :: Counter -> FilePath -> IO ()
sectionRealGhcHi counter workDir = case shimDemoRecords of
  [] -> check counter "realhi-demo-nonempty" False
  (demoFirst : _) -> checkRealGhcHi counter workDir demoFirst

-- | 'sectionRealGhcHi' body over a known-nonempty demo record list.
checkRealGhcHi :: Counter -> FilePath -> Proj.IfaceRecord -> IO ()
checkRealGhcHi counter workDir demoFirst = do
  -- In-process fail-closed projection errors (no GHC session needed).
  checkProjectFails counter "realhi-empty-unit" Real.GhcEmptyUnitName (Real.projectToGhcModIface "" "M" [])
  checkProjectFails counter "realhi-empty-modname" Real.GhcEmptyModuleName (Real.projectToGhcModIface "main" "" [])
  let badNs = setIrNameSpace "zzz" demoFirst
  checkProjectFails
    counter
    "realhi-unknown-namespace"
    (Real.GhcUnknownNamespace "zzz")
    (Real.projectToGhcModIface "main" "M" [badNs])
  let badOcc = setIrOccName "" demoFirst
  case Real.projectToGhcModIface "main" "M" [badOcc] of
    Left (Real.GhcEmptyOccName _) -> check counter "realhi-empty-occ" True
    Left err -> check counter ("realhi-empty-occ (got " ++ Real.renderGhcIfaceError err ++ ")") False
    Right _ -> check counter "realhi-empty-occ (unexpectedly projected)" False
  let badPrec = setIrFixity (Proj.FixitySpec Proj.AssocLeft 12) demoFirst
  checkProjectFails
    counter
    "realhi-bad-precedence"
    (Real.GhcBadPrecedence 12)
    (Real.projectToGhcModIface "main" "M" [badPrec])
  -- External verification against the real pinned GHC.
  pinned <- resolvePinnedGhc counter
  case pinned of
    Nothing -> return ()
    Just ghcBin -> do
      libDir <- pinnedLibDir counter ghcBin
      case libDir of
        Nothing -> return ()
        Just dir -> do
          profileResult <- Real.getHostProfile dir
          case profileResult of
            Left err -> check counter ("realhi-host-profile: " ++ Real.renderGhcIfaceError err) False
            Right profile -> do
              case Real.projectToGhcModIface "main" "ShimDemo" shimDemoRecords of
                Left err -> check counter ("realhi-project: " ++ Real.renderGhcIfaceError err) False
                Right iface -> do
                  let hiDir = workDir </> "realhi-out"
                  createDirectoryIfMissing True hiDir
                  let hiPath = hiDir </> "ShimDemo.hi"
                      dynHiPath = hiDir </> "ShimDemo.dyn_hi"
                  Real.writeRealLegacyHi profile hiPath iface
                  Real.writeRealLegacyHi profile (hiDir </> "ShimDemo2.hi") iface
                  second <- B.readFile (hiDir </> "ShimDemo2.hi")
                  first <- B.readFile hiPath
                  checkEq counter "realhi-deterministic-bytes" first second
                  let shimPaths =
                        Shim.DynTooPaths
                          { Shim.dtObjPath = hiDir </> "ShimDemo.o"
                          , Shim.dtDynObjPath = hiDir </> "ShimDemo.dyn_o"
                          , Shim.dtHiPath = hiPath
                          , Shim.dtDynHiPath = dynHiPath
                          }
                  B.writeFile (Shim.dtObjPath shimPaths) (B.pack [0])
                  shimmed <- Shim.applyDynTooShim (Shim.planDynTooShim shimPaths)
                  case shimmed of
                    Left err -> check counter ("realhi-shim-apply-ok " ++ err) False
                    Right () -> check counter "realhi-shim-apply-ok" True
                  (exitHi, outHi) <- runShowIface ghcBin hiPath
                  checkEq counter "realhi-show-iface-exit" ExitSuccess exitHi
                  checkShowIface "realhi-show-iface-hi" outHi
                  (exitDyn, outDyn) <- runShowIface ghcBin dynHiPath
                  checkEq counter "realhi-show-iface-dynhi-exit" ExitSuccess exitDyn
                  checkShowIface "realhi-show-iface-dynhi" outDyn
                  -- Control: a truncated interface must NOT verify, proving
                  -- the exit-0 checks above are meaningful.
                  B.writeFile (hiDir </> "Broken.hi") (B.take 32 first)
                  (exitBroken, _) <- runShowIface ghcBin (hiDir </> "Broken.hi")
                  case exitBroken of
                    ExitSuccess -> check counter "realhi-show-iface-rejects-broken (accepted garbage)" False
                    ExitFailure _ -> check counter "realhi-show-iface-rejects-broken" True
  where
    -- | Pin the real @--show-iface@ rendering: the exact module name on
    -- the interface line, every exported symbol, and the fixity line.
    checkShowIface :: String -> String -> IO ()
    checkShowIface label output = do
      let ifaceLines = [line | line <- lines output, "interface " `isPrefixOf` line]
      case ifaceLines of
        [ifaceLine] -> do
          check counter (label ++ "-one-interface-line") True
          check counter (label ++ "-module-ShimDemo") ("ShimDemo" `isInfixOf` ifaceLine)
        _ -> check counter (label ++ "-one-interface-line (got " ++ show (length ifaceLines) ++ ")") False
      forM_ ["foo", "Bar", "++"] $ \sym ->
        check counter (label ++ "-exports-" ++ sym) (sym `isInfixOf` output)
      check counter (label ++ "-fixity-infixr-5") ("infixr 5" `isInfixOf` output)

{-
Note [Real --show-iface verification]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The bespoke @GHCLegHi1@ bytes are self-describing, so this suite instead
verifies real GHC 9.14 interface files end to end: 'RealGhcHi' projects the
same canonical records onto 'ModIface' and serialises with
'GHC.Iface.Binary.writeBinIface', the file lands beside a @.dyn_hi@
symlink shim ('WayDynShim'), and the external pinned @ghc --show-iface@
-- which reads with 'IgnoreHiWay' but still checks the binary magic,
version, symbol tables, and name cache -- must exit 0 and print the exact
module, exports, and fixity. A truncated control file must fail, proving
the exit-0 assertions discriminate. The fixity rendering (@infixr 5@) and
the single @interface ... ShimDemo@ line pin GHC's real pretty-printer,
not this suite's expectations.
-}

-- ------------------------------------------------------------ main

-- | Run every section in an isolated scratch directory; fail on any red
-- assertion or a suspiciously small suite.
main :: IO ()
main = do
  counter <- newIORef (0, 0)
  tmp <- getTemporaryDirectory
  let workDir = tmp </> "legacy-hi-projector-check"
  _ <- try (removeDirectoryRecursive workDir) :: IO (Either IOException ())
  createDirectoryIfMissing True workDir
  sectionProjector counter
  sectionShim counter workDir
  sectionNoCodegen counter workDir
  sectionWayDyn counter
  sectionFuzz counter
  sectionRealGhcHi counter workDir
  _ <- try (removeDirectoryRecursive workDir) :: IO (Either IOException ())
  (good, bad) <- readIORef counter
  let total = good + bad
  putStrLn ("assertions: " ++ show total ++ " passed: " ++ show good ++ " failed: " ++ show bad)
  when (total < 600) $ do
    hPutStrLn stderr ("too few assertions: " ++ show total)
    check counter "at-least-600-assertions" False
  (goodFinal, badFinal) <- readIORef counter
  putStrLn ("final: " ++ show (goodFinal + badFinal) ++ " passed: " ++ show goodFinal ++ " failed: " ++ show badFinal)
  when (badFinal > 0) exitFailure
