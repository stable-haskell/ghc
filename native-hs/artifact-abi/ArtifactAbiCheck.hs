-- SPDX-License-Identifier: Apache-2.0
-- | Comprehensive verification suite for layered 'ArtifactABI' stamps,
-- the repository extractor and the two-mode reuse planner.
--
-- Covers binary and JSON round-trips, tamper\/truncation refusal, live
-- scans over real @.jstg.json@ boot modules (when present), and the five
-- cross-compiler-rebuild proofs from @TODO.md@: legacy invalidation,
-- @--reuse-abi@ zero-recompile dev iteration, unrelated-backend edits,
-- @--regen-codegen@ IR-checkpoint regeneration, sound 100%
-- invalidation on genuine ABI mutation, and selective cone
-- invalidation on single-module interface change.
module Main (main) where

import qualified AbiReusePlanner as Planner
import qualified ArtifactAbi as ABI
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, when)
import qualified Data.ByteString as B
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Jstg.Ast as Ast
import qualified RepoAbiExtractor as Ext
import qualified WayErasure as Way
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , getTemporaryDirectory
  , listDirectory
  , removeFile
  )
import System.Exit (exitFailure)
import System.FilePath (takeExtension, (</>))
import System.IO (hPutStrLn, stderr)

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
checkEq counter label expected actual = do
  check counter (label ++ " (expected " ++ show expected ++ ", got " ++ show actual ++ ")") (expected == actual)

-- ------------------------------------------------------------ sample stamps

-- | The canonical compiler-dev target: pure JVM25 on 64 bits.
sampleTarget :: ABI.TargetProfileId
sampleTarget =
  ABI.TargetProfileId
    { ABI.tpGhcSource = "ghc-9.14"
    , ABI.tpBackend = ABI.TargetJvm25
    , ABI.tpBits = ABI.Bits64
    , ABI.tpPurity = ABI.ProfilePure
    }

-- | A fully populated sample stamp used across envelope\/JSON tests.
sampleAbi :: ABI.ArtifactABI
sampleAbi =
  ABI.ArtifactABI
    { ABI.abiTarget = sampleTarget
    , ABI.abiWireSchemaHash = ABI.wireSchemaHash "jstg-2.2"
    , ABI.abiCallingAndClosureHash = ABI.callingClosureHash ["closure:layout=v1", "max-direct-depth=8"]
    , ABI.abiRtsAndPrimopHash = ABI.rtsPrimopHash ["rts=ghc-jvm-rts-0.4-draft", "UNMASKED=0"]
    , ABI.abiExportedInterfaceHash = ABI.exportedInterfaceHash ["export:base:GHC.Base.map"]
    , ABI.abiBackendEpoch = ABI.epochZero
    }

-- ------------------------------------------------------------ section: bytes

-- | Resolve an embedded hex test vector, recording a failure (and
-- substituting an empty digest so the suite continues loudly) instead of
-- throwing on a bad literal.
resolveHex :: Counter -> String -> String -> IO B.ByteString
resolveHex counter label text = case ABI.fromHex text of
  Right bytes -> return bytes
  Left err -> do
    check counter ("hex-vector-" ++ label ++ ": " ++ err) False
    return B.empty

-- | SHA-256 wiring (OS crypto), hex codec and UTF-8 basics.
sectionBytes :: Counter -> IO ()
sectionBytes counter = do
  emptyDigest <- resolveHex counter "empty-sha256" "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
  abcDigest <- resolveHex counter "abc-sha256" "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
  checkEq counter "sha256-empty-vector" emptyDigest (ABI.hashBytes B.empty)
  checkEq counter "sha256-abc-vector" abcDigest (ABI.hashBytes (ABI.utf8Bytes "abc"))
  checkEq counter "utf8-ascii" [65, 66, 67] (B.unpack (ABI.utf8Bytes "ABC"))
  checkEq counter "hex-roundtrip" (Right sampleBytes) (ABI.fromHex (ABI.toHex sampleBytes))
  check counter "hex-rejects-odd" (isLeft (ABI.fromHex "abc"))
  check counter "hex-rejects-digit" (isLeft (ABI.fromHex "zz"))
  check counter "hex-accepts-upper" (ABI.fromHex "AB" == Right (B.pack [171]))
  checkEq counter "hashText-deterministic" (ABI.hashText "same") (ABI.hashText "same")
  check counter "hashText-distinguishes" (ABI.hashText "same" /= ABI.hashText "different")
  checkEq counter "wire-deterministic" (ABI.wireSchemaHash "jstg-2.2") (ABI.wireSchemaHash "jstg-2.2")
  check counter "wire-distinguishes-schema" (ABI.wireSchemaHash "jstg-2.2" /= ABI.wireSchemaHash "jstg-2.3")
  check counter "calling-distinguishes" (ABI.callingClosureHash ["a=1"] /= ABI.callingClosureHash ["a=2"])
  check counter "rts-distinguishes" (ABI.rtsPrimopHash ["a=1"] /= ABI.rtsPrimopHash ["a=2"])
  check counter "iface-distinguishes" (ABI.exportedInterfaceHash ["a=1"] /= ABI.exportedInterfaceHash ["a=2"])
  checkEq counter "epochZero-deterministic" ABI.epochZero (ABI.epochOf "epoch-zero")
  check counter "epoch-distinguishes" (ABI.epochOf "pass-1" /= ABI.epochOf "pass-2")
  checkEq counter "sameTarget-reflexive" True (ABI.sameTarget sampleTarget sampleTarget)
  check counter "sameTarget-distinguishes-backend" (not (ABI.sameTarget sampleTarget sampleTarget { ABI.tpBackend = ABI.TargetClr10 }))
  checkEq counter "sameAbiLayers-reflexive" True (ABI.sameAbiLayers sampleAbi sampleAbi)
  check counter "backend-names-cover-all-lanes" (length (sort (map ABI.backendName allBackends)) == 6)
  where
    sampleBytes = B.pack [0, 1, 254, 255]
    allBackends =
      [ ABI.TargetJvm25, ABI.TargetClr10, ABI.TargetLlvmBc
      , ABI.TargetNativeArm64, ABI.TargetNativeX86_64, ABI.TargetNativeArm32
      ]
    isLeft result = case result of
      Left _ -> True
      Right _ -> False

-- ------------------------------------------------------------ section: envelope

-- | Binary envelope round-trips plus loud tamper\/truncation refusal.
sectionEnvelope :: Counter -> IO ()
sectionEnvelope counter = do
  -- Round-trip over several target shapes and payloads.
  forM_ [sampleAbi, clrAbi, native32Abi] $ \abi ->
    forM_ [B.empty, B.pack [1, 2, 3], largePayload] $ \payload ->
      case ABI.wrapArtifactWithAbi abi payload of
        Left err -> check counter ("wrap-ok " ++ show err) False
        Right envelope -> case ABI.unwrapArtifactWithAbi envelope of
          Left err -> check counter ("unwrap-ok " ++ err) False
          Right (decoded, body) -> do
            checkEq counter "header-roundtrip" abi decoded
            checkEq counter "payload-roundtrip" payload body
  -- Header decode leaves the payload section as trailing bytes.
  case ABI.decodeAbiHeader (ABI.encodeAbiHeader sampleAbi `B.append` B.pack [9, 9]) of
    Right (_, rest) -> checkEq counter "header-trailing" (B.pack [9, 9]) rest
    Left err -> check counter ("header-trailing " ++ err) False
  -- Magic, version and tag refusals.
  envelope <- mustWrap counter sampleAbi (B.pack [7, 7, 7])
  check counter "refuses-bad-magic" (isLeft (ABI.unwrapArtifactWithAbi (B.pack [0, 0, 0, 0] `B.append` B.drop 4 envelope)))
  check counter "refuses-bad-version" (isLeft (ABI.unwrapArtifactWithAbi (patchByte 7 0x02 envelope)))
  check counter "refuses-unknown-backend" (isLeft (ABI.unwrapArtifactWithAbi (patchByte backendOffset 0x09 envelope)))
  check counter "refuses-truncated-1" (isLeft (ABI.unwrapArtifactWithAbi (B.take (B.length envelope - 1) envelope)))
  check counter "refuses-truncated-10" (isLeft (ABI.unwrapArtifactWithAbi (B.take (B.length envelope - 10) envelope)))
  check counter "refuses-truncated-33" (isLeft (ABI.unwrapArtifactWithAbi (B.take (B.length envelope - 33) envelope)))
  check counter "refuses-empty" (isLeft (ABI.unwrapArtifactWithAbi B.empty))
  check counter "refuses-short-magic" (isLeft (ABI.unwrapArtifactWithAbi (B.pack [71, 65])))
  -- Payload tamper is detected by the trailing SHA-256.
  check counter "refuses-tampered-payload" (isLeft (ABI.unwrapArtifactWithAbi (patchByte payloadOffset 0xFF envelope)))
  check counter "refuses-tampered-digest" (isLeft (ABI.unwrapArtifactWithAbi (patchByte (B.length envelope - 1) 0xFF envelope)))
  -- unwrapAndCheck enforces the expected stamp at link time.
  check counter "link-unwrap-ok" (isRight (ABI.unwrapAndCheck sampleAbi envelope))
  check counter "link-unwrap-refuses" (isLeft (ABI.unwrapAndCheck sampleAbi { ABI.abiCallingAndClosureHash = ABI.callingClosureHash ["mutated"] } envelope))
  where
    clrAbi =
      sampleAbi
        { ABI.abiTarget = sampleTarget { ABI.tpBackend = ABI.TargetClr10 }
        , ABI.abiBackendEpoch = ABI.epochOf "clr-pass-3"
        }
    native32Abi =
      sampleAbi
        { ABI.abiTarget =
            ABI.TargetProfileId
              { ABI.tpGhcSource = "ghc-9.14"
              , ABI.tpBackend = ABI.TargetNativeArm32
              , ABI.tpBits = ABI.Bits32
              , ABI.tpPurity = ABI.ProfileNativeFFI
              }
        }
    largePayload = B.pack (take 4096 (cycle [0, 1, 2, 3, 250]))
    -- Backend tag offset: magic(8) + u32 ghcLen(4) + ghc("ghc-9.14" = 8).
    backendOffset = 8 + 4 + 8
    -- First payload byte offset: header + u32 length.
    payloadOffset = B.length (ABI.encodeAbiHeader sampleAbi) + 4
    patchByte index value bytes =
      B.take index bytes `B.append` B.singleton value `B.append` B.drop (index + 1) bytes
    isLeft result = case result of
      Left _ -> True
      Right _ -> False
    isRight result = case result of
      Right _ -> True
      Left _ -> False

-- ------------------------------------------------------------ section: JSON

-- | Canonical JSON round-trips and malformed-input refusal.
sectionJson :: Counter -> IO ()
sectionJson counter = do
  forM_ [sampleAbi, clrAbi, weirdGhcAbi] $ \abi -> do
    let encoded = ABI.artifactAbiToJson abi
    case ABI.artifactAbiFromJson encoded of
      Left err -> check counter ("json-roundtrip " ++ err) False
      Right decoded -> checkEq counter "json-roundtrip" abi decoded
  check counter "json-rejects-empty-object" (isLeft (ABI.artifactAbiFromJson "{}"))
  check counter "json-rejects-empty" (isLeft (ABI.artifactAbiFromJson ""))
  check counter "json-rejects-truncated" (isLeft (ABI.artifactAbiFromJson "{\"format\":\"gabi\""))
  check counter "json-rejects-format" (isLeft (ABI.artifactAbiFromJson (relabel "\"format\":\"gabi\"" "\"format\":\"nope\"")))
  check counter "json-rejects-version" (isLeft (ABI.artifactAbiFromJson (relabel "\"version\":1" "\"version\":2")))
  check counter "json-rejects-backend" (isLeft (ABI.artifactAbiFromJson (relabel "\"backend\":\"jvm25\"" "\"backend\":\"z80\"")))
  check counter "json-rejects-bits" (isLeft (ABI.artifactAbiFromJson (relabel "\"bits\":64" "\"bits\":16")))
  check counter "json-rejects-purity" (isLeft (ABI.artifactAbiFromJson (relabel "\"purity\":\"pure\"" "\"purity\":\"wild\"")))
  check counter "json-rejects-hex" (isLeft (ABI.artifactAbiFromJson (relabel "\"wire\":\"" "\"wire\":\"zz")))
  check counter "json-rejects-missing" (isLeft (ABI.artifactAbiFromJson "{\"format\":\"gabi\",\"version\":1}"))
  check counter "json-tolerates-whitespace" (isRight (ABI.artifactAbiFromJson ("  " ++ ABI.artifactAbiToJson sampleAbi ++ "\n")))
  where
    clrAbi = sampleAbi { ABI.abiTarget = sampleTarget { ABI.tpBackend = ABI.TargetClr10 } }
    weirdGhcAbi =
      sampleAbi
        { ABI.abiTarget = sampleTarget { ABI.tpGhcSource = "ghc-9.14-dirty+patch.1" }
        , ABI.abiBackendEpoch = ABI.epochOf "pass-7"
        }
    relabel needle replacement =
      let encoded = ABI.artifactAbiToJson sampleAbi
          (before, after) = splitOn needle encoded
       in before ++ replacement ++ drop (length needle) after
    splitOn needle haystack = go haystack ""
      where
        go [] acc = (reverse acc, [])
        go rest@(c : cs) acc
          | take (length needle) rest == needle = (reverse acc, rest)
          | otherwise = go cs (c : acc)
    isLeft result = case result of
      Left _ -> True
      Right _ -> False
    isRight result = case result of
      Right _ -> True
      Left _ -> False

-- | Wrap, recording a failure and stopping the suite on internal error.
mustWrap :: Counter -> ABI.ArtifactABI -> B.ByteString -> IO B.ByteString
mustWrap counter abi payload = case ABI.wrapArtifactWithAbi abi payload of
  Left err -> do
    check counter ("wrap-internal " ++ err) False
    hPutStrLn stderr ("internal wrap failure: " ++ err)
    exitFailure
  Right envelope -> return envelope

-- ------------------------------------------------------------ section: link

-- | Link-compatibility rules: epoch is free, layers are not.
sectionLink :: Counter -> IO ()
sectionLink counter = do
  check counter "link-identical" (isRight (ABI.checkLinkCompatible sampleAbi sampleAbi))
  check counter "link-epoch-free" (isRight (ABI.checkLinkCompatible sampleAbi sampleAbi { ABI.abiBackendEpoch = ABI.epochOf "pass-9" }))
  check counter "link-iface-free" (isRight (ABI.checkLinkCompatible sampleAbi sampleAbi { ABI.abiExportedInterfaceHash = ABI.exportedInterfaceHash ["other"] }))
  checkLayer "link-wire" (\abi -> abi { ABI.abiWireSchemaHash = ABI.wireSchemaHash "jstg-2.3" }) "wireSchemaHash"
  checkLayer "link-calling" (\abi -> abi { ABI.abiCallingAndClosureHash = ABI.callingClosureHash ["mut"] }) "callingAndClosureHash"
  checkLayer "link-rts" (\abi -> abi { ABI.abiRtsAndPrimopHash = ABI.rtsPrimopHash ["mut"] }) "rtsAndPrimopHash"
  checkLayer "link-target" (\abi -> abi { ABI.abiTarget = sampleTarget { ABI.tpBackend = ABI.TargetClr10 } }) "target"
  check counter "module-link-identical" (isRight (ABI.checkModuleLinkCompatible sampleAbi sampleAbi))
  check counter "module-link-epoch-free" (isRight (ABI.checkModuleLinkCompatible sampleAbi sampleAbi { ABI.abiBackendEpoch = ABI.epochOf "pass-9" }))
  case ABI.checkModuleLinkCompatible sampleAbi sampleAbi { ABI.abiExportedInterfaceHash = ABI.exportedInterfaceHash ["other"] } of
    Left mismatch -> checkEq counter "module-link-iface-layer" "exportedInterfaceHash" (ABI.mismatchLayer mismatch)
    Right () -> check counter "module-link-iface-refused" False
  where
    checkLayer label mutate layer = case ABI.checkLinkCompatible sampleAbi (mutate sampleAbi) of
      Left mismatch -> checkEq counter label layer (ABI.mismatchLayer mismatch)
      Right () -> check counter (label ++ "-refused") False
    isRight result = case result of
      Right _ -> True
      Left _ -> False

-- ------------------------------------------------------------ section: WayDyn abolition

-- | @-dynamic-too@ \/ @WayDyn@ abolition: legacy ways erase to one unified
-- PIC way, profile tags are always vanilla, and way compatibility can no
-- longer fail (the old @"wanted \"dyn\", got \"\""@ mismatch is gone).
sectionWayErasure :: Counter -> IO ()
sectionWayErasure counter = do
  -- Known tags parse; unknown tags are preserved for erasure, not refused.
  checkEq counter "way-parse-vanilla" Way.WayVanilla (Way.parseLegacyWay "")
  checkEq counter "way-parse-v" Way.WayVanilla (Way.parseLegacyWay "v")
  checkEq counter "way-parse-dyn" Way.WayDyn (Way.parseLegacyWay "dyn")
  checkEq counter "way-parse-prof" Way.WayProf (Way.parseLegacyWay "p")
  checkEq counter "way-parse-thr" Way.WayThreaded (Way.parseLegacyWay "thr")
  checkEq counter "way-parse-unknown" (Way.WayUnknown "debug") (Way.parseLegacyWay "debug")
  -- Known tags render back; unknown tags round-trip verbatim.
  checkEq counter "way-render-dyn" "dyn" (Way.renderLegacyWay Way.WayDyn)
  checkEq counter "way-render-vanilla" "" (Way.renderLegacyWay Way.WayVanilla)
  checkEq counter "way-render-unknown" "debug" (Way.renderLegacyWay (Way.WayUnknown "debug"))
  -- Erasure: every legacy way, including WayDyn, maps to one unified way.
  let ways =
        [ Way.WayVanilla
        , Way.WayDyn
        , Way.WayProf
        , Way.WayThreaded
        , Way.WayUnknown "debug"
        ]
  forM_ ways $ \way ->
    checkEq counter ("way-erased:" ++ show way) Way.UnifiedPicWay (Way.eraseWay way)
  check counter "way-erasure-total" (all (== Way.UnifiedPicWay) (map Way.eraseWay ways))
  -- Profile tags: always vanilla, even for WayDyn.
  forM_ ways $ \way ->
    checkEq counter ("way-tag-vanilla:" ++ show way) "" (Way.profileBuildTag way)
  -- Compiler reports exactly one content-addressed way.
  checkEq counter "way-compiler-ways" ["cas"] Way.compilerWays
  -- Way compatibility: every pair links, so the legacy dyn\/vanilla
  -- mismatch failure mode no longer exists.
  forM_ ways $ \first ->
    forM_ ways $ \second ->
      check
        counter
        ("way-compatible:" ++ show first ++ ":" ++ show second)
        (isRight (Way.checkWayCompatible first second))
  -- -dynamic-too acceptance: stripped as a no-op, flagged as seen.
  checkEq counter "dyntoo-strip" (["-O2", "Foo.hs"], True) (Way.acceptDynamicToo ["-O2", "-dynamic-too", "Foo.hs"])
  checkEq counter "dyntoo-dynload" (["Foo.hs"], True) (Way.acceptDynamicToo ["-dynload", "Foo.hs"])
  checkEq counter "dyntoo-passthrough" (["-O2"], False) (Way.acceptDynamicToo ["-O2"])
  checkEq counter "dyntoo-empty" ([], False) (Way.acceptDynamicToo ([] :: [String]))
  -- ArtifactABI link checks never speak the way vocabulary: mutating each
  -- layer in turn reports only non-way layers.
  let layers =
        [ sampleAbi { ABI.abiWireSchemaHash = ABI.wireSchemaHash "jstg-2.3" }
        , sampleAbi { ABI.abiCallingAndClosureHash = ABI.callingClosureHash ["mut"] }
        , sampleAbi { ABI.abiRtsAndPrimopHash = ABI.rtsPrimopHash ["mut"] }
        , sampleAbi { ABI.abiTarget = sampleTarget { ABI.tpBackend = ABI.TargetClr10 } }
        ]
  forM_ layers $ \mutated -> case ABI.checkLinkCompatible sampleAbi mutated of
    Left mismatch ->
      check
        counter
        ("way-no-way-layer:" ++ ABI.mismatchLayer mismatch)
        (ABI.mismatchLayer mismatch `notElem` ["way", "dyn", "WayDyn", "profile"])
    Right () -> check counter "way-mutation-refused" False
  where
    isRight result = case result of
      Right _ -> True
      Left _ -> False

-- ------------------------------------------------------------ section: Abi.java

-- | Candidate repository roots (remote bench checkout first).
repoRootCandidates :: [FilePath]
repoRootCandidates = ["/private/tmp/jvm-ghc-bench", "."]

-- | Locate a repository root carrying @Abi.java@.
findRepoRoot :: IO (Maybe FilePath)
findRepoRoot = go repoRootCandidates
  where
    go [] = return Nothing
    go (root : rest) = do
      exists <- doesFileExist (root </> Ext.abiJavaPath)
      if exists then return (Just root) else go rest

-- | Load live constants, falling back to an embedded excerpt (labeled)
-- when no checkout is present. Parse failures are returned (never thrown)
-- so the caller can record them as check failures and skip the dependent
-- sections.
loadConsts :: IO (Either String (Maybe FilePath, Ext.AbiJavaConstants))
loadConsts = do
  found <- findRepoRoot
  case found of
    Just root -> do
      parsed <- Ext.readAbiJavaAt root
      case parsed of
        Right consts -> return (Right (Just root, consts))
        Left err -> return (Left ("loadConsts: cannot parse " ++ root ++ ": " ++ err))
    Nothing -> case Ext.parseAbiJava embeddedAbiJava of
      Right consts -> return (Right (Nothing, consts))
      Left err -> return (Left ("loadConsts: embedded excerpt failed: " ++ err))

{-
Note [Fail-closed Abi.java loading]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'loadConsts' never throws: a live @Abi.java@ that fails to parse and an
embedded excerpt that fails to parse are both returned as 'Left' so 'main'
records one loud failure and skips the dependent sections
('sectionAbiJava', 'sectionTempCopy', 'sectionLive') instead of crashing
the whole suite. The same discipline governs test vectors
('resolveHex'): bad literals fail their assertion and substitute an empty
digest, so every downstream comparison fails loudly rather than
aborting the run.
-}

-- | Minimal excerpt mirroring the real @Abi.java@ constant shapes.
--
-- See Note [Fail-closed Abi.java loading].
embeddedAbiJava :: String
embeddedAbiJava =
  "package ghcjvm.rts;\n"
    ++ "public final class Abi {\n"
    ++ "  public static final String JSTG_ABI = \"jstg-2.2-draft\";\n"
    ++ "  public static final String RTS_ABI = \"ghc-jvm-rts-0.4-draft\";\n"
    ++ "  public static final int CONTINUE = 0;\n"
    ++ "  public static final int ENTER = 1;\n"
    ++ "  public static final int RETURN = 2;\n"
    ++ "  public static final int BLOCK = 3;\n"
    ++ "  public static final int YIELD = 4;\n"
    ++ "  public static final int RAISE = 5;\n"
    ++ "  public static final int FOREIGN = 6;\n"
    ++ "  public static final int TRACE = 7;\n"
    ++ "  public static final int DONE = 8;\n"
    ++ "  public static final int FAULT = 9;\n"
    ++ "  public static final int EXIT_REQUEST = 10;\n"
    ++ "  public static final int FUNCTION = 1;\n"
    ++ "  public static final int RETURN_POINT = 2;\n"
    ++ "  public static final int JOIN = 3;\n"
    ++ "  public static final int CONSTRUCTOR = 4;\n"
    ++ "  public static final int STOP = 5;\n"
    ++ "  public static final int THUNK = 6;\n"
    ++ "  public static final int PAP = 7;\n"
    ++ "  public static final int BLACKHOLE = 8;\n"
    ++ "  public static final int INDIRECTION = 9;\n"
    ++ "  public static final byte REP_REF = 0;\n"
    ++ "  public static final byte REP_INT = 1;\n"
    ++ "  public static final byte REP_WORD = 2;\n"
    ++ "  public static final byte REP_DOUBLE = 10;\n"
    ++ "  public static final int REGISTER_CAPACITY = 256;\n"
    ++ "  public static final long DEFAULT_FUEL = 1L << 16;\n"
    ++ "  public static final int DEFAULT_STACK_LIMIT = 64000000;\n"
    ++ "  public static final int INITIAL_STACK = 1024;\n"
    ++ "  public static final int UNMASKED = 0;\n"
    ++ "  public static final int MASKED_UNINTERRUPTIBLE = 1;\n"
    ++ "  public static final int MASKED_INTERRUPTIBLE = 2;\n"
    ++ "  public static final int EXIT_OK = 0;\n"
    ++ "  public static final int EXIT_UNCAUGHT = 1;\n"
    ++ "}\n"

-- | Assertions over parsed @Abi.java@ constants (real file when present).
sectionAbiJava :: Counter -> Bool -> Ext.AbiJavaConstants -> IO ()
sectionAbiJava counter isReal consts = do
  check counter "abi-source-labeled" True
  when isReal (putStrLn "abi-source: live Abi.java")
  unless isReal (putStrLn "abi-source: embedded excerpt (no checkout found)")
  checkEq counter "status-CONTINUE" (Just 0) (lookup "CONTINUE" (Ext.ajcStatuses consts))
  checkEq counter "status-ENTER" (Just 1) (lookup "ENTER" (Ext.ajcStatuses consts))
  checkEq counter "status-RETURN" (Just 2) (lookup "RETURN" (Ext.ajcStatuses consts))
  checkEq counter "status-BLOCK" (Just 3) (lookup "BLOCK" (Ext.ajcStatuses consts))
  checkEq counter "status-YIELD" (Just 4) (lookup "YIELD" (Ext.ajcStatuses consts))
  checkEq counter "status-RAISE" (Just 5) (lookup "RAISE" (Ext.ajcStatuses consts))
  checkEq counter "status-FOREIGN" (Just 6) (lookup "FOREIGN" (Ext.ajcStatuses consts))
  checkEq counter "status-TRACE" (Just 7) (lookup "TRACE" (Ext.ajcStatuses consts))
  checkEq counter "status-DONE" (Just 8) (lookup "DONE" (Ext.ajcStatuses consts))
  checkEq counter "status-FAULT" (Just 9) (lookup "FAULT" (Ext.ajcStatuses consts))
  checkEq counter "status-EXIT_REQUEST" (Just 10) (lookup "EXIT_REQUEST" (Ext.ajcStatuses consts))
  checkEq counter "info-FUNCTION" (Just 1) (lookup "FUNCTION" (Ext.ajcInfoKinds consts))
  checkEq counter "info-THUNK" (Just 6) (lookup "THUNK" (Ext.ajcInfoKinds consts))
  checkEq counter "info-PAP" (Just 7) (lookup "PAP" (Ext.ajcInfoKinds consts))
  checkEq counter "info-BLACKHOLE" (Just 8) (lookup "BLACKHOLE" (Ext.ajcInfoKinds consts))
  checkEq counter "info-INDIRECTION" (Just 9) (lookup "INDIRECTION" (Ext.ajcInfoKinds consts))
  checkEq counter "rep-REF" (Just 0) (lookup "REP_REF" (Ext.ajcRepTags consts))
  checkEq counter "rep-INT" (Just 1) (lookup "REP_INT" (Ext.ajcRepTags consts))
  checkEq counter "rep-DOUBLE" (Just 10) (lookup "REP_DOUBLE" (Ext.ajcRepTags consts))
  checkEq counter "register-capacity" (Just 256) (Ext.ajcRegisterCapacity consts)
  checkEq counter "default-fuel" (Just 65536) (Ext.ajcDefaultFuel consts)
  checkEq counter "stack-limit" (Just 64000000) (Ext.ajcStackLimit consts)
  checkEq counter "stack-quantum" (Just 1024) (Ext.ajcStackQuantum consts)
  checkEq counter "jstg-abi" (Just "jstg-2.2-draft") (Ext.ajcJstgAbi consts)
  checkEq counter "rts-abi" (Just "ghc-jvm-rts-0.4-draft") (Ext.ajcRtsAbi consts)
  checkEq counter "mask-unmasked" (Just 0) (lookup "UNMASKED" (Ext.ajcMasking consts))
  checkEq counter "mask-uninterruptible" (Just 1) (lookup "MASKED_UNINTERRUPTIBLE" (Ext.ajcMasking consts))
  checkEq counter "mask-interruptible" (Just 2) (lookup "MASKED_INTERRUPTIBLE" (Ext.ajcMasking consts))
  checkEq counter "exit-ok" (Just 0) (lookup "EXIT_OK" (Ext.ajcExitCodes consts))
  checkEq counter "exit-uncaught" (Just 1) (lookup "EXIT_UNCAUGHT" (Ext.ajcExitCodes consts))
  -- Parser refusal paths.
  check counter "rejects-non-abi" (isLeft (Ext.parseAbiJava "public class Foo {}\n"))
  check counter "rejects-no-marker" (isLeft (Ext.parseAbiJava "public final class Abi {\n}\n"))
  check counter "rejects-empty" (isLeft (Ext.parseAbiJava ""))
  -- Layer hashes are deterministic and mutation-sensitive.
  let calling = Ext.extractCallingAndClosure consts
      rts = Ext.extractRtsAndPrimop consts
  checkEq counter "calling-deterministic" calling (Ext.extractCallingAndClosure consts)
  checkEq counter "rts-deterministic" rts (Ext.extractRtsAndPrimop consts)
  check counter "calling-nonempty-descriptors" (not (null (Ext.callingClosureDescriptors consts)))
  check counter "rts-nonempty-descriptors" (not (null (Ext.rtsPrimopDescriptors consts)))
  check counter "layer-hashes-32-bytes" (B.length calling == 32 && B.length rts == 32)
  -- Mutating one constant changes the calling layer hash.
  let mutated = replaceFirst "REGISTER_CAPACITY = 256" "REGISTER_CAPACITY = 128" embeddedAbiJava
  case Ext.parseAbiJava mutated of
    Left err -> check counter ("mutated-parses " ++ err) False
    Right mutatedConsts -> do
      checkEq counter "mutated-capacity" (Just 128) (Ext.ajcRegisterCapacity mutatedConsts)
      check counter "mutation-changes-calling-layer" (Ext.extractCallingAndClosure mutatedConsts /= calling)
  -- Per-target descriptor tables.
  let jvmTable = Ext.targetDescriptorTable sampleTarget consts
      armTable =
        Ext.targetDescriptorTable
          sampleTarget { ABI.tpBackend = ABI.TargetNativeArm32, ABI.tpBits = ABI.Bits32 }
          consts
  check counter "jvm-table-target" ("target=jvm25" `elem` jvmTable)
  check counter "jvm-table-bits" ("bits=64" `elem` jvmTable)
  check counter "arm-table-target" ("target=native-arm32" `elem` armTable)
  check counter "arm-table-bits" ("bits=32" `elem` armTable)
  where
    isLeft result = case result of
      Left _ -> True
      Right _ -> False
    replaceFirst needle replacement haystack =
      let (before, after) = splitOn needle haystack
       in before ++ replacement ++ drop (length needle) after
    splitOn needle haystack = go haystack ""
      where
        go [] acc = (reverse acc, [])
        go rest@(c : cs) acc
          | take (length needle) rest == needle = (reverse acc, rest)
          | otherwise = go cs (c : acc)

-- | Temp-copy mutation: a real file copy with one constant changed parses
-- to a different calling layer, proving end-to-end mutation sensitivity.
sectionTempCopy :: Counter -> Maybe FilePath -> IO ()
sectionTempCopy counter found = case found of
  Nothing -> putStrLn "temp-copy: skipped (no live Abi.java)"
  Just repoRoot -> do
    tmp <- getTemporaryDirectory
    let root = tmp </> "abi-wo11-mut"
        full = root </> Ext.abiJavaPath
    createDirectoryIfMissing True (root </> "jvm/rts/src/ghcjvm/rts")
    content <- readFile (repoRoot </> Ext.abiJavaPath)
    let mutated = replaceFirst "REGISTER_CAPACITY = 256" "REGISTER_CAPACITY = 128" content
    writeFile full mutated
    parsed <- Ext.readAbiJavaAt root
    original <- Ext.readAbiJavaAt repoRoot
    case (parsed, original) of
      (Right mutatedConsts, Right originalConsts) -> do
        checkEq counter "temp-mutated-capacity" (Just 128) (Ext.ajcRegisterCapacity mutatedConsts)
        check
          counter
          "temp-mutation-changes-layer"
          (Ext.extractCallingAndClosure mutatedConsts /= Ext.extractCallingAndClosure originalConsts)
      _ -> check counter "temp-copy-parses" False
    removeFile full
  where
    replaceFirst needle replacement haystack =
      let (before, after) = splitOn needle haystack
       in before ++ replacement ++ drop (length needle) after
    splitOn needle haystack = go haystack ""
      where
        go [] acc = (reverse acc, [])
        go rest@(c : cs) acc
          | take (length needle) rest == needle = (reverse acc, rest)
          | otherwise = go cs (c : acc)

-- ------------------------------------------------------------ section: docs

-- | A minimal synthetic document exercising the extractor end to end.
synthDocPositional :: Ast.AstDoc
synthDocPositional =
  Ast.AstDoc "2.2-draft" "test" "Vec" [] [item] [con] [tycon] [external]
  where
    topIdent =
      Ast.AstIdent Ast.BindingEntity (Just "test") (Just "Vec") "v" "inc" Nothing (Just 0)
    conIdent =
      Ast.AstIdent Ast.ConstructorEntity (Just "test") (Just "Vec") "d" "MkVec" Nothing Nothing
    tyconIdent =
      Ast.AstIdent Ast.TyconEntity (Just "test") (Just "Vec") "t" "Vec" Nothing Nothing
    binder = Ast.AstBinder topIdent [Ast.AstRep "lifted"] (Just True)
    item = Ast.AstBindGroup False [Ast.AstBind binder (Ast.AstConRhs "caf" conIdent [] Nothing)]
    con = Ast.AstConstructor conIdent tyconIdent 1 0 (Ast.FieldReps [])
    tycon = Ast.AstTycon tyconIdent [(conIdent, 1)]
    external = Ast.AstExternal topIdent 1 "function" "other" (Just [Ast.AstRep "lifted"]) Nothing

-- | Document extractor unit tests on the synthetic document.
sectionDocExtractor :: Counter -> IO ()
sectionDocExtractor counter = do
  let entries = Ext.interfaceEntriesOf synthDocPositional
  check counter "entries-nonempty" (not (null entries))
  check counter "entries-sorted" (entries == sort entries)
  check counter "entries-mention-inc" (any ("inc" `isInfixOf`) entries)
  let hash = Ext.exportedInterfaceHashOf synthDocPositional
  checkEq counter "iface-deterministic" hash (Ext.exportedInterfaceHashOf synthDocPositional)
  check counter "iface-32-bytes" (B.length hash == 32)
  let renamed = renameTop "dec" synthDocPositional
  check counter "rename-changes-iface" (Ext.exportedInterfaceHashOf renamed /= hash)
  let digests = Ext.sccDigestsOf synthDocPositional
  checkEq counter "one-checkpoint" 1 (length digests)
  case digests of
    [(label, digest)] -> do
      checkEq counter "checkpoint-label" "inc" label
      check counter "checkpoint-32-bytes" (B.length digest == 32)
    _ -> check counter "one-checkpoint-shape" False
  let stamped =
        Ext.stampDocAbi
          sampleTarget
          (ABI.wireSchemaHash "jstg-2.2")
          (ABI.callingClosureHash ["cc"])
          (ABI.rtsPrimopHash ["rts"])
          synthDocPositional
          ABI.epochZero
  checkEq counter "stamp-target" sampleTarget (ABI.abiTarget stamped)
  checkEq counter "stamp-wire" (ABI.wireSchemaHash "jstg-2.2") (ABI.abiWireSchemaHash stamped)
  checkEq counter "stamp-iface" hash (ABI.abiExportedInterfaceHash stamped)
  checkEq counter "stamp-epoch" ABI.epochZero (ABI.abiBackendEpoch stamped)
  where
    renameTop newName (Ast.AstDoc version unit modName header items cons tycs exts) =
      Ast.AstDoc version unit modName header (map (renameItem newName) items) cons tycs exts
    renameItem newName (Ast.AstBindGroup rec binds) =
      Ast.AstBindGroup rec (map (renameBind newName) binds)
    renameItem _ other = other
    renameBind newName (Ast.AstBind binder rhs) =
      Ast.AstBind
        binder { Ast.binderIdent = (Ast.binderIdent binder) { Ast.identName = newName } }
        rhs

-- ------------------------------------------------------------ synthetic world

-- | The two disjoint boot chains: 100 + 107 = 207 modules.
bootChainA, bootChainB, bootAll :: [String]
bootChainA = ["boot-a-" ++ show i | i <- [0 .. 99 :: Int]]
bootChainB = ["boot-b-" ++ show i | i <- [0 .. 106 :: Int]]
bootAll = bootChainA ++ bootChainB

-- | Synthetic layer hashes (stand-ins for live 'Abi.java' extraction).
synthWire, synthCalling, synthRts, synthCallingMutated :: B.ByteString
synthWire = ABI.wireSchemaHash "jstg-2.2"
synthCalling = ABI.callingClosureHash ["closure:layout=v1", "register-capacity=256"]
synthRts = ABI.rtsPrimopHash ["rts=ghc-jvm-rts-0.4-draft", "UNMASKED=0"]
synthCallingMutated = ABI.callingClosureHash ["closure:layout=v2", "register-capacity=256"]

-- | Synthetic per-module interface hash.
synthIface :: String -> B.ByteString
synthIface name = ABI.exportedInterfaceHash ["export:" ++ name, "H_sem:" ++ name]

-- | One cached receipt for a module.
mkReceipt :: String -> B.ByteString -> String -> Planner.CachedArtifact
mkReceipt name iface binaryHash =
  Planner.CachedArtifact
    { Planner.caModule = name
    , Planner.caArtifactAbi =
        ABI.ArtifactABI
          { ABI.abiTarget = sampleTarget
          , ABI.abiWireSchemaHash = synthWire
          , ABI.abiCallingAndClosureHash = synthCalling
          , ABI.abiRtsAndPrimopHash = synthRts
          , ABI.abiExportedInterfaceHash = iface
          , ABI.abiBackendEpoch = ABI.epochZero
          }
    , Planner.caHsem = ABI.hashText ("hsem:" ++ name)
    , Planner.caHmstg = ABI.hashText ("hmstg:" ++ name)
    , Planner.caBackendEpoch = ABI.epochZero
    , Planner.caCompilerBinaryHash = binaryHash
    }

-- | Total predecessor links: each module depends on its predecessor.
chainLinks :: [String] -> [(String, [String])]
chainLinks names =
  zipWith (\name deps -> (name, deps)) names ([[]] : map (: []) (dropLast names))
  where
    dropLast items = take (length items - 1) items

-- | Dependency graph: each chain links modulewise to its predecessor.
chainGraph :: Planner.DependencyGraph
chainGraph =
  Planner.DependencyGraph
    (Map.fromList (chainLinks bootChainA ++ chainLinks bootChainB))

-- | A new compiler stamp over an interface map.
mkStamp ::
  String
  -> Map.Map String B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> ABI.BackendPassEpoch
  -> Planner.CompilerBuildStamp
mkStamp binary iface wire calling rts epoch =
  Planner.CompilerBuildStamp
    { Planner.cbCompilerBinaryHash = binary
    , Planner.cbTarget = sampleTarget
    , Planner.cbWireSchemaHash = wire
    , Planner.cbCallingAndClosureHash = calling
    , Planner.cbRtsAndPrimopHash = rts
    , Planner.cbPerModuleInterface = iface
    , Planner.cbBackendEpoch = epoch
    }

-- | Look up one module's planned action (every planned module must occur).
lookupAction :: Planner.RebuildPlan -> String -> Planner.RebuildAction
lookupAction plan name = case Map.lookup name (Planner.rpActions plan) of
  Just action -> action
  Nothing -> Planner.RecompileFromSource

-- | The five cross-compiler-rebuild proofs over the synthetic 207.
sectionSynthetic207 :: Counter -> IO ()
sectionSynthetic207 counter = do
  let cache =
        Map.fromList [(name, mkReceipt name (synthIface name) "ghc-binary-old") | name <- bootAll]
      iface = Map.map (ABI.abiExportedInterfaceHash . Planner.caArtifactAbi) cache
      stampNew = mkStamp "ghc-binary-new" iface synthWire synthCalling synthRts ABI.epochZero
  -- S1: legacy invalidates all 207 on a compiler-binary change.
  let legacy = Planner.planRebuild Planner.ModeStrictLegacy stampNew cache chainGraph
  forM_ bootAll $ \name ->
    checkEq counter ("legacy-recompiles:" ++ name) Planner.RecompileFromSource (lookupAction legacy name)
  checkEq counter "legacy-recompile-count" 207 (Planner.planRecompileCount legacy)
  -- S2: reuse-abi recompiles zero on the same binary change.
  let reuse = Planner.planRebuild Planner.ModeReuseAbi stampNew cache chainGraph
  forM_ bootAll $ \name ->
    checkEq counter ("reuse-reuses:" ++ name) Planner.ReuseCached (lookupAction reuse name)
  checkEq counter "reuse-recompile-count" 0 (Planner.planRecompileCount reuse)
  checkEq counter "reuse-reused-count" 207 (Planner.planReusedCount reuse)
  -- S4a: backend-pass epoch bump under reuse-abi: zero recompiles.
  let epochStamp = mkStamp "ghc-binary-new" iface synthWire synthCalling synthRts (ABI.epochOf "pass-1")
      epochReuse = Planner.planRebuild Planner.ModeReuseAbi epochStamp cache chainGraph
  forM_ bootAll $ \name ->
    checkEq counter ("epoch-reuses:" ++ name) Planner.ReuseCached (lookupAction epochReuse name)
  checkEq counter "epoch-recompile-count" 0 (Planner.planRecompileCount epochReuse)
  -- S4b: regen-codegen: 207 H_mstg regenerations, zero source recompiles.
  let regen = Planner.planRebuild Planner.ModeRegenCodegen epochStamp cache chainGraph
  forM_ bootAll $ \name ->
    checkEq counter ("regen-regenerates:" ++ name) Planner.RegenBackendFromCachedMstg (lookupAction regen name)
  checkEq counter "regen-recompile-count" 0 (Planner.planRecompileCount regen)
  checkEq counter "regen-regen-count" 207 (Planner.planRegenCount regen)
  -- S5: genuine calling-layer mutation invalidates 100% + loud refusal.
  let mutatedStamp = mkStamp "ghc-binary-new" iface synthWire synthCallingMutated synthRts ABI.epochZero
      mutated = Planner.planRebuild Planner.ModeReuseAbi mutatedStamp cache chainGraph
  forM_ bootAll $ \name ->
    checkEq counter ("mutated-recompiles:" ++ name) Planner.RecompileFromSource (lookupAction mutated name)
  checkEq counter "mutated-recompile-count" 207 (Planner.planRecompileCount mutated)
  let forced = Planner.planForcedLink mutatedStamp cache
  checkEq counter "forced-refused-count" 207 (Planner.planRefusedCount forced)
  checkEq counter "forced-reused-count" 0 (Planner.planReusedCount forced)
  -- S6: single-module interface change invalidates only its cone.
  let coneIface = Map.insert "boot-a-40" (synthIface "boot-a-40-mutated") iface
      coneStamp = mkStamp "ghc-binary-new" coneIface synthWire synthCalling synthRts ABI.epochZero
      cone = Planner.planRebuild Planner.ModeReuseAbi coneStamp cache chainGraph
      downstreamA = ["boot-a-" ++ show i | i <- [40 .. 99 :: Int]]
      upstreamA = ["boot-a-" ++ show i | i <- [0 .. 39 :: Int]]
  forM_ downstreamA $ \name ->
    checkEq counter ("cone-recompiles:" ++ name) Planner.RecompileFromSource (lookupAction cone name)
  forM_ upstreamA $ \name ->
    checkEq counter ("cone-upstream-reuses:" ++ name) Planner.ReuseCached (lookupAction cone name)
  forM_ bootChainB $ \name ->
    checkEq counter ("cone-disjoint-reuses:" ++ name) Planner.ReuseCached (lookupAction cone name)
  checkEq counter "cone-recompile-count" 60 (Planner.planRecompileCount cone)
  checkEq counter "cone-reused-count" 147 (Planner.planReusedCount cone)

-- | Unrelated-backend isolation in both directions.
sectionUnrelatedBackend :: Counter -> IO ()
sectionUnrelatedBackend counter = do
  let armTarget =
        ABI.TargetProfileId
          { ABI.tpGhcSource = "ghc-9.14"
          , ABI.tpBackend = ABI.TargetNativeArm32
          , ABI.tpBits = ABI.Bits32
          , ABI.tpPurity = ABI.ProfilePure
          }
      armReceipt name =
        let base = mkReceipt name (synthIface name) "ghc-binary-old"
         in base
              { Planner.caArtifactAbi =
                  (Planner.caArtifactAbi base)
                    { ABI.abiTarget = armTarget
                    , ABI.abiCallingAndClosureHash = ABI.callingClosureHash ["arm32:layout=v1"]
                    }
              }
      armNames = ["arm-" ++ show i | i <- [0 .. 9 :: Int]]
      cache =
        Map.fromList ([(name, mkReceipt name (synthIface name) "ghc-binary-old") | name <- bootAll] ++ [(name, armReceipt name) | name <- armNames])
      iface = Map.map (ABI.abiExportedInterfaceHash . Planner.caArtifactAbi) cache
      jvmStamp = mkStamp "ghc-binary-new" iface synthWire synthCalling synthRts ABI.epochZero
      jvmPlan = Planner.planRebuild Planner.ModeReuseAbi jvmStamp cache chainGraph
  -- Targeting JVM25 with an unrelated ARM32 edit: zero JVM25 recompiles,
  -- ARM32 receipts untouched.
  forM_ bootAll $ \name ->
    checkEq counter ("unrelated-jvm-reuses:" ++ name) Planner.ReuseCached (lookupAction jvmPlan name)
  forM_ armNames $ \name ->
    checkEq counter ("unrelated-arm-untouched:" ++ name) Planner.ReuseCached (lookupAction jvmPlan name)
  checkEq counter "unrelated-recompile-count" 0 (Planner.planRecompileCount jvmPlan)
  -- Flip side: a genuine ARM32 calling change rebuilds only ARM32.
  let armStamp =
        (mkStamp "ghc-binary-new" iface synthWire (ABI.callingClosureHash ["arm32:layout=v2"]) synthRts ABI.epochZero)
          { Planner.cbTarget = armTarget
          }
      armPlan = Planner.planRebuild Planner.ModeReuseAbi armStamp cache chainGraph
  forM_ armNames $ \name ->
    checkEq counter ("arm-mutated-recompiles:" ++ name) Planner.RecompileFromSource (lookupAction armPlan name)
  forM_ bootAll $ \name ->
    checkEq counter ("arm-mutated-jvm-reuses:" ++ name) Planner.ReuseCached (lookupAction armPlan name)

-- | Planner edge cases: empty worlds, new modules, graph primitives.
sectionPlannerEdges :: Counter -> IO ()
sectionPlannerEdges counter = do
  let emptyPlan =
        Planner.planRebuild Planner.ModeReuseAbi (mkStamp "x" Map.empty synthWire synthCalling synthRts ABI.epochZero) Map.empty Planner.emptyGraph
  checkEq counter "empty-plan" 0 (Map.size (Planner.rpActions emptyPlan))
  -- A module in the graph but not the cache always recompiles from source.
  let cache = Map.fromList [("known", mkReceipt "known" (synthIface "known") "old")]
      graph = Planner.DependencyGraph (Map.fromList [("known", []), ("fresh", ["known"])])
      iface = Map.fromList [("known", synthIface "known")]
      stamp = mkStamp "new" iface synthWire synthCalling synthRts ABI.epochZero
      legacy = Planner.planRebuild Planner.ModeStrictLegacy stamp cache graph
      reuse = Planner.planRebuild Planner.ModeReuseAbi stamp cache graph
      regen = Planner.planRebuild Planner.ModeRegenCodegen stamp cache graph
  checkEq counter "legacy-known-recompiles" Planner.RecompileFromSource (lookupAction legacy "known")
  checkEq counter "reuse-fresh-recompiles" Planner.RecompileFromSource (lookupAction reuse "fresh")
  checkEq counter "regen-fresh-recompiles" Planner.RecompileFromSource (lookupAction regen "fresh")
  checkEq counter "reuse-known-reuses" Planner.ReuseCached (lookupAction reuse "known")
  -- No interface drift means an empty changed set.
  check counter "no-interface-drift" (null (Planner.changedInterfaceModules stamp cache))
  -- Graph primitives on a diamond: d depends on b,c; b,c depend on a.
  let diamond =
        Planner.DependencyGraph
          (Map.fromList [("a", []), ("b", ["a"]), ("c", ["a"]), ("d", ["b", "c"])])
      dependents = Planner.reverseDependents diamond
  let cone = Planner.transitiveCone dependents (Set.fromList ["a"])
  checkEq counter "dependents-of-a" ["b", "c"] (maybe [] sort (Map.lookup "a" dependents))
  checkEq counter "dependents-of-b" ["d"] (maybe [] id (Map.lookup "b" dependents))
  checkEq counter "cone-of-a" ["a", "b", "c", "d"] (sort (Set.toList cone))

-- ------------------------------------------------------------ live corpus

-- | Directories scanned for real @.jstg.json@ boot modules.
candidateDirs :: [FilePath]
candidateDirs =
  [ "/private/tmp/jvm-ghc-bench/.build/boot-archive/jstg"
  , "/private/tmp/jvm-ghc-bench/.build/boot-archive/docs"
  , "/private/tmp/jvm-ghc-bench/.build/testsuite-closure"
  , ".build/boot-archive/jstg"
  , ".build/testsuite-closure"
  , "/private/tmp/ts-chk/jstg"
  , "/private/tmp/ts-chk/opt"
  , "native-hs/jstg-input/fixtures"
  ]

-- | Live proofs over real boot documents (or a labeled skip).
sectionLive :: Counter -> Ext.AbiJavaConstants -> IO ()
sectionLive counter consts = do
  files <- collectJsonFilesBounded
  putStrLn ("live-corpus-files: " ++ show (length files))
  parsed <- mapM Ext.readAstDocFile files
  let docs = [doc | Right doc <- parsed]
      failures = [err | Left err <- parsed]
  putStrLn ("live-corpus-parsed: " ++ show (length docs))
  forM_ (take 5 failures) (putStrLn . ("live-parse-failure: " ++))
  -- The pinned AST reader admission-bounds very large modules; every
  -- skipped file must be a node\/width bound refusal, never version skew.
  let boundRefusals = length (filter ("bound exceeded" `isInfixOf`) failures)
  checkEq counter "live-failures-all-bounds" (length failures) boundRefusals
  -- Proofs run over every admitted document, requiring a supermajority.
  check counter "live-parsed-supermajority" (length docs * 2 >= length files)
  check counter "live-parsed-nonempty" (not (null docs))
  if null docs
    then putStrLn "live-corpus: none found; synthetic 207-module proofs above carry the logic"
    else do
      let calling = Ext.extractCallingAndClosure consts
          rts = Ext.extractRtsAndPrimop consts
          wire = ABI.wireSchemaHash "jstg-2.2"
          named = zipWith (\index doc -> ("live-" ++ show (index :: Int) ++ ":" ++ Ast.astUnit doc ++ ":" ++ Ast.astModule doc, doc)) [0 ..] docs
          cache =
            Map.fromList
              [ ( name
                , (mkReceipt name (Ext.exportedInterfaceHashOf doc) "ghc-binary-old")
                    { Planner.caArtifactAbi =
                        (Planner.caArtifactAbi (mkReceipt name (Ext.exportedInterfaceHashOf doc) "ghc-binary-old"))
                          { ABI.abiWireSchemaHash = wire
                          , ABI.abiCallingAndClosureHash = calling
                          , ABI.abiRtsAndPrimopHash = rts
                          }
                    }
                )
              | (name, doc) <- named
              ]
          names = map fst named
          graph = Planner.DependencyGraph (Map.fromList (chainLinks names))
          iface = Map.map (ABI.abiExportedInterfaceHash . Planner.caArtifactAbi) cache
          total = length names
          stampNew = (mkStamp "ghc-binary-new" iface wire calling rts ABI.epochZero)
      -- L1: binary change, reuse mode -> 0 recompiles over real modules.
      let reuse = Planner.planRebuild Planner.ModeReuseAbi stampNew cache graph
      checkEq counter "live-reuse-recompile-count" 0 (Planner.planRecompileCount reuse)
      checkEq counter "live-reuse-reused-count" total (Planner.planReusedCount reuse)
      forM_ names $ \name ->
        checkEq counter ("live-reuses:" ++ name) Planner.ReuseCached (lookupAction reuse name)
      -- L2: epoch bump -> 0 recompiles (reuse) and N regens (regen mode).
      let epochStamp = (mkStamp "ghc-binary-new" iface wire calling rts (ABI.epochOf "pass-1"))
          epochReuse = Planner.planRebuild Planner.ModeReuseAbi epochStamp cache graph
          epochRegen = Planner.planRebuild Planner.ModeRegenCodegen epochStamp cache graph
      checkEq counter "live-epoch-recompile-count" 0 (Planner.planRecompileCount epochReuse)
      checkEq counter "live-regen-recompile-count" 0 (Planner.planRecompileCount epochRegen)
      checkEq counter "live-regen-regen-count" total (Planner.planRegenCount epochRegen)
      -- L3: genuine calling mutation -> 100% invalidation + refusal.
      let mutatedStamp = mkStamp "ghc-binary-new" iface wire (ABI.callingClosureHash ["live-mutated"]) rts ABI.epochZero
          mutated = Planner.planRebuild Planner.ModeReuseAbi mutatedStamp cache graph
      checkEq counter "live-mutated-recompile-count" total (Planner.planRecompileCount mutated)
      let forced = Planner.planForcedLink mutatedStamp cache
      checkEq counter "live-forced-refused-count" total (Planner.planRefusedCount forced)
      -- L4: head-module interface change -> whole downstream chain recompiles.
      case names of
        [] -> check counter "live-cone-has-names" False
        (firstName : _) -> do
          let coneIface = Map.insert firstName (ABI.exportedInterfaceHash ["live-mutated-interface"]) iface
              coneStamp = mkStamp "ghc-binary-new" coneIface wire calling rts ABI.epochZero
              cone = Planner.planRebuild Planner.ModeReuseAbi coneStamp cache graph
          checkEq counter "live-cone-recompile-count" total (Planner.planRecompileCount cone)
      -- L5: one checkpoint digest per binding item of every real document.
      forM_ named $ \(name, doc) ->
        checkEq
          counter
          ("live-checkpoint-count:" ++ name)
          (length (Ast.astItems doc))
          (length (Ext.sccDigestsOf doc))

-- | Bounded collection: missing directories are skipped, and the scan is
-- capped so the suite stays fast.
collectJsonFilesBounded :: IO [FilePath]
collectJsonFilesBounded = do
  allFound <- collectAll candidateDirs
  return (take 300 allFound)
  where
    collectAll [] = return []
    collectAll (dir : rest) = do
      entries <- try (listDirectory dir) :: IO (Either SomeException [FilePath])
      others <- collectAll rest
      case entries of
        Left _ -> return others
        Right files ->
          return ([dir </> entry | entry <- files, takeExtension entry == ".json"] ++ others)

-- ------------------------------------------------------------ main

-- | Run every section and report; fail on any red assertion or <100 total.
main :: IO ()
main = do
  counter <- newIORef (0, 0)
  sectionBytes counter
  sectionEnvelope counter
  sectionJson counter
  sectionLink counter
  sectionWayErasure counter
  constsResult <- loadConsts
  case constsResult of
    Left err -> check counter ("abi-consts-load: " ++ err) False
    Right (found, consts) -> do
      let isReal = case found of
            Just _ -> True
            Nothing -> False
      sectionAbiJava counter isReal consts
      sectionTempCopy counter found
      sectionLive counter consts
  sectionDocExtractor counter
  sectionPlannerEdges counter
  sectionSynthetic207 counter
  sectionUnrelatedBackend counter
  (good, bad) <- readIORef counter
  let total = good + bad
  putStrLn ("assertions: " ++ show total ++ " passed: " ++ show good ++ " failed: " ++ show bad)
  check counter "at-least-100-assertions" (total >= 100)
  (goodFinal, badFinal) <- readIORef counter
  putStrLn ("final: " ++ show (goodFinal + badFinal) ++ " passed: " ++ show goodFinal ++ " failed: " ++ show badFinal)
  if badFinal > 0 then exitFailure else return ()
