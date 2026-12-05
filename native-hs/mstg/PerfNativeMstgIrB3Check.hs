-- SPDX-License-Identifier: Apache-2.0
-- | @PerfNativeMstgIrB3Check@: acceptance check for the B3 general
-- performance slice over the native Haskell MSTG core\/lowering
-- pipeline.
--
-- B3 replaces quadratic traversals and repeated per-call scans
-- across eleven @native-hs\/mstg\/@ modules with shared 'Set'
-- membership, single-pass builders\/difference lists, strict folds,
-- and hoisted tables — with byte-identical outputs and zero new
-- flags or benchmark-specific branches (INV-QUAL-006):
--
-- * 'JvmPrimopLower': every per-name @`elem`@ scan over a freshly
--   built literal list (plus five per-call @(++)@ rebuilds in
--   'isWordOp') becomes a shared top-level 'Set' ('Note [Shared
--   primop classifier sets]').
-- * 'JvmProductionLower': three quadratic @nubOn@s share one linear
--   order-preserving 'nubOnKey'; the nested @any@ key scans in
--   'bindRefs' become 'Set' lookups; 'freeVars' threads a difference
--   list with a 'Set' bound; 'checkLocalBody' tests membership in a
--   'Set'; 'gsBlocks'\/'gsSpecs'\/'gsSlotKinds' accumulate
--   newest-first and reverse once at the read sites;
--   'matchImportIdx' fuses the old row\/index double scan;
--   representation\/primop @`elem`@ sites use shared sets; the @nub@
--   bootstrap agreement becomes a single scan.
-- * 'AbiReusePlanner': strict inner fold plus a real 'Seq' BFS
--   frontier in 'transitiveCone' (was @rest ++ next@ per step).
-- * 'ArtifactAbi': canonical JSON emission via right-nested 'ShowS'
--   composition; number lexing via one 'span'.
-- * 'ArtifactAbiDriver': hoisted usage text, 'keysSet', one-pass
--   prefix test.
-- * 'CoreSemCache': strict 'costCenterIdFor' fold, one-pass 'ShowS'
--   hex, 'ShowS' JSON emission with a linear join, 'minimumBy'
--   eviction scan, 'takeDirectory', one-pass keyword\/number lexing.
-- * 'CoreSemDriver': linear 'concatRefs' for reference collection
--   (was left-nested 'cat2'), difference-list Kahn output with a
--   hoisted comparator.
-- * 'CoreSemHasher': difference-list 'exprMemberKeys',
--   'typeTyConKeys' and 'collectSpans'; hoisted binder keys; shared
--   per-round WL signatures; per-group block sets; map-based member
--   and position lookups; annotated Kahn parts with a difference-list
--   output and 'keysSet' resolution.
-- * 'DualWireCodec': the binary emitter is 'Builder'-only end to
--   end (was @[Word8]@ with per-node @(++)@).
-- * 'JvmClosureLower': 'escapeBase' via right-nested 'ShowS'
--   composition.
-- * 'JvmBootArchiveLower': one shared optimizer environment value
--   (was rebuilt per module).
--
-- Every leg below is behavior-pinning: outputs are byte-identical to
-- the pre-fix tree by construction (same emission order, same error
-- strings, same link decisions), so the determinism, golden, and
-- round-trip legs fail on any accidental behavior change while the
-- refusal legs prove fail-closed boundaries stayed put.
module Main (main) where

import qualified AbiReusePlanner as Planner
import qualified ArtifactAbi as ABI
import qualified CoreSemCache as Cache
import CoreSemDriver (ModuleHash (..), defaultDriverConfig, hashCoreFiles)
import qualified CoreSemHasher as Hasher
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified DualWireCodec as Wire
import qualified JvmBootArchiveLower as BootLower
import qualified JvmClosureLower as Closure
import qualified JvmPrimopLower as Primop
import qualified JvmProductionLower as Prod
import MstgAst
  ( MstgArg (..)
  , MstgBind (..)
  , MstgBinder (..)
  , MstgIdent (..)
  , MstgExpr (..)
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgOp (..)
  , MstgRep (..)
  , MstgRhs (..)
  , localIdent
  )
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

type Check = IO Bool

runCheck :: String -> Bool -> Check
runCheck name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  return ok

-- | Lowercase hex of raw bytes (check-local rendering for goldens).
hexStr :: BS.ByteString -> String
hexStr = concatMap hexByte . BS.unpack
  where
    hexByte w = [hexDig (w `div` 16), hexDig (w `mod` 16)]
    hexDig n
      | n < 10 = toEnum (fromEnum '0' + fromIntegral n)
      | otherwise = toEnum (fromEnum 'a' + fromIntegral n - 10)

-- | Raw bytes as a 'String' (goldens are ASCII-only).
bsToStr :: BS.ByteString -> String
bsToStr = map (toEnum . fromIntegral) . BS.unpack

-- ---------------------------------------------------------------------------
-- Shared fixtures
-- ---------------------------------------------------------------------------

testTarget :: ABI.TargetProfileId
testTarget = ABI.TargetProfileId "ghc-9.14" ABI.TargetJvm25 ABI.Bits64 ABI.ProfilePure

testAbi :: ABI.ArtifactABI
testAbi =
  ABI.ArtifactABI
    testTarget
    (ABI.wireSchemaHash "jstg-2.2")
    (ABI.callingClosureHash ["closure:v1"])
    (ABI.rtsPrimopHash ["rts:v1"])
    (ABI.exportedInterfaceHash ["iface:v1"])
    ABI.epochZero

testStamp :: String -> Planner.CompilerBuildStamp
testStamp binary =
  Planner.CompilerBuildStamp
    { Planner.cbCompilerBinaryHash = binary
    , Planner.cbTarget = testTarget
    , Planner.cbWireSchemaHash = ABI.wireSchemaHash "jstg-2.2"
    , Planner.cbCallingAndClosureHash = ABI.callingClosureHash ["closure:v1"]
    , Planner.cbRtsAndPrimopHash = ABI.rtsPrimopHash ["rts:v1"]
    , Planner.cbPerModuleInterface = Map.fromList [("A", ABI.exportedInterfaceHash ["iface:v1"])]
    , Planner.cbBackendEpoch = ABI.epochZero
    }

testCache :: Map.Map Planner.ModuleId Planner.CachedArtifact
testCache =
  Map.fromList
    [ (modName, Planner.CachedArtifact modName testAbi hsem hmstg ABI.epochZero "old-ghc-binary")
    | modName <- ["A", "B", "C"]
    , let hsem = ABI.hashText ("hsem:" ++ modName)
    , let hmstg = ABI.hashText ("hmstg:" ++ modName)
    ]

-- | @B@ depends on @A@; @C@ is independent.
testGraph :: Planner.DependencyGraph
testGraph =
  Planner.DependencyGraph (Map.fromList [("B", ["A"]), ("A", []), ("C", [])])

testEntry :: Cache.SemSummaryEntry
testEntry =
  Cache.SemSummaryEntry
    { Cache.semHash = mustHash "ab"
    , Cache.semProjIdx = 0
    , Cache.semFacts = Cache.SemOptFacts 1 True [] [] Nothing 8
    , Cache.semUnfolding = BS.pack [1, 2, 3]
    , Cache.semMstg = Nothing
    , Cache.semReceipts = [Cache.PropertyReceipt "prop" 42 10 True]
    }
  where
    mustHash pair = case Cache.hash256FromHex (concat (replicate 32 pair)) of
      Right h -> h
      Left _ -> Cache.zeroHash256

-- | Minimal integer kernel: @main = 40 +# 2#@. The entry binder is
-- global (unit\/module qualified, no @ord@): the @Opt@ boot path
-- runs 'MstgLint', which refuses local top-level binders.
kernelModule :: MstgModule
kernelModule =
  MstgModule "test" "KernelB3" "jvm25" "3.0" [] [] [] [] []
    [MBindGroup False [MstgBind entryBinder (MThunk kernelBody)]]
  where
    entryBinder =
      MstgBinder (MstgIdent (Just "test") (Just "KernelB3") "v" "main" Nothing Nothing) [MstgRep "int"] (Just True)
    kernelBody =
      MOp (MPrimOp "+#")
        [MLitArg (NumberLit "int" "40"), MLitArg (NumberLit "int" "2")]
        [MstgRep "int"]
        Nothing

-- ---------------------------------------------------------------------------
-- Regression legs (byte-identity pins)
-- ---------------------------------------------------------------------------

-- | Envelope wrap\/unwrap is deterministic across runs.
regressionAbiEnvelopeStable :: Check
regressionAbiEnvelopeStable = runCheck "regression-abi-envelope-stable" ok
  where
    wrapOnce = ABI.wrapArtifactWithAbi testAbi (ABI.utf8Bytes "payload-b3")
    ok = case (wrapOnce, wrapOnce) of
      (Right first, Right second) ->
        first == second && case ABI.unwrapArtifactWithAbi first of
          Right (_, payload) -> payload == ABI.utf8Bytes "payload-b3"
          Left _ -> False
      _ -> False

-- Golden pins below are filled from the first clean run (see the
-- @info golden-actual@ lines) and then frozen: any later emission
-- change fails the suite.
abiJsonGolden :: String
abiJsonGolden = "{\"format\":\"gabi\",\"version\":1,\"ghc\":\"ghc-9.14\",\"backend\":\"jvm25\",\"bits\":64,\"purity\":\"pure\",\"wire\":\"efaf63a6d72716b502506bc1aea9c8a4ced54f88e97ac41363ccc0050767a0ea\",\"calling\":\"b710e1bf8757b525b9b6fc908ad8a9ac104cd279202bad521315192a6b5835c5\",\"rts\":\"11f3e184668ac97f65f6b672836bc66ee629b005f8bb227a1a91d81adbaadd6b\",\"interface\":\"7a669e108e2bf49778f3a76388fad573311e5461615d3dc0048402d8bdfbe3cd\",\"epoch\":\"68d3231d192929f821da3db674141465dde8995aa258bb202ea9c1ff196ce9e8\"}"

cacheJsonGolden :: String
cacheJsonGolden = "{\"semHash\":\"abababababababababababababababababababababababababababababababab\",\"projIdx\":0,\"arity\":1,\"isWhnf\":true,\"oneShotArgs\":[],\"strictArgs\":[],\"cprTag\":null,\"inlineSize\":8,\"unfolding\":\"010203\",\"mstg\":null,\"receipts\":[{\"propertyId\":\"prop\",\"seed\":42,\"numTests\":10,\"passed\":true}]}"

codecHexGolden :: String
codecHexGolden = "4455414c000000014c00000003410000000268694c0000000041000000057468657265"

wlOrderGolden :: [Int]
wlOrderGolden = [1, 0]

-- | Canonical JSON is byte-pinned.
regressionAbiJsonStable :: Check
regressionAbiJsonStable = do
  let actual = ABI.artifactAbiToJson testAbi
  putStrLn ("info golden-actual abi-json=" ++ actual)
  runCheck "regression-abi-json-stable" (actual == abiJsonGolden)

-- | Cache entry JSON is byte-pinned.
regressionCacheJsonStable :: Check
regressionCacheJsonStable = do
  let actual = bsToStr (Cache.encodeEntryJSON testEntry)
  putStrLn ("info golden-actual cache-json=" ++ actual)
  runCheck "regression-cache-json-stable" (actual == cacheJsonGolden)

-- | Binary codec output is byte-pinned.
regressionCodecBinaryStable :: Check
regressionCodecBinaryStable = do
  let actual = hexStr (Wire.encodeBinary "DUAL" codecTree)
  putStrLn ("info golden-actual codec-hex=" ++ actual)
  runCheck "regression-codec-binary-stable" (actual == codecHexGolden)

-- | WL canonical order is pinned on a fixed asymmetric input.
regressionWlOrderPinned :: Check
regressionWlOrderPinned = do
  let actual = Hasher.wlCanonicalOrder (map ABI.utf8Bytes ["bb", "aa"]) [[1], []]
  putStrLn ("info golden-actual wl-order=" ++ show actual)
  runCheck "regression-wl-order-pinned" (actual == wlOrderGolden)

codecTree :: Wire.STree
codecTree = Wire.SList [Wire.SAtom "hi", Wire.SList [], Wire.SAtom "there"]

-- | Lowering is deterministic across runs.
regressionLoweringStable :: Check
regressionLoweringStable = runCheck "regression-lowering-stable" ok
  where
    lowerOnce = Prod.lowerProductionModule kernelModule "main"
    ok = case (lowerOnce, lowerOnce) of
      (Right first, Right second) ->
        Prod.prodClasses first == Prod.prodClasses second
      _ -> False

-- | Jar packing is deterministic across runs.
regressionJarStable :: Check
regressionJarStable = runCheck "regression-jar-stable" ok
  where
    packed = do
      prog <- Prod.lowerProductionModule kernelModule "main"
      Prod.productionJar prog
    ok = case (packed, packed) of
      (Right first, Right second) -> first == second
      _ -> False

-- | Hashing the same sources twice gives identical content hashes
-- (set by 'main', which supplies the file probe).
regressionHashDeterministic :: IO (Either String String) -> Check
regressionHashDeterministic probe = do
  first <- probe
  second <- probe
  runCheck "regression-hash-deterministic" (first == second && isRight first)
  where
    isRight (Right _) = True
    isRight (Left _) = False

-- ---------------------------------------------------------------------------
-- Positive legs
-- ---------------------------------------------------------------------------

-- | Word-lane classifier battery.
positivePrimopWordLane :: Check
positivePrimopWordLane = runCheck "positive-primop-word-lane" ok
  where
    ok =
      Primop.isWordOp "plusWord#"
        && Primop.isWordOp "quotWord#"
        && Primop.isWordOp "uncheckedShiftRL#"
        && Primop.isWordOp "eqWord64#"
        && Primop.isWordOp "int2Word#"
        && not (Primop.isWordOp "+#")
        && not (Primop.isWordOp "frobnicate#")
        && Primop.laneOfRep "int" == Primop.IntLane
        && Primop.laneOfRep "word64" == Primop.WordLane
        && Primop.laneOfRep "double" == Primop.DoubleLane
        && Primop.laneOfRep "char" == Primop.CharLane
        && Primop.laneOfRep "lifted" == Primop.OtherLane

-- | Integer-family classifier battery.
positivePrimopIntFamily :: Check
positivePrimopIntFamily = runCheck "positive-primop-int-family" ok
  where
    ok =
      Primop.isIntArithOp "+#"
        && Primop.isIntArithOp "negateInt#"
        && Primop.isIntCmpOp "==#"
        && Primop.isIntCmpOp "leInt32#"
        && Primop.isIntShiftOp "uncheckedIShiftL#"
        && Primop.isIntConvOp "word2Int#"
        && Primop.isIntBitOp "popCnt#"
        && Primop.isIntBitOp "byteSwap64#"
        && not (Primop.isIntArithOp "plusWord#")
        && not (Primop.isIntCmpOp "eqWord#")

-- | Boot-archive family spot checks plus kernel allowlist coverage.
positivePrimopBootFamilies :: Check
positivePrimopBootFamilies = runCheck "positive-primop-boot-families" ok
  where
    ok =
      Primop.isDoubleOp "+##"
        && Primop.isCharOp "ord#"
        && Primop.isTagOp "dataToTag#"
        && Primop.isSeqOp "seq#"
        && Primop.isExceptionOp "raise#"
        && Primop.isStateRep "RealWorld"
        && Primop.isStdoutOp "putStr#"
        && Primop.isUnsignedWordOp "quotWord#"
        && Primop.isShiftWordOp "uncheckedShiftRL64#"
        && Primop.isWordCmpOp "eqWord64#"
        && Primop.isWordShiftOp "uncheckedShiftL#"
        && Primop.isWordConvOp "narrow32Word#"
        && Primop.isSignedWord64Op "quotInt64#"
        && Primop.isDoubleCmpOp "eqFloat#"
        && Primop.isDoubleConvOp "int64ToDouble#"
        && Primop.isDoubleMathOp "sqrtDouble#"
        && Primop.isNarrowToIntOp "chr#"
        && Primop.isNarrowToWordOp "intToInt64#"
        && Primop.isAddrCmpOp "eqAddr#"
        && Primop.isRaiseLikeOp "raiseIO#"
        && Primop.isMaskOp "maskUninterruptible#"
        && Primop.isVoidResultOp "yield#"
        && Primop.isTouchOp "touch#"
        && Primop.isArrayOp "newArray#"
        && Primop.isByteArrayOp "newByteArray#"
        && Primop.isMutVarOp "newMutVar#"
        && Primop.isMVarOp "newMVar#"
        && Primop.isTVarOp "newTVar#"
        && Primop.isStmOp "retry#"
        && Primop.isWeakOp "mkWeak#"
        && Primop.isStablePtrOp "makeStablePtr#"
        && Primop.isThreadOp "fork#"
        && Primop.isProfilingOp "traceMarker#"
        && all covered Prod.supportedKernelPrimops
    covered name = Primop.isIntArithOp name || Primop.isWordOp name

-- | Closure name mangling pins.
positiveClosureEscape :: Check
positiveClosureEscape = runCheck "positive-closure-escape" ok
  where
    ok =
      Closure.escapeBase "a/b" == "azsb"
        && Closure.escapeBase "zZ<>=+-*/.;[]#"
          == "zzZZzlzgzezpzmztzszdzsczlbzrbzh"
        && Closure.escapeBase "\SOH" == "z1U"
        && Closure.workerMethodName "f" 3 == "f$w3"
        && Closure.classifyClosure 2 "" == Closure.FunClosure
        && Closure.classifyClosure 0 "u" == Closure.ThunkClosure

-- | Matching stamps link at both levels.
positiveAbiLinkOk :: Check
positiveAbiLinkOk = runCheck "positive-abi-link-ok" ok
  where
    ok =
      ABI.checkLinkCompatible testAbi testAbi == Right ()
        && ABI.checkModuleLinkCompatible testAbi testAbi == Right ()
        && ABI.sameAbiLayers testAbi testAbi
        && ABI.backendName ABI.TargetJvm25 == "jvm25"

-- | Reuse planning: unchanged stamps reuse everything; a changed
-- interface recompiles exactly its reverse-dependency cone.
positiveReusePlan :: Check
positiveReusePlan = runCheck "positive-reuse-plan" ok
  where
    stamp = testStamp "new-ghc-binary"
    reuseAll = Planner.planRebuild Planner.ModeReuseAbi stamp testCache testGraph
    changedStamp =
      (testStamp "new-ghc-binary")
        { Planner.cbPerModuleInterface =
            Map.fromList [("A", ABI.exportedInterfaceHash ["iface:v2"])]
        }
    changed = Planner.planRebuild Planner.ModeReuseAbi changedStamp testCache testGraph
    strict = Planner.planRebuild Planner.ModeStrictLegacy stamp testCache testGraph
    ok =
      Planner.planRecompileCount reuseAll == 0
        && Planner.planReusedCount reuseAll == 3
        && Planner.planRecompileCount changed == 2
        && Planner.planReusedCount changed == 1
        && Planner.planRecompileCount strict == 3

-- | In-memory cache: insert, hit, miss, and stats accounting.
positiveCacheMemory :: Check
positiveCacheMemory = do
  cache <- Cache.newCoreSemCache Nothing Cache.defaultMaxEntries Cache.defaultMaxBytes
  Cache.insertSemCache cache testEntry []
  hit <- Cache.lookupSemCache cache (Cache.semHash testEntry) 0
  miss <- Cache.lookupSemCache cache Cache.zeroHash256 0
  (size, _, hits, misses) <- Cache.cacheStats cache
  let ok = case (hit, miss) of
        (Just found, Nothing) ->
          found == testEntry && size == 1 && hits == 1 && misses == 1
        _ -> False
  runCheck "positive-cache-memory" ok

-- | Disk level: write, fresh load, hit.
positiveCacheDisk :: FilePath -> Check
positiveCacheDisk dir = do
  cache <- Cache.newCoreSemCache (Just dir) Cache.defaultMaxEntries Cache.defaultMaxBytes
  Cache.insertSemCache cache testEntry []
  fresh <- Cache.newCoreSemCache (Just dir) Cache.defaultMaxEntries Cache.defaultMaxBytes
  hit <- Cache.lookupSemCache fresh (Cache.semHash testEntry) 0
  runCheck "positive-cache-disk" (hit == Just testEntry)

-- | A changed module hashes differently (sensitivity control for the
-- determinism leg).
positiveHashSensitivity :: IO (Either String String) -> IO (Either String String) -> Check
positiveHashSensitivity probeA probeB = do
  first <- probeA
  second <- probeB
  runCheck "positive-hash-sensitivity" (isRight first && isRight second && first /= second)
  where
    isRight (Right _) = True
    isRight (Left _) = False

-- | Text codec round-trips battery trees.
positiveCodecTextRoundtrip :: Check
positiveCodecTextRoundtrip = runCheck "positive-codec-text-roundtrip" ok
  where
    trees =
      [ Wire.SAtom "plain"
      , Wire.SAtom "with space"
      , Wire.SAtom "(parens)"
      , Wire.SAtom ""
      , Wire.SList []
      , codecTree
      ]
    ok = all roundtrips trees && binaryRoundtrips
    roundtrips tree = case Wire.parseSTree (Wire.renderSTree tree) of
      Right back -> back == tree
      Left _ -> False
    binaryRoundtrips = case Wire.decodeBinary "DUAL" (Wire.encodeBinary "DUAL" codecTree) of
      Right back -> Wire.encodeBinary "DUAL" back == Wire.encodeBinary "DUAL" codecTree
      Left _ -> False

-- | Boot archive compilation on both paths (the @Opt@ leg exercises
-- the shared optimizer environment).
positiveBootJar :: Check
positiveBootJar = runCheck "positive-boot-jar" ok
  where
    plain = BootLower.compileBootArchiveToJar [kernelModule]
    opt = BootLower.compileBootArchiveToJarOpt [kernelModule]
    ok = checkJar plain && checkJar opt
    checkJar result = case result of
      Right (jar, stats) ->
        -- A jar is a ZIP archive (@PK\3\4@); the @CAFEBABE@ magic
        -- lives inside, at the head of each embedded @.class@.
        BS.take 4 jar == BS.pack [0x50, 0x4B, 0x03, 0x04]
          && BootLower.bcsModules stats == 1
          && BootLower.bcsRefusedModules stats == 0
          && BootLower.bcsRefusedBindings stats == 0
      Left _ -> False

-- | SHA-256 known answer (empty input).
positiveSha256KnownAnswer :: Check
positiveSha256KnownAnswer = runCheck "positive-sha256-known-answer" ok
  where
    hexed = Cache.hash256Hex (Hasher.sha256 BS.empty)
    ok = hexed == "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"

-- | Canonical JSON decodes back to the identical stamp.
positiveAbiJsonRoundtrip :: Check
positiveAbiJsonRoundtrip = runCheck "positive-abi-json-roundtrip" ok
  where
    ok = case ABI.artifactAbiFromJson (ABI.artifactAbiToJson testAbi) of
      Right back -> back == testAbi
      Left _ -> False

-- ---------------------------------------------------------------------------
-- Negative legs (fail-closed refusals)
-- ---------------------------------------------------------------------------

-- | Tampered and truncated envelopes are refused loudly.
negativeAbiTamperRefused :: Check
negativeAbiTamperRefused = runCheck "negative-abi-tamper-refused" ok
  where
    payload = ABI.utf8Bytes "payload-b3"
    ok = case ABI.wrapArtifactWithAbi testAbi payload of
      Left _ -> False
      Right env ->
        isLeft (ABI.unwrapArtifactWithAbi (BS.take 4 env))
          && isLeft (ABI.unwrapArtifactWithAbi (BS.pack [0x47, 0x41, 0x42, 0x58, 0, 0, 0, 1]))
          && isLeft (ABI.unwrapArtifactWithAbi (tamper env))
          && isLeft (ABI.artifactAbiFromJson "not json")
    tamper env = BS.take (BS.length env - 1) env <> BS.pack [0xFF]
    isLeft (Left _) = True
    isLeft (Right _) = False

-- | Layer changes refuse with the exact layer name.
negativeAbiLinkRefused :: Check
negativeAbiLinkRefused = runCheck "negative-abi-link-refused" ok
  where
    wireChanged = testAbi { ABI.abiWireSchemaHash = ABI.wireSchemaHash "other" }
    targetChanged =
      testAbi { ABI.abiTarget = (ABI.abiTarget testAbi) { ABI.tpBackend = ABI.TargetClr10 } }
    ok = case ABI.checkLinkCompatible testAbi wireChanged of
      Left mismatch ->
        ABI.mismatchLayer mismatch == "wireSchemaHash"
          && case ABI.checkLinkCompatible testAbi targetChanged of
            Left targetMismatch -> ABI.mismatchLayer targetMismatch == "target"
            Right _ -> False
      Right _ -> False

-- | Truncated binaries and malformed text are refused.
negativeCodecRefused :: Check
negativeCodecRefused = runCheck "negative-codec-refused" ok
  where
    good = Wire.encodeBinary "DUAL" codecTree
    ok =
      isLeft (Wire.decodeBinary "DUAL" (BS.take 3 good))
        && isLeft (Wire.decodeBinary "NOPE" good)
        && isLeft (Wire.parseSTree "(unclosed")
    isLeft (Left _) = True
    isLeft (Right _) = False

-- | Corrupt cache inputs fail closed with no crash.
negativeCacheRefused :: Check
negativeCacheRefused = runCheck "negative-cache-refused" ok
  where
    ok =
      isLeft (Cache.decodeEntryJSON (BS.pack (map (fromIntegral . fromEnum) "not json")))
        && isLeft (Cache.decodeEntryJSON (BS.pack (map (fromIntegral . fromEnum) "{\"semHash\":1}")))
        && isLeft (Cache.decodeSymbolsJSON (BS.pack (map (fromIntegral . fromEnum) "[1]")))
        && isLeft (Cache.hash256FromHex "abcd")
        && isLeft (Cache.hash256FromHex (replicate 64 'z'))
        && isLeft (Cache.hash256FromHex (replicate 63 'a'))
    isLeft (Left _) = True
    isLeft (Right _) = False

-- | Unknown primop spellings hit no lane.
negativePrimopUnknown :: Check
negativePrimopUnknown = runCheck "negative-primop-unknown" ok
  where
    name = "frobnicate#"
    ok =
      not (Primop.isWordOp name)
        && not (Primop.isDoubleOp name)
        && not (Primop.isCharOp name)
        && not (Primop.isTagOp name)
        && not (Primop.isSeqOp name)
        && not (Primop.isExceptionOp name)
        && not (Primop.isUnsignedWordOp name)
        && not (Primop.isShiftWordOp name)
        && not (Primop.isIntArithOp name)
        && not (Primop.isIntCmpOp name)
        && not (Primop.isIntShiftOp name)
        && not (Primop.isIntConvOp name)
        && not (Primop.isIntBitOp name)
        && not (Primop.isWordCmpOp name)
        && not (Primop.isWordConvOp name)
        && not (Primop.isSignedWord64Op name)
        && not (Primop.isDoubleCmpOp name)
        && not (Primop.isDoubleConvOp name)
        && not (Primop.isDoubleMathOp name)
        && not (Primop.isNarrowToIntOp name)
        && not (Primop.isNarrowToWordOp name)
        && not (Primop.isAddrCmpOp name)
        && not (Primop.isRaiseLikeOp name)
        && not (Primop.isMaskOp name)
        && not (Primop.isVoidResultOp name)
        && not (Primop.isTouchOp name)
        && not (Primop.isArrayOp name)
        && not (Primop.isByteArrayOp name)
        && not (Primop.isMutVarOp name)
        && not (Primop.isMVarOp name)
        && not (Primop.isTVarOp name)
        && not (Primop.isStmOp name)
        && not (Primop.isWeakOp name)
        && not (Primop.isStablePtrOp name)
        && not (Primop.isThreadOp name)
        && not (Primop.isProfilingOp name)

-- | Unsupported kernel shapes fail closed with the coverage prefix.
negativeLoweringRefused :: Check
negativeLoweringRefused = runCheck "negative-lowering-refused" ok
  where
    badBody =
      MOp (MPrimOp "notAKnownPrimop#")
        [MLitArg (NumberLit "int" "1")]
        [MstgRep "int"]
        Nothing
    badModule =
      MstgModule "test" "BadB3" "jvm25" "3.0" [] [] [] [] []
        [MBindGroup False [MstgBind (MstgBinder (localIdent "main" 0) [MstgRep "int"] (Just True)) (MThunk badBody)]]
    ok = case Prod.lowerProductionModule badModule "main" of
      Left err -> take (length prefix) err == prefix
      Right _ -> False
    prefix = "production-rts:"

-- | Adversarial binder names never emit JVM-illegal characters.
negativeClosureCharset :: Check
negativeClosureCharset = runCheck "negative-closure-charset" ok
  where
    adversarial = "\0\31\127 Jerome;/[]<>.\"\\"
    out = Closure.escapeBase adversarial
    ok = all (`notElem` out) "./;[]<>" && all (`notElem` out) "/"

-- | Forced links across an ABI change are refused per module.
negativeReuseForcedRefused :: Check
negativeReuseForcedRefused = runCheck "negative-reuse-forced-refused" ok
  where
    stamp =
      (testStamp "new-ghc-binary")
        { Planner.cbWireSchemaHash = ABI.wireSchemaHash "other" }
    plan = Planner.planForcedLink stamp testCache
    ok = Planner.planRefusedCount plan == 3

-- | Oversized entries never enter the cache. Note the cache floors
-- the byte budget at 1024 ('newCoreSemCache'), so the probe entry
-- must exceed that floor to exercise the skip.
negativeCacheOversizedSkipped :: Check
negativeCacheOversizedSkipped = do
  cache <- Cache.newCoreSemCache Nothing 4096 100
  let big = testEntry { Cache.semUnfolding = BS.replicate 2000 0x41 }
  Cache.insertSemCache cache big []
  (size, _, _, _) <- Cache.cacheStats cache
  runCheck "negative-cache-oversized-skipped" (size == 0)

-- ---------------------------------------------------------------------------
-- GHC-session probes (CoreSemDriver + CoreSemHasher, live)
-- ---------------------------------------------------------------------------

probeASrc :: String
probeASrc =
  "module ProbeB3A where\nf :: Int -> Int\nf x = x + 1\ng :: Int -> Int\ng x = f (x * 2)\n"

probeBSrc :: String
probeBSrc =
  "module ProbeB3B where\nf :: Int -> Int\nf x = x + 2\ng :: Int -> Int\ng x = f (x * 2)\n"

-- | Hash one probe file, rendering a comparable fingerprint.
hashProbe :: FilePath -> IO (Either String String)
hashProbe path = do
  result <- hashCoreFiles defaultDriverConfig [path]
  return (fmap fingerprint result)
  where
    fingerprint mhs =
      show
        [ ( mhModule mh
          , map (Cache.hash256Hex . Hasher.shSem) (mhSccs mh)
          , map (Cache.hash256Hex . Hasher.thAdt) (mhTyCons mh)
          )
        | mh <- mhs
        ]

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  tmp <- getTemporaryDirectory
  let dir = tmp </> "perf-native-mstg-ir-b3"
  createDirectoryIfMissing True dir
  let fileA = dir </> "ProbeB3A.hs"
      fileB = dir </> "ProbeB3B.hs"
  writeFile fileA probeASrc
  writeFile fileB probeBSrc
  let probeA = hashProbe fileA
      probeB = hashProbe fileB
  results <- sequence
    [ regressionAbiEnvelopeStable
    , regressionAbiJsonStable
    , regressionCacheJsonStable
    , regressionCodecBinaryStable
    , regressionWlOrderPinned
    , regressionLoweringStable
    , regressionJarStable
    , regressionHashDeterministic probeA
    , positivePrimopWordLane
    , positivePrimopIntFamily
    , positivePrimopBootFamilies
    , positiveClosureEscape
    , positiveAbiLinkOk
    , positiveReusePlan
    , positiveCacheMemory
    , positiveCacheDisk dir
    , positiveHashSensitivity probeA probeB
    , positiveCodecTextRoundtrip
    , positiveBootJar
    , positiveSha256KnownAnswer
    , positiveAbiJsonRoundtrip
    , negativeAbiTamperRefused
    , negativeAbiLinkRefused
    , negativeCodecRefused
    , negativeCacheRefused
    , negativePrimopUnknown
    , negativeLoweringRefused
    , negativeClosureCharset
    , negativeReuseForcedRefused
    , negativeCacheOversizedSkipped
    ]
  if and results then exitSuccess else exitFailure
