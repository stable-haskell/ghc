-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | TEST ONLY: actual Haskell whole-method family acceptance.
-- SOURCE ONLY until the controlled native/frontend/compiler/runtime run.
--
-- Args (absolute): INSTALL_HOME C_SUPERVISOR SHA256SUM PINNED_GHC
-- PLAN_ENCODER PYTHON REPOSITORY RELOCATED_JDK COMPILER_PROFILE FRESH_OWNED_DIR.
-- Optional leading --families NAME[,NAME...] selects known families in corpus
-- order. ALL corpus fixture paths remain bound before/after every run;
-- shared fixture paths repeat once per family record.
-- PLAN_ENCODER is the existing production plan-model/EncoderMain executable,
-- built with all current PlanRoute lanes. INSTALL_HOME must bind a compiler
-- containing the aceef9c4 --trace-phases first-target record. An old compiler
-- without that record refuses here; no bN label is guessed or supplied.
--
-- Reuses runPipeline, compileCommand, assembleCommand, the native plan
-- encoder, routeWorker, validatePlan, and existing sandbox/receipt helpers.
-- It creates no production pipeline/IR/provider/fixture and uses no Python
-- driver. Python is TEST ONLY ZIP/receipt inspection and sandbox-profile
-- preparation. Receipt digests are checked with the established hashlib;
-- external file digests use the existing DriverBinding.shaProvider.
--
-- The caller binds the full install/tool/JDK/helper/module closure and
-- original fixture bytes before/after, supplies the proven clean SDK env
-- (both wrapper role flags, pinned frontend tools and otool on PATH, owned
-- TMPDIR/HOME), and the existing owned-tree
-- RSS4GiB/process24/log32MiB/live-host/total-wall guard. The trusted outer
-- controller MUST run outside a sandbox: Darwin cannot apply another profile
-- from a sandboxed process. Each compiler/tool child gets COMPILER_PROFILE;
-- each guest gets ONLY its own strict runtime profile. The internal
-- --pipeline-child mode runs unchanged runPipeline under COMPILER_PROFILE so
-- its exact-frontend binding stays intact (no wrapper substituted as tool).
-- This adapter is not a replacement for the guard. All child tools use the frozen supervisor
-- and bounded capture: wall120s/CPU60, adapter135s. Compile -Wall -Werror
-- -threaded -rtsopts; existing six boot packages and native modules only.
--
-- Native -O1 binaries provide fresh independent exact output. Each fixture
-- keeps all of its ordinary Main/main calls; ONE selected worker per family
-- is lowered natively, the other workers keep the ordinary Java backend.
-- Fresh source, admitted JSTG, ordinary successful program/log/target,
-- encoder output, sidecar, plan program/JAR, six-key receipt, emitted class,
-- entry/runMainIO metadata, native outputs and raw captures are retained.
-- Owned output must be absent. Nothing is deleted; caller owns final cleanup.
-- Genuine async cancellation propagates through the existing adapters.
module Main (main) where

import BoundedInput (BoundedInput (..), readBoundedInput)
import Capture (CaptureFailure (..), DrainOutcome (..))
import Control.Monad (forM_, unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Utf8
import Data.List (isPrefixOf, nub, sort, sortOn, stripPrefix)
import Data.Word (Word8)
import DriverBinding (bindSchemaFile, shaProvider)
import GHC.Clock (getMonotonicTime)
import InstalledResources
  ( BootDoc (..), DiscoveredResources (..), InstalledLayout (..)
  , JavaBinding (..), discoverInstalledResources )
import Jstg.Json (JVal (..), parseJson)
import Pipeline (PipelineRequest (..), PipelineSuccess (..), defaultMaxJstgBytes, runPipeline)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel (decodePlan, encodePlan, validatePlan)
import PlanRoute (routeWorker)
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..))
import SourceToJar (StageCommand (..), assembleCommand, buildClasspath, compileCommand)
import SupervisedCapture (CaptureCaps (..), CapturedOutcome (..), runCaptured)
import System.Directory
  ( canonicalizePath, copyFile, createDirectory, doesFileExist, getFileSize
  , listDirectory, withCurrentDirectory )
import System.Environment (getArgs, getExecutablePath)
import System.FilePath ((</>), isAbsolute, takeDirectory)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.Posix.Files
  ( getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink, setFileMode )
import T1Encoder (selectTopWorker)

data Tools = Tools
  { tHome :: FilePath, tSupervisor :: FilePath, tSha :: FilePath
  , tGhc :: FilePath, tEncoder :: FilePath, tPython :: FilePath
  , tRepo :: FilePath, tJdk :: FilePath, tCompilerProfile :: FilePath }
  deriving (Show)

-- Select profiles by a closed role, never a command-name/argv heuristic.
data ChildRole = CompilerChild | GuestRuntime FilePath FilePath FilePath
  deriving (Show)

data Family = Family String FilePath String Int

families :: [Family]
families =
  [ Family "arithmetic" "native-hs/plan/fixtures/plan-int-arithmetic/arith/Main.hs" "rawSub" 12
  , Family "predicate" "native-hs/plan/fixtures/plan-int-predicate/predicate/Main.hs" "rawLt" 72
  , Family "chain" "native-hs/plan/fixtures/plan-int-chain/chain/Main.hs" "rawChain" 12
  , Family "chain-three" "native-hs/plan/fixtures/plan-int-chain-three/chain-three/Main.hs" "rawThree" 12
  , Family "negate" "native-hs/plan/fixtures/plan-int-negate/negate/Main.hs" "rawNegate" 9
  , Family "order-le" "native-hs/plan/fixtures/plan-int-ordercase/ordercase/Main.hs" "rawLeCase" 36
  , Family "order-ge" "native-hs/plan/fixtures/plan-int-ordercase/ordercase/Main.hs" "rawGeCase" 36
  , Family "neq-case" "native-hs/plan/fixtures/plan-int-ordercase/ordercase/Main.hs" "rawNeqCase" 36
  , Family "word-add" "native-hs/plan/fixtures/plan-word/word/Main.hs" "rawWordAdd" 36
  , Family "word-sub" "native-hs/plan/fixtures/plan-word/word/Main.hs" "rawWordSub" 36
  , Family "word-mul" "native-hs/plan/fixtures/plan-word/word/Main.hs" "rawWordMul" 36
  , Family "word-complement" "native-hs/plan/fixtures/plan-word-complement/complement/Main.hs" "rawComplement" 12
  , Family "word-lit-add" "native-hs/plan/fixtures/plan-word-literal/litword/Main.hs" "$wrawLitAdd" 36
  , Family "word-lit-sub" "native-hs/plan/fixtures/plan-word-literal/litword/Main.hs" "$wrawLitSub" 36
  , Family "word-lit-mul" "native-hs/plan/fixtures/plan-word-literal/litword/Main.hs" "$wrawLitMul" 36
  , Family "word-lt" "native-hs/plan/fixtures/plan-word-order/order/Main.hs" "rawLtW" 48
  , Family "word-le" "native-hs/plan/fixtures/plan-word-order/order/Main.hs" "rawLeW" 48
  , Family "word-gt" "native-hs/plan/fixtures/plan-word-order/order/Main.hs" "rawGtW" 48
  , Family "word-ge" "native-hs/plan/fixtures/plan-word-order/order/Main.hs" "rawGeW" 48
  , Family "word-eq" "native-hs/plan/fixtures/plan-word-equality/equality/Main.hs" "rawEqW" 24
  , Family "word-ne" "native-hs/plan/fixtures/plan-word-equality/equality/Main.hs" "rawNeW" 24
  , Family "int-le" "native-hs/plan/fixtures/plan-int-predicate/predicate/Main.hs" "rawLe" 72
  , Family "int-gt" "native-hs/plan/fixtures/plan-int-predicate/predicate/Main.hs" "rawGt" 72
  , Family "int-ge" "native-hs/plan/fixtures/plan-int-predicate/predicate/Main.hs" "rawGe" 72
  , Family "int-ne" "native-hs/plan/fixtures/plan-int-predicate/predicate/Main.hs" "rawNe" 72
  , Family "int-eq" "native-hs/plan/fixtures/plan-int-predicate/predicate/Main.hs" "rawEq" 72
  , Family "word2int" "native-hs/plan/fixtures/plan-word-cast/cast/Main.hs" "rawWord2Int" 20
  , Family "int2word" "native-hs/plan/fixtures/plan-word-cast/cast/Main.hs" "rawInt2Word" 20
  , Family "word-and" "native-hs/plan/fixtures/plan-word-bit/bit/Main.hs" "rawAndW" 36
  , Family "word-or" "native-hs/plan/fixtures/plan-word-bit/bit/Main.hs" "rawOrW" 36
  , Family "word-xor" "native-hs/plan/fixtures/plan-word-bit/bit/Main.hs" "rawXorW" 36
  , Family "word-lit-and" "native-hs/plan/fixtures/plan-word-bit-literal/bitliteral/Main.hs" "rawAndLitW" 36
  , Family "word-lit-or" "native-hs/plan/fixtures/plan-word-bit-literal/bitliteral/Main.hs" "rawOrLitW" 36
  , Family "word-lit-xor" "native-hs/plan/fixtures/plan-word-bit-literal/bitliteral/Main.hs" "rawXorLitW" 36
  , Family "int-shift-l" "native-hs/plan/fixtures/plan-int-shift-literal/shift/Main.hs" "rawShiftL3" 36
  , Family "int-shift-ra" "native-hs/plan/fixtures/plan-int-shift-literal/shift/Main.hs" "rawShiftRA3" 36
  , Family "int-shift-rl" "native-hs/plan/fixtures/plan-int-shift-literal/shift/Main.hs" "rawShiftRL3" 36
  , Family "word-shift-l" "native-hs/plan/fixtures/plan-word-shift-literal/shift/Main.hs" "rawWordShiftL3" 24
  , Family "word-shift-rl" "native-hs/plan/fixtures/plan-word-shift-literal/shift/Main.hs" "rawWordShiftRL3" 24
  , Family "int-arith-lit" "native-hs/plan/fixtures/plan-int-arithmetic-literal/arithmeticliteral/Main.hs" "rawLitAddI" 36
  , Family "int-complement" "native-hs/plan/fixtures/plan-int-complement/complement/Main.hs" "rawComplementI" 12
  , Family "int-pred-lit" "native-hs/plan/fixtures/plan-int-predicate-literal/predicate/Main.hs" "rawLtLitI" 72
  , Family "word-pred-lit" "native-hs/plan/fixtures/plan-word-predicate-literal/predicateliteral/Main.hs" "rawLtLitW" 84
  , Family "int-to-int64" "native-hs/plan/fixtures/plan-int-to-int64/cast/Main.hs" "rawIntToInt64" 12
  , Family "word64-to-word" "native-hs/plan/fixtures/plan-word64-cast/word64cast/Main.hs" "rawWord64ToWord" 10
  , Family "word-to-word64" "native-hs/plan/fixtures/plan-word64-cast/word64cast/Main.hs" "rawWordToWord64" 10
  , Family "int-narrow-8" "native-hs/plan/fixtures/plan-int-narrow/narrow/Main.hs" "rawNarrow8Int" 12
  , Family "int-narrow-16" "native-hs/plan/fixtures/plan-int-narrow/narrow/Main.hs" "rawNarrow16Int" 12
  , Family "int-narrow-32" "native-hs/plan/fixtures/plan-int-narrow/narrow/Main.hs" "rawNarrow32Int" 12
  , Family "word-narrow-8" "native-hs/plan/fixtures/plan-word-narrow/narrow/Main.hs" "rawNarrow8Word" 14
  , Family "word-narrow-16" "native-hs/plan/fixtures/plan-word-narrow/narrow/Main.hs" "rawNarrow16Word" 14
  , Family "word-narrow-32" "native-hs/plan/fixtures/plan-word-narrow/narrow/Main.hs" "rawNarrow32Word" 14
  , Family "word-chain" "native-hs/plan/fixtures/plan-word-chain/chain/Main.hs" "rawChainWord" 24
  , Family "word64-arithmetic" "native-hs/plan/fixtures/plan-word64-arithmetic/arithmetic/Main.hs" "rawPlusWord64" 42
  , Family "int8-arithmetic" "native-hs/plan/fixtures/plan-int8-arithmetic/plus-int8/Main.hs" "rawPlusInt8" 12
  , Family "word8-arithmetic" "native-hs/plan/fixtures/plan-word8-arithmetic/plus-word8/Main.hs" "rawPlusWord8" 12
  , Family "int16-32-arithmetic" "native-hs/plan/fixtures/plan-int16-32-arithmetic/plus-int16/Main.hs" "rawPlusInt16" 12
  , Family "word16-32-arithmetic" "native-hs/plan/fixtures/plan-word16-32-arithmetic/plus-word16/Main.hs" "rawPlusWord16" 12
  , Family "float-add" "native-hs/plan/fixtures/plan-float-add/float-add/Main.hs" "floatAdd#" 13
  , Family "double-add" "native-hs/plan/fixtures/plan-double-add/double-add/Main.hs" "doubleAdd#" 13
  , Family "word8-predicate" "native-hs/plan/fixtures/plan-word8-predicate/lt-word8/Main.hs" "rawLtWord8" 12
  , Family "int8-predicate" "native-hs/plan/fixtures/plan-int8-predicate/lt-int8/Main.hs" "rawLtInt8" 12
  , Family "word16-32-predicate" "native-hs/plan/fixtures/plan-word16-32-predicate/lt-word16/Main.hs" "rawLtWord16" 12
  , Family "int16-32-predicate" "native-hs/plan/fixtures/plan-int16-32-predicate/lt-int16/Main.hs" "rawLtInt16" 12
  , Family "word-ordercase" "native-hs/plan/fixtures/plan-word-ordercase/ordercase/Main.hs" "rawLtCaseW" 48
  , Family "word64-bit" "native-hs/plan/fixtures/plan-word64-bit/bit/Main.hs" "rawAndWord64" 36
  , Family "word64-predicate" "native-hs/plan/fixtures/plan-word64-predicate/predicate/Main.hs" "rawLtWord64" 72
  , Family "int64-negate" "native-hs/plan/fixtures/plan-int64-negate/negate/Main.hs" "rawNegateInt64" 9
  , Family "word64-not" "native-hs/plan/fixtures/plan-word64-not/not/Main.hs" "rawNotWord64" 14
  , Family "word-case-tree" "native-hs/plan/fixtures/plan-word-case-tree/nested/Main.hs" "rawNestedWord" 12
  , Family "sized-word-complement" "native-hs/plan/fixtures/plan-sized-word-complement/not-word8/Main.hs" "rawNotWord8" 12
  , Family "sized-word-shift" "native-hs/plan/fixtures/plan-sized-word-shift/shift-l-word8/Main.hs" "rawShiftLWord8" 36
  , Family "sized-int-shift" "native-hs/plan/fixtures/plan-sized-int-shift/shift-l-int8/Main.hs" "rawShiftLInt8" 44
  ]

pinnedGhc :: FilePath
pinnedGhc = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"

assert :: String -> Bool -> IO ()
assert label ok = unless ok (ioError (userError ("FAIL: " ++ label)))

require :: Show e => Either e a -> IO a
require = either (ioError . userError . show) return

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of
    ["--pipeline-child", home, sup, sha, source, fresh] -> do
      assert "absolute NUL-free internal pipeline paths"
        (all (\p -> isAbsolute p && '\0' `notElem` p) [home, sup, sha, source, fresh])
      pipelineChild home sup sha source fresh
    _ -> do
      (selected, paths) <- require (selectFamilies args)
      case paths of
        [home, sup, sha, ghc, encoder, py, repo, jdk, profile, owned] -> do
          assert "absolute NUL-free caller paths" (all (\p -> isAbsolute p && '\0' `notElem` p) paths)
          assert "exact pinned native GHC" (ghc == pinnedGhc)
          check (Tools home sup sha ghc encoder py repo jdk profile) owned selected
        _ -> ioError (userError
          "UNRUN: expected [--families NAME[,NAME...]] INSTALL_HOME C_SUPERVISOR SHA256SUM PINNED_GHC PLAN_ENCODER PYTHON REPOSITORY RELOCATED_JDK COMPILER_PROFILE FRESH_OWNED_DIR")

selectFamilies :: [String] -> Either String ([Family], [String])
selectFamilies ("--families" : names : paths) =
  let split text = case break (== ',') text of
        (name, []) -> [name]
        (name, _ : rest) -> name : split rest
      requested = split names
      known = [name | Family name _ _ _ <- families]
  in if any null requested || any (`notElem` known) requested || length (nub requested) /= length requested
     then Left "UNRUN: family selection must be nonempty, known and duplicate-free"
     else Right ([family | family@(Family name _ _ _) <- families, name `elem` requested], paths)
selectFamilies ["--families"] = Left "UNRUN: missing family selection"
selectFamilies paths = Right (families, paths)

check :: Tools -> FilePath -> [Family] -> IO ()
check tools ownedSpelling selectedFamilies = do
  forM_ [tSupervisor tools, tSha tools, tGhc tools, tEncoder tools, tPython tools,
      tJdk tools </> "bin/java", tCompilerProfile tools] $ \path -> do
    present <- doesFileExist path
    unless present (ioError (userError ("UNRUN: prerequisite unavailable: " ++ path)))
  createDirectory ownedSpelling
  owned <- canonicalizePath ownedSpelling
  resources <- discoverInstalledResources (Just (tHome tools)) >>= require
  self <- getExecutablePath >>= canonicalizePath
  let layout = discoveredLayout resources
      digest = shaProvider (tSupervisor tools) (tSha tools) 10 5
  java <- case discoveredJava resources of
    AmbientJava path -> return path
    RecordedJava path -> return path
    SearchPathJava -> ioError (userError "UNRUN: build Java must be install-bound")
  jdk <- canonicalizePath (tJdk tools)
  assert "standalone JDK relocated outside Nix" (not ("/nix/store/" `isPrefixOf` (jdk ++ "/")))
  runtimeJava <- canonicalizePath (jdk </> "bin/java")
  let fixtures = [tRepo tools </> path | Family _ path _ _ <- families]
      helpers = [tRepo tools </> "scripts/jvm_sandbox.py",
        tRepo tools </> "tests/e2e/test_native_plan_mvp.py",
        tRepo tools </> "tests/e2e/test_source_to_jar_demo.py",
        tRepo tools </> "scripts/procgroup.py",
        tRepo tools </> "scripts/agent_env.py",
        tRepo tools </> "tests/e2e/fixtures/jarhello/jar_builder.py",
        tRepo tools </> "native-hs/native-jar-accept/native_layout_check.py"]
      bound = fixtures ++ helpers ++ [java, runtimeJava, compilerJar layout, rtsJar layout,
        bcprovJar layout, tEncoder tools, tGhc tools, tSupervisor tools, tSha tools, tPython tools,
        tCompilerProfile tools, self]
  forM_ fixtures $ \path -> do
    present <- doesFileExist path
    unless present (ioError (userError ("UNRUN: required family fixture unavailable: " ++ path)))
  before <- mapM (\path -> (,) path <$> (digest path >>= require)) bound
  writeFile (owned </> "caller-bindings.before.txt")
    (show (tools, [name | Family name _ _ _ <- selectedFamilies], before, pendingChecks resources) ++ "\n")
  (versionOut, versionErr) <- run tools owned "java-version" owned java ["-version"]
  assert "install-bound Java 25 probe"
    (BS.null versionOut && any (\line -> C8.pack "version \"25." `BS.isInfixOf` line
      || C8.pack "version \"25\"" `BS.isInfixOf` line) (C8.lines versionErr))
  forM_ selectedFamilies (checkFamily tools self owned resources java runtimeJava jdk)
  after <- mapM (\path -> (,) path <$> (digest path >>= require)) bound
  writeFile (owned </> "caller-bindings.after.txt") (show after ++ "\n")
  assert "original fixtures, compiler, encoder, tools and helper bytes unchanged" (before == after)
  let count = show (length selectedFamilies)
      selected = unwords [name ++ "/" ++ worker | Family name _ worker _ <- selectedFamilies]
  putStrLn ("PASS " ++ count ++ "/" ++ count ++ " selected actual Haskell plan-target families ("
    ++ show (length families) ++ " total corpus families): " ++ selected
    ++ "; " ++ count ++ " native-equal copied Main IO JARs and strict six-key receipts")

checkFamily :: Tools -> FilePath -> FilePath -> DiscoveredResources -> FilePath -> FilePath -> FilePath -> Family -> IO ()
checkFamily tools self owned resources java runtimeJava jdk (Family name fixtureRelative workerName expectedLines) = do
  let dir = owned </> (name ++ " family with spaces")
      sourceDir = dir </> "source"
      source = sourceDir </> "Main.hs"
      nativeObj = dir </> "native obj"
      dumps = dir </> "native dumps"
      nativeBinary = dir </> "native-oracle"
      pipelineDir = dir </> "fresh pipeline"
      jstgDir = pipelineDir </> "jstg"
      docPath = jstgDir </> "Main.jstg.json"
      sidecar = jstgDir </> "Main.plan.json"
      ordinary = dir </> "ordinary-program.jar"
      planned = dir </> "planned-program.jar"
      output = dir </> "Main.jar"
      layout = discoveredLayout resources
      digest path = shaProvider (tSupervisor tools) (tSha tools) 10 5 path >>= require
      fixture = tRepo tools </> fixtureRelative
  mapM_ createDirectory [dir, sourceDir, nativeObj, dumps]
  fixtureBytes <- BS.readFile fixture
  copyFile fixture source
  sourceHash <- digest source
  _ <- run tools dir "native-build" sourceDir (tGhc tools)
    ["--make", "-O1", "-fforce-recomp", "-rtsopts", "Main.hs",
      "-outputdir", nativeObj, "-dumpdir", dumps, "-ddump-file-prefix", "native-family", "-o", nativeBinary]
  nativeOut <- runtime tools dir "native-run" runtimeJava jdk nativeBinary Nothing
  let rows = C8.lines nativeOut
      signedDecimal text = case C8.uncons text of
        Just ('-', rest) -> not (BS.null rest) && C8.all digit rest
        _ -> not (BS.null text) && C8.all digit text
      digit c = c >= '0' && c <= '9'
  assert "fresh native oracle has the fixture's full numeric observation count"
    (length rows == expectedLines && all signedDecimal rows && C8.isSuffixOf (C8.pack "\n") nativeOut)
  -- The same binary's narrow pipeline child runs inside the compiler SB;
  -- runPipeline still observes the actual frontend executable, not a wrapper.
  -- A child refusal is retained as a failed captured stage, never a fallback.
  _ <- run tools dir "fresh-pipeline" dir self
    ["--pipeline-child", tHome tools, tSupervisor tools, tSha tools, source, pipelineDir]
  names <- sort <$> listDirectory jstgDir
  assert "ordinary first compile has ONLY the fresh source document, no sidecar" (names == ["Main.jstg.json"])
  input <- readBoundedInput defaultMaxJstgBytes docPath >>= require
  document <- require (parseJson (decodedText input))
  docHash <- digest docPath
  (want, binderId) <- require (qualifiedWorker workerName document)
  require (requireWordShape name want binderId document)
  require (requireUnaryWordShape name want binderId document)
  require (requireWordComparisonShape name want binderId document)
  require (requireCastShape name want binderId document)
  require (requireWordBitShape name want binderId document)
  require (requireShiftLiteralShape name want binderId document)
  let docs = [bootPath boot | boot <- bootDocs resources] ++ [docPath]
      command jar = compileCommand java (buildClasspath layout) jar docs
      ordinaryCommand = command ordinary
  -- The ordinary command succeeds completely BEFORE its record is consumed.
  -- This invocation owns the log and output; no old record can be supplied.
  ordinaryArgs <- require (traceCompilerArgs (scArgs ordinaryCommand))
  (_, ordinaryTrace) <- run tools dir "ordinary-compile" dir (scTool ordinaryCommand)
    ordinaryArgs
  regularNonempty ordinary
  target@(owner, method) <- require (recordedTarget binderId ordinaryTrace)
  ordinaryHash <- digest ordinary
  traceHash <- digest (dir </> "ordinary-compile/stderr.bin")
  compilerHash <- digest (compilerJar layout)
  writeFile (dir </> "first-target-binding.txt")
    (show (want, binderId, target, sourceHash, docHash, compilerHash, ordinaryHash, traceHash) ++ "\n")
  localPlan <- require (routeWorker want (MethodSpec owner method 0 1) docHash sourceHash document)
  require (validatePlan localPlan)
  let planBytes = Utf8.encodeUtf8 (Text.pack (encodePlan localPlan))
  -- Encoder output must equal the same native gate/lowerer result byte-for-byte;
  -- the route's fixed bank protocol and complete validatePlan run are mandatory.
  (encoded, encoderErr) <- run tools dir "native-plan-encoder" dir (tEncoder tools)
    [docPath, "--worker", wwUnit want, wwModule want, wwName want, wwNs want,
      "--source", source, "--doc-sha256", docHash, "--source-sha256", sourceHash,
      "--method-owner", owner, "--method-name", method]
  assert "real native encoder emits exactly the routed canonical plan, no diagnostics"
    (encoded == planBytes && BS.null encoderErr)
  encodedText <- require (Utf8.decodeUtf8' encoded)
  encodedValue <- require (parseJson (Text.unpack encodedText))
  decodedPlan <- require (decodePlan encodedValue)
  require (validatePlan decodedPlan)
  assert "encoder plan round-trips exactly" (decodedPlan == localPlan)
  BS.writeFile sidecar encoded
  let plannedCommand = command planned
  _ <- run tools dir "plan-compile" dir (scTool plannedCommand) (scArgs plannedCommand)
  regularNonempty planned
  let assembledCommand = assembleCommand java layout planned output
  _ <- run tools dir "assemble" dir (scTool assembledCommand) (scArgs assembledCommand)
  regularNonempty output
  inspectionScript <- require (receiptScriptFor name)
  (_, inspectErr) <- run tools dir "receipt-inspection" dir (tPython tools)
    ["-I", "-B", "-c", inspectionScript, tRepo tools, source, docPath, sidecar, ordinary, planned, output,
      dir </> "receipt-evidence", dir </> "first-target-binding.txt"]
  assert "receipt inspection has no stderr" (BS.null inspectErr)
  actual <- runtime tools dir "copied-jar-run" runtimeJava jdk output (Just output)
  assert (name ++ ": copied standalone Main IO output equals the fresh native oracle") (actual == nativeOut)
  assert "source and admitted document unchanged across target/encoder/compiler/assembly"
    . (== sourceHash) =<< digest source
  assert "same admitted document bytes throughout" . (== docHash) =<< digest docPath
  assert "ordinary compiler artifact retained unchanged" . (== ordinaryHash) =<< digest ordinary
  assert "successful first-target log retained unchanged" . (== traceHash) =<< digest (dir </> "ordinary-compile/stderr.bin")
  assert "compiler bytes unchanged throughout" . (== compilerHash) =<< digest (compilerJar layout)
  assert "protected original fixture unchanged" . (== fixtureBytes) =<< BS.readFile fixture
  assert "fresh source copy still exactly equals the compiled fixture" . (== fixtureBytes) =<< BS.readFile source
  putStrLn ("PASS " ++ name ++ " selected " ++ show want ++ " target " ++ show target)

-- Internal mode only; it has no guest runtime branch and never applies a
-- second sandbox. The parent applies the bound compiler profile before exec.
-- Fresh acquisition keeps any existing caller data outside this child's scope.
pipelineChild :: FilePath -> FilePath -> FilePath -> FilePath -> FilePath -> IO ()
pipelineChild home sup sha source fresh = do
  createDirectory fresh
  dir <- canonicalizePath fresh
  resources <- discoverInstalledResources (Just home) >>= require
  let layout = discoveredLayout resources
      digest = shaProvider sup sha 10 5
      jstgDir = dir </> "jstg"
      ghcDir = dir </> "ghc"
      docPath = jstgDir </> "Main.jstg.json"
  mapM_ createDirectory [jstgDir, ghcDir]
  schema <- bindSchemaFile 1048576 (validatorSchema layout) digest (validatorSchema layout) >>= require
  let frontend = SupervisedRequest sup (frontendExe layout)
        ["--jstg-out", jstgDir, "-O1", "-no-link", "-no-user-package-db", "-package-env", "-",
          "-outputdir", ghcDir, "-i" ++ takeDirectory source, source] 120 60 135
      request = PipelineRequest
        { plHome = Just home, plDigestProvider = Just digest, plFrontend = frontend
        , plCaps = caps, plJstgOut = docPath, plMaxJstgBytes = defaultMaxJstgBytes
        , plSchema = schema, plPublish = docPath, plStagePolicy = Nothing }
  writeFile (dir </> "pipeline-request.txt") (show frontend ++ "\n")
  captured <- runPipeline request
  writeFile (dir </> "pipeline-outcome.txt") (show captured ++ "\n")
  receipt <- require captured
  assert "pipeline receipt binds this exact fresh document and frontend"
    (psPublish receipt == docPath && psTool receipt == frontendExe layout && psJstgBytes receipt > 0)
  putStrLn ("PASS fresh production pipeline " ++ show receipt)

-- Json input is already production-admitted. Select exactly one TOP-LEVEL
-- qualified definition by the actual document unit/module and recorded name.
qualifiedWorker :: String -> JVal -> Either String (WantedWorker, JVal)
qualifiedWorker wanted doc = do
  top <- object doc
  moduleFields <- field "module" top >>= object
  unit <- field "unit" moduleFields >>= string
  modul <- field "name" moduleFields >>= string
  groups <- field "bindings" top >>= array
  let entries group = case group of
        JObj fields | Just (JArr binds) <- lookup "binds" fields -> binds
        JObj fields | Just _ <- lookup "binder" fields, Just _ <- lookup "rhs" fields -> [group]
        _ -> []
      candidates = [ident | entry <- concatMap entries groups,
        JObj fields <- [entry], Just (JObj binder) <- [lookup "binder" fields],
        Just (ident@(JObj fieldsId)) <- [lookup "id" binder], lookup "name" fieldsId == Just (JStr wanted),
        lookup "unit" fieldsId == Just (JStr unit), lookup "module" fieldsId == Just (JStr modul)]
  ident <- case candidates of
    [value] -> Right value
    _ -> Left "missing/ambiguous actual top-level fixture worker"
  fieldsId <- object ident
  namespace <- field "ns" fieldsId >>= string
  let want = WantedWorker unit modul wanted namespace
  _ <- selectTopWorker unit modul wanted namespace doc
  Right (want, ident)

-- A fresh export must exhibit the ORIGINAL selected Word# primitive and
-- annotations. A synthetic model or a different optimized shape cannot
-- qualify these source fixtures. Non-Word family paths are unchanged.
requireWordShape :: String -> WantedWorker -> JVal -> JVal -> Either String ()
requireWordShape family want binderId doc =
  case lookup family [("word-add", "plusWord#"), ("word-sub", "minusWord#"),
      ("word-mul", "timesWord#")] of
    Nothing -> Right ()
    Just expectedOp -> do
      entry <- selectTopWorker (wwUnit want) (wwModule want) (wwName want) (wwNs want) doc
      entryFields <- object entry
      binderFields <- field "binder" entryFields >>= object
      actualBinder <- field "id" binderFields
      unless (sameIdent actualBinder binderId) (Left "fresh Word worker full binder changed")
      reps <- field "reps" binderFields >>= array
      unless (reps == [JStr "lifted"]) (Left "fresh Word worker top binder is not lifted")
      rhs <- field "rhs" entryFields >>= object
      kind <- field "kind" rhs >>= string
      update <- field "update" rhs >>= string
      free <- field "free" rhs >>= array
      unless (kind == "closure" && update == "reentrant" && null free)
        (Left "fresh Word worker is not a closed reentrant closure")
      returns <- field "type_reps" rhs >>= array
      unless (returns == [JStr "word"]) (Left "fresh Word worker lacks exact type_reps [word]")
      formals <- field "args" rhs >>= array
      unless (length formals == 2) (Left "fresh Word worker does not have exactly two formals")
      formalIds <- mapM wordFormal formals
      case formalIds of
        [left, right] -> unless (not (sameIdent left right)) (Left "fresh Word worker repeats a formal identity")
        _ -> Left "fresh Word worker formal identity count differs"
      bodyFields <- field "body" rhs >>= object
      tag <- field "e" bodyFields >>= string
      unless (tag == "op") (Left "fresh Word worker body is not a direct original primitive")
      operation <- field "op" bodyFields >>= object
      opKind <- field "k" operation >>= string
      opName <- field "name" operation >>= string
      unless (opKind == "primop" && opName == expectedOp)
        (Left ("fresh Word worker primitive differs from " ++ expectedOp))
      results <- field "result_reps" bodyFields >>= array
      unless (results == [JStr "word"]) (Left "fresh Word worker direct result is not word")
      operands <- field "args" bodyFields >>= array
      unless (length operands == 2) (Left "fresh Word primitive does not have exactly two operands")
      forM_ operands $ \value -> do
        fields <- object value
        variable <- case fields of
          [("var", ident)] -> Right ident
          _ -> Left "fresh Word primitive operand is not one formal variable"
        unless (any (sameIdent variable) formalIds) (Left "fresh Word primitive operand escapes its full formal scope")
  where
    wordFormal value = do
      fields <- object value
      reps <- field "reps" fields >>= array
      unless (reps == [JStr "word"]) (Left "fresh Word formal is not exactly word")
      field "id" fields
    sameIdent (JObj left) (JObj right) = sortOn fst left == sortOn fst right
    sameIdent _ _ = False

-- Fresh unary captures are pinned to the ORIGINAL observed worker, not the
-- two-formal source wrappers or a rewritten document. D proof8556/1717 and
-- literal proofa61d/75d51281 establish the complement/arithmetic-literal shapes.
-- The three bitwise-literal shapes remain fresh-capture conditions (BET).
-- All other family guards and execution paths remain unchanged.
requireUnaryWordShape :: String -> WantedWorker -> JVal -> JVal -> Either String ()
requireUnaryWordShape family want binderId doc =
  case lookup family
      [("word-complement", ("not#", Nothing)),
       ("word-lit-add", ("plusWord#", Just (False, "9223372036854775808"))),
       ("word-lit-sub", ("minusWord#", Just (True, "18446744073709551615"))),
       ("word-lit-mul", ("timesWord#", Just (False, "3"))),
       ("word-lit-and", ("and#", Just (False, "9223372036854775809"))),
       ("word-lit-or", ("or#", Just (True, "9223372036854775808"))),
       ("word-lit-xor", ("xor#", Just (False, "81985529216486895")))] of
    Nothing -> Right ()
    Just (expectedOp, literalSpec) -> do
      entry <- selectTopWorker (wwUnit want) (wwModule want) (wwName want) (wwNs want) doc
      entryFields <- object entry
      binderFields <- field "binder" entryFields >>= object
      actualBinder <- field "id" binderFields
      identity True actualBinder
      unless (sameIdent actualBinder binderId) (Left "fresh unary Word full binder changed")
      binderFieldsId <- object actualBinder
      unless (all (\(key, value) -> lookup key binderFieldsId == Just (JStr value))
          [("unit", wwUnit want), ("module", wwModule want), ("name", wwName want), ("ns", wwNs want)])
        (Left "fresh unary Word qualified identity differs")
      reps <- field "reps" binderFields >>= array
      unless (reps == [JStr "lifted"]) (Left "fresh unary Word top binder is not lifted")
      rhs <- field "rhs" entryFields >>= object
      kind <- field "kind" rhs >>= string
      update <- field "update" rhs >>= string
      free <- field "free" rhs >>= array
      unless (kind == "closure" && update == "reentrant" && null free)
        (Left "fresh unary Word worker is not closed/reentrant")
      returns <- field "type_reps" rhs >>= array
      unless (returns == [JStr "word"]) (Left "fresh unary Word type_reps differs")
      formals <- field "args" rhs >>= array
      formalFields <- case formals of
        [only] -> object only
        _ -> Left "fresh unary Word worker must have exactly ONE formal"
      formalReps <- field "reps" formalFields >>= array
      unless (formalReps == [JStr "word"]) (Left "fresh unary Word formal is not word")
      formalId <- field "id" formalFields
      identity False formalId
      bodyFields <- field "body" rhs >>= object
      tag <- field "e" bodyFields >>= string
      unless (tag == "op") (Left "fresh unary Word body is not a direct original primitive")
      op <- field "op" bodyFields >>= object
      unless (lookup "k" op == Just (JStr "primop") && lookup "name" op == Just (JStr expectedOp))
        (Left "fresh unary Word primitive differs")
      results <- field "result_reps" bodyFields >>= array
      unless (results == [JStr "word"]) (Left "fresh unary Word direct result is not word")
      operands <- field "args" bodyFields >>= array
      case (literalSpec, operands) of
        (Nothing, [variable]) -> exactVar formalId variable
        (Just (literalFirst, digits), [left, right]) ->
          if literalFirst then exactLit digits left >> exactVar formalId right
            else exactVar formalId left >> exactLit digits right
        _ -> Left "fresh unary Word original operand shape differs"
  where
    sameIdent (JObj left) (JObj right) = sortOn fst left == sortOn fst right
    sameIdent _ _ = False
    identity isGlobal value = do
      fields <- object value
      let hasOrd = lookup "ord" fields /= Nothing
          keys = ["entity", "name", "ns"] ++ (if isGlobal then ["unit", "module"] else [])
            ++ (if hasOrd then ["ord"] else [])
      unless (sort (map fst fields) == sort keys && (isGlobal || hasOrd))
        (Left "fresh unary Word identity fields/ordinal differ")
      entity <- field "entity" fields >>= string
      namespace <- field "ns" fields >>= string
      identName <- field "name" fields >>= string
      unless (entity == "binding" && namespace == "v" && not (null identName))
        (Left "fresh unary Word identity is not a named value binding")
      if isGlobal
        then do
          unit <- field "unit" fields >>= string
          modul <- field "module" fields >>= string
          unless (not (null unit) && not (null modul)) (Left "fresh unary Word qualified scope is empty")
        else Right ()
      case lookup "ord" fields of
        Nothing -> Right ()
        Just (JNum "0") -> Right ()
        Just (JNum digits@(first : _))
          | first >= '1' && first <= '9' && length digits <= 10
            && all (\c -> c >= '0' && c <= '9') digits
            && (length digits < 10 || digits <= "2147483647") -> Right ()
        _ -> Left "fresh unary Word ordinal is not bounded canonical decimal"
    exactVar formal value = do
      fields <- object value
      case fields of
        [("var", actual)] | sameIdent formal actual -> Right ()
        _ -> Left "fresh unary Word operand is not the exact sole formal"
    exactLit digits value = do
      fields <- object value
      literal <- case fields of
        [("lit", actual)] -> object actual
        _ -> Left "fresh unary Word operand is not one literal"
      unless (sortOn fst literal == sortOn fst
          [("l", JStr "number"), ("type", JStr "word"), ("value", JStr digits)])
        (Left "fresh unary Word literal is not the exact captured numeric word")

-- Each comparison must survive fresh capture as its ORIGINAL direct Word#
-- operation. Nested boot nodes do not prove this envelope, and a wrapper or
-- reordered operands refuse instead of being rewritten into a passing shape.
requireWordComparisonShape :: String -> WantedWorker -> JVal -> JVal -> Either String ()
requireWordComparisonShape family want binderId doc =
  case lookup family
      [("word-lt", "ltWord#"), ("word-le", "leWord#"),
       ("word-gt", "gtWord#"), ("word-ge", "geWord#"),
       ("word-eq", "eqWord#"), ("word-ne", "neWord#")] of
    Nothing -> Right ()
    Just expectedOp -> do
      entry <- selectTopWorker (wwUnit want) (wwModule want) (wwName want) (wwNs want) doc
      entryFields <- object entry
      binderFields <- field "binder" entryFields >>= object
      actualBinder <- field "id" binderFields
      identity True actualBinder
      unless (sameIdent actualBinder binderId) (Left "fresh Word comparison full binder changed")
      binderFieldsId <- object actualBinder
      unless (all (\(key, value) -> lookup key binderFieldsId == Just (JStr value))
          [("unit", wwUnit want), ("module", wwModule want), ("name", wwName want), ("ns", wwNs want)])
        (Left "fresh Word comparison qualified identity differs")
      reps <- field "reps" binderFields >>= array
      unless (reps == [JStr "lifted"]) (Left "fresh Word comparison top binder is not lifted")
      rhs <- field "rhs" entryFields >>= object
      kind <- field "kind" rhs >>= string
      update <- field "update" rhs >>= string
      free <- field "free" rhs >>= array
      unless (kind == "closure" && update == "reentrant" && null free)
        (Left "fresh Word comparison is not closed/reentrant")
      returns <- field "type_reps" rhs >>= array
      unless (returns == [JStr "int"]) (Left "fresh Word comparison type_reps is not int")
      formals <- field "args" rhs >>= array
      (first, second) <- case formals of
        [left, right] -> do
          first <- wordFormal left
          second <- wordFormal right
          unless (not (sameIdent first second)) (Left "fresh Word comparison repeats a formal identity")
          Right (first, second)
        _ -> Left "fresh Word comparison must have exactly TWO formals"
      bodyFields <- field "body" rhs >>= object
      tag <- field "e" bodyFields >>= string
      unless (tag == "op") (Left "fresh Word comparison body is not a direct original primitive")
      op <- field "op" bodyFields >>= object
      unless (lookup "k" op == Just (JStr "primop") && lookup "name" op == Just (JStr expectedOp))
        (Left "fresh Word comparison primitive differs")
      results <- field "result_reps" bodyFields >>= array
      unless (results == [JStr "int"]) (Left "fresh Word comparison direct result is not int")
      operands <- field "args" bodyFields >>= array
      case operands of
        [left, right] -> exactVar first left >> exactVar second right
        _ -> Left "fresh Word comparison must have exactly TWO original operands"
  where
    sameIdent (JObj left) (JObj right) = sortOn fst left == sortOn fst right
    sameIdent _ _ = False
    wordFormal value = do
      fields <- object value
      reps <- field "reps" fields >>= array
      unless (reps == [JStr "word"]) (Left "fresh Word comparison formal is not word")
      ident <- field "id" fields
      identity False ident
      Right ident
    identity isGlobal value = do
      fields <- object value
      let hasOrd = lookup "ord" fields /= Nothing
          keys = ["entity", "name", "ns"] ++ (if isGlobal then ["unit", "module"] else [])
            ++ (if hasOrd then ["ord"] else [])
      unless (sort (map fst fields) == sort keys && (isGlobal || hasOrd))
        (Left "fresh Word comparison identity fields/ordinal differ")
      entity <- field "entity" fields >>= string
      namespace <- field "ns" fields >>= string
      identName <- field "name" fields >>= string
      unless (entity == "binding" && namespace == "v" && not (null identName))
        (Left "fresh Word comparison identity is not a named value binding")
      if isGlobal
        then do
          unit <- field "unit" fields >>= string
          modul <- field "module" fields >>= string
          unless (not (null unit) && not (null modul)) (Left "fresh Word comparison qualified scope is empty")
        else Right ()
      case lookup "ord" fields of
        Nothing -> Right ()
        Just (JNum "0") -> Right ()
        Just (JNum digits@(first : _))
          | first >= '1' && first <= '9' && length digits <= 10
            && all (\c -> c >= '0' && c <= '9') digits
            && (length digits < 10 || digits <= "2147483647") -> Right ()
        _ -> Left "fresh Word comparison ordinal is not bounded canonical decimal"
    exactVar formal value = do
      fields <- object value
      case fields of
        [("var", actual)] | sameIdent formal actual -> Right ()
        _ -> Left "fresh Word comparison operand differs from its exact ordered formal"

-- Both cast directions require the fresh ORIGINAL unary primitive envelope;
-- preserving 64 bits in the plan does not prove producer shape by itself.
requireCastShape :: String -> WantedWorker -> JVal -> JVal -> Either String ()
requireCastShape family want binderId doc =
  case lookup family
      [("word2int", ("word2Int#", "word", "int")),
       ("int2word", ("int2Word#", "int", "word")),
       ("int-to-int64", ("intToInt64#", "int", "int64")),
       ("word64-to-word", ("word64ToWord#", "word64", "word")),
       ("word-to-word64", ("wordToWord64#", "word", "word64"))] of
    Nothing -> Right ()
    Just (expectedOp, inputRep, outputRep) -> do
      entry <- selectTopWorker (wwUnit want) (wwModule want) (wwName want) (wwNs want) doc
      entryFields <- object entry
      binderFields <- field "binder" entryFields >>= object
      actualBinder <- field "id" binderFields
      identity True actualBinder
      unless (sameIdent actualBinder binderId) (Left "fresh cast full binder changed")
      binderFieldsId <- object actualBinder
      unless (all (\(key, value) -> lookup key binderFieldsId == Just (JStr value))
          [("unit", wwUnit want), ("module", wwModule want), ("name", wwName want), ("ns", wwNs want)])
        (Left "fresh cast qualified identity differs")
      reps <- field "reps" binderFields >>= array
      unless (reps == [JStr "lifted"]) (Left "fresh cast top binder is not lifted")
      rhs <- field "rhs" entryFields >>= object
      kind <- field "kind" rhs >>= string
      update <- field "update" rhs >>= string
      free <- field "free" rhs >>= array
      unless (kind == "closure" && update == "reentrant" && null free)
        (Left "fresh cast worker is not closed/reentrant")
      returns <- field "type_reps" rhs >>= array
      unless (returns == [JStr outputRep]) (Left "fresh cast type_reps differs from its direction")
      formals <- field "args" rhs >>= array
      formalFields <- case formals of
        [only] -> object only
        _ -> Left "fresh cast worker must have exactly ONE formal"
      formalReps <- field "reps" formalFields >>= array
      unless (formalReps == [JStr inputRep]) (Left "fresh cast input rep differs from its direction")
      formalId <- field "id" formalFields
      identity False formalId
      bodyFields <- field "body" rhs >>= object
      tag <- field "e" bodyFields >>= string
      unless (tag == "op") (Left "fresh cast body is not a direct original primitive")
      op <- field "op" bodyFields >>= object
      unless (lookup "k" op == Just (JStr "primop") && lookup "name" op == Just (JStr expectedOp))
        (Left "fresh cast primitive differs from its direction")
      results <- field "result_reps" bodyFields >>= array
      unless (results == [JStr outputRep]) (Left "fresh cast direct result differs from its direction")
      operands <- field "args" bodyFields >>= array
      case operands of
        [variable] -> do
          fields <- object variable
          case fields of
            [("var", actual)] | sameIdent formalId actual -> Right ()
            _ -> Left "fresh cast operand is not the exact sole formal"
        _ -> Left "fresh cast must have exactly ONE original operand"
  where
    sameIdent (JObj left) (JObj right) = sortOn fst left == sortOn fst right
    sameIdent _ _ = False
    identity isGlobal value = do
      fields <- object value
      let hasOrd = lookup "ord" fields /= Nothing
          keys = ["entity", "name", "ns"] ++ (if isGlobal then ["unit", "module"] else [])
            ++ (if hasOrd then ["ord"] else [])
      unless (sort (map fst fields) == sort keys && (isGlobal || hasOrd))
        (Left "fresh cast identity fields/ordinal differ")
      entity <- field "entity" fields >>= string
      namespace <- field "ns" fields >>= string
      identName <- field "name" fields >>= string
      unless (entity == "binding" && namespace == "v" && not (null identName))
        (Left "fresh cast identity is not a named value binding")
      if isGlobal
        then do
          unit <- field "unit" fields >>= string
          modul <- field "module" fields >>= string
          unless (not (null unit) && not (null modul)) (Left "fresh cast qualified scope is empty")
        else Right ()
      case lookup "ord" fields of
        Nothing -> Right ()
        Just (JNum "0") -> Right ()
        Just (JNum digits@(first : _))
          | first >= '1' && first <= '9' && length digits <= 10
            && all (\c -> c >= '0' && c <= '9') digits
            && (length digits < 10 || digits <= "2147483647") -> Right ()
        _ -> Left "fresh cast ordinal is not bounded canonical decimal"

-- A bitwise fixture must retain its ORIGINAL direct binary Word# envelope.
-- Neither nested boot nodes nor synthetic plans establish this fresh shape.
requireWordBitShape :: String -> WantedWorker -> JVal -> JVal -> Either String ()
requireWordBitShape family want binderId doc =
  case lookup family [("word-and", "and#"), ("word-or", "or#"), ("word-xor", "xor#")] of
    Nothing -> Right ()
    Just expectedOp -> do
      entry <- selectTopWorker (wwUnit want) (wwModule want) (wwName want) (wwNs want) doc >>= object
      binder <- field "binder" entry >>= object
      actualId <- field "id" binder
      identity True actualId
      actualFields <- object actualId
      unless (sameIdent actualId binderId && all (\(key, value) -> lookup key actualFields == Just (JStr value))
          [("unit", wwUnit want), ("module", wwModule want), ("name", wwName want), ("ns", wwNs want)])
        (Left "fresh Word bitwise full qualified binder differs")
      unless (lookup "reps" binder == Just (JArr [JStr "lifted"])) (Left "fresh Word bitwise top binder is not lifted")
      rhs <- field "rhs" entry >>= object
      unless (all (\(key, value) -> lookup key rhs == Just value)
          [("kind", JStr "closure"), ("update", JStr "reentrant"), ("free", JArr []), ("type_reps", JArr [JStr "word"])])
        (Left "fresh Word bitwise worker is not closed/reentrant word-returning")
      args <- field "args" rhs >>= array
      (first, second) <- case args of
        [a, b] -> do
          left <- wordFormal a
          right <- wordFormal b
          unless (not (sameIdent left right)) (Left "fresh Word bitwise formal identities repeat")
          Right (left, right)
        _ -> Left "fresh Word bitwise worker must have exactly TWO formals"
      body <- field "body" rhs >>= object
      unless (lookup "e" body == Just (JStr "op") && lookup "result_reps" body == Just (JArr [JStr "word"]))
        (Left "fresh Word bitwise body is not a direct word-result operation")
      operation <- field "op" body >>= object
      unless (lookup "k" operation == Just (JStr "primop") && lookup "name" operation == Just (JStr expectedOp))
        (Left "fresh Word bitwise original primitive differs")
      operands <- field "args" body >>= array
      case operands of
        [a, b] -> exactVar first a >> exactVar second b
        _ -> Left "fresh Word bitwise primitive must have exactly TWO operands"
  where
    sameIdent (JObj left) (JObj right) = sortOn fst left == sortOn fst right
    sameIdent _ _ = False
    wordFormal value = do
      fields <- object value
      unless (lookup "reps" fields == Just (JArr [JStr "word"])) (Left "fresh Word bitwise formal is not word")
      ident <- field "id" fields
      identity False ident
      Right ident
    exactVar expected value = do
      fields <- object value
      case fields of
        [("var", actual)] | sameIdent expected actual -> Right ()
        _ -> Left "fresh Word bitwise operand is not its exact ordered formal"
    identity isGlobal value = do
      fields <- object value
      let hasOrd = lookup "ord" fields /= Nothing
          keys = ["entity", "name", "ns"] ++ (if isGlobal then ["unit", "module"] else [])
            ++ (if hasOrd then ["ord"] else [])
      identName <- field "name" fields >>= string
      unless (sort (map fst fields) == sort keys && (isGlobal || hasOrd) && not (null identName)
          && lookup "entity" fields == Just (JStr "binding") && lookup "ns" fields == Just (JStr "v"))
        (Left "fresh Word bitwise identity fields/scope differ")
      forM_ (if isGlobal then ["unit", "module"] else []) $ \key -> do
        scope <- field key fields >>= string
        unless (not (null scope)) (Left "fresh Word bitwise qualified scope is empty")
      unless (maybe True ordinal (lookup "ord" fields)) (Left "fresh Word bitwise ordinal is not bounded canonical decimal")
    ordinal (JNum "0") = True
    ordinal (JNum digits@(first : _)) = first >= '1' && first <= '9' && length digits <= 10
      && all (\c -> c >= '0' && c <= '9') digits && (length digits < 10 || digits <= "2147483647")
    ordinal _ = False

-- These FIVE original fixtures pin count3, not every admitted shift count.
-- Fresh capture must expose the exact primitive/rep/formal/order below; a
-- rewritten arithmetic worker or a wrapper is a refusal, never substitute proof.
requireShiftLiteralShape :: String -> WantedWorker -> JVal -> JVal -> Either String ()
requireShiftLiteralShape family want binderId doc =
  case lookup family
      [("int-shift-l", ("int", "uncheckedIShiftL#")),
       ("int-shift-ra", ("int", "uncheckedIShiftRA#")),
       ("int-shift-rl", ("int", "uncheckedIShiftRL#")),
       ("word-shift-l", ("word", "uncheckedShiftL#")),
       ("word-shift-rl", ("word", "uncheckedShiftRL#"))] of
    Nothing -> Right ()
    Just (rep, expectedOp) -> do
      entry <- selectTopWorker (wwUnit want) (wwModule want) (wwName want) (wwNs want) doc >>= object
      binder <- field "binder" entry >>= object
      actualId <- field "id" binder
      identity True actualId
      actualFields <- object actualId
      unless (sameIdent actualId binderId && all (\(key, value) -> lookup key actualFields == Just (JStr value))
          [("unit", wwUnit want), ("module", wwModule want), ("name", wwName want), ("ns", wwNs want)])
        (Left "fresh shift full qualified binder differs")
      unless (lookup "reps" binder == Just (JArr [JStr "lifted"])) (Left "fresh shift top binder is not lifted")
      rhs <- field "rhs" entry >>= object
      unless (all (\(key, value) -> lookup key rhs == Just value)
          [("kind", JStr "closure"), ("update", JStr "reentrant"), ("free", JArr []), ("type_reps", JArr [JStr rep])])
        (Left "fresh shift worker is not closed/reentrant with its original scalar result")
      formals <- field "args" rhs >>= array
      onlyFormal <- case formals of
        [formal] -> do
          fields <- object formal
          unless (lookup "reps" fields == Just (JArr [JStr rep])) (Left "fresh shift formal rep differs")
          ident <- field "id" fields
          identity False ident
          Right ident
        _ -> Left "fresh shift worker must have exactly ONE formal"
      body <- field "body" rhs >>= object
      unless (lookup "e" body == Just (JStr "op") && lookup "result_reps" body == Just (JArr [JStr rep]))
        (Left "fresh shift body is not a direct original scalar operation")
      operation <- field "op" body >>= object
      unless (lookup "k" operation == Just (JStr "primop") && lookup "name" operation == Just (JStr expectedOp))
        (Left "fresh shift original primitive differs")
      operands <- field "args" body >>= array
      case operands of
        [JObj [("var", actual)], JObj [("lit", JObj literal)]]
          | sameIdent actual onlyFormal && sortOn fst literal == sortOn fst
              [("l", JStr "number"), ("type", JStr "int"), ("value", JStr "3")] -> Right ()
        _ -> Left "fresh shift operands must be the exact formal then number/int literal3"
  where
    sameIdent (JObj left) (JObj right) = sortOn fst left == sortOn fst right
    sameIdent _ _ = False
    identity isGlobal value = do
      fields <- object value
      let hasOrd = lookup "ord" fields /= Nothing
          keys = ["entity", "name", "ns"] ++ (if isGlobal then ["unit", "module"] else [])
            ++ (if hasOrd then ["ord"] else [])
      identName <- field "name" fields >>= string
      unless (sort (map fst fields) == sort keys && (isGlobal || hasOrd) && not (null identName)
          && lookup "entity" fields == Just (JStr "binding") && lookup "ns" fields == Just (JStr "v"))
        (Left "fresh shift identity fields/scope differ")
      forM_ (if isGlobal then ["unit", "module"] else []) $ \key -> do
        scope <- field key fields >>= string
        unless (not (null scope)) (Left "fresh shift qualified scope is empty")
      unless (maybe True ordinal (lookup "ord" fields)) (Left "fresh shift ordinal is not bounded canonical decimal")
    ordinal (JNum "0") = True
    ordinal (JNum digits@(first : _)) = first >= '1' && first <= '9' && length digits <= 10
      && all (\c -> c >= '0' && c <= '9') digits && (length digits < 10 || digits <= "2147483647")
    ordinal _ = False

-- The JVM consumes everything before the main-class token. The trace option
-- belongs to the compiler, so insert it after that ONE exact token only.
traceCompilerArgs :: [String] -> Either String [String]
traceCompilerArgs args =
  case break (== "ghcjvm.compiler.Main") args of
    (before, mainClass : after) | mainClass `notElem` after ->
      Right (before ++ [mainClass, "--trace-phases"] ++ after)
    _ -> Left "ordinary compiler argv must contain exactly one ghcjvm.compiler.Main token"

recordedTarget :: JVal -> BS.ByteString -> Either String (String, String)
recordedTarget binderId trace = do
  decoded <- either (Left . show) Right (Utf8.decodeUtf8' trace)
  let records = [record | line <- lines (Text.unpack decoded),
        Just record <- [stripPrefix "ghc-jvm-compiler: " line], ": plan-target " `contains` record]
  parsed <- mapM parseRecord records
  case [(owner, label) | (owner, label, ident) <- parsed, sameObject ident binderId] of
    [target] -> Right target
    _ -> Left "successful current ordinary compiler has no unique exact-Ident first-target record"
  where
    contains needle value = any (isPrefixOf needle) (suffixes value)
    suffixes [] = [[]]
    suffixes value@(_ : rest) = value : suffixes rest
    parseRecord value = do
      (owner, rest) <- splitMarker [] value
      let (label, remaining) = span (/= ' ') rest
      keyText <- maybe (Left "malformed target record key") Right (stripPrefix " " remaining)
      unless (validLabel label) (Left "malformed target b-label")
      ident <- parseJson keyText
      _ <- object ident
      Right (owner, label, ident)
    splitMarker _ [] = Left "malformed plan-target record"
    splitMarker acc value@(c : rest) = case stripPrefix ": plan-target " value of
      Just remainder -> Right (reverse acc, remainder)
      Nothing -> splitMarker (c : acc) rest
    validLabel ('b' : digits) = not (null digits) && all (\c -> c >= '0' && c <= '9') digits
    validLabel _ = False
    sameObject (JObj left) (JObj right) = sortOn fst left == sortOn fst right
    sameObject _ _ = False

object :: JVal -> Either String [(String, JVal)]
object (JObj fields) = Right fields
object _ = Left "expected object"

field :: String -> [(String, JVal)] -> Either String JVal
field name = maybe (Left ("missing " ++ name)) Right . lookup name

string :: JVal -> Either String String
string (JStr value) = Right value
string _ = Left "expected string"

array :: JVal -> Either String [JVal]
array (JArr values) = Right values
array _ = Left "expected array"

caps :: CaptureCaps
caps = CaptureCaps 1048576 1048576 8388608 1048576

run :: Tools -> FilePath -> String -> FilePath -> FilePath -> [String] -> IO (BS.ByteString, BS.ByteString)
run = runChild CompilerChild

runChild :: ChildRole -> Tools -> FilePath -> String -> FilePath -> FilePath -> [String] -> IO (BS.ByteString, BS.ByteString)
runChild role tools owned label cwd executable argv = do
  let logDir = owned </> label
      tmp = logDir </> "tmp"
      home = logDir </> "home"
      (environment, profile) = case role of
        CompilerChild -> (["TMPDIR=" ++ tmp, "HOME=" ++ home], tCompilerProfile tools)
        GuestRuntime guestProfile guestHome guestTmp ->
          (["-i", "PATH=/usr/bin:/bin", "LC_ALL=C", "HOME=" ++ guestHome, "TMPDIR=" ++ guestTmp], guestProfile)
      request = SupervisedRequest (tSupervisor tools) "/usr/bin/env"
        (environment ++ ["/usr/bin/sandbox-exec", "-f", profile, executable] ++ argv) 120 60 135
  mapM_ createDirectory [logDir, tmp, home]
  writeFile (logDir </> "request.txt") (show (role, cwd, request) ++ "\n")
  putStrLn ("START " ++ label)
  start <- getMonotonicTime
  outcome <- withCurrentDirectory cwd (runCaptured request caps)
  end <- getMonotonicTime
  saveDrain logDir "stdout" (coStdout outcome)
  saveDrain logDir "stderr" (coStderr outcome)
  writeFile (logDir </> "outcome.txt") (show (coProc outcome, end-start) ++ "\n")
  putStrLn ("END " ++ label ++ " " ++ show (coProc outcome) ++ " seconds=" ++ show (end-start))
  out <- BS.pack <$> complete (coStdout outcome)
  err <- BS.pack <$> complete (coStderr outcome)
  assert (label ++ ": actual tool exit 0; inspect retained logs on refusal") (coProc outcome == ProcOk)
  let marker = C8.pack "supervisor: tool-terminal si_code si_status 1 0\n"
  assert "exact successful supervisor terminal evidence" (marker `BS.isSuffixOf` err)
  return (out, BS.take (BS.length err - BS.length marker) err)

saveDrain :: FilePath -> String -> Either CaptureFailure DrainOutcome -> IO ()
saveDrain dir label result = do
  let value = either cfPartial id result
  BS.writeFile (dir </> (label ++ ".bin")) (BS.pack (doKept value))
  writeFile (dir </> (label ++ ".capture.txt"))
    (show (either (Just . cfReason) (const Nothing) result, doTotal value,
      doEOF value, doCapped value, doHitDrainBound value) ++ "\n")

complete :: Either CaptureFailure DrainOutcome -> IO [Word8]
complete (Right value) | doEOF value && not (doCapped value) && not (doHitDrainBound value) = return (doKept value)
complete _ = ioError (userError "FAIL: incomplete/capped captured stream; raw partial evidence retained")

regularNonempty :: FilePath -> IO ()
regularNonempty path = do
  status <- getSymbolicLinkStatus path
  size <- getFileSize path
  assert "actual nonempty regular product" (isRegularFile status && not (isSymbolicLink status) && size > 0)

-- The existing protected receipt validator is specialized to planWorker.
-- Reuse its exact six-key contract/hex checks without changing its oracle or
-- globals; apply those same checks to this actual plan's selected worker.
-- SIX bit selectors use v1.1; FIVE shift selectors use v1.2. Keep the old
-- script byte-exact and change only its ONE admission assertion, never data
-- or protected module globals. Drift is a loud test setup refusal.
receiptScriptFor :: String -> Either String String
receiptScriptFor family
  | family `elem` ["int-shift-l", "int-shift-ra", "int-shift-rl", "word-shift-l", "word-shift-rl"] = do
      let old = "assert plan['admission'] == dict(worker=plan['worker'], doc_sha256=plan['doc_sha256'], source_sha256=plan['source_sha256'], gate=protected.PLAN_GATE)"
          versioned = "assert plan['admission'] == dict(worker=plan['worker'], doc_sha256=plan['doc_sha256'], source_sha256=plan['source_sha256'], gate='native-plan-v1.2')"
          sourceLines = lines receiptScript
      unless (length (filter (== old) sourceLines) == 1) (Left "v1 receipt admission assertion drifted")
      Right (unlines [if line == old then versioned else line | line <- sourceLines])
  | family `elem` ["word-and", "word-or", "word-xor", "word-lit-and", "word-lit-or", "word-lit-xor"] = do
      let old = "assert plan['admission'] == dict(worker=plan['worker'], doc_sha256=plan['doc_sha256'], source_sha256=plan['source_sha256'], gate=protected.PLAN_GATE)"
          versioned = "assert plan['admission'] == dict(worker=plan['worker'], doc_sha256=plan['doc_sha256'], source_sha256=plan['source_sha256'], gate='native-plan-v1.1')"
          sourceLines = lines receiptScript
      unless (length (filter (== old) sourceLines) == 1) (Left "v1 receipt admission assertion drifted")
      Right (unlines [if line == old then versioned else line | line <- sourceLines])
  | otherwise = Right receiptScript

receiptScript :: String
receiptScript = unlines
  [ "import hashlib, importlib.util, json, sys, zipfile"
  , "from pathlib import Path"
  , "repo, src, doc, side, ordinary, planned, final, evidence, target = map(Path, sys.argv[1:])"
  , "def load(name, path):"
  , "    spec = importlib.util.spec_from_file_location(name, path); mod = importlib.util.module_from_spec(spec); sys.modules[name] = mod; spec.loader.exec_module(mod); return mod"
  , "protected = load('plan_receipt_contract', repo / 'tests/e2e/test_native_plan_mvp.py')"
  , "builder = load('jar_contract', repo / 'tests/e2e/fixtures/jarhello/jar_builder.py')"
  , "assets = load('native_asset_contract', repo / 'native-hs/native-jar-accept/native_layout_check.py')"
  , "def unique(pairs):"
  , "    result = {}"
  , "    for k, v in pairs:"
  , "        assert k not in result, ('duplicate key', k)"
  , "        result[k] = v"
  , "    return result"
  , "decode = lambda raw: json.loads(raw.decode('utf-8'), object_pairs_hook=unique)"
  , "sha = lambda raw: hashlib.sha256(raw).hexdigest()"
  , "plan_bytes = side.read_bytes(); plan = decode(plan_bytes)"
  , "assert plan['doc_sha256'] == sha(doc.read_bytes()) and plan['source_sha256'] == sha(src.read_bytes())"
  , "assert plan['admission'] == dict(worker=plan['worker'], doc_sha256=plan['doc_sha256'], source_sha256=plan['source_sha256'], gate=protected.PLAN_GATE)"
  , "assert target.is_file() and target.stat().st_size > 0"
  , "evidence.mkdir()"
  , "with zipfile.ZipFile(ordinary) as z:"
  , "    assert protected.PLAN_PATH not in z.namelist() and protected.PLAN_RECEIPT_PATH not in z.namelist()"
  , "    m = decode(z.read(plan['method']['owner'] + '.link.json'))"
  , "    rows = [b for b in m['bindings'] if all(b['id'].get(k) == v for k, v in plan['worker'].items())]"
  , "    assert len(rows) == 1 and rows[0]['kind'] == 'function' and 'refusal' not in rows[0]"
  , "    assert 'b' + str(rows[0]['label']) == plan['method']['name']"
  , "previous = None"
  , "for tag, path in [('program', planned), ('standalone', final)]:"
  , "    with zipfile.ZipFile(path) as z:"
  , "        assert len(z.namelist()) == len(set(z.namelist()))"
  , "        raw = z.read(protected.PLAN_RECEIPT_PATH); receipt = decode(raw)"
  , "        assert set(receipt) == protected.PLAN_RECEIPT_KEYS and type(receipt['plan_receipt_schema']) is int and receipt['plan_receipt_schema'] == 1"
  , "        assert receipt['worker'] == plan['worker']"
  , "        assert all(protected._is_sha256_hex(receipt[k]) for k in ('source_sha256', 'plan_sha256', 'class_sha256'))"
  , "        assert receipt['source_sha256'] == sha(src.read_bytes())"
  , "        assert z.read(protected.PLAN_PATH) == plan_bytes and receipt['plan_sha256'] == sha(plan_bytes)"
  , "        cls = plan['method']['owner'] + '.class'; assert receipt['emitted_class'] == cls"
  , "        cls_bytes = z.read(cls); assert receipt['class_sha256'] == sha(cls_bytes)"
  , "        assert raw == json.dumps(receipt, ensure_ascii=False, sort_keys=True, separators=(',', ':')).encode('utf-8')"
  , "        if previous is not None: assert previous == (raw, cls_bytes)"
  , "        previous = raw, cls_bytes"
  , "        entry_raw = z.read('META-INF/ghcjvm/entry.json'); assert not builder.validate_entry_json(entry_raw)"
  , "        entry = decode(entry_raw); assert entry['io'] is True and entry['declaring_module'] == 'Main'"
  , "        for name, payload in [('receipt.json', raw), ('entry.json', entry_raw), ('emitted.class', cls_bytes)]: (evidence / (tag + '-' + name)).write_bytes(payload)"
  , "        if tag == 'standalone':"
  , "            assert not builder.validate_manifest(z.read('META-INF/MANIFEST.MF'))"
  , "            assert any(n.startswith(builder.LICENSE_DIR) for n in z.namelist()); assets.validate_native_archive(z)"
  , "print('PASS strict six-key method-plan receipt, source/doc/plan/class binding, ordinary target and Main IO entry')"
  ]

profileScript :: String
profileScript = unlines
  [ "import sys"
  , "from pathlib import Path"
  , "repo, kind, exe, jdk, data, work, cwd, output = sys.argv[1:]"
  , "sys.path.insert(0, str(Path(repo) / 'scripts'))"
  , "from jvm_sandbox import profile, native_inputs"
  , "exe = Path(exe).resolve(); extra = ['(allow file-read* (literal \"/dev/null\"))']"
  , "assert kind in ('native', 'jar')"
  , "inputs = native_inputs(exe) if kind == 'native' else [Path(data)]"
  , "jdk = None if kind == 'native' else Path(jdk).resolve()"
  , "if kind == 'jar': extra.append('(deny file-read* (subpath \"/nix/store\"))')"
  , "Path(output).write_text(profile(Path(work), exe, inputs, jdk, literals=(Path(cwd),), extra=tuple(extra)))"
  ]

runtime :: Tools -> FilePath -> String -> FilePath -> FilePath -> FilePath -> Maybe FilePath -> IO BS.ByteString
runtime tools dir label java jdk input jar = do
  let assets = dir </> (label ++ " assets")
      cwd = assets </> "copied product only"
      work = assets </> "work"
      home = work </> "home"
      profile = assets </> "runtime.sb"
      copied = cwd </> "Main.jar"
      kind = maybe "native" (const "jar") jar
      exe = maybe input (const java) jar
  mapM_ createDirectory [assets, cwd, work, home]
  case jar of
    Nothing -> return ()
    Just path -> do
      copyFile path copied
      setFileMode copied 0o444
      assert "ONLY the standalone JAR was copied" . (== ["Main.jar"]) =<< listDirectory cwd
      original <- BS.readFile path
      assert "copied JAR exact bytes" . (== original) =<< BS.readFile copied
  (outProfile, errProfile) <- run tools dir (label ++ "-profile") assets (tPython tools)
    ["-I", "-B", "-c", profileScript, tRepo tools, kind, exe, jdk, copied, work, cwd, profile]
  assert "profile construction is silent" (BS.null outProfile && BS.null errProfile)
  let productArgs = maybe ["+RTS", "-M64m", "-RTS"] (const ["-jar", copied]) jar
  (out, err) <- runChild (GuestRuntime profile home work) tools dir label cwd exe productArgs
  assert "empty native/JAR runtime stderr" (BS.null err)
  entries <- sort <$> listDirectory work
  writeFile (assets </> "runtime-residue.txt") (show entries ++ "\n")
  assert "no extracted native assets or unexpected runtime work survives"
    (null (filter (\name -> name /= "home" && not ("hsperfdata_" `isPrefixOf` name)) entries))
  status <- getSymbolicLinkStatus home
  assert "owned HOME remains a directory" (isDirectory status && not (isSymbolicLink status))
  assert "empty owned runtime HOME" . null =<< listDirectory home
  return out
