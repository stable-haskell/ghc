-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | TEST ONLY: public installed native CLI automatic whole-method plans.
-- SOURCE ONLY until a controlled strict build and all three real legs pass.
-- Args (absolute): INSTALL_HOME PUBLIC_INSTALLED_CLI PINNED_GHC SUPERVISOR
-- SHA256SUM PYTHON REPOSITORY RELOCATED_JDK COMPILER_PROFILE ABSENT_OWNED_DIR.
-- Optional prefix: --cases one,zero,multiple selects a nonempty subset in
-- the fixed corpus order. Default is all three; all fixture bytes stay bound.
-- PUBLIC_INSTALLED_CLI is INSTALL_HOME/bin/jvm-unknown-java25-ghc. Every
-- public call is Main.hs ONLY: no home/worker/sidecar/entry/tool/resource
-- override. InstalledCompiler clears GHC_JVM_HOME/JAVA_HOME; default resource
-- discovery and automatic plan selection are the behavior under test.
--
-- Three immutable fixtures: one rawNegate worker -> plan+six-key receipt;
-- Hello -> neither; three raw arithmetic workers -> neither. All fresh
-- pinned native -O1 controls for selected cases run BEFORE any public CLI call.
-- Sources, raw captures, input bindings, products, extracted plan/class/entry
-- evidence and copied-JAR results remain in the exclusively acquired directory.
-- Python is TEST ONLY the existing receipt/archive contract and sandbox
-- inspection; Haskell uses the established SHA provider and PlanModel decoder.
-- No production pipeline, encoder, target record or plan sidecar is recreated.
--
-- PROOF LIMIT: normal CLI cleanup removes the consumed fresh JSTG. Its bytes
-- and independently recomputed doc SHA are unavailable through this public
-- interface. Embedded plan/admission doc SHA equality is an ASSERTION only;
-- this adapter does not claim an independent consumed-document hash proof.
-- Source/plan/class hashes, strict plan structure and public runtime behavior
-- ARE checked. Full source/frontend/document provenance requires separately
-- bound production composition evidence, without altering this public argv.
--
-- Caller: trusted outer controller OUTSIDE sandbox, full immutable prefix,
-- JDK/tool/helper/source closure bound before/after, clean pinned SDK/otool env,
-- complete-tree RSS4GiB/process24/log32MiB/live-host/total-wall guard and owned
-- process cleanup. Each compiler/control/inspection child gets the explicit
-- compiler profile; every guest gets ONLY its own strict runtime profile.
-- CLI wall300s/CPU60, others wall120s/CPU60, adapter +15s. Runtime is copied
-- JAR ONLY, plain java -jar, denied Nix/network/fork, empty owned HOME/TMPDIR.
-- Genuine async propagates. Nothing is deleted; caller owns final cleanup.
-- Build -Wall -Werror -threaded -rtsopts; existing six boot packages and
-- native-driver/installed-resources/jstg-input/jstg-reader/proc-adapter/plan-model.
module Main (main) where

import BoundedInput (BoundedInput (..), readBoundedInput)
import Capture (CaptureFailure (..), DrainOutcome (..))
import Control.Monad (forM, forM_, unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.List (isPrefixOf, nub, sort)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Utf8
import Data.Word (Word8)
import DriverBinding (shaProvider)
import GHC.Clock (getMonotonicTime)
import Jstg.Json (parseJson)
import PlanModel (Plan (..), WorkerIdent (..), decodePlan, encodePlan, validatePlan)
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..))
import SupervisedCapture (CaptureCaps (..), CapturedOutcome (..), runCaptured)
import System.Directory
  ( canonicalizePath, copyFile, createDirectory, doesFileExist, getFileSize
  , listDirectory, withCurrentDirectory )
import System.Environment (getArgs)
import System.FilePath ((</>), isAbsolute)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.Posix.Files
  ( getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink, setFileMode )

data Tools = Tools
  { installHome :: FilePath, installedCli :: FilePath, nativeGhc :: FilePath
  , supervisor :: FilePath, sha256sum :: FilePath, python :: FilePath
  , repository :: FilePath, relocatedJdk :: FilePath, compilerProfile :: FilePath }
  deriving (Show)

data ChildRole = CompilerChild | InstalledCompiler | GuestRuntime FilePath FilePath FilePath
  deriving (Show)

data Fixture = Fixture String FilePath String (Maybe String) Int
data Product = Product String FilePath FilePath BS.ByteString (Maybe String)

fixtures :: [Fixture]
fixtures =
  [ Fixture "one-negate" "native-hs/plan-int-negate/fixtures/negate/Main.hs"
      "54a6ce93a37d6145335eee796b847ad65dabca32f7b20492bc2558e817bd70e5" (Just "rawNegate") 9
  , Fixture "zero-hello" "native-hs/native-jar-accept/fixtures/Hello.hs"
      "f905c14105addab731f0c205bf8bfec7b77fe805a8609c9e2c76fbeac96b0c93" Nothing 0
  , Fixture "multiple-arithmetic" "native-hs/plan-int-arithmetic/fixtures/arith/Main.hs"
      "d4d1bbe78915fc976bc002fe6015cf8396e92377ab6ccc4e0d3450627ff94917" Nothing 12
  ]

fixtureCase :: Fixture -> String
fixtureCase (Fixture name _ _ _ _) = takeWhile (/= '-') name

selectCases :: [String] -> Either String ([Fixture], [String])
selectCases ("--cases":value:args)
  | any null names || any (`notElem` map fixtureCase fixtures) names
      || length names /= length (nub names) =
      Left "UNRUN: --cases requires distinct names from one,zero,multiple"
  | otherwise = Right (filter ((`elem` names) . fixtureCase) fixtures, args)
  where
    names = split value
    split text = case break (== ',') text of
      (name, []) -> [name]
      (name, _:rest) -> name : split rest
selectCases ["--cases"] = Left "UNRUN: --cases needs a comma-separated selection"
selectCases args = Right (fixtures, args)

pinnedGhc :: FilePath
pinnedGhc = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"

assert :: String -> Bool -> IO ()
assert label ok = unless ok (ioError (userError ("FAIL: " ++ label)))

require :: Show e => Either e a -> IO a
require = either (ioError . userError . show) return

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  (selected, args) <- getArgs >>= require . selectCases
  case args of
    [home, cli, ghc, sup, sha, py, repo, jdk, profile, owned] -> do
      assert "absolute NUL-free paths" (all (\p -> isAbsolute p && '\0' `notElem` p) args)
      assert "exact pinned native GHC" (ghc == pinnedGhc)
      check (Tools home cli ghc sup sha py repo jdk profile) owned selected
    _ -> ioError (userError "UNRUN: expected INSTALL_HOME PUBLIC_INSTALLED_CLI PINNED_GHC SUPERVISOR SHA256SUM PYTHON REPOSITORY RELOCATED_JDK COMPILER_PROFILE ABSENT_OWNED_DIR")

check :: Tools -> FilePath -> [Fixture] -> IO ()
check tools spelling selected = do
  actualCli <- canonicalizePath (installedCli tools)
  expectedCli <- canonicalizePath (installHome tools </> "bin/jvm-unknown-java25-ghc")
  assert "actual PUBLIC installed canonical CLI" (actualCli == expectedCli)
  jdk <- canonicalizePath (relocatedJdk tools)
  assert "copied-JAR JDK outside Nix" (not ("/nix/store/" `isPrefixOf` (jdk ++ "/")))
  java <- canonicalizePath (jdk </> "bin/java")
  let repo = repository tools
      paths = [repo </> path | Fixture _ path _ _ _ <- fixtures]
        ++ [installedCli tools, nativeGhc tools, supervisor tools, sha256sum tools,
            python tools, java, compilerProfile tools]
        ++ map (repo </>) ["scripts/jvm_sandbox.py", "scripts/procgroup.py", "scripts/agent_env.py",
            "tests/e2e/test_native_plan_mvp.py", "tests/e2e/test_source_to_jar_demo.py",
            "tests/e2e/fixtures/jarhello/jar_builder.py", "native-hs/native-jar-accept/native_layout_check.py"]
  forM_ paths $ \path -> do
    present <- doesFileExist path
    unless present (ioError (userError ("UNRUN: required input unavailable: " ++ path)))
  createDirectory spelling
  owned <- canonicalizePath spelling
  before <- bindings tools paths
  writeFile (owned </> "input-bindings.before.txt") (show (tools, map fixtureCase selected, before) ++ "\n")
  report owned selected 0
  -- All selected independent native controls precede any installed compile.
  products <- forM selected (prepare tools owned java jdk)
  forM_ (zip ([1..] :: [Int]) products) $ \(completed, Product name dir source native worker) -> do
    let output = dir </> "Main.jar"
        inspectDir = dir </> "receipt-evidence"
    result <- runChild InstalledCompiler tools dir "installed-compile" dir 300 (installedCli tools) ["Main.hs"]
    (out, err) <- successBytes "public installed compile" result
    assert "default public compile/link announcements" (out == C8.pack "Compiling Main.hs\nLinking Main.jar\n" && BS.null err)
    regularNonempty output
    names <- sort <$> listDirectory dir
    assert "no final output staging partials" (not (any (isPrefixOf "Main.jar.") names))
    inspected <- run tools dir "receipt-inspection" dir 120 (python tools)
      ["-I", "-B", "-c", inspectionScript, repository tools, source, output, maybe "" id worker, inspectDir]
    (inspectionOut, inspectionErr) <- successBytes "strict artifact inspection" inspected
    assert "silent strict artifact inspection" (BS.null inspectionOut && BS.null inspectionErr)
    forM_ worker $ \wanted -> do
      input <- readBoundedInput 1048576 (inspectDir </> "plan.json") >>= require
      plan <- require (parseJson (decodedText input) >>= decodePlan)
      require (validatePlan plan)
      assert "canonical exact whole-method plan bytes"
        (rawBytes input == Utf8.encodeUtf8 (Text.pack (encodePlan plan)))
      sourceHash <- shaProvider (supervisor tools) (sha256sum tools) 10 5 source >>= require
      assert "actual plan binds original source and exact worker"
        (pSrcHash plan == sourceHash && pWorker plan == WorkerIdent "main" "Main" wanted "v")
      writeFile (inspectDir </> "document-binding-limit.txt")
        "Embedded plan/admission doc SHA is an assertion; consumed fresh JSTG was removed by normal public CLI cleanup. No independent doc-byte hash claim.\n"
    actual <- runtime tools dir "copied-jar-run" java jdk output (Just output)
    assert (name ++ ": exact fresh-native copied-JAR output") (actual == native)
    original <- case [path | Fixture n path _ _ _ <- fixtures, n == name] of
      [path] -> BS.readFile (repository tools </> path)
      _ -> ioError (userError "missing/ambiguous fixed fixture")
    assert "compiled source stays exact" . (== original) =<< BS.readFile source
    report owned selected completed
    putStrLn ("PASS " ++ name ++ ": actual public automatic-plan behavior + native-equal copied Main IO JAR")
  after <- bindings tools paths
  writeFile (owned </> "input-bindings.after.txt") (show after ++ "\n")
  assert "all consumed tools/helpers/fixtures unchanged" (before == after)
  putStrLn ("PASS " ++ show (length selected) ++ "/" ++ show (length selected)
    ++ " selected PUBLIC auto-plan cases " ++ show (map fixtureCase selected)
    ++ " (corpus_total=3); consumed-document independent hash proof remains separate")

report :: FilePath -> [Fixture] -> Int -> IO ()
report owned selected passed = writeFile (owned </> "case-status.txt")
  ("selected=" ++ show (length selected) ++ "; corpus_total=3; cases=" ++ show (map fixtureCase selected)
    ++ "; pass=" ++ show passed ++ "; remaining_unqualified=" ++ show (length selected-passed) ++ "\n")

prepare :: Tools -> FilePath -> FilePath -> FilePath -> Fixture -> IO Product
prepare tools owned java jdk (Fixture name relative expected worker count) = do
  let dir = owned </> (name ++ " source with spaces")
      source = dir </> "Main.hs"
      obj = dir </> "native obj"
      dumps = dir </> "native dumps"
      binary = dir </> "native-oracle"
  mapM_ createDirectory [dir, obj, dumps]
  copyFile (repository tools </> relative) source
  bound <- shaProvider (supervisor tools) (sha256sum tools) 10 5 source >>= require
  assert "immutable original fixture bytes" (bound == expected)
  built <- run tools dir "native-build" dir 120 (nativeGhc tools)
    ["--make", "-O1", "-fforce-recomp", "-rtsopts", source, "-outputdir", obj,
      "-dumpdir", dumps, "-ddump-file-prefix", "native-auto", "-o", binary]
  _ <- successBytes "fresh pinned native build" built
  regularNonempty binary
  native <- runtime tools dir "native-control" java jdk binary Nothing
  let numeric row = case C8.uncons row of
        Just ('-', rest) -> not (BS.null rest) && C8.all digit rest
        _ -> not (BS.null row) && C8.all digit row
      digit c = c >= '0' && c <= '9'
  if count == 0 then assert "protected Hello output" (native == C8.pack "Hello JVM!\n")
    else assert "complete fresh native numeric observations"
      (length (C8.lines native) == count && all numeric (C8.lines native) && C8.isSuffixOf (C8.pack "\n") native)
  return (Product name dir source native worker)

inspectionScript :: String
inspectionScript = unlines
  [ "import hashlib, importlib.util, json, sys, zipfile"
  , "from pathlib import Path"
  , "repo, source, jar, wanted, evidence = sys.argv[1:]; repo, source, jar, evidence = map(Path, (repo, source, jar, evidence))"
  , "def load(name, path):"
  , "    spec = importlib.util.spec_from_file_location(name, path); mod = importlib.util.module_from_spec(spec); sys.modules[name] = mod; spec.loader.exec_module(mod); return mod"
  , "protected = load('auto_plan_receipt_contract', repo / 'tests/e2e/test_native_plan_mvp.py')"
  , "builder = load('auto_plan_jar_contract', repo / 'tests/e2e/fixtures/jarhello/jar_builder.py')"
  , "assets = load('auto_plan_assets_contract', repo / 'native-hs/native-jar-accept/native_layout_check.py')"
  , "def unique(pairs):"
  , "    result = {}"
  , "    for k, v in pairs:"
  , "        assert k not in result, ('duplicate key', k)"
  , "        result[k] = v"
  , "    return result"
  , "decode = lambda raw: json.loads(raw.decode('utf-8'), object_pairs_hook=unique)"
  , "sha = lambda raw: hashlib.sha256(raw).hexdigest()"
  , "evidence.mkdir()"
  , "with zipfile.ZipFile(jar) as z:"
  , "    names = z.namelist(); assert len(names) == len(set(names))"
  , "    entry_raw = z.read('META-INF/ghcjvm/entry.json'); assert not builder.validate_entry_json(entry_raw)"
  , "    entry = decode(entry_raw); assert entry['io'] is True and entry['declaring_module'] == 'Main'"
  , "    assert not builder.validate_manifest(z.read('META-INF/MANIFEST.MF'))"
  , "    assert any(n.startswith(builder.LICENSE_DIR) for n in names); assets.validate_native_archive(z)"
  , "    (evidence / 'entry.json').write_bytes(entry_raw)"
  , "    if not wanted:"
  , "        assert protected.PLAN_PATH not in names and protected.PLAN_RECEIPT_PATH not in names"
  , "    else:"
  , "        raw = z.read(protected.PLAN_RECEIPT_PATH); receipt = decode(raw)"
  , "        assert set(receipt) == protected.PLAN_RECEIPT_KEYS and type(receipt['plan_receipt_schema']) is int and receipt['plan_receipt_schema'] == 1"
  , "        worker = dict(unit='main', module='Main', name=wanted, ns='v'); assert receipt['worker'] == worker"
  , "        assert all(protected._is_sha256_hex(receipt[k]) for k in ('source_sha256','plan_sha256','class_sha256'))"
  , "        assert receipt['source_sha256'] == sha(source.read_bytes())"
  , "        plan_raw = z.read(protected.PLAN_PATH); plan = decode(plan_raw)"
  , "        assert receipt['plan_sha256'] == sha(plan_raw) and plan['source_sha256'] == receipt['source_sha256'] and plan['worker'] == worker"
  , "        assert protected._is_sha256_hex(plan['doc_sha256'])"
  , "        assert plan['admission'] == dict(worker=worker, source_sha256=plan['source_sha256'], doc_sha256=plan['doc_sha256'], gate=protected.PLAN_GATE)"
  , "        cls = plan['method']['owner'] + '.class'; assert receipt['emitted_class'] == cls"
  , "        class_raw = z.read(cls); assert receipt['class_sha256'] == sha(class_raw)"
  , "        assert raw == json.dumps(receipt, ensure_ascii=False, sort_keys=True, separators=(',',':')).encode('utf-8')"
  , "        metadata = decode(z.read(plan['method']['owner'] + '.link.json'))"
  , "        rows = [b for b in metadata['bindings'] if all(b['id'].get(k) == v for k,v in worker.items())]"
  , "        assert len(rows) == 1 and rows[0]['kind'] == 'function' and 'refusal' not in rows[0]"
  , "        assert 'b' + str(rows[0]['label']) == plan['method']['name']"
  , "        for name, data in [('plan.json',plan_raw),('receipt.json',raw),('emitted.class',class_raw)]: (evidence / name).write_bytes(data)"
  ]

bindings :: Tools -> [FilePath] -> IO [(FilePath, String)]
bindings tools = mapM $ \path -> do
  result <- shaProvider (supervisor tools) (sha256sum tools) 10 5 path
  digest <- either (ioError . userError) return result
  return (path, digest)

-- One small adapter to the EXISTING runner, with no separate process protocol.
-- Raw captured streams are saved even when the drain or process refuses.
run :: Tools -> FilePath -> String -> FilePath -> Double -> FilePath -> [String]
    -> IO (ProcOutcome, BS.ByteString, BS.ByteString)
run = runChild CompilerChild

runChild :: ChildRole -> Tools -> FilePath -> String -> FilePath -> Double -> FilePath -> [String]
    -> IO (ProcOutcome, BS.ByteString, BS.ByteString)
runChild role tools owned label cwd seconds tool args = do
  let logDir = owned </> label
      tmp = logDir </> "tmp"
      home = logDir </> "home"
      (environment, profile) = case role of
        CompilerChild -> (["TMPDIR=" ++ tmp, "HOME=" ++ home], compilerProfile tools)
        InstalledCompiler -> (["-u", "GHC_JVM_HOME", "-u", "JAVA_HOME", "TMPDIR=" ++ tmp, "HOME=" ++ home], compilerProfile tools)
        GuestRuntime guestProfile guestHome guestTmp ->
          (["-i", "PATH=/usr/bin:/bin", "LC_ALL=C", "HOME=" ++ guestHome, "TMPDIR=" ++ guestTmp], guestProfile)
      argv = environment ++ ["/usr/bin/sandbox-exec", "-f", profile, tool] ++ args
      request = SupervisedRequest (supervisor tools) "/usr/bin/env" argv seconds 60 (seconds + 15)
  mapM_ createDirectory [logDir, tmp, home]
  writeFile (logDir </> "request.txt") (show (role, cwd, request) ++ "\n")
  start <- getMonotonicTime
  putStrLn ("START " ++ label)
  outcome <- withCurrentDirectory cwd (runCaptured request (CaptureCaps 1048576 4194304 1048576 4194304))
  end <- getMonotonicTime
  saveDrain logDir "stdout" (coStdout outcome)
  saveDrain logDir "stderr" (coStderr outcome)
  writeFile (logDir </> "outcome.txt") (show (coProc outcome, end - start) ++ "\n")
  putStrLn ("END " ++ label ++ " " ++ show (coProc outcome) ++ " seconds=" ++ show (end-start))
  out <- complete (label ++ " stdout") (coStdout outcome)
  err <- complete (label ++ " stderr") (coStderr outcome)
  return (coProc outcome, BS.pack out, BS.pack err)

saveDrain :: FilePath -> String -> Either CaptureFailure DrainOutcome -> IO ()
saveDrain dir stream result = do
  let partial = either cfPartial id result
      reason = either (Just . cfReason) (const Nothing) result
  BS.writeFile (dir </> (stream ++ ".bin")) (BS.pack (doKept partial))
  writeFile (dir </> (stream ++ ".capture.txt"))
    (show (reason, doTotal partial, doCapped partial, doDrained partial, doEOF partial, doHitDrainBound partial) ++ "\n")

complete :: String -> Either CaptureFailure DrainOutcome -> IO [Word8]
complete label result = case result of
  Right value | doEOF value && not (doCapped value) && not (doHitDrainBound value) -> return (doKept value)
  _ -> ioError (userError ("FAIL: incomplete " ++ label ++ "; retained raw prefix/capture evidence"))

successBytes :: String -> (ProcOutcome, BS.ByteString, BS.ByteString) -> IO (BS.ByteString, BS.ByteString)
successBytes label (status, out, err) = do
  assert (label ++ ": actual tool exit 0") (status == ProcOk)
  payload <- terminal 0 err
  return (out, payload)

-- Remove ONLY the transport's exact final terminal marker, never normalize
-- guest diagnostics. Raw stderr above retains it for independent inspection.
terminal :: Int -> BS.ByteString -> IO BS.ByteString
terminal code err = do
  let marker = C8.pack ("supervisor: tool-terminal si_code si_status 1 " ++ show code ++ "\n")
  assert "exact supervisor terminal evidence" (marker `BS.isSuffixOf` err)
  return (BS.take (BS.length err - BS.length marker) err)

regularNonempty :: FilePath -> IO ()
regularNonempty path = do
  status <- getSymbolicLinkStatus path
  size <- getFileSize path
  assert "published product is a nonempty regular file, not a symlink"
    (isRegularFile status && not (isSymbolicLink status) && size > 0)

-- Reuse the established profile builder/native-library discovery. This is
-- profile preparation ONLY: all real executions still use runCaptured above.
profileScript :: String
profileScript = unlines
  [ "import sys"
  , "from pathlib import Path"
  , "repo, kind, exe, jdk, data, work, cwd, output = sys.argv[1:]"
  , "sys.path.insert(0, str(Path(repo) / 'scripts'))"
  , "from jvm_sandbox import profile, native_inputs"
  , "exe, work, cwd = Path(exe).resolve(), Path(work), Path(cwd)"
  , "extra = ['(allow file-read* (literal \"/dev/null\"))']"
  , "assert kind in ('native', 'jar')"
  , "inputs = native_inputs(exe) if kind == 'native' else [Path(data)]"
  , "jdk = None if kind == 'native' else Path(jdk).resolve()"
  , "if kind == 'jar': extra.append('(deny file-read* (subpath \"/nix/store\"))')"
  , "Path(output).write_text(profile(work, exe, inputs, jdk, literals=(cwd,), extra=tuple(extra)))"
  ]

runtime :: Tools -> FilePath -> String -> FilePath -> FilePath -> FilePath -> Maybe FilePath -> IO BS.ByteString
runtime tools owned label java jdk input jar = do
  let dir = owned </> (label ++ " assets")
      cwd = dir </> "copied product only"
      work = dir </> "work"
      home = work </> "home"
      sb = dir </> "runtime.sb"
      copied = cwd </> "Local.jar"
      kind = maybe "native" (const "jar") jar
      exe = maybe input (const java) jar
  mapM_ createDirectory [dir, cwd, work, home]
  case jar of
    Nothing -> return ()
    Just path -> do
      copyFile path copied
      setFileMode copied 0o444
      assert "only the standalone JAR was copied" . (== ["Local.jar"]) =<< listDirectory cwd
      original <- BS.readFile path
      assert "copied JAR bytes match the actual product" . (== original) =<< BS.readFile copied
  prepared <- run tools owned (label ++ "-profile") dir 120 (python tools)
    ["-I", "-B", "-c", profileScript, repository tools, kind, exe, jdk, copied, work, cwd, sb]
  (profileOut, profileErr) <- successBytes "runtime profile construction" prepared
  assert "profile construction has no output" (BS.null profileOut && BS.null profileErr)
  let productArgs = maybe ["+RTS", "-M64m", "-RTS"] (const ["-jar", copied]) jar
  result <- runChild (GuestRuntime sb home work) tools owned label cwd 120 exe productArgs
  (out, err) <- successBytes label result
  assert (label ++ ": empty runtime stderr") (BS.null err)
  entries <- sort <$> listDirectory work
  let unexpected = filter (\name -> name /= "home" && not ("hsperfdata_" `isPrefixOf` name)) entries
  writeFile (dir </> "runtime-residue.txt") (show entries ++ "\n")
  assert "no extracted native assets or unexpected runtime work survives" (null unexpected)
  homeStatus <- getSymbolicLinkStatus home
  assert "runtime HOME remains an owned directory" (isDirectory homeStatus && not (isSymbolicLink homeStatus))
  assert "runtime HOME is empty" . null =<< listDirectory home
  pure out
