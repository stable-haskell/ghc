-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | TEST ONLY: public INSTALLED NATIVE CLI outcome acceptance. SOURCE ONLY;
-- actual GHC/frontend/CLI/JAR qualification remains UNRUN until a lease grant.
-- Args (absolute): INSTALL_HOME INSTALLED_NATIVE_CLI PINNED_GHC SUPERVISOR
-- SHA256SUM PYTHON REPOSITORY RELOCATED_JDK COMPILER_PROFILE FRESH_OWNED_DIR.
--
-- The unchanged c79682eb manifest/checker bind EchoMain.hs, UncaughtMain.hs,
-- Exit7Main.hs and RX3's program-prefix-only normalizer. Original BASENAMES
-- and bytes are preserved. Native GHC and frontend consume the SAME absolute
-- source paths: no Main.hs rename can hide the declared-module filename bug.
-- All native controls pass the protected oracle BEFORE any installed build.
-- CLI argv is source plus optional -o ONLY: no --home/schema/tool/resource
-- overrides. The supplied prefix binds identity; normal installed self-
-- discovery is exercised with GHC_JVM_HOME and JAVA_HOME removed in children.
-- Default CLI -O1 is compared with fresh pinned native -O1, never a cached JAR.
--
-- The trusted controller runs OUTSIDE a sandbox under the existing complete-
-- tree RSS4GiB/process24/log32MiB/live-host/total-wall guard. Each compiler,
-- native GHC, profile-builder and comparator child gets the caller-bound
-- compiler profile; each generated native/JAR guest gets ONLY its strict
-- jvm_sandbox profile, exactly once. Plain java -jar is unchanged. The caller
-- binds the full prefix/JDK/tool/helper closure before/after and supplies the
-- sanitized pinned SDK/otool PATH. Controller and guests use C.UTF-8 as the
-- protected manifest requires. No network, fixture/oracle change or new runner.
-- Build -Wall -Werror -threaded -rtsopts with the existing six boot packages
-- and native-driver/installed-resources/jstg-input/jstg-reader/proc-adapter.
-- Tool wall120s/CPU60 (CLI wall300s), bounded capture, adapter +15s; an outer
-- cumulative wall cap and owned-tree cleanup remain mandatory.
--
-- Raw captures include the control terminal line. Guest files remove ONLY
-- that exact final line with the manifest's INDEPENDENT expected exit0/1/7;
-- no guest stderr is filtered. The original Python comparator alone applies
-- the existing RX3 rule. Sources, outputs, argv, profiles, raw/guest streams,
-- comparisons and failed-fresh evidence remain owned for caller cleanup.
-- Denominator: four outcome cases, plus three builds and one failed-fresh
-- regression. Only successful actual JVM/oracle comparisons count as PASS;
-- static checks/native controls/compilation alone never qualify these cases.
module Main (main) where

import BoundedInput (BoundedInput (..), readBoundedInput)
import Capture (CaptureFailure (..), DrainOutcome (..))
import Control.Monad (forM, forM_, unless, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf, sort)
import Data.Word (Word8)
import DriverBinding (shaProvider)
import GHC.Clock (getMonotonicTime)
import Jstg.Json (JVal (..), parseJson)
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..))
import SupervisedCapture (CaptureCaps (..), CapturedOutcome (..), runCaptured)
import System.Directory
  ( canonicalizePath, copyFile, createDirectory, doesFileExist, getFileSize
  , listDirectory, withCurrentDirectory )
import System.Environment (getArgs, lookupEnv)
import System.FilePath ((</>), isAbsolute, takeBaseName, takeFileName)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.Posix.Files
  ( getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink, setFileMode )

data Tools = Tools
  { installHome :: FilePath, installedCli :: FilePath, nativeGhc :: FilePath
  , supervisor :: FilePath, sha256sum :: FilePath, python :: FilePath
  , repository :: FilePath, relocatedJdk :: FilePath, compilerProfile :: FilePath }
  deriving (Show)

data ChildRole = CompilerChild | GuestRuntime FilePath FilePath FilePath
  deriving (Show)

data Program = Program String FilePath String
data Case = Case String String [String] Int
data Product = Product String FilePath FilePath FilePath
data Evidence = Evidence FilePath FilePath Int

caseNames :: [String]
caseNames = ["echo-empty", "echo-boundaries", "uncaught", "exit7"]

manifestRelative, checkerRelative :: FilePath
manifestRelative = "native-hs/native-jar-accept/fixtures/outcomes/cases.json"
checkerRelative = "native-hs/native-jar-accept/fixtures/outcomes/check_outcomes.py"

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
    [home, cli, ghc, sup, sha, py, repo, jdk, profile, owned] -> do
      assert "absolute NUL-free paths" (all (\p -> isAbsolute p && '\0' `notElem` p) args)
      assert "exact pinned native GHC" (ghc == pinnedGhc)
      check (Tools home cli ghc sup sha py repo jdk profile) owned
    _ -> ioError (userError
      "UNRUN: expected INSTALL_HOME INSTALLED_NATIVE_CLI PINNED_GHC SUPERVISOR SHA256SUM PYTHON REPOSITORY RELOCATED_JDK COMPILER_PROFILE FRESH_OWNED_DIR")

check :: Tools -> FilePath -> IO ()
check tools spelling = do
  let repo = repository tools
      manifest = repo </> manifestRelative
      checker = repo </> checkerRelative
      brokenFixture = repo </> "native-hs/native-jar-accept/fixtures/Broken.hs"
      digest path = shaProvider (supervisor tools) (sha256sum tools) 10 5 path >>= require
  forM_ [manifest, checker, brokenFixture, installedCli tools, nativeGhc tools,
      supervisor tools, sha256sum tools, python tools, compilerProfile tools,
      relocatedJdk tools </> "bin/java"] $ \path -> do
    present <- doesFileExist path
    unless present (ioError (userError ("UNRUN: prerequisite unavailable: " ++ path)))
  actualCli <- canonicalizePath (installedCli tools)
  expectedCli <- canonicalizePath (installHome tools </> "bin/jvm-unknown-java25-ghc-native")
  assert "PUBLIC installed native CLI identity" (actualCli == expectedCli)
  createDirectory spelling
  owned <- canonicalizePath spelling
  jdk <- canonicalizePath (relocatedJdk tools)
  java <- canonicalizePath (jdk </> "bin/java")
  assert "strict copied-JAR JDK is relocated outside Nix" (not ("/nix/store/" `isPrefixOf` (jdk ++ "/")))
  assert "exact protected c796 outcome manifest" . (== "512e6d352abd2fa89331d484da55abf6d51991f3a30b82704efbed18d99568a6") =<< digest manifest
  assert "exact protected outcome comparator" . (== "e79c6aecb6de2c7760f4939a26c5064474eb5ca4c3e8e90db94569c6bd050507") =<< digest checker
  input <- readBoundedInput 1048576 manifest >>= require
  spec <- require (parseJson (decodedText input))
  (locale, programs, cases, normalizer) <- require (readSpec spec)
  controllerLocale <- lookupEnv "LC_ALL"
  assert "controller locale must preserve native Unicode argv" (controllerLocale == Just locale)
  let paths = [manifest, checker, compilerProfile tools, installedCli tools,
        nativeGhc tools, supervisor tools, sha256sum tools, python tools, java,
        repo </> "scripts/jvm_sandbox.py", brokenFixture, repo </> fst normalizer]
        ++ [repo </> path | Program _ path _ <- programs]
  before <- forM paths (\path -> (,) path <$> digest path)
  writeFile (owned </> "caller-bindings.before.txt") (show (tools, before) ++ "\n")
  forM_ programs $ \(Program _ path expected) ->
    assert ("original source hash: " ++ path) . (== expected) =<< digest (repo </> path)
  assert "protected RX3-only normalizer source" . (== snd normalizer) =<< digest (repo </> fst normalizer)
  statuses <- newIORef [(name, "UNRUN") | name <- caseNames]
  report owned statuses
  products <- forM programs (prepareNative tools owned)
  -- Protected native controls all precede the first public CLI call. The
  -- comparator sees native/native here ONLY to validate the protected oracle;
  -- these calls never mark a JVM case PASS.
  controls <- forM cases $ \item@(Case name program _ expected) -> do
    Product _ dir _ binary <- selectProduct program products
    native <- runtime tools dir ("native-" ++ name) java jdk locale binary Nothing item
      (noteFailure owned statuses [name] "NATIVE_ORACLE_FAILURE" expected)
    nativeCheck <- compareCapture tools owned ("native-control-" ++ name) item native native
    noteFailure owned statuses [name] "NATIVE_ORACLE_FAILURE" 0 nativeCheck
    _ <- expectedBytes 0 nativeCheck
    setStatus owned statuses [name] "NATIVE_CONTROL_PASS; JVM_UNRUN"
    return (name, native)
  forM_ products $ \(Product program dir source _) -> do
    let affected = [name | Case name p _ _ <- cases, p == program]
        output = if program == "uncaught" then dir </> "Uncaught app.jar"
          else dir </> (takeBaseName source ++ ".jar")
        args = [source] ++ if program == "uncaught" then ["-o", output] else []
    assert "fresh PUBLIC CLI final output absent" . not =<< doesFileExist output
    setStatus owned statuses affected "COMPILE_RUNNING; JVM_UNRUN"
    result <- run tools dir "installed-compile" dir 300 (installedCli tools) args
    noteFailure owned statuses affected "COMPILE_FAILURE" 0 result
    (out, err) <- expectedBytes 0 result
    assert "exact public compile/link announcements and empty CLI stderr"
      (out == C8.pack ("Compiling " ++ takeFileName source ++ "\nLinking " ++ takeFileName output ++ "\n") && BS.null err)
    regularNonempty output
    entries <- sort <$> listDirectory dir
    assert "no output staging/atomic partials" (not (any (isPrefixOf (takeFileName output ++ ".")) entries))
    forM_ [item | item@(Case _ p _ _) <- cases, p == program] $ \item@(Case name _ _ expected) -> do
      setStatus owned statuses [name] "RUNTIME_RUNNING"
      jvm <- runtime tools dir ("jvm-" ++ name) java jdk locale output (Just output) item
        (noteFailure owned statuses [name] "RUNTIME_DIFF_FAILURE" expected)
      native <- maybe (ioError (userError "missing native control")) return (lookup name controls)
      compareResult <- compareCapture tools owned ("compare-" ++ name) item native jvm
      noteFailure owned statuses [name] "RUNTIME_DIFF_FAILURE" 0 compareResult
      _ <- expectedBytes 0 compareResult
      setStatus owned statuses [name] "PASS"
  -- Reuse the existing invalid-Haskell fixture for fresh publication refusal;
  -- it is separate from, and never modifies, the three protected programs.
  let badDir = owned </> "failed fresh with spaces"
      badSource = badDir </> "Broken.hs"
      badOutput = badDir </> "Fresh failure.jar"
  createDirectory badDir
  copyFile brokenFixture badSource
  failed <- run tools badDir "compile-refusal" badDir 300 (installedCli tools) [badSource, "-o", badOutput]
  (_, diagnostic) <- expectedBytes 1 failed
  assert "invalid Haskell refused by real frontend" (C8.pack "source-to-jar refused: frontend failed: ProcExit 1" `BS.isInfixOf` diagnostic)
  names <- sort <$> listDirectory badDir
  assert "failed fresh creates no final JAR/staging/atomic partials" (names == ["Broken.hs", "compile-refusal"])
  forM_ programs $ \(Program name relative _) -> do
    Product _ _ source _ <- selectProduct name products
    original <- BS.readFile (repo </> relative)
    assert "same native/frontend source copy remains exact" . (== original) =<< BS.readFile source
  after <- forM paths (\path -> (,) path <$> digest path)
  writeFile (owned </> "caller-bindings.after.txt") (show after ++ "\n")
  assert "all protected inputs/tools/profile bytes unchanged" (before == after)
  report owned statuses
  putStrLn "PASS 4/4 PUBLIC installed native CLI outcomes; 3 original-basename builds, independent native controls, copied plain JARs, failed-fresh no-final"

prepareNative :: Tools -> FilePath -> Program -> IO Product
prepareNative tools owned (Program name relative _) = do
  let dir = owned </> (name ++ " source with spaces")
      source = dir </> takeFileName relative
      obj = dir </> "native obj"
      dumps = dir </> "native dumps"
      binary = dir </> "native-oracle"
  mapM_ createDirectory [dir, obj, dumps]
  copyFile (repository tools </> relative) source
  original <- BS.readFile (repository tools </> relative)
  assert "original basename and exact bytes retained" . (== original) =<< BS.readFile source
  result <- run tools dir "native-build" dir 120 (nativeGhc tools)
    ["--make", "-O1", "-fforce-recomp", "-rtsopts", source, "-outputdir", obj,
      "-dumpdir", dumps, "-ddump-file-prefix", "native-outcome", "-o", binary]
  _ <- expectedBytes 0 result
  regularNonempty binary
  return (Product name dir source binary)

selectProduct :: String -> [Product] -> IO Product
selectProduct wanted products = case [p | p@(Product name _ _ _) <- products, name == wanted] of
  [one] -> return one
  _ -> ioError (userError "missing/ambiguous program in protected manifest")

report :: FilePath -> IORef [(String, String)] -> IO ()
report owned statuses = do
  rows <- readIORef statuses
  let count prefix = length (filter (isPrefixOf prefix . snd) rows)
      passed = length (filter ((== "PASS") . snd) rows)
      compileFailed = count "COMPILE_FAILURE"
      runtimeFailed = count "RUNTIME_DIFF_FAILURE"
      unrun = length rows - passed - compileFailed - runtimeFailed
  writeFile (owned </> "case-status.txt")
    ("selected=4; pass=" ++ show passed ++ "; compile_failure=" ++ show compileFailed
      ++ "; runtime_diff_failure=" ++ show runtimeFailed ++ "; unsupported=0; unrun=" ++ show unrun
      ++ "; native_oracle_failure=" ++ show (count "NATIVE_ORACLE_FAILURE")
      ++ " (native failure is JVM-unrun; no unsupported relabelling)\n" ++ show rows ++ "\n")

setStatus :: FilePath -> IORef [(String, String)] -> [String] -> String -> IO ()
setStatus owned statuses names status = do
  modifyIORef' statuses (map (\row@(name, _) -> if name `elem` names then (name, status) else row))
  report owned statuses

noteFailure :: FilePath -> IORef [(String, String)] -> [String] -> String -> Int -> (ProcOutcome, BS.ByteString, BS.ByteString) -> IO ()
noteFailure owned statuses names phase expected (status, _, _) = when (status /= expectedStatus expected) $
  setStatus owned statuses names (case status of
    ProcExit _ -> phase ++ " " ++ show status
    ProcOk -> phase ++ " unexpected exit0"
    _ -> "UNRUN operational/resource refusal: " ++ show status)

readSpec :: JVal -> Either String (String, [Program], [Case], (FilePath, String))
readSpec value = do
  top <- object value
  unless (lookup "schema" top == Just (JNum "1") && lookup "license" top == Just (JStr "Apache-2.0")) (Left "unexpected protected manifest identity")
  locale <- field "runtime_locale" top >>= string
  unless (locale == "C.UTF-8") (Left "unexpected protected runtime locale")
  programs <- field "programs" top >>= object
  unless (sort (map fst programs) == ["echo", "exit7", "uncaught"]) (Left "changed protected program denominator")
  ps <- forM ["echo", "uncaught", "exit7"] $ \name -> do
    row <- field name programs >>= object
    Program name <$> (field "source" row >>= string) <*> (field "source_sha256" row >>= string)
  cases <- field "cases" top >>= object
  unless (sort (map fst cases) == sort caseNames) (Left "changed protected case denominator")
  cs <- forM caseNames $ \name -> do
    row <- field name cases >>= object
    program <- field "program" row >>= string
    argv <- field "argv" row >>= array >>= mapM string
    code <- field "exit" row >>= \n -> case n of
      JNum "0" -> Right 0
      JNum "1" -> Right 1
      JNum "7" -> Right 7
      _ -> Left "unsupported protected exit status"
    Right (Case name program argv code)
  normalizer <- field "normalizer" top >>= object
  source <- field "source" normalizer >>= string
  hash <- field "source_sha256" normalizer >>= string
  Right (locale, ps, cs, (source, hash))

object :: JVal -> Either String [(String, JVal)]
object (JObj fields) = Right fields
object _ = Left "expected manifest object"

field :: String -> [(String, JVal)] -> Either String JVal
field name = maybe (Left ("missing " ++ name)) Right . lookup name

string :: JVal -> Either String String
string (JStr text) = Right text
string _ = Left "expected manifest string"

array :: JVal -> Either String [JVal]
array (JArr values) = Right values
array _ = Left "expected manifest array"

compareCapture :: Tools -> FilePath -> String -> Case -> Evidence -> Evidence -> IO (ProcOutcome, BS.ByteString, BS.ByteString)
compareCapture tools owned label (Case name _ _ _) (Evidence nout nerr nrc) (Evidence jout jerr jrc) =
  run tools owned label owned 120 (python tools)
    ["-I", "-B", repository tools </> checkerRelative, "--repository", repository tools, "--case", name,
      "--native-stdout", nout, "--native-stderr", nerr, "--native-exit", show nrc,
      "--jvm-stdout", jout, "--jvm-stderr", jerr, "--jvm-exit", show jrc]

expectedStatus :: Int -> ProcOutcome
expectedStatus 0 = ProcOk
expectedStatus n = ProcExit n

expectedBytes :: Int -> (ProcOutcome, BS.ByteString, BS.ByteString) -> IO (BS.ByteString, BS.ByteString)
expectedBytes expected (status, out, err) = do
  assert ("actual tool exit matches independent expected " ++ show expected) (status == expectedStatus expected)
  let marker = C8.pack ("supervisor: tool-terminal si_code si_status 1 " ++ show expected ++ "\n")
  assert "exact frozen control terminal metadata" (marker `BS.isSuffixOf` err)
  return (out, BS.take (BS.length err - BS.length marker) err)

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
        CompilerChild -> (["-u", "GHC_JVM_HOME", "-u", "JAVA_HOME", "TMPDIR=" ++ tmp, "HOME=" ++ home], compilerProfile tools)
        GuestRuntime guestProfile guestHome guestTmp ->
          (["-i", "PATH=/usr/bin:/bin", "LC_ALL=C.UTF-8", "HOME=" ++ guestHome, "TMPDIR=" ++ guestTmp], guestProfile)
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


runtime :: Tools -> FilePath -> String -> FilePath -> FilePath -> String -> FilePath -> Maybe FilePath -> Case
        -> ((ProcOutcome, BS.ByteString, BS.ByteString) -> IO ()) -> IO Evidence
runtime tools owned label java jdk locale input jar (Case _ _ argv expected) observe = do
  let dir = owned </> (label ++ " assets")
      cwd = dir </> "copied product only"
      work = dir </> "work"
      home = work </> "home"
      sb = dir </> "runtime.sb"
      copied = cwd </> "Program.jar"
      kind = maybe "native" (const "jar") jar
      exe = maybe input (const java) jar
      outPath = dir </> "guest.stdout.bin"
      errPath = dir </> "guest.stderr.bin"
  assert "unchanged protected runtime locale" (locale == "C.UTF-8")
  mapM_ createDirectory [dir, cwd, work, home]
  case jar of
    Nothing -> return ()
    Just path -> do
      copyFile path copied
      setFileMode copied 0o444
      assert "ONLY the standalone JAR was copied" . (== ["Program.jar"]) =<< listDirectory cwd
      actual <- BS.readFile path
      assert "copied JAR exact bytes" . (== actual) =<< BS.readFile copied
  prepared <- run tools owned (label ++ "-profile") dir 120 (python tools)
    ["-I", "-B", "-c", profileScript, repository tools, kind, exe, jdk, copied, work, cwd, sb]
  (profileOut, profileErr) <- expectedBytes 0 prepared
  assert "profile construction is silent" (BS.null profileOut && BS.null profileErr)
  let productArgs = maybe ["+RTS", "-M64m", "-RTS"] (const ["-jar", copied]) jar ++ argv
  result <- runChild (GuestRuntime sb home work) tools owned label cwd 120 exe productArgs
  observe result
  (out, err) <- expectedBytes expected result
  -- Keep actual guest bytes intact. Only the EXACT expected transport marker
  -- was removed; check_outcomes.py owns every semantic stderr comparison.
  BS.writeFile outPath out
  BS.writeFile errPath err
  writeFile (dir </> "guest.exit.txt") (show expected ++ "\n")
  entries <- sort <$> listDirectory work
  writeFile (dir </> "runtime-residue.txt") (show entries ++ "\n")
  assert "no extracted native assets or unexpected runtime work survives"
    (null (filter (\name -> name /= "home" && not ("hsperfdata_" `isPrefixOf` name)) entries))
  status <- getSymbolicLinkStatus home
  assert "runtime HOME remains an owned directory" (isDirectory status && not (isSymbolicLink status))
  assert "runtime HOME empty" . null =<< listDirectory home
  return (Evidence outPath errPath expected)
