-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | TEST ONLY: focused PUBLIC installed native CLI --prune acceptance.
-- Args (absolute): INSTALL_HOME PUBLIC_NATIVE_CLI PINNED_GHC SUPERVISOR
-- SHA256SUM PYTHON REPOSITORY RELOCATED_JDK COMPILER_PROFILE CLOSED_CLI_PROFILE
-- FRESH_OWNED_DIR. The explicit public executable must be a bound native
-- Mach-O inside the selected prefix's bin; its actual invoked name/version
-- are recorded, without a guessed -native filename or a generated alias.
-- No --home/schema/entry/tool/resource overrides or ambient resource homes.
--
-- The caller independently audits/binds the closed compiler profile: default
-- deny exec, exact non-Python production executable closure, Python data/map
-- read denial. Actual baseline/closed exec and file-read EPERM controls below
-- are necessary, not a substitute for that audit. Python is test-side only.
--
-- One fresh original EchoMain.hs feeds pinned native -O1 BEFORE public
-- --prune. The two unchanged c796 echo cases use the protected comparator.
-- Only each resulting JAR is copied and run with plain java -jar. A real
-- --prune syntax-error rebuild must preserve the successful output, which is
-- copied/run again; a failed fresh output must remain absent. These are
-- FRONTEND-stage public refusals, not post-filter failure injection; the
-- separate PruneStage/API qualification owns post-filter refusal/parity.
-- Denominators: 2 runtime outcome cases + 2 publication refusal controls;
-- preserved-output rerun is additional evidence, not another outcome case.
--
-- Trusted controller OUTSIDE sandbox under the existing complete-tree guard:
-- cumulative <=600s with90s cleanup INSIDE, RSS4GiB/process24/log32MiB,
-- live-host/swap admission. Every compiler/profile/comparator child receives
-- its bound compiler sandbox, each guest its strict sandbox exactly once.
-- Full prefix/JDK/tools/helpers must be bound before/after by the caller.
-- The outer controller supplies the established sanitized SDK/tool env;
-- credentials, PYTHONPATH and other developer overrides must be absent.
-- Child CPU60; tool/runtime wall120, CLI wall300, adapter+15. Native guest
-- heap64MiB; plain JAR relies on shipped Reexec1GiB/4-core resource defaults.
-- No network/new runner/production pipeline/crypto/fixture/oracle changes.
-- Raw captures and exact control-terminal metadata are retained; ONLY that
-- frozen expected terminal line is stripped from guest evidence. Existing
-- protected Python owns semantic comparison. Caller owns output cleanup.
-- Source-only: strict build, active controls, GHC/CLI/JAR execution UNRUN.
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
import System.FilePath ((</>), isAbsolute, takeDirectory, takeFileName)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.Posix.Files
  ( getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink, setFileMode )

data Tools = Tools
  { installHome :: FilePath, installedCli :: FilePath, nativeGhc :: FilePath
  , supervisor :: FilePath, sha256sum :: FilePath, python :: FilePath
  , repository :: FilePath, relocatedJdk :: FilePath, compilerProfile :: FilePath
  , closedCliProfile :: Maybe FilePath }
  deriving (Show)

data ChildRole = CompilerChild | InstalledCompiler | GuestRuntime FilePath FilePath FilePath
  deriving (Show)
data Case = Case String String [String] Int
data Evidence = Evidence FilePath FilePath Int

caseNames :: [String]
caseNames = ["echo-empty", "echo-boundaries"]
publicationNames :: [String]
publicationNames = ["failed-rebuild", "failed-fresh"]
manifestRelative, checkerRelative :: FilePath
manifestRelative = "native-hs/native-cli/fixtures/jar-accept/outcomes/cases.json"
checkerRelative = "native-hs/native-cli/fixtures/jar-accept/outcomes/check_outcomes.py"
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
    [home, cli, ghc, sup, sha, py, repo, jdk, profile, closed, owned] -> do
      assert "absolute NUL-free paths" (all (\p -> isAbsolute p && '\0' `notElem` p) args)
      assert "exact pinned native GHC" (ghc == pinnedGhc)
      check (Tools home cli ghc sup sha py repo jdk profile (Just closed)) closed owned
    _ -> ioError (userError "UNRUN: expected INSTALL_HOME PUBLIC_NATIVE_CLI PINNED_GHC SUPERVISOR SHA256SUM PYTHON REPOSITORY RELOCATED_JDK COMPILER_PROFILE CLOSED_CLI_PROFILE FRESH_OWNED_DIR")

check :: Tools -> FilePath -> FilePath -> IO ()
check tools closed spelling = do
  let repo = repository tools
      manifest = repo </> manifestRelative
      checker = repo </> checkerRelative
      broken = repo </> "native-hs/native-cli/fixtures/jar-accept/Broken.hs"
      digest path = shaProvider (supervisor tools) (sha256sum tools) 10 5 path >>= require
  forM_ [manifest, checker, broken, installedCli tools, nativeGhc tools,
      supervisor tools, sha256sum tools, python tools, compilerProfile tools,
      closed, relocatedJdk tools </> "bin/java"] $ \path -> do
    present <- doesFileExist path
    unless present (ioError (userError ("UNRUN: prerequisite unavailable: " ++ path)))
  actualCli <- canonicalizePath (installedCli tools)
  publicBin <- canonicalizePath (installHome tools </> "bin")
  assert "actual public executable belongs to selected installed bin" (takeDirectory actualCli == publicBin)
  regularNonempty actualCli
  executableBytes <- BS.readFile actualCli
  assert "actual Darwin arm64 native Mach-O, not a Python/Java wrapper"
    (BS.take 8 executableBytes == BS.pack [0xcf, 0xfa, 0xed, 0xfe, 0x0c, 0, 0, 1])
  createDirectory spelling
  owned <- canonicalizePath spelling
  jdk <- canonicalizePath (relocatedJdk tools)
  java <- canonicalizePath (jdk </> "bin/java")
  assert "strict copied-JAR JDK relocated outside Nix" (not ("/nix/store/" `isPrefixOf` (jdk ++ "/")))
  assert "exact protected c796 manifest" . (== "512e6d352abd2fa89331d484da55abf6d51991f3a30b82704efbed18d99568a6") =<< digest manifest
  assert "exact protected comparator" . (== "e79c6aecb6de2c7760f4939a26c5064474eb5ca4c3e8e90db94569c6bd050507") =<< digest checker
  input <- readBoundedInput 1048576 manifest >>= require
  (locale, relative, sourcePin, cases, normalizer, normalizerPin) <- require (parseJson (decodedText input) >>= readEchoSpec)
  assert "controller locale preserves native Unicode argv" . (== Just locale) =<< lookupEnv "LC_ALL"
  let paths = [manifest, checker, broken, actualCli, nativeGhc tools,
        supervisor tools, sha256sum tools, python tools, compilerProfile tools,
        closed, java, repo </> relative, repo </> normalizer,
        repo </> "scripts/jvm_sandbox.py", "/usr/bin/sandbox-exec"]
  before <- forM paths (\path -> (,) path <$> digest path)
  writeFile (owned </> "caller-bindings.before.txt") (show (tools, before) ++ "\n")
  assert "protected original Echo source bytes" . (== sourcePin) =<< digest (repo </> relative)
  assert "protected RX3-only normalizer bytes" . (== normalizerPin) =<< digest (repo </> normalizer)
  statuses <- newIORef [(name, "UNRUN") | name <- caseNames ++ publicationNames ++ ["preserved-output-rerun"]]
  report owned statuses
  proofControls tools owned closed =<< require (maybe (Left "UNRUN: missing bound Python SHA") Right (lookup (python tools) before))
  version <- runChild InstalledCompiler tools owned "public-version" owned 120 (installedCli tools) ["--version"]
  (versionOut, versionErr) <- expectedBytes 0 version
  assert "actual invoked native command version"
    (versionOut == C8.pack (takeFileName (installedCli tools) ++ " 0.1.0-prototype (target jvm-unknown-java25, profile: pinned GHC 9.14 + Temurin 25; driver: native Haskell, Java codegen intermediate)\n") && BS.null versionErr)
  let sourceDir = owned </> "original source with spaces"
      source = sourceDir </> takeFileName relative
      obj = sourceDir </> "native obj"
      dumps = sourceDir </> "native dumps"
      binary = sourceDir </> "native-oracle"
      outputDir = owned </> "public output with spaces"
      output = outputDir </> "Public pruned app.jar"
      fresh = outputDir </> "Fresh pruned refusal.jar"
      legacyStage = output ++ ".stage"
      sentinel = legacyStage </> "caller-owned.bin"
      sentinelBytes = BS.pack [0, 117, 115, 101, 114, 255, 10]
  mapM_ createDirectory [sourceDir, obj, dumps, outputDir, legacyStage]
  BS.writeFile sentinel sentinelBytes
  copyFile (repo </> relative) source
  original <- BS.readFile source
  BS.writeFile (owned </> "original-source.bin") original
  nativeBuild <- run tools owned "native-build" sourceDir 120 (nativeGhc tools)
    ["--make", "-O1", "-fforce-recomp", "-rtsopts", source, "-outputdir", obj,
      "-dumpdir", dumps, "-ddump-file-prefix", "native-outcome", "-o", binary]
  _ <- expectedBytes 0 nativeBuild
  regularNonempty binary
  controls <- forM cases $ \item@(Case name _ _ _) -> do
    native <- runtime tools owned ("native-" ++ name) java jdk locale binary Nothing item
      (noteOutcome owned statuses [name] "NATIVE_ORACLE_FAILURE" 0)
    oracle <- compareCapture tools owned ("native-control-" ++ name) item native native
    noteOutcome owned statuses [name] "NATIVE_ORACLE_FAILURE" 0 oracle
    _ <- expectedBytes 0 oracle
    return (name, native)
  result <- runChild InstalledCompiler tools owned "public-prune" sourceDir 300 (installedCli tools) [source, "-o", output, "--prune"]
  noteOutcome owned statuses caseNames "COMPILE_FAILURE" 0 result
  (out, err) <- expectedBytes 0 result
  assert "exact public prune phase lines/empty stderr"
    (out == C8.pack ("Compiling " ++ takeFileName source ++ "\nLinking " ++ takeFileName output ++ "\n") && BS.null err)
  regularNonempty output
  publishedHash <- digest output
  forM_ cases $ \item@(Case name _ _ _) -> do
    native <- require (maybe (Left "missing native control") Right (lookup name controls))
    jvm <- runtime tools owned ("pruned-" ++ name) java jdk locale output (Just output) item
      (noteOutcome owned statuses [name] "RUNTIME_DIFF_FAILURE" 0)
    comparison <- compareCapture tools owned ("compare-" ++ name) item native jvm
    noteOutcome owned statuses [name] "RUNTIME_DIFF_FAILURE" 0 comparison
    _ <- expectedBytes 0 comparison
    setStatus owned statuses [name] "PASS"
  BS.writeFile (owned </> "published.sha256") (C8.pack (publishedHash ++ "\n"))
  -- Keep the protected source immutable; only this owned copy is replaced.
  copyFile broken source
  bad <- BS.readFile source
  BS.writeFile (owned </> "refusal-source.bin") bad
  let refuse label target = do
        failed <- runChild InstalledCompiler tools owned label sourceDir 300 (installedCli tools) [source, "-o", target, "--prune"]
        noteOutcome owned statuses [label] "PUBLICATION_FAILURE" 1 failed
        (failureOut, failureErr) <- expectedBytes 1 failed
        assert "actual frontend-stage public --prune refusal, no Linking"
          (failureOut == C8.pack ("Compiling " ++ takeFileName source ++ "\n")
            && C8.pack "source-to-jar refused: frontend failed: ProcExit 1" `BS.isInfixOf` failureErr)
  refuse "failed-rebuild" output
  assert "failed public pruned rebuild preserves exact prior JAR SHA" . (== publishedHash) =<< digest output
  assert "unowned legacy stage sentinel survives" . (== sentinelBytes) =<< BS.readFile sentinel
  setStatus owned statuses ["failed-rebuild"] "PASS"
  refuse "failed-fresh" fresh
  assert "failed fresh public --prune leaves no final" . not =<< doesFileExist fresh
  entries <- sort <$> listDirectory outputDir
  assert "all successful/refused owned staging and atomic partials gone"
    (entries == sort [takeFileName output, takeFileName legacyStage])
  setStatus owned statuses ["failed-fresh"] "PASS"
  forM_ [item | item@(Case name _ _ _) <- cases, name == "echo-boundaries"] $ \item -> do
    native <- require (maybe (Left "missing preserved-output native control") Right (lookup "echo-boundaries" controls))
    again <- runtime tools owned "preserved-output" java jdk locale output (Just output) item
      (noteOutcome owned statuses ["preserved-output-rerun"] "RUNTIME_DIFF_FAILURE" 0)
    comparison <- compareCapture tools owned "compare-preserved-output" item native again
    noteOutcome owned statuses ["preserved-output-rerun"] "RUNTIME_DIFF_FAILURE" 0 comparison
    _ <- expectedBytes 0 comparison
    setStatus owned statuses ["preserved-output-rerun"] "PASS"
  BS.writeFile source original
  assert "same original source used before real public compile" . (== original) =<< BS.readFile (repo </> relative)
  after <- forM paths (\path -> (,) path <$> digest path)
  writeFile (owned </> "caller-bindings.after.txt") (show after ++ "\n")
  assert "all caller inputs/tools/profiles unchanged" (before == after)
  report owned statuses
  putStrLn "PASS public installed --prune: 2/2 protected outcomes +2/2 frontend-refusal publication controls +preserved-output rerun; native-first, self-discovery, copied plain JARs"
  putStrLn "PASS active Python exec/data-read denials; no-Python scope also requires independent closed-policy/full-tool-closure audit; no post-filter injection claim"

report :: FilePath -> IORef [(String, String)] -> IO ()
report owned statuses = do
  rows <- readIORef statuses
  let counts names =
        let counted = [(state, length [() | (name, status) <- rows, name `elem` names, status == state])
              | state <- ["PASS", "COMPILE_FAILURE", "RUNTIME_DIFF_FAILURE", "PUBLICATION_FAILURE"]]
        in counted ++ [("UNRUN", length names - sum (map snd counted))]
  writeFile (owned </> "case-status.txt")
    ("runtime_selected=2; " ++ show (counts caseNames) ++ "; publication_selected=2; " ++ show (counts publicationNames)
      ++ "; unsupported=0 (native/resource/control unknowns remain JVM-unrun)\n" ++ show rows ++ "\n")

setStatus :: FilePath -> IORef [(String, String)] -> [String] -> String -> IO ()
setStatus owned statuses names value = do
  modifyIORef' statuses (map (\row@(name, _) -> if name `elem` names then (name, value) else row))
  report owned statuses

noteOutcome :: FilePath -> IORef [(String, String)] -> [String] -> String -> Int -> (ProcOutcome, BS.ByteString, BS.ByteString) -> IO ()
noteOutcome owned statuses names failure expected (status, _, _) = when (status /= expectedStatus expected) $
  setStatus owned statuses names (case status of ProcExit _ -> failure; ProcOk -> failure; _ -> "UNRUN")

readEchoSpec :: JVal -> Either String (String, FilePath, String, [Case], FilePath, String)
readEchoSpec value = do
  top <- object value
  locale <- field "runtime_locale" top >>= string
  unless (locale == "C.UTF-8") (Left "unexpected protected locale")
  programs <- field "programs" top >>= object
  echo <- field "echo" programs >>= object
  source <- field "source" echo >>= string
  sourcePin <- field "source_sha256" echo >>= string
  allCases <- field "cases" top >>= object
  selected <- forM caseNames $ \name -> do
    row <- field name allCases >>= object
    program <- field "program" row >>= string
    argv <- field "argv" row >>= array >>= mapM string
    unless (program == "echo" && lookup "exit" row == Just (JNum "0")) (Left "protected echo case changed")
    Right (Case name program argv 0)
  normalizer <- field "normalizer" top >>= object
  normalizerPath <- field "source" normalizer >>= string
  normalizerPin <- field "source_sha256" normalizer >>= string
  Right (locale, source, sourcePin, selected, normalizerPath, normalizerPin)

proofControls :: Tools -> FilePath -> FilePath -> String -> IO ()
proofControls tools owned closed expectedPython = do
  baseline <- BS.readFile (compilerProfile tools)
  restricted <- BS.readFile closed
  assert "closed and baseline profiles must differ" (baseline /= restricted)
  let command = ["-I", "-B", "-c", "import sys; sys.stdout.write('ghc-jvm-python-body-ran\\n')"]
      sentinel = C8.pack "ghc-jvm-python-body-ran\n"
  allowed <- run tools owned "python-baseline-control" owned 120 (python tools) command
  (out, err) <- expectedBytes 0 allowed
  assert "baseline control actually executes this Python body" (out == sentinel && BS.null err)
  denied@(status, _, _) <- runChild InstalledCompiler tools owned "python-denial-control" owned 120 (python tools) command
  unless (status == ProcExit 71) (ioError (userError "UNRUN: closed-profile Python result is not Darwin exec-denial71; inspect raw control captures"))
  (deniedOut, deniedErr) <- expectedBytes 71 denied
  let diagnostic = C8.pack ("sandbox-exec: execvp() of '" ++ python tools ++ "' failed: Operation not permitted\n")
  unless (BS.null deniedOut && deniedErr == diagnostic)
    (ioError (userError "UNRUN: Python denial lacks exact execvp EPERM evidence; no no-Python claim"))
  let readCommand = ["--", python tools]
      readDiagnostic = C8.pack (takeFileName (sha256sum tools) ++ ": " ++ python tools ++ ": Operation not permitted\n")
  readable@(readStatus, _, _) <- run tools owned "python-read-baseline-control" owned 120 (sha256sum tools) readCommand
  unless (readStatus == ProcOk) (ioError (userError "UNRUN: baseline SHA tool did not read Python; inspect raw control captures"))
  (readOut, readErr) <- expectedBytes 0 readable
  unless (readOut == C8.pack (expectedPython ++ "  " ++ python tools ++ "\n") && BS.null readErr)
    (ioError (userError "UNRUN: baseline Python read does not match its bound SHA and exact filename"))
  unreadable@(deniedReadStatus, _, _) <- runChild InstalledCompiler tools owned "python-read-denial-control" owned 120 (sha256sum tools) readCommand
  unless (deniedReadStatus == ProcExit 1) (ioError (userError "UNRUN: closed-profile SHA result is not file-read refusal1; inspect raw control captures"))
  (deniedReadOut, deniedReadErr) <- expectedBytes 1 unreadable
  unless (BS.null deniedReadOut && deniedReadErr == readDiagnostic)
    (ioError (userError "UNRUN: Python read denial lacks exact SHA file-read EPERM evidence; no no-Python claim"))
  writeFile (owned </> "python-denial-control.txt")
    "PASS baseline sentinel/SHA + exact closed-profile execvp EPERM71 and SHA file-read EPERM1; production closure/policy audit remains a caller prerequisite\n"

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
        InstalledCompiler -> (["-u", "GHC_JVM_HOME", "-u", "JAVA_HOME", "TMPDIR=" ++ tmp, "HOME=" ++ home], maybe (compilerProfile tools) id (closedCliProfile tools))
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
