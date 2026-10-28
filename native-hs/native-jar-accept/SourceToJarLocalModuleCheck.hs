-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | TEST ONLY: real installed NATIVE CLI acceptance, not a SourceToJar API
-- substitute. SOURCE ONLY until a controlled toolchain/runtime run succeeds.
--
-- Args (all absolute): INSTALL_HOME INSTALLED_NATIVE_CLI PINNED_GHC
-- C_SUPERVISOR SHA256SUM PYTHON REPOSITORY RELOCATED_JDK COMPILER_PROFILE
-- FRESH_OWNED_DIR.
-- The CLI must be INSTALL_HOME/bin/jvm-unknown-java25-ghc-native. Its normal
-- installed resources are discovered without --home/schema/frontend/tool or
-- resource overrides. Only CLI children remove GHC_JVM_HOME and JAVA_HOME.
-- REPOSITORY supplies the unchanged localimport fixtures and jvm_sandbox.py;
-- Python is TEST ONLY profile construction, never the production driver.
--
-- Build -Wall -Werror -threaded -rtsopts with the existing native-driver,
-- installed-resources, jstg-input, jstg-reader and proc-adapter include paths;
-- packages base, directory, filepath, unix, bytestring, text only. The caller
-- binds the complete immutable prefix, pinned tools/JDK/helper closure and
-- sources before/after, provides the established sanitized SDK environment
-- (including pinned otool on PATH), and complete-tree
-- RSS4GiB/process24/log32MiB/live-host/total-wall supervision. Run this trusted
-- controller OUTSIDE a sandbox: Darwin cannot apply the guest profile from an
-- already sandboxed process (sandbox.h). The supplied immutable compiler
-- profile is applied separately to every GHC/CLI/profile-builder child.
-- This executable is not a replacement for the outer resource guard.
-- CLI invocations have 300s wall/60s CPU bounds and use production defaults;
-- native build/profile/runtime invocations have 120s/60s bounds. No unbounded
-- subprocess or shell command is used. Runtime profiles reuse jvm_sandbox,
-- deny network/fork, and JAR runs additionally deny Nix-store reads.
--
-- All input copies, argv, raw captures (including supervisor terminal
-- markers), products, profiles and refusal evidence remain under the NEW
-- owned directory for caller inspection/cleanup, including on failure.
-- No unowned data is deleted. Genuine async cancellation propagates through
-- runCaptured; the caller still owns final process/extraction cleanup checks.
-- This covers one two-module program, not general module/package support.
-- The multi-envelope seam rules it must preserve (entry doc by filename,
-- helpers sorted then Main last, helper-source GHC finder rule,
-- unclaimed docs fail loudly, failed builds publish nothing) are pinned
-- by 'multiEnvelopeEntryDoc'/'multiEnvelopeOrder'/'helperSourceFor'
-- and the 'seamSelfCheck' below; executed multi-shape refusal legs
-- live in tests/e2e/test_native_fresh_hello_acceptance.py.
module Main (main) where

import Capture (CaptureFailure (..), DrainOutcome (..))
import Control.Monad (unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.List (isPrefixOf, sort)
import Data.Word (Word8)
import DriverBinding (shaProvider)
import GHC.Clock (getMonotonicTime)
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..))
import SupervisedCapture (CaptureCaps (..), CapturedOutcome (..), runCaptured)
import System.Directory
  ( canonicalizePath, copyFile, createDirectory, doesFileExist, getFileSize
  , listDirectory, renameFile, withCurrentDirectory )
import System.Environment (getArgs)
import System.FilePath ((</>), dropExtension, isAbsolute, takeDirectory, takeFileName)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.Posix.Files
  ( getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink
  , setFileMode )

data Tools = Tools
  { installHome :: FilePath, installedCli :: FilePath, nativeGhc :: FilePath
  , supervisor :: FilePath, sha256sum :: FilePath, python :: FilePath
  , repository :: FilePath, relocatedJdk :: FilePath, compilerProfile :: FilePath }
  deriving (Show)

-- Roles are chosen at the call site, never inferred from argv or log labels.
-- A guest receives ONLY its dedicated runtime profile, never a nested compiler
-- profile. HOME/TMPDIR belong to that guest's exclusively owned runtime work.
data ChildRole = CompilerChild | InstalledCompiler | GuestRuntime FilePath FilePath FilePath
  deriving (Show)

pinnedGhc :: FilePath
pinnedGhc = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"

assert :: String -> Bool -> IO ()
assert label ok = unless ok (ioError (userError ("FAIL: " ++ label)))

requireFile :: FilePath -> IO ()
requireFile path = do
  exists <- doesFileExist path
  unless exists (ioError (userError ("UNRUN: required input unavailable: " ++ path)))

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of
    [home, cli, ghc, sup, sha, py, repo, jdk, profile, owned] -> do
      assert "all paths must be absolute and NUL-free"
        (all (\p -> isAbsolute p && '\0' `notElem` p) args)
      assert "native oracle is the exact pinned GHC" (ghc == pinnedGhc)
      check (Tools home cli ghc sup sha py repo jdk profile) owned
    _ -> ioError (userError
      "UNRUN: expected INSTALL_HOME INSTALLED_NATIVE_CLI PINNED_GHC C_SUPERVISOR SHA256SUM PYTHON REPOSITORY RELOCATED_JDK COMPILER_PROFILE FRESH_OWNED_DIR")

check :: Tools -> FilePath -> IO ()
check tools ownedSpelling = do
  -- Frozen seam rules first: no children, no tools, no network.
  seamSelfCheck
  let fixtureDir = repository tools </> "tests/e2e/fixtures/source-to-jar-demo/localimport"
      fixtureMain = fixtureDir </> "Main.hs"
      fixtureHelper = fixtureDir </> "Greeting.hs"
      javaSpelling = relocatedJdk tools </> "bin/java"
      sandboxModule = repository tools </> "scripts/jvm_sandbox.py"
      boundPaths = [installedCli tools, nativeGhc tools, supervisor tools,
        sha256sum tools, python tools, javaSpelling, fixtureMain, fixtureHelper,
        sandboxModule, compilerProfile tools]
  mapM_ requireFile boundPaths
  cli <- canonicalizePath (installedCli tools)
  expectedCli <- canonicalizePath (installHome tools </> "bin/jvm-unknown-java25-ghc-native")
  assert "run the actual installed native CLI" (cli == expectedCli)
  jdk <- canonicalizePath (relocatedJdk tools)
  assert "strict copied-JAR runs require a relocated JDK outside Nix"
    (not ("/nix/store/" `isPrefixOf` (jdk ++ "/")))
  java <- canonicalizePath javaSpelling
  createDirectory ownedSpelling -- Exclusive acquisition; never reuse caller data.
  owned <- canonicalizePath ownedSpelling
  writeFile (owned </> "caller-tools.txt") (show tools ++ "\n")
  initialBindings <- bindings tools boundPaths
  writeFile (owned </> "input-bindings.before.txt") (show initialBindings ++ "\n")
  let sourceDir = owned </> "source with spaces"
      outputDir = owned </> "output with spaces"
      inputDir = owned </> "retained inputs"
      mainSource = sourceDir </> "Main.hs"
      helper = sourceDir </> "Greeting.hs"
      defaultJar = sourceDir </> "Main.jar"
      changedJar = outputDir </> "Local changed.jar"
      freshBadJar = outputDir </> "Missing helper fresh.jar"
  mapM_ createDirectory [sourceDir, outputDir, inputDir]
  mainBytes <- BS.readFile fixtureMain
  helperBytes <- BS.readFile fixtureHelper
  changedHelper <- changeGreeting helperBytes
  copyFile fixtureMain mainSource
  copyFile fixtureHelper helper
  retainSources inputDir "original" mainBytes helperBytes
  let sameSources expectedHelper = do
        actualMain <- BS.readFile mainSource
        actualHelper <- BS.readFile helper
        assert "both actual compiler inputs equal the retained source snapshot"
          (actualMain == mainBytes && actualHelper == expectedHelper)
      compile name extra = runChild InstalledCompiler tools owned name sourceDir 300
        (installedCli tools) (["Main.hs"] ++ extra)
      successful label jar expectedName result = do
        (out, err) <- successBytes label result
        assert (label ++ ": exact public phase output and empty tool stderr")
          (out == C8.pack ("Compiling Main.hs\nLinking " ++ expectedName ++ "\n") && BS.null err)
        regularNonempty jar
      sourceEntries expected = do
        names <- sort <$> listDirectory sourceDir
        assert "source dir contains no stale native/JSTG/compiler artifacts" (names == sort expected)
  -- Each independent native binary and its exact output are established BEFORE
  -- the corresponding installed build. Native artifacts never enter sourceDir.
  sameSources helperBytes
  nativeInitial <- buildNative tools owned "native initial" sourceDir
  initialOutput <- runtime tools owned "native-initial-run" java jdk nativeInitial Nothing
  assert "unchanged test_03c native oracle" (initialOutput == C8.pack "Hello Local!\n")
  initial <- compile "installed-default" []
  successful "installed default" defaultJar "Main.jar" initial
  sameSources helperBytes
  sourceEntries ["Main.hs", "Greeting.hs", "Main.jar"]
  defaultBytes <- BS.readFile defaultJar
  initialJvm <- runtime tools owned "copied-default-run" java jdk defaultJar (Just defaultJar)
  assert "default copied standalone JAR equals independent native output" (initialJvm == initialOutput)
  -- Main.hs is byte-identical. Only the copied helper changes, so an old helper
  -- document or product cannot satisfy the changed native/JAR output predicate.
  BS.writeFile helper changedHelper
  retainSources inputDir "changed" mainBytes changedHelper
  sameSources changedHelper
  nativeChanged <- buildNative tools owned "native changed" sourceDir
  changedOutput <- runtime tools owned "native-changed-run" java jdk nativeChanged Nothing
  assert "changed helper has an independently observed different greeting"
    (changedOutput == C8.pack "Hello Local Again!\n" && changedOutput /= initialOutput)
  changed <- compile "installed-explicit-output" ["-O1", "-o", changedJar]
  successful "installed explicit -o" changedJar (takeFileName changedJar) changed
  sameSources changedHelper
  sourceEntries ["Main.hs", "Greeting.hs", "Main.jar"]
  changedBytes <- BS.readFile changedJar
  assert "changing helper changes product bytes" (changedBytes /= defaultBytes)
  changedJvm <- runtime tools owned "copied-changed-run" java jdk changedJar (Just changedJar)
  assert "fresh helper copied standalone JAR equals independent native output" (changedJvm == changedOutput)
  assert "explicit output did not modify default output" . (== defaultBytes) =<< BS.readFile defaultJar
  -- Move, do not destroy, the actual changed compiler input. There are no .hi
  -- or .o files in sourceDir, and all native output directories are elsewhere.
  renameFile helper (inputDir </> "missing-Greeting.hs")
  rebuilt <- compile "missing-helper-rebuild" ["-O1", "-o", changedJar]
  missingHelper "missing helper rebuild" rebuilt
  assert "failed rebuild preserves prior successful JAR exactly" . (== changedBytes) =<< BS.readFile changedJar
  fresh <- compile "missing-helper-fresh" ["-O1", "-o", freshBadJar]
  missingHelper "missing helper fresh" fresh
  assert "failed fresh build leaves no final JAR" . not =<< doesFileExist freshBadJar
  outputs <- sort <$> listDirectory outputDir
  assert "no leaked output staging or atomic partials" (outputs == [takeFileName changedJar])
  sourceEntries ["Main.hs", "Main.jar"]
  assert "default output survives both refusals" . (== defaultBytes) =<< BS.readFile defaultJar
  preservedJvm <- runtime tools owned "copied-preserved-run" java jdk changedJar (Just changedJar)
  assert "preserved product remains runnable and native-equal" (preservedJvm == changedOutput)
  assert "protected original fixture Main remains unchanged" . (== mainBytes) =<< BS.readFile fixtureMain
  assert "protected original fixture helper remains unchanged" . (== helperBytes) =<< BS.readFile fixtureHelper
  finalBindings <- bindings tools boundPaths
  writeFile (owned </> "input-bindings.after.txt") (show finalBindings ++ "\n")
  assert "consumed tools, runtime helper and protected fixtures unchanged" (finalBindings == initialBindings)
  putStrLn "PASS local-module installed native CLI autodiscovery: 2 native oracles, default/-o, helper freshness, 2 missing-helper refusals, 3 copied standalone-JAR runs"

changeGreeting :: BS.ByteString -> IO BS.ByteString
changeGreeting input = do
  let needle = C8.pack "\"Hello Local!\""
      replacement = C8.pack "\"Hello Local Again!\""
      (before, found) = BS.breakSubstring needle input
      after = BS.drop (BS.length needle) found
  assert "existing helper has exactly one expected greeting literal"
    (not (BS.null found) && not (needle `BS.isInfixOf` after))
  return (before <> replacement <> after)

retainSources :: FilePath -> String -> BS.ByteString -> BS.ByteString -> IO ()
retainSources root label mainBytes helperBytes = do
  let dir = root </> label
  createDirectory dir
  BS.writeFile (dir </> "Main.hs") mainBytes
  BS.writeFile (dir </> "Greeting.hs") helperBytes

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

missingHelper :: String -> (ProcOutcome, BS.ByteString, BS.ByteString) -> IO ()
missingHelper label (status, out, err) = do
  assert (label ++ ": public CLI compile refusal (not timeout/setup failure)") (status == ProcExit 1)
  assert (label ++ ": compilation announced, no linking announcement")
    (out == C8.pack "Compiling Main.hs\n")
  diagnostics <- terminal 1 err
  assert (label ++ ": clear diagnostic names the missing helper")
    (C8.pack "Greeting" `BS.isInfixOf` diagnostics
      && C8.pack "source-to-jar refused: frontend failed: ProcExit 1" `BS.isInfixOf` diagnostics)

-- Multi-envelope seam (AGREED 2026-10-26, frozen for lanes): the wire
-- stays @envelope_schema:1@/@finished-module-v1@/@full@; the executable
-- (entry-doc) envelope keeps @entry@+@entry_label@ while library
-- envelopes OMIT both keys. The entry document is @Main.jstg.json@ by
-- filename; only it may take the Hello route and it must carry the
-- program entry, while helper documents take the collection route with
-- no entry (a helper WITH an entry refuses as multiple-entry; an entry
-- doc WITHOUT one refuses as missing-entry). Helper sources follow the
-- GHC finder rule below with no fallback; helpers run sorted with Main
-- last; any unclaimed document fails the whole program loudly; failed
-- builds publish nothing.
multiEnvelopeEntryDoc :: FilePath
multiEnvelopeEntryDoc = "Main.jstg.json"

-- Helpers sorted, entry last: the single Java application run repeats
-- @--envelope@ in this order.
multiEnvelopeOrder :: [FilePath] -> FilePath -> [FilePath]
multiEnvelopeOrder helpers entry = sort helpers ++ [entry]

-- Helper source GHC finder rule: GHC maps dots in the module name to
-- directory separators under the single @-i@ directory, so the helper
-- for document @Foo.Bar.jstg.json@ is @takeDirectory jrSource </>
-- Foo/Bar.hs@, with no fallback; a missing helper source refuses
-- loudly. @docStem@ is the document filename minus its @.jstg.json@
-- suffix.
helperSourceFor :: FilePath -> FilePath -> FilePath
helperSourceFor jrSource docPath =
  takeDirectory jrSource </> map dotToSlash stem ++ ".hs"
  where
    stem = dropExtension (dropExtension (takeFileName docPath))
    dotToSlash '.' = '/'
    dotToSlash c = c

-- Source-only self-check of the frozen seam rules above: no children,
-- no tools, no network. Runs first inside 'check', before any child.
seamSelfCheck :: IO ()
seamSelfCheck = do
  assert "entry doc is Main.jstg.json by filename"
    (multiEnvelopeEntryDoc == "Main.jstg.json")
  assert "helpers sort before entry, entry last"
    (multiEnvelopeOrder ["B.jstg.json", "A.jstg.json"] "Main.jstg.json"
      == ["A.jstg.json", "B.jstg.json", "Main.jstg.json"])
  assert "helper source finder rule keeps flat siblings"
    (helperSourceFor "/work/Main.hs" "/stage/Salutation.jstg.json"
      == "/work/Salutation.hs")
  assert "helper source finder rule maps dots to directories"
    (helperSourceFor "/work/Main.hs" "/stage/Foo.Bar.jstg.json"
      == "/work/Foo/Bar.hs")

regularNonempty :: FilePath -> IO ()
regularNonempty path = do
  status <- getSymbolicLinkStatus path
  size <- getFileSize path
  assert "published product is a nonempty regular file, not a symlink"
    (isRegularFile status && not (isSymbolicLink status) && size > 0)

buildNative :: Tools -> FilePath -> String -> FilePath -> IO FilePath
buildNative tools owned label sourceDir = do
  let work = owned </> (label ++ " artifacts")
      obj = work </> "obj"
      dumps = work </> "dumps"
      binary = work </> "native-oracle"
  mapM_ createDirectory [work, obj, dumps]
  result <- run tools owned label sourceDir 120 (nativeGhc tools)
    ["--make", "-O1", "-fforce-recomp", "-rtsopts", "-i" ++ sourceDir,
      "Main.hs", "-outputdir", obj, "-dumpdir", dumps, "-ddump-file-prefix", "native-local",
      "-o", binary]
  _ <- successBytes label result
  regularNonempty binary
  return binary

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
