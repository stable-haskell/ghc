-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks of the actual PruneStage module. The same binary has a
-- controlled fake-Java role, launched by the REAL frozen C supervisor and
-- SupervisedCapture adapter. It checks exact argv/order and emits deliberate
-- attestations/exits/files. These fixtures are not Java/ZIP/Linker parity or
-- installed --prune qualification; those require the real Java tools separately.
-- No production dependency injection or substitute process adapter is added.
--
-- Compile -threaded -Wall -Werror with the existing base/directory/filepath/
-- unix/bytestring/text boot packages and -i paths for prune-stage, proc-adapter,
-- installed-resources and jstg-reader. Run under the owned bounded sandbox:
--
-- > PruneStageCheck --supervisor ABSOLUTE_BOUND_SUPERVISOR --work ABSENT_OWNED_DIR
--
-- The work directory is atomically acquired and removed by this check only.
-- Inherited TMPDIR must already be caller-owned. No GHC/Java/process check was
-- executed when these source files were delivered.
module Main (main) where

import Capture (DrainOutcome (..))
import Control.Concurrent (threadDelay)
import Control.Exception
  ( AsyncException (..), IOException, bracket, throwIO, try )
import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import Data.Char (ord)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (intercalate)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import Data.Word (Word8)
import Numeric (showHex)
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..))
import PruneStage
import SupervisedCapture (CaptureCaps (..), CapturedOutcome (..), runCapturedIn)
import System.Directory
  ( canonicalizePath, createDirectory, doesPathExist, getCurrentDirectory
  , removeDirectoryRecursive )
import System.Environment (getArgs, getExecutablePath)
import System.Exit (ExitCode (..), exitFailure, exitWith)
import System.FilePath ((</>), isAbsolute, searchPathSeparator, takeDirectory)
import System.IO (hPutStrLn, stderr, stdout)
import System.Posix.Files
  ( createLink, createSymbolicLink, getSymbolicLinkStatus, isDirectory
  , isSymbolicLink, readSymbolicLink )
import Text.Read (readMaybe)

data Mode
  = Good | ExtraFields | Attestation String | RawAttestation [Word8]
  | AttestExit Int | FilterExit Int | NoOutput | LinkOutput | SymlinkOutput
  | DirectoryOutput | OccupiedAfterValidation | StderrOnly | LoudStdout | LoudStderr
  | FilterLoud | Busy
  deriving (Eq, Read, Show)

data Fixture = Fixture
  { fxMode :: Mode, fxSource :: FilePath, fxOutput :: FilePath
  , fxLog :: FilePath, fxClasspath :: String }
  deriving (Read, Show)

originalSha, stagedSha :: String
originalSha = replicate 64 'a'
stagedSha = replicate 64 'b'

writeUtf8 :: FilePath -> String -> IO ()
writeUtf8 path = BS.writeFile path . Encoding.encodeUtf8 . Text.pack

jsonString :: String -> String
jsonString value = '"' : concatMap escape value ++ "\""
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape c | ord c < 0x20 = "\\u" ++ replicate (4 - length hex) '0' ++ hex
             | otherwise = [c]
      where hex = showHex (ord c) ""

attested :: FilePath -> String
attested path = "{\"validated\":true,\"jar\":" ++ jsonString path
  ++ ",\"sha256\":" ++ jsonString originalSha ++ "}"

-- Child fixture: no shell, external utility, generic FFI or native archive code.
-- The first classpath component holds a private test configuration; the exact
-- three-component classpath and all Java flags/options are checked before IO.
fakeJava :: [String] -> IO ()
fakeJava args = case args of
  "-Xmx1g" : "-XX:ActiveProcessorCount=4" : tmpOption : "-cp" : cp : rest -> do
    raw <- BS.readFile (takeWhile (/= searchPathSeparator) cp)
    fixture <- case readMaybe (Text.unpack (Encoding.decodeUtf8 raw)) of
      Nothing -> fixtureBad "cannot decode controlled fixture"
      Just value -> pure value
    unless (tmpOption == "-Djava.io.tmpdir=" ++ takeDirectory (fxOutput fixture))
      (fixtureBad "both Java invocations must use the owned stage for temporary files")
    unless (cp == fxClasspath fixture) (fixtureBad "classpath order/identity changed")
    case rest of
      ["ghcjvm.rts.PrePruneValidate", "--jar", source]
        | source == fxSource fixture -> do
            appendFile (fxLog fixture) "validate\n"
            fakeAttestation fixture
      ["ghcjvm.compiler.prune.Pruner", "--program", source,
        "--out", output, "--validated-sha256", sha]
        | source == fxSource fixture && output == fxOutput fixture && sha == originalSha -> do
            appendFile (fxLog fixture) "filter\n"
            fakeFilter fixture
      _ -> fixtureBad "class/options/original/output/SHA argv changed"
  _ -> fixtureBad "Java flags/argument order changed"

fixtureBad :: String -> IO a
fixtureBad why = hPutStrLn stderr why >> exitWith (ExitFailure 99)

fakeAttestation :: Fixture -> IO ()
fakeAttestation f = case fxMode f of
  AttestExit rc -> hPutStrLn stderr "attestation refused by fixture" >> exitWith (ExitFailure rc)
  Attestation text -> putUtf8 text
  RawAttestation bytes -> BS.hPut stdout (BS.pack bytes)
  ExtraFields -> putUtf8 ("{\"extra\":42,\"sha256\":" ++ jsonString originalSha
    ++ ",\"jar\":" ++ jsonString (fxSource f) ++ ",\"validated\":true}")
  OccupiedAfterValidation -> writeUtf8 (fxOutput f) "keep validator-created data\n" >> emit
  StderrOnly -> BS.hPut stderr (Encoding.encodeUtf8 (Text.pack (attested (fxSource f))))
  LoudStdout -> putUtf8 (attested (fxSource f) ++ replicate 8192 ' ')
  LoudStderr -> BS.hPut stderr (BS.replicate 1024 120) >> emit
  Busy -> busy
  _ -> emit
  where
    emit = putUtf8 (attested (fxSource f))
    busy = threadDelay 100000 >> busy
    putUtf8 text = BS.hPut stdout (Encoding.encodeUtf8 (Text.pack (text ++ "\n")))

fakeFilter :: Fixture -> IO ()
fakeFilter f = case fxMode f of
  FilterExit rc -> writeUtf8 out "partial staged bytes\n"
    >> hPutStrLn stderr "filter refused by fixture" >> exitWith (ExitFailure rc)
  NoOutput -> pure ()
  LinkOutput -> createLink (fxSource f) out
  SymlinkOutput -> createSymbolicLink (fxSource f) out
  DirectoryOutput -> createDirectory out
  FilterLoud -> writeUtf8 out "new staged bytes\n" >> BS.hPut stderr (BS.replicate 1024 120)
  _ -> writeUtf8 out "new staged bytes\n" >> putStrLn "{\"fixture\":true}"
  where out = fxOutput f

makeCase :: FilePath -> FilePath -> FilePath -> String -> Mode
  -> IO (PruneRequest, Fixture, IORef Int)
makeCase root supervisor java name mode = do
  let dir = root </> name
      stage = dir </> "owned stage"
      source = dir </> "assembled \955 input.jar"
      logFile = dir </> "argv.log"
      control = dir </> "compiler.jar"
      cp = intercalate [searchPathSeparator] [control, dir </> "rts.jar", dir </> "provider.jar"]
  createDirectory dir
  createDirectory stage
  writeUtf8 source "original assembled bytes\n"
  resolved <- canonicalizePath source
  resolvedStage <- canonicalizePath stage
  let fixture = Fixture mode resolved (resolvedStage </> "pruned.jar") logFile cp
  writeUtf8 control (show fixture)
  count <- newIORef 0
  let request = PruneRequest
        { prTools = PruneTools java [control, dir </> "rts.jar", dir </> "provider.jar"]
        , prSupervisor = supervisor, prAssembledJar = source, prStageDir = stage
        , prTimeoutSecs = 5, prCpuSecs = 5, prAdapterSecs = 12
        , prCaps = CaptureCaps 4096 4096 4096 4096
        , prDigest = \path -> do
            unless (path == fxOutput fixture) (ioError (userError "wrong provider path"))
            modifyIORef' count (+ 1)
            pure (Right stagedSha)
        }
  pure (request, fixture, count)

check :: String -> Bool -> IO Int
check name ok = do
  if ok then putStrLn ("PASS " ++ name) else hPutStrLn stderr ("FAIL " ++ name)
  pure (if ok then 0 else 1)

readLog :: Fixture -> IO String
readLog f = do
  exists <- doesPathExist (fxLog f)
  if exists then readFile (fxLog f) else pure ""

isUsage, isAttestation, isFilter, isDigest :: Either PruneFailure PrunedStage -> Bool
isUsage (Left (PruneUsage _)) = True
isUsage _ = False
isAttestation (Left (PruneAttestation _ _ _)) = True
isAttestation _ = False
isFilter (Left (PruneFilter _ _ _ _ _)) = True
isFilter _ = False
isDigest (Left (PruneStagedDigest _ _ _ _ _)) = True
isDigest _ = False

-- The first two rows exercise runCapturedIn cwd transport directly. The
-- remaining rows exercise the public runPruneStage cases with no staged
-- policy binding; they do not qualify staged-prune cwd behavior.
runChecks :: FilePath -> FilePath -> FilePath -> IO Int
runChecks root supervisor java = do
  parentCwd <- getCurrentDirectory
  cwdOutcome <- runCapturedIn root
    (SupervisedRequest supervisor java ["--cwd-probe"] 5 5 12)
    (CaptureCaps 4096 4096 4096 4096)
  parentCwdAfter <- getCurrentDirectory
  let cwdBytes = case coStdout cwdOutcome of
        Right bytes | doEOF bytes && not (doCapped bytes) && not (doHitDrainBound bytes) -> doKept bytes
        _ -> []
  cwd <- check "supervised child uses the explicit owned cwd"
    (coProc cwdOutcome == ProcOk && cleanStreams cwdOutcome
      && cwdBytes == BS.unpack (Encoding.encodeUtf8 (Text.pack (root ++ "\n"))))
  parent <- check "explicit child cwd does not change the parent cwd" (parentCwdAfter == parentCwd)
  positive <- mapM success [Good, ExtraFields]
  usageChecks <- sequence
    [ usageCase "empty-classpath" (\r -> r {prTools = (prTools r) {ptClasspath = []}})
    , usageCase "relative-classpath" (\r -> r {prTools = (prTools r) {ptClasspath = ["relative.jar"]}})
    , usageCase "nul-classpath" (\r -> r {prTools = (prTools r) {ptClasspath = ["/bad\0.jar"]}})
    , usageCase "separator-classpath" (\r -> r {prTools = (prTools r) {ptClasspath = ["/bad:part.jar"]}})
    , usageCase "relative-java" (\r -> r {prTools = (prTools r) {ptJava = "java"}})
    , usageCase "relative-supervisor" (\r -> r {prSupervisor = "supervisor"})
    , usageCase "relative-original" (\r -> r {prAssembledJar = "assembled.jar"})
    , usageCase "relative-stage" (\r -> r {prStageDir = "stage"})
    , usageCase "nonfinite-timeout" (\r -> r {prTimeoutSecs = 1/0})
    , usageCase "nan-cpu" (\r -> r {prCpuSecs = 0/0})
    , usageCase "nonfinite-adapter" (\r -> r {prAdapterSecs = 1/0})
    , usageCase "adapter-not-later" (\r -> r {prAdapterSecs = prTimeoutSecs r})
    , usageCase "zero-capture-cap" (\r -> r {prCaps = (prCaps r) {capStdout = 0}})
    , usageCase "negative-drain-cap" (\r -> r {prCaps = (prCaps r) {drainStderr = -1}})
    ]
  invalid <- mapM badAttestation
    [ ("missing-validated", "{\"jar\":PATH,\"sha256\":HASH}")
    , ("missing-jar", "{\"validated\":true,\"sha256\":HASH}")
    , ("missing-sha", "{\"validated\":true,\"jar\":PATH}")
    , ("duplicate-validated", "{\"validated\":true,\"validated\":true,\"jar\":PATH,\"sha256\":HASH}")
    , ("duplicate-jar", "{\"validated\":true,\"jar\":PATH,\"jar\":PATH,\"sha256\":HASH}")
    , ("duplicate-sha", "{\"validated\":true,\"jar\":PATH,\"sha256\":HASH,\"sha256\":HASH}")
    , ("false-validated", "{\"validated\":false,\"jar\":PATH,\"sha256\":HASH}")
    , ("string-validated", "{\"validated\":\"true\",\"jar\":PATH,\"sha256\":HASH}")
    , ("wrong-path", "{\"validated\":true,\"jar\":\"/wrong.jar\",\"sha256\":HASH}")
    , ("number-path", "{\"validated\":true,\"jar\":1,\"sha256\":HASH}")
    , ("short-hash", "{\"validated\":true,\"jar\":PATH,\"sha256\":\"abc\"}")
    , ("long-hash", "{\"validated\":true,\"jar\":PATH,\"sha256\":\"" ++ replicate 65 'a' ++ "\"}")
    , ("uppercase-hash", "{\"validated\":true,\"jar\":PATH,\"sha256\":\"" ++ replicate 64 'A' ++ "\"}")
    , ("not-object", "[]")
    , ("junk-prefix", "diagnostic\n{\"validated\":true,\"jar\":PATH,\"sha256\":HASH}")
    , ("two-records", "{}\n{\"validated\":true,\"jar\":PATH,\"sha256\":HASH}")
    ]
  transport <- sequence
    [ attestCase "invalid-utf8" (RawAttestation [255]) id isAttestation
    , attestCase "stderr-is-not-attestation" StderrOnly id isAttestation
    , attestCase "stdout-capped" LoudStdout
        (\r -> r {prCaps = CaptureCaps 4096 16384 4096 4096}) isAttestation
    , attestCase "stderr-capped" LoudStderr stderrCaps isAttestation
    , attestCase "filter-capped" FilterLoud filterCaps isFilter
    , attestCase "timeout" Busy (\r -> r {prTimeoutSecs = 1, prAdapterSecs = 8})
        (\v -> case v of Left (PruneAttestation _ (Just c) _) -> coProc c == ProcTimeout; _ -> False)
    ]
  exits <- sequence
    [ exitCase "validate-exit2" (AttestExit 2) True 2
    , exitCase "filter-usage2" (FilterExit 2) False 2
    , exitCase "filter-transform1" (FilterExit 1) False 1
    ]
  ownership <- ownershipChecks
  providers <- providerChecks
  pure (cwd + parent + sum (positive ++ usageChecks ++ invalid ++ transport ++ exits ++ ownership ++ providers))
  where
    stderrCaps r = r {prCaps = CaptureCaps 4096 4096 32 4096}
    -- The supervisor terminal record must fit before this case reaches filter.
    filterCaps r = r {prCaps = CaptureCaps 4096 4096 64 4096}
    success mode = do
      (r, f, count) <- makeCase root supervisor java ("positive-" ++ show mode) mode
      result <- runPruneStage Nothing r
      calls <- readIORef count
      logText <- readLog f
      bytes <- BS.readFile (fxOutput f)
      original <- BS.readFile (fxSource f)
      let cp = fxClasspath f
          common = [java,"-Xmx1g","-XX:ActiveProcessorCount=4",
            "-Djava.io.tmpdir=" ++ prStageDir r,"-cp",cp]
          evidence = case result of
            Right got -> psStagedJar got == fxOutput f
              && psOriginalSha256 got == originalSha && psPrunedSha256 got == stagedSha
              && psValidateArgv got == common ++ ["ghcjvm.rts.PrePruneValidate","--jar",fxSource f]
              && psPruneArgv got == common ++ ["ghcjvm.compiler.prune.Pruner","--program",fxSource f,
                    "--out",fxOutput f,"--validated-sha256",originalSha]
              && coProc (psAttestOutcome got) == ProcOk && coProc (psPruneOutcome got) == ProcOk
              && cleanStreams (psAttestOutcome got) && cleanStreams (psPruneOutcome got)
            _ -> False
      check ("positive " ++ show mode) (evidence && calls == 1 && logText == "validate\nfilter\n"
        && bytes == Encoding.encodeUtf8 (Text.pack "new staged bytes\n")
        && original == Encoding.encodeUtf8 (Text.pack "original assembled bytes\n"))
    usageCase name change = do
      (r, f, count) <- makeCase root supervisor java name Good
      result <- runPruneStage Nothing (change r)
      calls <- readIORef count
      logText <- readLog f
      check name (isUsage result && calls == 0 && null logText)
    badAttestation (name, template) = do
      (r, f, count) <- makeCase root supervisor java name Good
      let text = replace "HASH" (jsonString originalSha) (replace "PATH" (jsonString (fxSource f)) template)
          bad = f {fxMode = Attestation text}
      case ptClasspath (prTools r) of
        control : _ -> writeUtf8 control (show bad)
        [] -> fixtureBad "controlled fixture has no classpath entry"
      result <- runPruneStage Nothing r
      calls <- readIORef count
      logText <- readLog f
      check name (isAttestation result && calls == 0 && logText == "validate\n")
    attestCase name mode change predicate = do
      (r, f, count) <- makeCase root supervisor java name mode
      result <- runPruneStage Nothing (change r)
      calls <- readIORef count
      logText <- readLog f
      let reachedFilter = mode /= FilterLoud || logText == "validate\nfilter\n"
      check name (predicate result && calls == 0 && reachedFilter)
    exitCase name mode validation rc = do
      (r, f, count) <- makeCase root supervisor java name mode
      result <- runPruneStage Nothing r
      calls <- readIORef count
      let matches = case result of
            Left (PruneAttestation (tool : _) (Just c) _) -> validation && tool == java && coProc c == ProcExit rc
            Left (PruneFilter (validateTool : _) vc (tool : _) (Just c) _) -> not validation && validateTool == java
              && coProc vc == ProcOk && tool == java && coProc c == ProcExit rc
            _ -> False
      retained <- if validation then pure True else doesPathExist (fxOutput f)
      check name (matches && calls == 0 && retained)
    ownershipChecks = do
      existing <- mapM occupied ["file","directory","dangling-symlink","hard-link"]
      alias <- do
        (r, f, _) <- makeCase root supervisor java "original-is-output" Good
        writeUtf8 (fxOutput f) "preserve original at fixed leaf\n"
        result <- runPruneStage Nothing (r {prAssembledJar = fxOutput f})
        bytes <- BS.readFile (fxOutput f)
        logText <- readLog f
        check "original/output alias refuses before spawn" (isUsage result && null logText
          && bytes == Encoding.encodeUtf8 (Text.pack "preserve original at fixed leaf\n"))
      changed <- do
        (r, f, count) <- makeCase root supervisor java "occupied-after-validation" OccupiedAfterValidation
        result <- runPruneStage Nothing r
        calls <- readIORef count
        bytes <- BS.readFile (fxOutput f)
        logText <- readLog f
        check "second absence check preserves data" (isFilter result && calls == 0
          && bytes == Encoding.encodeUtf8 (Text.pack "keep validator-created data\n") && logText == "validate\n")
      outputs <- mapM (\(name,mode) -> do
          (r, f, count) <- makeCase root supervisor java name mode
          result <- runPruneStage Nothing r
          calls <- readIORef count
          original <- BS.readFile (fxSource f)
          check name (isFilter result && calls == 0
            && original == Encoding.encodeUtf8 (Text.pack "original assembled bytes\n")))
        [("missing-output",NoOutput),("output-hard-link",LinkOutput),
         ("output-symlink",SymlinkOutput),("output-directory",DirectoryOutput)]
      pure (existing ++ [alias,changed] ++ outputs)
    occupied kind = do
      (r, f, _) <- makeCase root supervisor java ("existing-" ++ kind) Good
      case kind of
        "directory" -> createDirectory (fxOutput f)
          >> writeUtf8 (fxOutput f </> "sentinel") "preserve directory data\n"
        "dangling-symlink" -> createSymbolicLink (fxOutput f ++ ".missing") (fxOutput f)
        "hard-link" -> createLink (fxSource f) (fxOutput f)
        _ -> writeUtf8 (fxOutput f) "preserve existing data\n"
      result <- runPruneStage Nothing r
      still <- getSymbolicLinkStatus (fxOutput f)
      logText <- readLog f
      preserved <- case kind of
        "file" -> (== Encoding.encodeUtf8 (Text.pack "preserve existing data\n")) <$> BS.readFile (fxOutput f)
        "directory" -> do
          bytes <- BS.readFile (fxOutput f </> "sentinel")
          pure (isDirectory still && bytes == Encoding.encodeUtf8 (Text.pack "preserve directory data\n"))
        "dangling-symlink" -> do
          target <- readSymbolicLink (fxOutput f)
          pure (isSymbolicLink still && target == fxOutput f ++ ".missing")
        _ -> (== Encoding.encodeUtf8 (Text.pack "original assembled bytes\n")) <$> BS.readFile (fxOutput f)
      check ("existing " ++ kind) (isUsage result && null logText && preserved)
    providerChecks = do
      failures <- mapM (\(name, provider) -> do
          (r, _, _) <- makeCase root supervisor java name Good
          result <- runPruneStage Nothing (r {prDigest = provider})
          check name (isDigest result))
        [ ("provider-left", \_ -> pure (Left "provider unavailable"))
        , ("provider-io", \_ -> ioError (userError "provider IO failure"))
        , ("provider-bad-sha", \_ -> pure (Right "not a digest"))
        , ("provider-lazy-char", \_ -> pure (Right (replicate 63 'a' ++ [error "lazy digest char"])))
        , ("provider-lazy-left", \_ -> pure (Left (error "lazy provider failure")))
        ]
      async <- do
        (r, f, _) <- makeCase root supervisor java "provider-async" Good
        result <- try (runPruneStage Nothing (r {prDigest = \_ -> throwIO ThreadKilled}))
          :: IO (Either AsyncException (Either PruneFailure PrunedStage))
        exists <- doesPathExist (fxOutput f)
        check "provider async propagates; caller output retained" (result == Left ThreadKilled && exists)
      pure (failures ++ [async])

cleanStreams :: CapturedOutcome -> Bool
cleanStreams outcome = all clean [coStdout outcome, coStderr outcome]
  where
    clean (Right bytes) = doEOF bytes && not (doCapped bytes) && not (doHitDrainBound bytes)
    clean _ = False

replace :: String -> String -> String -> String
replace needle value = go
  where
    go [] = []
    go text | take (length needle) text == needle = value ++ go (drop (length needle) text)
    go (c:rest) = c : go rest

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--cwd-probe"] -> getCurrentDirectory >>= putStrLn
    "-Xmx1g" : _ -> fakeJava args
    ["--supervisor", supervisor, "--work", work]
      | isAbsolute supervisor && isAbsolute work -> do
          self <- getExecutablePath >>= canonicalizePath
          outcome <- try (bracket (createDirectory work >> canonicalizePath work)
            removeDirectoryRecursive (\root -> runChecks root supervisor self))
            :: IO (Either IOException Int)
          case outcome of
            Left err -> hPutStrLn stderr ("check setup/cleanup failed: " ++ show err) >> exitFailure
            Right failures -> when (failures /= 0) exitFailure
    _ -> do
      hPutStrLn stderr "usage: PruneStageCheck --supervisor ABSOLUTE_BOUND_SUPERVISOR --work ABSENT_OWNED_DIR"
      exitWith (ExitFailure 2)
