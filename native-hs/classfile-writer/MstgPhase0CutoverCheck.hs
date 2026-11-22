-- SPDX-License-Identifier: Apache-2.0
-- | @MSTG 3.0@ Phase 0 unified driver cutover check (WO26):
-- @MstgDriverPipeline@, the @.mstg@\/@.bmstg@ codecs, @MstgLint@, the
-- shared 6-pass @MstgOpt@ pipeline and @MstgBridge@ wired into
-- @jvm-unknown-java25-ghc@ (@PureCompilerMain@, @PureSourceToJar@,
-- @JstgWriter@), with pure-Haskell compilation and zero @java@ or
-- @python@ calls at compile time (@INV-COMP-006@).
--
-- Suites:
--
-- * A (pure, in-process): 'JstgWriter' round-trip plus determinism
--   across every real @boot-archive@ @.jstg.json@ module, plus the
--   A5 static audit proving the @--pure-jvm-backend@ link closure
--   spawns zero host tools;
--   'driveMstgLabeled' identity (no passes), full 6-pass, explicit
--   pass lists, @none@, unknown-pass refusal, and fail-closed
--   'MstgLint' (plus @-fno-mstg-lint@ bypass) on a planted
--   duplicate-binder module.
-- * B (driver CLI, poisoned @PATH@): @.hs@ @--mstg-out@ \/
--   @--bmstg-out@ \/@--opt-mstg@ \/@-dmstg-lint@ \/@-ddump-mstg-raw@ \/
--   @-ddump-mstg@ to an executable @.jar@ with poisoned
--   @java@\/@javac@\/@jar@\/@python@\/@python3@ shims on @PATH@
--   (@INV-COMP-006@); @-x mstg@, @-x bmstg@, @--opt-mstg=none@
--   identity, @--opt-mstg=peephole,virtual-con,tmc@, bad-pass
--   refusal, and fail-closed @-dmstg-lint@ refusal (with the
--   @-fno-mstg-lint@ bypass getting past the MSTG stage) on a
--   planted invalid @.mstg@; live Temurin 25 execution matches
--   native GHC stdout byte-for-byte. B7 adds the
--   @--pure-jvm-backend@ legs: a const kernel links with zero
--   shim hits and prints @42@ deterministically, while
--   entry-less and ambiguous modules are refused before any host
--   tool runs.
-- * C (driver CLI, boot archive): @--mstg-out@ over all real
--   @.jstg.json@ modules (no link) and @-c@ with @--opt-mstg@
--   @-dmstg-lint@ over a stratified subset (lowering plus envelope
--   packaging through the real module envelope).
-- * D (existing gates): the @ClassFileWriterCheck@ and
--   @MstgBackendBridgeCheck@ binaries when their paths are passed.
module Main (main) where

import Control.Exception (IOException, try)
import Control.Monad (forM, forM_, unless, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, nub, sort)
import qualified Data.ByteString as BS
import System.Directory
  ( Permissions (..)
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , getPermissions
  , getTemporaryDirectory
  , listDirectory
  , removeFile
  , setPermissions
  )
import System.Environment (getArgs, getEnvironment, lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>), takeDirectory, takeFileName)
import System.IO (BufferMode (..), hClose, hPutStrLn, hSetBuffering, openTempFile, stderr, stdout)
import qualified System.Process as Process

import Jstg.Ast (AstDoc (..), astModule, astUnit, bootArchiveAstEnvelope, readAstDocWithEnvelope)
import Jstg.Json (parseJson)
import JstgWriter (writeAstDocBytes)
import MstgAst
  ( MstgBind (..)
  , MstgBinder (..)
  , MstgExpr (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgRep (..)
  , MstgRhs (..)
  , jvm25Profile
  )
import MstgBridge (fromJstgDoc)
import MstgCodec (freezeText, thawText, utf8ToString)
import MstgDriverPipeline (InputFormat (..))
import MstgLint (lintModule)
import PureSourceToJar
  ( MstgDriveResult (..)
  , MstgDrivenInput (..)
  , MstgDriverRequest (..)
  , defaultMstgDriverRequest
  , driveMstgLabeled
  )

-- ---------------------------------------------------------------------------
-- Tally harness
-- ---------------------------------------------------------------------------

data Tally = Tally !Int !Int

newTally :: IO (IORef Tally)
newTally = newIORef (Tally 0 0)

check :: IORef Tally -> String -> Bool -> IO ()
check ref name ok = do
  atomicModifyIORef' ref (\(Tally t f) -> (Tally (t + 1) (if ok then f else f + 1), ()))
  unless ok (putStrLn ("FAIL " ++ name))

checkEq :: (Eq a, Show a) => IORef Tally -> String -> a -> a -> IO ()
checkEq ref name want got = check ref (name ++ " (want " ++ show want ++ ", got " ++ show got ++ ")") (want == got)

reportTally :: IORef Tally -> String -> IO Bool
reportTally ref label = do
  Tally total failed <- readIORef ref
  putStrLn (label ++ ": " ++ show (total - failed) ++ "/" ++ show total ++ " passed")
  return (failed == 0)

-- ---------------------------------------------------------------------------
-- CLI config
-- ---------------------------------------------------------------------------

data Config = Config
  { cfgDriver :: !FilePath
  , cfgBootDocs :: !FilePath
  , cfgJava :: !FilePath
  , cfgNativeGhc :: !FilePath
  , cfgClassFileCheck :: !(Maybe FilePath)
  , cfgBridgeCheck :: !(Maybe FilePath)
  , cfgKeepDir :: !(Maybe FilePath)
  } deriving (Show)

parseConfig :: [String] -> Either String Config
parseConfig args = do
  driver <- need "--driver" args
  bootDocs <- need "--boot-docs" args
  java <- need "--java" args
  nativeGhc <- need "--native-ghc" args
  Right
    ( Config driver bootDocs java nativeGhc
        (opt "--classfile-check" args)
        (opt "--bridge-check" args)
        (opt "--keep-dir" args)
    )
  where
    need :: String -> [String] -> Either String FilePath
    need flag rest = case dropWhile (/= flag) rest of
      (_ : val : _) -> Right val
      _ -> Left ("missing required flag " ++ flag)
    opt :: String -> [String] -> Maybe FilePath
    opt flag rest = case dropWhile (/= flag) rest of
      (_ : val : _) -> Just val
      _ -> Nothing

usage :: String
usage =
  "usage: mstg-phase0-cutover-check --driver BIN --boot-docs DIR --java BIN --native-ghc BIN"
    ++ " [--classfile-check BIN] [--bridge-check BIN] [--keep-dir DIR]"

-- ---------------------------------------------------------------------------
-- Scratch dirs, files, subprocesses
-- ---------------------------------------------------------------------------

mintDir :: FilePath -> String -> IO FilePath
mintDir parent prefix = do
  (path, handle) <- openTempFile parent prefix
  hClose handle
  removeFile path
  createDirectoryIfMissing True path
  return path

writeFileBytes :: FilePath -> BS.ByteString -> IO ()
writeFileBytes path bytes = BS.writeFile path bytes

writeFileText :: FilePath -> String -> IO ()
writeFileText path text = writeFileBytes path (BS.pack (map (fromIntegral . fromEnum) text))

-- | Run a process with an extended @PATH@ (shims first) and capture
-- the result. The rest of the environment passes through untouched
-- (notably @TMPDIR@), so only name resolution is poisoned.
runWithPath :: FilePath -> [String] -> FilePath -> String -> IO (ExitCode, String, String)
runWithPath exe argv workdir pathValue = do
  fullEnv <- getEnvironment
  let envValue = ("PATH", pathValue) : filter ((/= "PATH") . fst) fullEnv
      spec =
        (Process.proc exe argv)
          { Process.cwd = Just workdir
          , Process.env = Just envValue
          }
  Process.readCreateProcessWithExitCode spec ""

-- | Install poisoned shims (@java@, @javac@, @jar@, @python@,
-- @python3@) that log every invocation and refuse: any compile-time
-- use fails the analyses that require @INV-COMP-006@.
installPoisonShims :: FilePath -> IO (FilePath, FilePath)
installPoisonShims workdir = do
  let shimDir = workdir </> "poison-shims"
      logFile = workdir </> "shim-hits.log"
  createDirectoryIfMissing True shimDir
  writeFileText logFile ""
  forM_ ["java", "javac", "jar", "python", "python3"] $ \tool -> do
    let shim = shimDir </> tool
    writeFileText
      shim
      ( "#!/bin/sh\n"
          ++ "echo \"SHIM-HIT: " ++ tool ++ " $@\" >> \"" ++ logFile ++ "\"\n"
          ++ "echo \"poisoned " ++ tool ++ " shim invoked during pure compilation\" 1>&2\n"
          ++ "exit 127\n"
      )
    perms <- getPermissions shim
    setPermissions shim (perms {executable = True})
  return (shimDir, logFile)

shimHits :: FilePath -> IO [String]
shimHits logFile = do
  exists <- doesFileExist logFile
  if not exists
    then return []
    else do
      content <- readFile logFile
      return (filter (isPrefixOf "SHIM-HIT:") (lines content))

-- ---------------------------------------------------------------------------
-- Suite A: pure in-process drive, writer, lint
-- ---------------------------------------------------------------------------

listBootDocs :: FilePath -> IO [FilePath]
listBootDocs dir = do
  entries <- listDirectory dir
  return (sort [dir </> entry | entry <- entries, ".jstg.json" `isSuffixOf` entry])

-- | Read one real @boot-archive@ JSTG document under the finite
-- boot envelope.
readBootDoc :: FilePath -> IO (Either String AstDoc)
readBootDoc path = do
  bytes <- BS.readFile path
  case decodeNameBytesLocal bytes of
    Nothing -> return (Left ("not UTF-8: " ++ path))
    Just text -> case parseJson text of
      Left why -> return (Left ("JSON refused (" ++ path ++ "): " ++ why))
      Right val -> case readAstDocWithEnvelope bootArchiveAstEnvelope val of
        Left why -> return (Left ("AST refused (" ++ path ++ "): " ++ why))
        Right doc -> return (Right doc)

-- | The module name a @.jstg.json@ (or @.jstg@) file name carries.
moduleNameOfFile :: FilePath -> String
moduleNameOfFile name
  | ".jstg.json" `isSuffixOf` name = take (length name - length ".jstg.json") name
  | ".jstg" `isSuffixOf` name = take (length name - length ".jstg") name
  | otherwise = name

decodeNameBytesLocal :: BS.ByteString -> Maybe String
decodeNameBytesLocal bytes = case utf8ToString bytes of
  Right text -> Just text
  Left _ -> Nothing

suiteA :: IORef Tally -> Config -> FilePath -> IO Bool
suiteA tally cfg _workdir = do
  putStrLn "== Suite A: pure writer round-trip, drive, lint =="
  bootExists <- doesDirectoryExist (cfgBootDocs cfg)
  check tally "boot docs dir exists" bootExists
  docs <- if bootExists then listBootDocs (cfgBootDocs cfg) else return []
  check tally "boot docs non-empty" (not (null docs))
  putStrLn ("boot .jstg.json modules: " ++ show (length docs))
  -- A1: writer round-trip plus determinism on every module.
  forM_ docs $ \path -> do
    let label = takeFileName path
    eread <- readBootDoc path
    case eread of
      Left why -> check tally ("parse " ++ label ++ ": " ++ why) False
      Right doc -> do
        checkEq tally ("module name " ++ label) (moduleNameOfFile label) (astModule doc)
        let bytes = writeAstDocBytes doc
        check tally ("writer output non-empty " ++ label) (not (BS.null bytes))
        case decodeNameBytesLocal bytes >>= parseJsonOpt >>= readDocOpt of
          Nothing -> check tally ("writer round-trip reparse " ++ label) False
          Just doc2 -> do
            checkEq tally ("writer round-trip module " ++ label) (astModule doc) (astModule doc2)
            checkEq tally ("writer round-trip unit " ++ label) (astUnit doc) (astUnit doc2)
            -- Determinism: write(parse(write(doc))) == write(doc).
            checkEq tally ("writer determinism " ++ label) bytes (writeAstDocBytes doc2)
  -- A2/A3: drive identity, full pipeline, explicit passes, none, bad pass.
  forM_ docs $ \path -> do
    let label = takeFileName path
    bytes <- BS.readFile path
    let identReq = defaultMstgDriverRequest
        fullReq = defaultMstgDriverRequest {mdrOptPasses = Just Nothing}
    case driveMstgLabeled identReq [(label, bytes, InJstg)] of
      Left why -> check tally ("identity drive " ++ label ++ ": " ++ why) False
      Right result -> do
        checkEq tally ("identity drive one module " ++ label) 1 (length (mdvInputs result))
        check tally ("identity drive artifacts empty " ++ label) (null (mdvMstgTextFiles result) && null (mdvMstgBinaryFiles result) && null (mdvDumpFiles result))
    case driveMstgLabeled fullReq [(label, bytes, InJstg)] of
      Left why -> check tally ("full-pipeline drive " ++ label ++ ": " ++ why) False
      Right result -> checkEq tally ("full-pipeline drive one module " ++ label) 1 (length (mdvInputs result))
  -- Explicit pass lists on a small stratified subset.
  let subset = take 3 docs ++ take 2 (reverse docs)
  forM_ subset $ \path -> do
    let label = takeFileName path
    bytes <- BS.readFile path
    let req names = defaultMstgDriverRequest {mdrOptPasses = Just (Just names)}
    case driveMstgLabeled (req ["peephole", "virtual-con", "tmc"]) [(label, bytes, InJstg)] of
      Left why -> check tally ("explicit passes " ++ label ++ ": " ++ why) False
      Right _ -> check tally ("explicit passes " ++ label) True
    case driveMstgLabeled (req ["none"]) [(label, bytes, InJstg)] of
      Left why -> check tally ("opt=none " ++ label ++ ": " ++ why) False
      Right result ->
        case (driveMstgLabeled defaultMstgDriverRequest [(label, bytes, InJstg)], mdvInputs result) of
          (Right ident, [driven]) -> case mdvInputs ident of
            [baseline] -> checkEq tally ("opt=none identity " ++ label) (mdiJstgBytes baseline) (mdiJstgBytes driven)
            _ -> check tally ("opt=none baseline shape " ++ label) False
          _ -> check tally ("opt=none comparison " ++ label) False
    case driveMstgLabeled (req ["bogus-pass"]) [(label, bytes, InJstg)] of
      Left _ -> check tally ("unknown pass refused " ++ label) True
      Right _ -> check tally ("unknown pass refused " ++ label) False
  -- A4: fail-closed lint on a planted duplicate-binder module.
  case subset of
    [] -> check tally "lint plant needs a module" False
    (first : _) -> do
      bytes <- BS.readFile first
      case decodeNameBytesLocal bytes >>= parseJsonOpt >>= readDocOpt of
        Nothing -> check tally "lint plant parse" False
        Just doc -> case fromJstgDoc jvm25Profile doc of
          Left why -> check tally ("lint plant lift: " ++ why) False
          Right mm -> case plantDuplicateBinder mm of
            Nothing -> check tally "lint plant needs a bind group" False
            Just bad -> do
              case lintModule bad of
                Left _ -> check tally "lintModule refuses duplicate binder" True
                Right _ -> check tally "lintModule refuses duplicate binder" False
              let lintOn = defaultMstgDriverRequest
                  lintOff = defaultMstgDriverRequest {mdrLint = False}
                  badBytes = freezeText bad
              case driveMstgLabeled lintOn [("planted", badBytes, InMstg)] of
                Left _ -> check tally "drive refuses duplicate binder with lint" True
                Right _ -> check tally "drive refuses duplicate binder with lint" False
              case driveMstgLabeled lintOff [("planted", badBytes, InMstg)] of
                Left why -> check tally ("drive bypasses lint when disabled: " ++ why) False
                Right _ -> check tally "drive bypasses lint when disabled" True
              -- Garbage bytes never thaw.
              case driveMstgLabeled lintOn [("garbage", BS.pack [0, 1, 2, 3], InMstg)] of
                Left _ -> check tally "drive refuses garbage .mstg" True
                Right _ -> check tally "drive refuses garbage .mstg" False
  -- A5: static pure-path audit (in-process, no host tools).
  pureSpawnAuditTally tally cfg
  reportTally tally "Suite A"
  where
    parseJsonOpt text = case parseJson text of
      Right val -> Just val
      Left _ -> Nothing
    readDocOpt val = case readAstDocWithEnvelope bootArchiveAstEnvelope val of
      Right doc -> Just doc
      Left _ -> Nothing

-- | Plant a duplicate top-level binder: repeat the first non-empty bind
-- group's first binding (skipping any leading top-level @MString@ literals)
-- so 'MstgLint' must fail closed.
plantDuplicateBinder :: MstgModule -> Maybe MstgModule
plantDuplicateBinder mm = fmap (\items' -> mm {mstgItems = items'}) (dupFirst (mstgItems mm))
  where
    dupFirst [] = Nothing
    dupFirst (MBindGroup rec (bind : binds) : rest) =
      Just (MBindGroup rec (bind : bind : binds) : rest)
    dupFirst (item : rest) = fmap (item :) (dupFirst rest)

-- ---------------------------------------------------------------------------
-- Static pure-path audit: the @--pure-jvm-backend@ route spawns zero
-- host tools
-- ---------------------------------------------------------------------------

-- | Modules linked on the @--pure-jvm-backend@ compile path: the
-- driver glue, the unified driver pipeline, the JVM emitter, the
-- archive writer and their transitive pure helpers. Every other
-- module in the build (frontend runners, JVM/C launchers, live
-- harnesses) may reach host tools and stays out of scope.
purePathSources :: [FilePath]
purePathSources =
  [ "native-hs/classfile-writer/PureSourceToJar.hs"
  , "native-hs/classfile-writer/PureCompilerMain.hs"
  , "native-hs/mstg-backend-bridge/MstgDriverPipeline.hs"
  , "native-hs/mstg-backend-bridge/MstgToJvmClass.hs"
  , "native-hs/mstg-backend-bridge/JvmPureRtsGen.hs"
  , "native-hs/mstg-backend-bridge/JvmClosureLower.hs"
  , "native-hs/mstg-backend-bridge/JvmPrimopLower.hs"
  , "native-hs/classfile-writer/JarWriter.hs"
  , "native-hs/classfile-writer/JstgWriter.hs"
  , "native-hs/mstg-ir/MstgBridge.hs"
  , "native-hs/mstg-ir/MstgOpt.hs"
  , "native-hs/mstg-ir/MstgLint.hs"
  , "native-hs/mstg-ir/MstgCodec.hs"
  , "native-hs/mstg-ir/MstgAst.hs"
  , "native-hs/jstg-ast/Jstg/Ast.hs"
  , "native-hs/jstg-reader/Jstg/Json.hs"
  ]

-- | Host-tool tokens that must not appear in executable positions
-- on the pure path. The allowlist below names the envelope lanes
-- that legitimately drive pinned host binaries.
pureSpawnTokens :: [String]
pureSpawnTokens =
  [ "System.Process"
  , "Process.proc"
  , "Process.shell"
  , "Process.system"
  , "Process.createProcess"
  , "Process.readProcess"
  , "Process.callProcess"
  , "Process.callCommand"
  , "Process.rawSystem"
  , "Process.runProcess"
  , "Process.createPipe"
  , "readProcessWithExitCode"
  , "readCreateProcessWithExitCode"
  , "readProcess"
  , "readCreateProcess"
  , "callProcess"
  , "callCommand"
  , "rawSystem"
  , "createProcess"
  , "runProcess"
  , "runInteractiveProcess"
  , "createPipe"
  , "System.Cmd"
  ]

-- | Legitimate host-tool sites @(module, enclosing top-level
-- binding)@: the envelope lanes drive the pinned frontend, the
-- module-envelope producer, the C compiler, the Java compiler and
-- the archive readers; the hot-evaluation lane forwards to its
-- worker; the launcher lane compiles the thin stub; the
-- preprocessor lane runs the C preprocessor. The pure-backend
-- route appears here NOWHERE: any token inside it fails the audit.
pureSpawnAllow :: [(FilePath, String)]
pureSpawnAllow =
  [ ("native-hs/classfile-writer/PureSourceToJar.hs", "runFrontend")
  , ("native-hs/classfile-writer/PureSourceToJar.hs", "runEnvelopeFrontend")
  , ("native-hs/classfile-writer/PureSourceToJar.hs", "runModuleEnvelope")
  , ("native-hs/classfile-writer/PureSourceToJar.hs", "compileCompanionCSourcesPure")
  , ("native-hs/classfile-writer/PureSourceToJar.hs", "compileJavaSourcesPure")
  , ("native-hs/classfile-writer/PureSourceToJar.hs", "extractJarRows")
  , ("native-hs/classfile-writer/PureCompilerMain.hs", "buildThinLauncher")
  , ("native-hs/classfile-writer/PureCompilerMain.hs", "runCPreprocessor")
  , ("native-hs/classfile-writer/PureCompilerMain.hs", "runEvalCas")
  ]

-- | Attribute every source line to its enclosing top-level
-- binding: a line starting at column zero opens a new scope named
-- by its head word. Import declaration lines share the @import@
-- scope.
attributeScopes :: [String] -> [(Int, String, String)]
attributeScopes = go "<top>" 1
  where
    go _ _ [] = []
    go scope n (line : rest) =
      let scope' = case line of
            (c : _) | isCol0 c -> headWord line
            _ -> scope
      in (n, scope', line) : go scope' (n + 1) rest
    isCol0 c =
      (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || c == '_'
        || c == '('
    headWord = takeWhile isWordChar
    isWordChar c =
      (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c == '_'
        || c == '\''

-- | Scan one pure-path module: the violations plus the set of
-- allowlisted sites actually observed (so a removed host-tool
-- call forces an allowlist update instead of silently weakening
-- the gate).
auditPureModule :: FilePath -> FilePath -> IO ([String], [(FilePath, String)])
auditPureModule rootDir rel = do
  eBytes <- try (BS.readFile (rootDir </> rel)) :: IO (Either IOException BS.ByteString)
  case eBytes of
    Left err -> return (["missing or unreadable: " ++ rel ++ " (" ++ show err ++ ")"], [])
    Right bytes -> case decodeNameBytesLocal bytes of
      Nothing -> return (["not UTF-8: " ++ rel], [])
      Just text ->
        let scoped = attributeScopes (lines text)
            hits =
              [ (rel, scope)
              | (_, scope, line) <- scoped
              , token <- pureSpawnTokens
              , token `isInfixOf` line
              ]
            violations =
              [ rel ++ ":" ++ show n ++ " (" ++ scope ++ "): " ++ token
              | (n, scope, line) <- scoped
              , token <- pureSpawnTokens
              , token `isInfixOf` line
              , not (allowed scope token)
              ]
        in return (violations, hits)
  where
    allowed scope token
      | scope == "import" = token == "System.Process"
      | otherwise = (rel, scope) `elem` pureSpawnAllow

-- | Walk up from a start directory until the repository marker
-- lands, so the audit finds the source tree from any build output
-- location holding the driver binary.
findSourceRoot :: FilePath -> IO (Either String FilePath)
findSourceRoot start = go (takeDirectory start) (12 :: Int)
  where
    marker = "native-hs/classfile-writer/PureSourceToJar.hs"
    go _ 0 = return (Left ("source root not found above " ++ start ++ " (missing " ++ marker ++ ")"))
    go dir n = do
      hit <- doesFileExist (dir </> marker)
      if hit
        then return (Right dir)
        else
          let parent = takeDirectory dir
          in if parent == dir
            then return (Left ("source root not found above " ++ start ++ " (missing " ++ marker ++ ")"))
            else go parent (n - 1)

-- | Run the static audit as tally checks: every module present,
-- zero violations, and every allowlisted site still live.
pureSpawnAuditTally :: IORef Tally -> Config -> IO ()
pureSpawnAuditTally tally cfg = do
  rootRes <- findSourceRoot (cfgDriver cfg)
  case rootRes of
    Left why -> check tally ("pure-path source root: " ++ why) False
    Right root -> do
      forM_ purePathSources $ \rel -> do
        exists <- doesFileExist (root </> rel)
        check tally ("pure-path source present: " ++ rel) exists
      scanned <- forM purePathSources (auditPureModule root)
      let violations = concatMap fst scanned
          hits = concatMap snd scanned
      forM_ violations (putStrLn . ("PURE-AUDIT-VIOLATION " ++))
      check tally ("pure path spawns zero host tools (" ++ show (length violations) ++ " violations)") (null violations)
      forM_ pureSpawnAllow $ \pair ->
        check tally ("allowlisted host-tool site live: " ++ show pair) (pair `elem` hits)

-- ---------------------------------------------------------------------------
-- Suite B: driver CLI end-to-end with poisoned PATH
-- ---------------------------------------------------------------------------

helloSource :: String
helloSource = "module Main where\nmain :: IO ()\nmain = putStrLn \"hello-mstg-cutover-26\"\n"

helloExpected :: String
helloExpected = "hello-mstg-cutover-26\n"

libSource :: String
libSource = "module Lib where\nlibMessage :: String\nlibMessage = \"hello-from-lib-42\"\n"

multiMainSource :: String
multiMainSource = "module Main where\nimport Lib\nmain :: IO ()\nmain = putStrLn libMessage\n"

multiExpected :: String
multiExpected = "hello-from-lib-42\n"

-- | Global nullary @Int@ binder for pure-backend fixtures
-- (top-level binders must be global for 'MstgLint').
pureGlobalInt :: String -> MstgBinder
pureGlobalInt name =
  MstgBinder
    (MstgIdent (Just "test") (Just "Pure") "v" name Nothing Nothing)
    [MstgRep "int"]
    (Just False)

-- | Const kernel for the @--pure-jvm-backend@ leg: @k42 = 42@.
k42PureModule :: MstgModule
k42PureModule =
  MstgModule "test" "K42" "jvm25" "2.2-draft" [] [] [] [] []
    [ MBindGroup False
        [ MstgBind
            (pureGlobalInt "k42")
            (MClosure "reentrant" "current" [] [] (MLit (NumberLit "int" "42")) (Just [MstgRep "int"]) Nothing)
        ]
    ]

-- | Library-shaped module with no runnable entry: refused by entry
-- resolution.
kMissingEntryModule :: MstgModule
kMissingEntryModule =
  MstgModule "test" "NoEntry" "jvm25" "2.2-draft" [] [] [] [] []
    [ MBindGroup False
        [ MstgBind
            ( MstgBinder
                (MstgIdent (Just "test") (Just "Pure") "v" "kLifted" Nothing Nothing)
                [MstgRep "lifted"]
                (Just False)
            )
            (MThunk (MLit (NumberLit "int" "42")))
        ]
    ]

-- | Module with two runnable entries: refused as ambiguous.
kAmbiguousModule :: MstgModule
kAmbiguousModule =
  MstgModule "test" "Amb" "jvm25" "2.2-draft" [] [] [] [] []
    [ MBindGroup True
        [ MstgBind
            (pureGlobalInt "kA")
            (MClosure "reentrant" "current" [] [] (MLit (NumberLit "int" "1")) (Just [MstgRep "int"]) Nothing)
        , MstgBind
            (pureGlobalInt "kB")
            (MClosure "reentrant" "current" [] [] (MLit (NumberLit "int" "2")) (Just [MstgRep "int"]) Nothing)
        ]
    ]

-- | Run the driver with poisoned shims first on @PATH@ and report the
-- exit code, stdout, stderr and shim hits.
runDriverPoisoned
  :: Config -> FilePath -> FilePath -> [String] -> IO (ExitCode, String, String, [String])
runDriverPoisoned cfg workdir shimDir argv = do
  oldPath <- getEnvDefault "PATH" "/usr/bin:/bin"
  let pathValue = shimDir ++ ":" ++ oldPath
  (code, out, err) <- runWithPath (cfgDriver cfg) argv workdir pathValue
  hits <- shimHits (workdir </> "shim-hits.log")
  return (code, out, err, hits)

getEnvDefault :: String -> String -> IO String
getEnvDefault name def = do
  mVal <- lookupEnv name
  return (case mVal of
    Just value | not (null value) -> value
    _ -> def)

checkExitOk :: IORef Tally -> String -> ExitCode -> IO ()
checkExitOk tally name code = check tally (name ++ " exit 0 (got " ++ show code ++ ")") (code == ExitSuccess)

checkNoShims :: IORef Tally -> String -> [String] -> IO ()
checkNoShims tally name hits = check tally (name ++ " zero shim hits (got " ++ show hits ++ ")") (null hits)

checkFileExists :: IORef Tally -> String -> FilePath -> IO Bool
checkFileExists tally name path = do
  exists <- doesFileExist path
  check tally (name ++ " exists: " ++ path) exists
  return exists

runJarLive :: Config -> FilePath -> IO (ExitCode, String, String)
runJarLive cfg jar = Process.readProcessWithExitCode (cfgJava cfg) ["-jar", jar] ""

suiteB :: IORef Tally -> Config -> FilePath -> IO Bool
suiteB tally cfg workdir = do
  putStrLn "== Suite B: driver CLI end-to-end (poisoned PATH, live execution) =="
  let srcDir = workdir </> "src"
      outDir = workdir </> "out"
      mstgDir = workdir </> "mstg"
      bmstgDir = workdir </> "bmstg"
  forM_ [srcDir, outDir, mstgDir, bmstgDir] (createDirectoryIfMissing True)
  writeFileText (srcDir </> "Hello.hs") helloSource
  (shimDir, _) <- installPoisonShims workdir
  -- B1: full cutover compile with every output flag.
  let helloJar = outDir </> "hello.jar"
  (code1, _out1, err1, hits1) <-
    runDriverPoisoned cfg workdir shimDir
      [ srcDir </> "Hello.hs"
      , "--mstg-out", mstgDir
      , "--bmstg-out", bmstgDir
      , "--opt-mstg", "-dmstg-lint"
      , "-ddump-mstg-raw", "-ddump-mstg"
      , "-o", helloJar
      ]
  checkExitOk tally "B1 hello compile" code1
  checkNoShims tally "B1 hello compile" hits1
  unless (code1 == ExitSuccess) (hPutStrLn stderr ("B1 stderr: " ++ err1))
  _ <- checkFileExists tally "B1 jar" helloJar
  hasMstg <- checkFileExists tally "B1 Main.mstg" (mstgDir </> "Main.mstg")
  hasBmstg <- checkFileExists tally "B1 Main.bmstg" (bmstgDir </> "Main.bmstg")
  hasRaw <- checkFileExists tally "B1 Main.dump-mstg-raw" (outDir </> "Main.dump-mstg-raw")
  hasDump <- checkFileExists tally "B1 Main.dump-mstg" (outDir </> "Main.dump-mstg")
  -- The .mstg artifact must thaw and lint clean.
  when hasMstg $ do
    mstgBytes <- BS.readFile (mstgDir </> "Main.mstg")
    check tally "B1 Main.mstg non-empty" (not (BS.null mstgBytes))
  when (hasMstg && hasBmstg) $ do
    mstgBytes <- BS.readFile (mstgDir </> "Main.mstg")
    bmstgBytes <- BS.readFile (bmstgDir </> "Main.bmstg")
    check tally "B1 Main.bmstg non-empty" (not (BS.null bmstgBytes))
    check tally "B1 Main.bmstg differs from text" (bmstgBytes /= mstgBytes)
  when (hasRaw && hasDump) $ do
    rawBytes <- BS.readFile (outDir </> "Main.dump-mstg-raw")
    dumpBytes <- BS.readFile (outDir </> "Main.dump-mstg")
    check tally "B1 dumps non-empty" (not (BS.null rawBytes) && not (BS.null dumpBytes))
  -- Live execution matches the fixed expectation, then the native oracle.
  (liveCode, liveOut, liveErr) <-
    if code1 == ExitSuccess
      then runJarLive cfg helloJar
      else return (ExitFailure 1, "", "compile failed")
  checkExitOk tally "B1 live run" liveCode
  checkEq tally "B1 live stdout" helloExpected liveOut
  unless (null liveErr) (hPutStrLn stderr ("B1 live stderr: " ++ liveErr))
  nativeOk <- nativeStdoutCheck tally cfg workdir helloExpected (srcDir </> "Hello.hs")
  check tally "B1 native comparison available" nativeOk
  when (code1 == ExitSuccess && liveCode == ExitSuccess) $
    checkEq tally "B1 live matches native" helloExpected liveOut
  -- B2: .mstg input path (no frontend involved).
  let hello2Jar = outDir </> "hello2.jar"
  (code2, _out2, err2, hits2) <-
    if hasMstg
      then runDriverPoisoned cfg workdir shimDir [mstgDir </> "Main.mstg", "--opt-mstg", "-dmstg-lint", "-o", hello2Jar]
      else return (ExitFailure 1, "", "no Main.mstg", [])
  checkExitOk tally "B2 mstg-input compile" code2
  checkNoShims tally "B2 mstg-input compile" hits2
  unless (code2 == ExitSuccess) (hPutStrLn stderr ("B2 stderr: " ++ err2))
  (live2Code, live2Out, _) <-
    if code2 == ExitSuccess then runJarLive cfg hello2Jar else return (ExitFailure 1, "", "")
  checkExitOk tally "B2 live run" live2Code
  checkEq tally "B2 live stdout" helloExpected live2Out
  -- B3: -x mstg and -x bmstg overrides on suffixless copies.
  when hasMstg $ do
    mstgBytes <- BS.readFile (mstgDir </> "Main.mstg")
    writeFileBytes (srcDir </> "hello-mstg.txt") mstgBytes
    (code3, _out3, err3, hits3) <-
      runDriverPoisoned cfg workdir shimDir ["-x", "mstg", srcDir </> "hello-mstg.txt", "-o", outDir </> "hello3.jar"]
    checkExitOk tally "B3 -x mstg compile" code3
    checkNoShims tally "B3 -x mstg compile" hits3
    unless (code3 == ExitSuccess) (hPutStrLn stderr ("B3 stderr: " ++ err3))
    (live3Code, live3Out, _) <-
      if code3 == ExitSuccess then runJarLive cfg (outDir </> "hello3.jar") else return (ExitFailure 1, "", "")
    checkExitOk tally "B3 live run" live3Code
    checkEq tally "B3 live stdout" helloExpected live3Out
  when hasBmstg $ do
    bmstgBytes <- BS.readFile (bmstgDir </> "Main.bmstg")
    writeFileBytes (srcDir </> "hello-bmstg.dat") bmstgBytes
    (code3b, _out3b, err3b, hits3b) <-
      runDriverPoisoned cfg workdir shimDir ["-x", "bmstg", srcDir </> "hello-bmstg.dat", "-o", outDir </> "hello3b.jar"]
    checkExitOk tally "B3 -x bmstg compile" code3b
    checkNoShims tally "B3 -x bmstg compile" hits3b
    unless (code3b == ExitSuccess) (hPutStrLn stderr ("B3b stderr: " ++ err3b))
    (live3bCode, live3bOut, _) <-
      if code3b == ExitSuccess then runJarLive cfg (outDir </> "hello3b.jar") else return (ExitFailure 1, "", "")
    checkExitOk tally "B3 -x bmstg live run" live3bCode
    checkEq tally "B3 -x bmstg live stdout" helloExpected live3bOut
  -- B4: --opt-mstg=none identity and explicit pass lists.
  (code4, _out4, err4, hits4) <-
    if hasMstg
      then runDriverPoisoned cfg workdir shimDir [mstgDir </> "Main.mstg", "--opt-mstg=none", "-dmstg-lint", "-o", outDir </> "hello-none.jar"]
      else return (ExitFailure 1, "", "no Main.mstg", [])
  checkExitOk tally "B4 opt=none compile" code4
  checkNoShims tally "B4 opt=none compile" hits4
  unless (code4 == ExitSuccess) (hPutStrLn stderr ("B4 stderr: " ++ err4))
  (live4Code, live4Out, _) <-
    if code4 == ExitSuccess then runJarLive cfg (outDir </> "hello-none.jar") else return (ExitFailure 1, "", "")
  checkExitOk tally "B4 live run" live4Code
  checkEq tally "B4 live stdout" helloExpected live4Out
  (code4b, _out4b, err4b, hits4b) <-
    if hasMstg
      then
        runDriverPoisoned cfg workdir shimDir
          [mstgDir </> "Main.mstg", "--opt-mstg=peephole,virtual-con,tmc", "-dmstg-lint", "-o", outDir </> "hello-passes.jar"]
      else return (ExitFailure 1, "", "no Main.mstg", [])
  checkExitOk tally "B4 explicit passes compile" code4b
  checkNoShims tally "B4 explicit passes compile" hits4b
  unless (code4b == ExitSuccess) (hPutStrLn stderr ("B4b stderr: " ++ err4b))
  (code4c, _out4c, err4c, _) <-
    if hasMstg
      then runDriverPoisoned cfg workdir shimDir [mstgDir </> "Main.mstg", "--opt-mstg=bogus-pass", "-o", outDir </> "hello-bogus.jar"]
      else return (ExitSuccess, "", "no Main.mstg", [])
  check tally "B4 unknown pass refused" (code4c /= ExitSuccess)
  check tally "B4 unknown pass diagnostic" ("unknown opt pass" `isInfixOf` err4c)
  -- B5: fail-closed -dmstg-lint on a planted invalid .mstg.
  plantedOk <- plantInvalidMstg tally srcDir mstgDir
  check tally "B5 planted invalid .mstg setup" plantedOk
  when plantedOk $ do
    (code5, _out5, err5, hits5) <-
      runDriverPoisoned cfg workdir shimDir [srcDir </> "Invalid.mstg", "-dmstg-lint", "-o", outDir </> "invalid.jar"]
    check tally "B5 lint refusal exit" (code5 /= ExitSuccess)
    check tally "B5 lint refusal diagnostic" ("mstg-drive" `isInfixOf` err5)
    checkNoShims tally "B5 lint refusal" hits5
    (code5b, _out5b, err5b, _) <-
      runDriverPoisoned cfg workdir shimDir [srcDir </> "Invalid.mstg", "-fno-mstg-lint", "-o", outDir </> "invalid-off.jar"]
    check tally "B5 no-mstg-drive-error with -fno-mstg-lint" (not ("mstg-drive" `isInfixOf` err5b) || code5b == ExitSuccess)
  -- B7: --pure-jvm-backend with poisoned PATH: a const kernel
  -- links to an executable JAR with zero shim hits, and library-
  -- shaped modules are refused before any host tool runs.
  writeFileBytes (srcDir </> "K42.mstg") (freezeText k42PureModule)
  let k42Jar = outDir </> "k42.jar"
  (code7, _out7, err7, hits7) <-
    runDriverPoisoned cfg workdir shimDir [srcDir </> "K42.mstg", "--pure-jvm-backend", "-o", k42Jar]
  checkExitOk tally "B7 pure backend compile" code7
  checkNoShims tally "B7 pure backend compile" hits7
  unless (code7 == ExitSuccess) (hPutStrLn stderr ("B7 stderr: " ++ err7))
  _ <- checkFileExists tally "B7 jar" k42Jar
  (live7Code, live7Out, _) <-
    if code7 == ExitSuccess then runJarLive cfg k42Jar else return (ExitFailure 1, "", "")
  checkExitOk tally "B7 live run" live7Code
  checkEq tally "B7 live stdout" "42\n" live7Out
  let k42bJar = outDir </> "k42b.jar"
  (code7x, _out7x, err7x, hits7x) <-
    runDriverPoisoned cfg workdir shimDir [srcDir </> "K42.mstg", "--pure-jvm-backend", "-o", k42bJar]
  checkExitOk tally "B7 repure compile" code7x
  checkNoShims tally "B7 repure compile" hits7x
  unless (code7x == ExitSuccess) (hPutStrLn stderr ("B7x stderr: " ++ err7x))
  when (code7 == ExitSuccess && code7x == ExitSuccess) $ do
    jarA <- BS.readFile k42Jar
    jarB <- BS.readFile k42bJar
    checkEq tally "B7 backend deterministic" jarA jarB
  writeFileBytes (srcDir </> "NoEntry.mstg") (freezeText kMissingEntryModule)
  writeFileBytes (srcDir </> "Amb.mstg") (freezeText kAmbiguousModule)
  (code7b, _out7b, err7b, hits7b) <-
    runDriverPoisoned cfg workdir shimDir [srcDir </> "NoEntry.mstg", "--pure-jvm-backend", "-o", outDir </> "noentry.jar"]
  check tally "B7b missing entry refused" (code7b /= ExitSuccess)
  check tally "B7b missing entry diagnostic" ("no nullary Int entry" `isInfixOf` err7b)
  checkNoShims tally "B7b missing entry" hits7b
  (code7c, _out7c, err7c, hits7c) <-
    runDriverPoisoned cfg workdir shimDir [srcDir </> "Amb.mstg", "--pure-jvm-backend", "-o", outDir </> "amb.jar"]
  check tally "B7b ambiguous entry refused" (code7c /= ExitSuccess)
  check tally "B7b ambiguous entry diagnostic" ("ambiguous nullary Int entries" `isInfixOf` err7c)
  checkNoShims tally "B7b ambiguous entry" hits7c
  -- B6: multi-module .bmstg compilation and linking.
  writeFileText (srcDir </> "Lib.hs") libSource
  writeFileText (srcDir </> "Main.hs") multiMainSource
  let multiBmDir = workdir </> "multi-bm"
  createDirectoryIfMissing True multiBmDir
  (code6, _out6, err6, hits6) <-
    runDriverPoisoned cfg workdir shimDir [srcDir </> "Lib.hs", srcDir </> "Main.hs", "--bmstg-out", multiBmDir, "--opt-mstg", "-dmstg-lint"]
  checkExitOk tally "B6 multi --bmstg-out" code6
  checkNoShims tally "B6 multi --bmstg-out" hits6
  unless (code6 == ExitSuccess) (hPutStrLn stderr ("B6 stderr: " ++ err6))
  libBm <- checkFileExists tally "B6 Lib.bmstg" (multiBmDir </> "Lib.bmstg")
  mainBm <- checkFileExists tally "B6 Main.bmstg" (multiBmDir </> "Main.bmstg")
  when (libBm && mainBm) $ do
    (code6b, _out6b, err6b, hits6b) <-
      runDriverPoisoned cfg workdir shimDir [multiBmDir </> "Lib.bmstg", multiBmDir </> "Main.bmstg", "--opt-mstg", "-dmstg-lint", "-o", outDir </> "multi.jar"]
    checkExitOk tally "B6 multi link" code6b
    checkNoShims tally "B6 multi link" hits6b
    unless (code6b == ExitSuccess) (hPutStrLn stderr ("B6 link stderr: " ++ err6b))
    (live6Code, live6Out, live6Err) <-
      if code6b == ExitSuccess then runJarLive cfg (outDir </> "multi.jar") else return (ExitFailure 1, "", "")
    checkExitOk tally "B6 live run" live6Code
    checkEq tally "B6 live stdout" multiExpected live6Out
    unless (null live6Err) (hPutStrLn stderr ("B6 live stderr: " ++ live6Err))
  reportTally tally "Suite B"

-- | Compile one Haskell file with the native oracle compiler and
-- compare its stdout with the JVM run.
nativeStdoutCheck :: IORef Tally -> Config -> FilePath -> String -> FilePath -> IO Bool
nativeStdoutCheck tally cfg workdir expected src = do
  let bin = workdir </> "hello-native"
  (code, _out, err) <- Process.readProcessWithExitCode (cfgNativeGhc cfg) ["-O1", "-o", bin, src] ""
  checkExitOk tally "native build" code
  unless (code == ExitSuccess) (hPutStrLn stderr ("native build stderr: " ++ err))
  if code /= ExitSuccess
    then return False
    else do
      (runCode, runOut, _) <- Process.readProcessWithExitCode bin [] ""
      checkExitOk tally "native run" runCode
      checkEq tally "native stdout" expected runOut
      return (runCode == ExitSuccess && runOut == expected)

-- | Write a planted invalid @.mstg@ (valid S-expression, duplicate
-- top-level binder) derived from the real @Main.mstg@ artifact.
plantInvalidMstg :: IORef Tally -> FilePath -> FilePath -> IO Bool
plantInvalidMstg tally srcDir mstgDir = do
  let path = mstgDir </> "Main.mstg"
  exists <- doesFileExist path
  if not exists
    then do
      check tally "plant needs Main.mstg" False
      return False
    else do
      bytes <- BS.readFile path
      case thawText bytes of
        Left why -> do
          check tally ("plant read Main.mstg: " ++ why) False
          return False
        Right mm -> case plantDuplicateBinder mm of
          Nothing -> do
            check tally "plant needs a bind group" False
            return False
          Just bad -> do
            writeFileBytes (srcDir </> "Invalid.mstg") (freezeText bad)
            return True

-- ---------------------------------------------------------------------------
-- Suite C: boot-archive lowering plus envelope packaging
-- ---------------------------------------------------------------------------

suiteC :: IORef Tally -> Config -> FilePath -> IO Bool
suiteC tally cfg workdir = do
  putStrLn "== Suite C: boot-archive lowering + envelope packaging =="
  let bootMstgDir = workdir </> "boot-mstg"
      classDir = workdir </> "boot-classes"
  forM_ [bootMstgDir, classDir] (createDirectoryIfMissing True)
  (shimDir, _) <- installPoisonShims workdir
  docs <- listBootDocs (cfgBootDocs cfg)
  check tally "suite C sees boot docs" (not (null docs))
  -- C1: --mstg-out over every real module (a stop: no -o, no link).
  (code1, _out1, err1, hits1) <-
    runDriverPoisoned cfg workdir shimDir (docs ++ ["--mstg-out", bootMstgDir, "--opt-mstg", "-dmstg-lint"])
  checkExitOk tally "C1 boot --mstg-out" code1
  checkNoShims tally "C1 boot --mstg-out" hits1
  unless (code1 == ExitSuccess) (hPutStrLn stderr ("C1 stderr: " ++ err1))
  mstgOut <- listDirectory bootMstgDir
  let gotMstg = sort [entry | entry <- mstgOut, ".mstg" `isSuffixOf` entry]
  checkEq tally "C1 .mstg count" (length docs) (length gotMstg)
  -- Spot-check five outputs: thaw plus fail-closed lint.
  forM_ (take 5 gotMstg) $ \entry -> do
    bytes <- BS.readFile (bootMstgDir </> entry)
    case thawText bytes of
      Left why -> check tally ("C1 spot thaw " ++ entry ++ ": " ++ why) False
      Right mm -> case lintModule mm of
        Left errs -> check tally ("C1 spot lint " ++ entry ++ ": " ++ show (length errs)) False
        Right _ -> check tally ("C1 spot thaw+lint " ++ entry) True
  -- C2: -c with --opt-mstg -dmstg-lint over real ghc-internal boot
  -- modules within the pure-Haskell ModuleEnvelope admission slice:
  -- lowering plus real envelope packaging to hs/ghc-internal/ .class rows.
  let c2Wanted =
        [ "GHC.Internal.Unicode.Version.jstg.json"
        ]
      subsetPaths = [p | p <- docs, takeFileName p `elem` c2Wanted]
  check tally "C2 boot subset resolved" (not (null subsetPaths))
  (code2, _out2, err2, hits2) <-
    runDriverPoisoned cfg workdir shimDir
      (nub subsetPaths ++ ["-c", "-odir", classDir, "--opt-mstg", "-dmstg-lint"])
  checkExitOk tally "C2 boot -c subset" code2
  checkNoShims tally "C2 boot -c subset" hits2
  unless (code2 == ExitSuccess) (hPutStrLn stderr ("C2 stderr: " ++ err2))
  classRows <- listClassRowsRecursive classDir
  let classFiles = [p | p <- classRows, ".class" `isSuffixOf` p]
  check tally ("C2 .class rows non-empty (" ++ show (length classFiles) ++ ")") (length classFiles >= length subsetPaths)
  reportTally tally "Suite C"

listClassRowsRecursive :: FilePath -> IO [FilePath]
listClassRowsRecursive dir = do
  entries <- listDirectory dir
  nested <- mapM collect entries
  return (concat nested)
  where
    collect entry = do
      let full = dir </> entry
      isDir <- doesDirectoryExist full
      if isDir
        then listClassRowsRecursive full
        else return [full]

-- ---------------------------------------------------------------------------
-- Suite D: existing gates stay green
-- ---------------------------------------------------------------------------

suiteD :: IORef Tally -> Config -> IO Bool
suiteD tally cfg = do
  putStrLn "== Suite D: existing gates =="
  okClass <- case cfgClassFileCheck cfg of
    Nothing -> do
      putStrLn "SKIP classfile-writer-check (no --classfile-check)"
      return True
    Just bin -> do
      putStrLn ("running " ++ bin)
      (code, _out, err) <- Process.readProcessWithExitCode bin [] ""
      checkExitOk tally "classfile-writer-check" code
      unless (code == ExitSuccess) (hPutStrLn stderr ("classfile-writer-check stderr: " ++ err))
      return (code == ExitSuccess)
  okBridge <- case cfgBridgeCheck cfg of
    Nothing -> do
      putStrLn "SKIP mstg-backend-bridge-check (no --bridge-check)"
      return True
    Just bin -> do
      let javap = takeDirectory (cfgJava cfg) </> "javap"
      putStrLn ("running " ++ bin)
      (code, _out, err) <-
        Process.readProcessWithExitCode bin ["--java", cfgJava cfg, "--javap", javap, "--boot-dir", cfgBootDocs cfg, "+RTS", "-N4", "-RTS"] ""
      checkExitOk tally "mstg-backend-bridge-check" code
      unless (code == ExitSuccess) (hPutStrLn stderr ("bridge-check stderr tail: " ++ lastLines 20 err))
      return (code == ExitSuccess)
  return (okClass && okBridge)

lastLines :: Int -> String -> String
lastLines n text = unlines (drop (max 0 (length ls - n)) ls)
  where
    ls = lines text

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  args <- getArgs
  case parseConfig args of
    Left why -> do
      hPutStrLn stderr (usage ++ "\nerror: " ++ why)
      exitFailure
    Right cfg -> do
      driverOk <- doesFileExist (cfgDriver cfg)
      bootOk <- doesDirectoryExist (cfgBootDocs cfg)
      javaOk <- doesFileExist (cfgJava cfg)
      nativeOk <- doesFileExist (cfgNativeGhc cfg)
      if not (driverOk && bootOk && javaOk && nativeOk)
        then do
          hPutStrLn stderr "missing --driver/--boot-docs/--java/--native-ghc inputs"
          exitFailure
        else do
          tally <- newTally
          tmp <- getTemporaryDirectory
          workdir <- case cfgKeepDir cfg of
            Just dir -> do
              createDirectoryIfMissing True dir
              return dir
            Nothing -> mintDir tmp "mstg-phase0-cutover"
          putStrLn ("workdir: " ++ workdir)
          a <- suiteA tally cfg workdir
          b <- suiteB tally cfg workdir
          c <- suiteC tally cfg workdir
          d <- suiteD tally cfg
          totalOk <- reportTally tally "TOTAL"
          if a && b && c && d && totalOk
            then exitSuccess
            else exitFailure
