-- SPDX-License-Identifier: Apache-2.0
-- | @pure-jvm-suite-check@: comprehensive verification suite for the
-- pure-Haskell JVM boot-linked workload suite (@>= 2200@ counted
-- assertions, @0@ failures, @0@ skips).
--
-- Per workload (63 programs: 20 original plus 35 canonical Tier 1-3
-- benchmark cells plus 12 NoFib programs, with shared selectors
-- counted once) the suite:
--
-- * compiles the @.hs@ sources in memory via @GHC.StgToMstg@ (one
--   pinned-GHC session per workload, @-O1@ STG);
-- * checks the module set, the native GHC 9.14 oracle stdout, and
--   agreement of the oracle with the pinned corpus expectation;
-- * at 0-pass and 6-pass @MstgOpt@: lint-clean optimization,
--   @toJstgDoc@ success, @ClassFile v69@ emission, manifest
--   (@Main-Class@, @Mstg-Content-SHA256@ via 'MstgCasHasher') checks,
--   entry-class magic\/version\/method checks, byte-for-byte
--   re-emission determinism, and live Java 25 execution with exact
--   stdout agreement against both the native oracle and the pinned
--   expectation, plus 0-pass\/6-pass stdout parity;
-- * for @bootLinkedProbe@: links the user module with real
--   boot-archive modules from @--boot-docs@ (or the embedded
--   fallback subset) into one verified archive and runs it live.
--
-- Plus: poisoned-@PATH@ proof ('INV-COMP-006') running
-- @ghc-pure-jvm-suite@ with failing logging stubs for @javac@,
-- @jar@, @python@, @python3@ and @clang@ and proving zero stub hits;
-- and fail-closed negatives (malformed @.hs@, missing file, missing
-- and empty entry symbols, corrupt @.bmstg@, unknown workload).
--
-- Usage:
--
-- @pure-jvm-suite-check --ghc PATH --java PATH --ghc-libdir DIR [--boot-docs DIR] [--runner PATH] [--workdir DIR]@
--
-- Remote build mirrors @PureJvmBootLinker@ with @-main-is Main@ on
-- this file; run via @scripts\/remote_ssh.sh@ on
-- @aarch64-darwin-3.lan@ with @timeout@.
module Main (main) where

import qualified Data.ByteString as BS
import Control.Exception (SomeException, try)
import Control.Monad (forM, forM_, unless, when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, sort, sortOn)
import System.Directory (createDirectory, createDirectoryIfMissing, findExecutable, getTemporaryDirectory)
import System.Environment (getArgs, getEnvironment)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>), takeBaseName)
import System.IO (hPutStrLn, stderr, stdout, hFlush)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode, readProcess)

import JarWriter (ZipEntryRaw (..))
import MstgAst (MstgModule (..))
import MstgBridge (toJstgDoc)
import MstgCodec (thawBinary)
import MstgLint (lintModule)
import PureJvmBootLinker
  ( BootLinkSpec
  , BootLinkStats (..)
  , JavaRun (..)
  , buildNativeOracle
  , checkClassFileV69
  , countClassMethods
  , defaultBootLinkSpec
  , findManifest
  , jarEntries
  , linkSlicedJar
  , linkWorkloadJar
  , linkWorkloadJarOpt
  , loadBootModules
  , manifestHeaders
  , manifestMainClass
  , compileHsToMstg
  , optimizeMstg
  , prepareEntrySlice
  , runJarLive
  )
import PureJvmBootLinker (GhcToolchain (..))
import PureJvmWorkloadCorpus (Workload (..), allWorkloads, workloadSources)

-- ---------------------------------------------------------------------------
-- Counting harness (PASS per assertion, exit 0 iff zero failures)
-- ---------------------------------------------------------------------------

-- | Assertion counters.
data Ctx = Ctx
  { ctxPass :: IORef Int
  , ctxFail :: IORef Int
  }

-- | Fresh counters.
newCtx :: IO Ctx
newCtx = Ctx <$> newIORef 0 <*> newIORef 0

-- | Count one assertion; print only failures (plus a progress dot
-- every 50 passes to keep remote logs alive).
check :: Ctx -> String -> Bool -> IO ()
check ctx _label True = do
  n <- readIORef (ctxPass ctx)
  modifyIORef' (ctxPass ctx) (+ 1)
  when (n `mod` 50 == 0) (putStr "." >> hFlush stdout)
check ctx label False = do
  modifyIORef' (ctxFail ctx) (+ 1)
  putStrLn ("FAIL " ++ label)

-- | Require the running total to reach the contracted floor.
requireFloor :: Ctx -> Int -> IO ()
requireFloor ctx need = do
  p <- readIORef (ctxPass ctx)
  f <- readIORef (ctxFail ctx)
  check ctx ("assertion-floor>=" ++ show need ++ " (got " ++ show (p + f) ++ ")") (p + f >= need)

-- ---------------------------------------------------------------------------
-- Options
-- ---------------------------------------------------------------------------

-- | Check options.
data CheckOpts = CheckOpts
  { coGhc :: FilePath
  , coJava :: FilePath
  , coLibdir :: Maybe FilePath
  , coBootDocs :: FilePath
  , coRunner :: Maybe FilePath
  , coWorkdir :: Maybe FilePath
  } deriving (Show)

-- | Parse check argv; 'Left' is a usage error.
parseCheckOpts :: [String] -> Either String CheckOpts
parseCheckOpts = go (CheckOpts "ghc" "java" Nothing "" Nothing Nothing)
  where
    go o [] = Right o
    go o ("--ghc" : p : rest) = go o {coGhc = p} rest
    go o ("--java" : p : rest) = go o {coJava = p} rest
    go o ("--ghc-libdir" : d : rest) = go o {coLibdir = Just d} rest
    go o ("--boot-docs" : d : rest) = go o {coBootDocs = d} rest
    go o ("--runner" : p : rest) = go o {coRunner = Just p} rest
    go o ("--workdir" : d : rest) = go o {coWorkdir = Just d} rest
    go _ (flag : _) = Left ("unknown flag: " ++ flag)

-- | Resolve the suite runner: an explicit @--runner@ path wins,
-- otherwise @ghc-pure-jvm-suite@ is looked up on @PATH@ (so the gate
-- passes with @.build\/native-cli\/bin@ on @PATH@ and no flag).
-- Truly absent runners stay @Nothing@ and fail closed downstream.
resolveRunner :: CheckOpts -> IO (Maybe FilePath)
resolveRunner opts = case coRunner opts of
  Just path -> pure (Just path)
  Nothing -> findExecutable "ghc-pure-jvm-suite"

-- | Claim a fresh per-run directory.
claimWorkdir :: FilePath -> String -> IO FilePath
claimWorkdir base prefix = go (0 :: Int)
  where
    go n = do
      let dir = base </> (prefix ++ "-" ++ show n)
      taken <- try (createDirectory dir) :: IO (Either SomeException ())
      case taken of
        Right () -> return dir
        Left _ -> go (n + 1)

-- | Resolve the GHC libdir.
resolveLibdir :: CheckOpts -> IO (Either String FilePath)
resolveLibdir opts = case coLibdir opts of
  Just dir -> pure (Right dir)
  Nothing -> do
    res <- try (readProcess (coGhc opts) ["--print-libdir"] "") :: IO (Either SomeException String)
    pure (case res of
      Left ex -> Left ("ghc --print-libdir failed: " ++ show ex)
      Right out -> Right (reverse (dropWhile (== '\n') (reverse out))))

-- ---------------------------------------------------------------------------
-- Per-workload verification
-- ---------------------------------------------------------------------------

-- | Environment shared across workloads.
data Env = Env
  { envCtx :: Ctx
  , envGhc :: FilePath
  , envJava :: FilePath
  , envToolchain :: GhcToolchain
  , envBootDocs :: FilePath
  , envRoot :: FilePath
  }

-- | Expected module names from workload file names.
expectedModules :: Workload -> [String]
expectedModules w = sort [takeBaseName f | (f, _) <- workloadSources w]

-- | Filesystem-safe workload directory: @java -cp@ splits on @:@, so a
-- colon in @wName@ would break live execution. Assertion tags keep the
-- raw @wName@; only the directory is sanitized.
sanitizeWorkloadDir :: String -> FilePath
sanitizeWorkloadDir = map (\c -> if c == ':' || c == '/' then '-' else c)

-- | Verify one workload at 0-pass and 6-pass.
verifyWorkload :: Env -> Workload -> IO ()
verifyWorkload env w = do
  let ctx = envCtx env
      dir = envRoot env </> sanitizeWorkloadDir (wName w)
  createDirectoryIfMissing True dir
  compiled <- compileHsToMstg (envToolchain env) (dir </> "hs") (workloadSources w)
  oracle <- buildNativeOracle (envGhc env) (dir </> "oracle") (workloadSources w) (wMainModule w)
  check ctx (wName w ++ ":ghc-in-memory-ok") (isRight compiled)
  case compiled of
    Left _ -> pure ()
    Right pairs -> do
      let names = sort (map fst pairs)
      check ctx (wName w ++ ":module-set") (names == expectedModules w)
      let userMods = sortOn mstgName (map snd pairs)
      check ctx (wName w ++ ":oracle-ok") (isRight oracle)
      case oracle of
        Left _ -> pure ()
        Right out -> do
          check ctx (wName w ++ ":oracle-pinned") (out == wExpect w)
          bootMods <- bootModulesFor env w dir
          outs <- forM [0, 6] (verifyPass env w dir userMods bootMods out)
          case outs of
            [o0, o6] -> check ctx (wName w ++ ":opt-parity") (o0 == o6)
            _ -> check ctx (wName w ++ ":opt-parity") False

-- | Boot modules for boot-linked workloads (archive subset when
-- available, else the embedded single-module fallback).
bootModulesFor :: Env -> Workload -> FilePath -> IO [MstgModule]
bootModulesFor env w dir
  | not (wBootLinked w) = pure []
  | otherwise = do
      res <- loadBootModules (envBootDocs env) 207
      case res of
        Right (m : ms) -> pure (m : ms)
        _ -> do
          helper <- compileHsToMstg (envToolchain env) (dir </> "boothelp") embeddedSources
          case helper of
            Right pairs -> pure (map snd pairs)
            Left _ -> pure []
  where
    embeddedSources = [("BootProbeLib.hs", unlines
      [ "module BootProbeLib where"
      , ""
      , "{-# NOINLINE probeAdd #-}"
      , "probeAdd :: Int -> Int -> Int"
      , "probeAdd x y = x + y"
      ])]

-- | Verify one optimization pass; returns the live stdout. The entry
-- slice is prepared first (merge, normalize, unbox, prune) and
-- 'MstgOpt' runs on that pruned slice, mirroring the link pipeline.
verifyPass :: Env -> Workload -> FilePath -> [MstgModule] -> [MstgModule] -> String -> Int -> IO String
verifyPass env w dir userMods bootMods oracleOut opt = do
  let ctx = envCtx env
      tag = wName w ++ ":opt" ++ show opt
      spec = defaultBootLinkSpec (wEntry w)
  case prepareEntrySlice spec userMods of
    Left _ -> check ctx (tag ++ ":link-ok") False >> pure ""
    Right sliced -> case optimizeMstg opt sliced of
      Left _ -> check ctx (tag ++ ":opt-ok") False >> pure ""
      Right optMod -> do
        check ctx (tag ++ ":opt-ok") True
        check ctx (tag ++ ":opt-lint") (case lintModule optMod of
          Right () -> True
          Left _ -> False)
        check ctx (tag ++ ":toJstgDoc") (case toJstgDoc optMod of
          Right _ -> True
          Left _ -> False)
        case linkSlicedJar spec optMod bootMods of
          Left _ -> check ctx (tag ++ ":link-ok") False >> pure ""
          Right (jar, stats) -> do
            check ctx (tag ++ ":link-ok") True
            check ctx (tag ++ ":classes>0") (blsClasses stats > 0)
            check ctx (tag ++ ":methods>0") (blsMethods stats > 0)
            check ctx (tag ++ ":jar>0") (blsJarBytes stats > 0)
            checkMainClass ctx tag jar stats
            checkDigest ctx tag jar stats
            checkEntryClass ctx tag jar stats
            checkDeterminism ctx tag spec userMods bootMods jar opt
            runAndCheck env tag dir jar stats oracleOut w

-- | Manifest @Main-Class@ equals the linked main class.
checkMainClass :: Ctx -> String -> BS.ByteString -> BootLinkStats -> IO ()
checkMainClass ctx tag jar stats = case manifestMainClass jar of
  Right cls -> check ctx (tag ++ ":main-class") (cls == blsMainClass stats)
  Left _ -> check ctx (tag ++ ":main-class") False

-- | Manifest @Mstg-Content-SHA256@ equals the recomputed digest.
checkDigest :: Ctx -> String -> BS.ByteString -> BootLinkStats -> IO ()
checkDigest ctx tag jar stats = case findManifest jar of
  Right (Just payload) -> case digestOf payload of
    Just hex -> check ctx (tag ++ ":manifest-digest") (hex == blsManifestDigest stats)
    Nothing -> check ctx (tag ++ ":manifest-digest") False
  _ -> check ctx (tag ++ ":manifest-digest") False
  where
    digestOf payload = lookup "Mstg-Content-SHA256" (manifestHeaders payload)

-- | Entry class parses as @ClassFile v69@ with at least one method.
checkEntryClass :: Ctx -> String -> BS.ByteString -> BootLinkStats -> IO ()
checkEntryClass ctx tag jar stats = case entryBytes jar stats of
  Left _ -> do
    check ctx (tag ++ ":entry-found") False
    check ctx (tag ++ ":entry-v69") False
    check ctx (tag ++ ":entry-methods") False
  Right bytes -> do
    check ctx (tag ++ ":entry-found") True
    case checkClassFileV69 bytes of
      Right (_, 69) -> check ctx (tag ++ ":entry-v69") True
      _ -> check ctx (tag ++ ":entry-v69") False
    case countClassMethods bytes of
      Right n -> check ctx (tag ++ ":entry-methods") (n > 0)
      Left _ -> check ctx (tag ++ ":entry-methods") False

-- | Entry class bytes from the jar.
entryBytes :: BS.ByteString -> BootLinkStats -> Either String BS.ByteString
entryBytes jar stats = do
  entries <- jarEntries jar
  let want = map (\c -> if c == '.' then '/' else c) (blsMainClass stats) ++ ".class"
  case [p | e <- entries, let p = zerPayload e, zerPath e == want] of
    [bytes] -> Right bytes
    _ -> Left "check: entry class missing from jar"

-- | Re-linking the same inputs through the full prepare, optimize
-- and emit pipeline re-emits byte-identical jar bytes.
checkDeterminism :: Ctx -> String -> BootLinkSpec -> [MstgModule] -> [MstgModule] -> BS.ByteString -> Int -> IO ()
checkDeterminism ctx tag spec userMods bootMods jar opt =
  case linkWorkloadJarOpt opt spec userMods bootMods of
    Right (jar2, _) -> check ctx (tag ++ ":deterministic") (jar == jar2)
    Left _ -> check ctx (tag ++ ":deterministic") False

-- | Run the jar live and compare stdout with the oracle and the pin.
runAndCheck :: Env -> String -> FilePath -> BS.ByteString -> BootLinkStats -> String -> Workload -> IO String
runAndCheck env tag dir jar stats oracleOut w = do
  let ctx = envCtx env
  res <- runJarLive (envJava env) (dir </> ("check-" ++ tagName tag ++ ".jar")) jar (blsMainClass stats)
  case res of
    Left _ -> do
      check ctx (tag ++ ":run-ok") False
      check ctx (tag ++ ":exit-0") False
      check ctx (tag ++ ":stdout-oracle") False
      check ctx (tag ++ ":stdout-pinned") False
      pure ""
    Right run -> do
      check ctx (tag ++ ":run-ok") True
      check ctx (tag ++ ":exit-0") (jrExit run == ExitSuccess)
      check ctx (tag ++ ":stdout-oracle") (jrStdout run == oracleOut)
      check ctx (tag ++ ":stdout-pinned") (jrStdout run == wExpect w)
      pure (jrStdout run)
  where
    tagName = map (\c -> if c == ':' then '-' else c)

-- | 'True' for 'Right'.
isRight :: Either a b -> Bool
isRight (Right _) = True
isRight _ = False

-- ---------------------------------------------------------------------------
-- Boot-linked probe extras
-- ---------------------------------------------------------------------------

-- | Extra assertions for @bootLinkedProbe@: boot content rides along
-- (real archive subset when @--boot-docs@ decodes, else the embedded
-- single-module fallback) in one verified archive.
verifyBootProbeExtras :: Env -> IO ()
verifyBootProbeExtras env = do
  let ctx = envCtx env
      dir = envRoot env </> "bootLinkedProbe"
  case filter ((== "bootLinkedProbe") . wName) allWorkloads of
    [w] -> do
      bootMods <- bootModulesFor env w dir
      check ctx "bootLinkedProbe:boot-content>0" (not (null bootMods))
      res <- loadBootModules (envBootDocs env) 207
      let src = case res of
            Right (_ : _) -> "archive-subset"
            _ -> "embedded-fallback"
      check ctx ("bootLinkedProbe:boot-source-" ++ src) True
    _ -> check ctx "bootLinkedProbe:present-in-corpus" False

-- ---------------------------------------------------------------------------
-- Poisoned-PATH proof (INV-COMP-006)
-- ---------------------------------------------------------------------------

-- | Failing logging stub source: appends one HIT line, exits 99.
stubScript :: String -> String
stubScript logPath = unlines
  [ "#!/bin/sh"
  , "echo \"HIT $(basename $0) $@\" >> \"" ++ logPath ++ "\""
  , "exit 99"
  ]

-- | Run @ghc-pure-jvm-suite@ with failing logging stubs for @javac@,
-- @jar@, @python@, @python3@ and @clang@ first on @PATH@ and prove
-- zero stub hits: the pure-Haskell toolchain never shells out to
-- them (absolute @--ghc@\/@--java@\/@--ghc-libdir@ paths are used, so
-- @PATH@ is never consulted for tools).
verifyPoisonedPath :: Env -> CheckOpts -> IO ()
verifyPoisonedPath env opts = do
  let ctx = envCtx env
  case coRunner opts of
    Nothing -> check ctx "poisoned-path:runner-present" False
    Just runner -> do
      let stubDir = envRoot env </> "stubs"
          logPath = envRoot env </> "stub-hits.log"
          workSub = envRoot env </> "poisoned"
      createDirectoryIfMissing True stubDir
      createDirectoryIfMissing True workSub
      forM_ ["javac", "jar", "python", "python3", "clang"] $ \tool ->
        writeFile (stubDir </> tool) (stubScript logPath)
      -- Stubs must be executable to intercept PATH lookups.
      (_, _, _) <- readCreateProcessWithExitCode (proc "chmod" ["+x", stubDir </> "javac", stubDir </> "jar", stubDir </> "python", stubDir </> "python3", stubDir </> "clang"]) ""
      writeFile logPath ""
      curEnv <- getEnvironment
      let cp = (proc runner
            [ "--pure-jvm-only", "--workload", "fib", "--workload", "tak"
            , "--ghc", envGhc env, "--java", envJava env
            , "--ghc-libdir", gtLibdirOf (envToolchain env)
            , "--workdir", workSub
            ]) { env = Just (("PATH", stubDir ++ ":/usr/bin:/bin") : filter ((/= "PATH") . fst) curEnv) }
      (code, _out, _err) <- readCreateProcessWithExitCode cp ""
      check ctx "poisoned-path:runner-exit-0" (code == ExitSuccess)
      hits <- readFile logPath
      let hitLines = filter (isInfixOf "HIT") (lines hits)
      forM_ ["javac", "jar", "python", "python3", "clang"] $ \tool ->
        check ctx ("poisoned-path:no-" ++ tool ++ "-hits") (not (any (isInfixOf tool) hitLines))

-- | Project the libdir out of the toolchain.
gtLibdirOf :: GhcToolchain -> FilePath
gtLibdirOf = gtLibdir

-- ---------------------------------------------------------------------------
-- Fail-closed negatives
-- ---------------------------------------------------------------------------

-- | Malformed @.hs@, missing files, missing\/empty entries, corrupt
-- @.bmstg@ and unknown workloads all fail closed.
verifyNegatives :: Env -> CheckOpts -> IO ()
verifyNegatives env opts = do
  let ctx = envCtx env
      dir = envRoot env </> "negatives"
  createDirectoryIfMissing True dir
  -- Malformed Haskell fails closed in memory.
  bad <- compileHsToMstg (envToolchain env) (dir </> "bad") [("Main.hs", "module Main where\nthis is not haskell = = =\n")]
  check ctx "negative:malformed-hs" (not (isRight bad))
  -- A main module that was never written fails the native oracle.
  noMain <- buildNativeOracle (envGhc env) (dir </> "nomain") [("Main.hs", "module Main where\nmain :: IO ()\nmain = print (1 :: Int)\n")] "Nope"
  check ctx "negative:missing-main" (not (isRight noMain))
  -- Missing entry symbol fails the link.
  fibMods <- compileHsToMstg (envToolchain env) (dir </> "fib") (workloadSourcesOf "fib")
  case fibMods of
    Left _ -> check ctx "negative:missing-entry-setup" False
    Right pairs -> do
      let mods = map snd pairs
      check ctx "negative:missing-entry-setup" True
      check ctx "negative:missing-entry" (not (isRight (linkWorkloadJar (defaultBootLinkSpec "Nope.nope") mods [])))
      check ctx "negative:empty-entry" (not (isRight (linkWorkloadJar (defaultBootLinkSpec "") mods [])))
      check ctx "negative:empty-modules" (not (isRight (linkWorkloadJar (defaultBootLinkSpec "Main.main") [] [])))
  -- Corrupt binary MSTG fails closed.
  check ctx "negative:corrupt-bmstg" (not (isRight (thawBinary (BS.pack [0, 1, 2, 3, 255, 254]))))
  -- Unknown workload names fail with usage exit 2.
  case coRunner opts of
    Nothing -> check ctx "negative:runner-present" False
    Just runner -> do
      (code, _, _) <- readCreateProcessWithExitCode (proc runner ["--workload", "no-such-workload"]) ""
      check ctx "negative:unknown-workload" (code == ExitFailure 2)

-- | Sources of a corpus workload by name (empty for unknown names).
workloadSourcesOf :: String -> [(FilePath, String)]
workloadSourcesOf name = case filter ((== name) . wName) allWorkloads of
  [w] -> workloadSources w
  _ -> []

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

-- | Entry point.
main :: IO ()
main = do
  args <- getArgs
  case parseCheckOpts args of
    Left err -> do
      hPutStrLn stderr ("pure-jvm-suite-check: " ++ err)
      exitWith (ExitFailure 2)
    Right opts -> do
      ctx <- newCtx
      libRes <- resolveLibdir opts
      case libRes of
        Left err -> do
          hPutStrLn stderr ("pure-jvm-suite-check: " ++ err)
          exitWith (ExitFailure 1)
        Right libdir -> do
          base <- case coWorkdir opts of
            Just dir -> createDirectoryIfMissing True dir >> pure dir
            Nothing -> getTemporaryDirectory
          root <- claimWorkdir base "pure-jvm-suite-check"
          runner <- resolveRunner opts
          let env = Env ctx (coGhc opts) (coJava opts) (GhcToolchain libdir "-O1") (coBootDocs opts) root
              opts' = opts { coRunner = runner }
          forM_ allWorkloads (verifyWorkload env)
          verifyBootProbeExtras env
          verifyPoisonedPath env opts'
          verifyNegatives env opts'
          requireFloor ctx 2200
          putStrLn ""
          p <- readIORef (ctxPass ctx)
          f <- readIORef (ctxFail ctx)
          putStrLn ("pure-jvm-suite-check: PASS " ++ show p ++ " FAIL " ++ show f)
          unless (f == 0) (exitWith (ExitFailure 1))
