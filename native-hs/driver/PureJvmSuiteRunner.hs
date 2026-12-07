-- SPDX-License-Identifier: Apache-2.0
-- | @ghc-pure-jvm-suite@: standalone CLI over the pure-Haskell JVM
-- boot-linked workload suite.
--
-- @--list@ names the 63 workloads; @--run-all@ runs them end to end
-- (@.hs@ source through in-memory @GHC.StgToMstg@, 0-pass and 6-pass
-- @MstgOpt@, @MstgToJvmClass@, live Java 25); @--workload NAME@
-- selects one (repeatable); @--opt-comparison@ prints the 0-pass
-- versus 6-pass class\/method\/byte table with live parity;
-- @--json-out PATH@ writes deterministic JSON telemetry that clearly
-- distinguishes pure-JVM @bridge\/rt@ runs per 'INV-TEST-002'.
--
-- Remote build mirrors @PureJvmBootLinker@: @-package ghc -package
-- ghc-boot@ plus the @pure-jvm-suite@, @stg-to-mstg@, @mstg-ir@,
-- @mstg-backend-bridge@, @classfile-writer@, @jstg@,
-- @jstg@, @jstg@ and @jstg@ include dirs, with
-- @-main-is Main@ on this file. Never run locally: build and run via
-- @scripts\/remote_ssh.sh@ on @aarch64-darwin-3.lan@.
module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (forM, forM_, when)
import Data.List (sortOn)
import qualified Data.Set as Set
import System.Directory (createDirectory, createDirectoryIfMissing, getTemporaryDirectory)

-- Note [B3 Stackage Driver Perf]
--   Runner argv accumulation appended per workload flag ('++ [name]',
--   O(N^2) on long selections); flags now accumulate on a reversed
--   spine with one final 'reverse'. Workload validation probes a
--   strict name 'Set' (O(log N)) instead of 'notElem' scans, JSON
--   telemetry renders through difference-list ('ShowS') builders, and
--   selection itself rides the corpus 'Map'. All argv, telemetry,
--   and selection outputs are byte-identical. Zero new flags.
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcess)

import PureJvmBootLinker
  ( BootLinkStats (..)
  , JavaRun (..)
  , buildNativeOracle
  , defaultBootLinkSpec
  , linkSlicedJar
  , loadBootModules
  , compileHsToMstg
  , optimizeMstg
  , prepareEntrySlice
  , runJarLive
  )
import PureJvmBootLinker (GhcToolchain (..))
import MstgAst (MstgModule (..))
import PureJvmWorkloadCorpus (Workload (..), lookupWorkload, workloadNames, workloadSources)

-- ---------------------------------------------------------------------------
-- Options
-- ---------------------------------------------------------------------------

-- | Runner options.
data Options = Options
  { optList :: Bool
  , optRunAll :: Bool
  , optWorkloads :: [String]
  , optComparison :: Bool
  , optPureJvmOnly :: Bool
  , optJsonOut :: Maybe FilePath
  , optGhc :: FilePath
  , optJava :: FilePath
  , optLibdir :: Maybe FilePath
  , optBootDocs :: FilePath
  , optWorkdir :: Maybe FilePath
  , optKeepTmp :: Bool
  } deriving (Show)

-- | Defaults: pinned-tool paths come from flags or PATH.
defaultOptions :: Options
defaultOptions = Options False False [] False False Nothing "ghc" "java" Nothing "" Nothing False

-- | Parse runner argv; 'Left' is a usage error. Workload flags
-- accumulate on a reversed spine (O(1) per flag) with one final
-- 'reverse', instead of a left-nested append (see Note [B3 Stackage
-- Driver Perf]).
parseOptions :: [String] -> Either String Options
parseOptions argv = case go defaultOptions [] argv of
  Left err -> Left err
  Right (o, revWorkloads) -> Right o {optWorkloads = reverse revWorkloads}
  where
    go o rev [] = Right (o, rev)
    go o rev ("--list" : rest) = go o {optList = True} rev rest
    go o rev ("--run-all" : rest) = go o {optRunAll = True} rev rest
    go o rev ("--workload" : name : rest) = go o (name : rev) rest
    go o rev ("--opt-comparison" : rest) = go o {optComparison = True} rev rest
    go o rev ("--pure-jvm-only" : rest) = go o {optPureJvmOnly = True} rev rest
    go o rev ("--json-out" : path : rest) = go o {optJsonOut = Just path} rev rest
    go o rev ("--ghc" : path : rest) = go o {optGhc = path} rev rest
    go o rev ("--java" : path : rest) = go o {optJava = path} rev rest
    go o rev ("--ghc-libdir" : dir : rest) = go o {optLibdir = Just dir} rev rest
    go o rev ("--boot-docs" : dir : rest) = go o {optBootDocs = dir} rev rest
    go o rev ("--workdir" : dir : rest) = go o {optWorkdir = Just dir} rev rest
    go o rev ("--keep-tmp" : rest) = go o {optKeepTmp = True} rev rest
    go _ _ (flag : _) = Left ("unknown flag: " ++ flag)

-- | Usage text.
usage :: String
usage = unlines
  [ "usage: ghc-pure-jvm-suite [--list] [--run-all] [--workload NAME]..."
  , "         [--opt-comparison] [--json-out PATH]"
  , "         [--ghc PATH] [--java PATH] [--ghc-libdir DIR] [--boot-docs DIR]"
  , "         [--workdir DIR] [--keep-tmp]"
  ]

-- ---------------------------------------------------------------------------
-- Telemetry
-- ---------------------------------------------------------------------------

-- | Per-pass telemetry for one workload.
data PassTelemetry = PassTelemetry
  { ptOpt :: Int
  , ptClasses :: Int
  , ptMethods :: Int
  , ptClassBytes :: Int
  , ptJarBytes :: Int
  , ptManifestDigest :: String
  , ptMainClass :: String
  , ptStdout :: String
  , ptExitOk :: Bool
  , ptMatchesOracle :: Bool
  , ptMatchesPinned :: Bool
  } deriving (Show)

-- | Whole-workload telemetry.
data WorkloadTelemetry = WorkloadTelemetry
  { wtName :: String
  , wtDesc :: String
  , wtEntry :: String
  , wtPasses :: [PassTelemetry]
  , wtOracle :: String
  , wtBootSource :: String
  , wtBootLinked :: Int
  , wtPass :: Bool
  } deriving (Show)

-- | JSON string literal as a difference list (see Note [B3 Stackage
-- Driver Perf]): O(1) append per character, byte-identical output.
jsonStrShowS :: String -> ShowS
jsonStrShowS s = ('"' :) . foldr (.) id (map esc s) . ('"' :)
  where
    esc '"' = ("\\\"" ++)
    esc '\\' = ("\\\\" ++)
    esc '\n' = ("\\n" ++)
    esc '\r' = ("\\r" ++)
    esc '\t' = ("\\t" ++)
    esc c
      | c < ' ' = ("\\u00" ++) . hex (fromEnum c)
      | otherwise = (c :)
    hex n = (hexDigit (n `div` 16) :) . (hexDigit (n `mod` 16) :)
    digits = "0123456789abcdef"
    -- Total hex-alphabet indexing via 'drop' plus a single 'uncons'
    -- step (INV-QUAL-004): @n@ is @fromEnum c@ for @c < ' '@, so both
    -- residues are valid positions in the 16-character alphabet and the
    -- @[]@ fallback (fail-closed @'0'@) is unreachable.
    hexDigit i = case drop (i `mod` 16) digits of
      (c : _) -> c
      [] -> '0'

-- | Render telemetry deterministically with a single 'ShowS' fold
-- (see Note [B3 Stackage Driver Perf]); output is byte-identical.
renderJson :: [WorkloadTelemetry] -> String
renderJson teles = ("[\n" ++) . renderAll teles . ("\n]\n" ++ ) $ ""
  where
    renderAll [] = id
    renderAll (t : ts) = renderOne t . renderRest ts
    renderRest [] = id
    renderRest (t : ts) = (",\n" ++) . renderOne t . renderRest ts
    renderOne t =
      ("  {" ++)
        . ("\"name\": " ++)
        . jsonStrShowS (wtName t)
        . (", \"desc\": " ++)
        . jsonStrShowS (wtDesc t)
        . (", \"entry\": " ++)
        . jsonStrShowS (wtEntry t)
        . (", \"backend\": \"pure-jvm-bridge-rt\"" ++)
        . (", \"verify\": \"bytecode-verification-enabled\"" ++)
        . (", \"oracleStdout\": " ++)
        . jsonStrShowS (wtOracle t)
        . (", \"bootSource\": " ++)
        . jsonStrShowS (wtBootSource t)
        . (", \"bootLinked\": " ++)
        . (show (wtBootLinked t) ++)
        . (", \"pass\": " ++)
        . ((if wtPass t then "true" else "false") ++)
        . (", \"passes\": [" ++)
        . renderPasses (wtPasses t)
        . ("]}" ++)
    renderPasses [] = id
    renderPasses (p : ps) = renderPass p . renderPassRest ps
    renderPassRest [] = id
    renderPassRest (p : ps) = (", " ++) . renderPass p . renderPassRest ps
    renderPass p =
      ("{" ++)
        . ("\"optPasses\": " ++)
        . (show (ptOpt p) ++)
        . (", \"classes\": " ++)
        . (show (ptClasses p) ++)
        . (", \"methods\": " ++)
        . (show (ptMethods p) ++)
        . (", \"classBytes\": " ++)
        . (show (ptClassBytes p) ++)
        . (", \"jarBytes\": " ++)
        . (show (ptJarBytes p) ++)
        . (", \"manifestDigest\": " ++)
        . jsonStrShowS (ptManifestDigest p)
        . (", \"mainClass\": " ++)
        . jsonStrShowS (ptMainClass p)
        . (", \"stdout\": " ++)
        . jsonStrShowS (ptStdout p)
        . (", \"exitOk\": " ++)
        . ((if ptExitOk p then "true" else "false") ++)
        . (", \"matchesOracle\": " ++)
        . ((if ptMatchesOracle p then "true" else "false") ++)
        . (", \"matchesPinned\": " ++)
        . ((if ptMatchesPinned p then "true" else "false") ++)
        . ("}" ++)

-- ---------------------------------------------------------------------------
-- Work directories
-- ---------------------------------------------------------------------------

-- | Claim a fresh per-run directory: numeric suffixes are tried until
-- @createDirectory@ succeeds.
claimWorkdir :: FilePath -> String -> IO FilePath
claimWorkdir base prefix = go (0 :: Int)
  where
    go n = do
      let dir = base </> (prefix ++ "-" ++ show n)
      taken <- try (createDirectory dir) :: IO (Either SomeException ())
      case taken of
        Right () -> return dir
        Left _ -> go (n + 1)

-- ---------------------------------------------------------------------------
-- One workload end to end
-- ---------------------------------------------------------------------------

-- | Options resolved with absolute tool paths.
data Env = Env
  { envGhc :: FilePath
  , envJava :: FilePath
  , envToolchain :: GhcToolchain
  , envBootDocs :: FilePath
  , envPureJvmOnly :: Bool
  , envRoot :: FilePath
  } deriving (Show)

-- | Filesystem-safe workload directory: @java -cp@ splits on @:@.
sanitizeWorkloadDir :: String -> FilePath
sanitizeWorkloadDir = map (\c -> if c == ':' || c == '/' then '-' else c)

-- | Run one workload at 0-pass and 6-pass; return telemetry.
runWorkload :: Env -> Workload -> IO WorkloadTelemetry
runWorkload env w = do
  let dir = envRoot env </> sanitizeWorkloadDir (wName w)
  createDirectoryIfMissing True dir
  let tc = envToolchain env
  compiled <- compileHsToMstg tc (dir </> "hs") (workloadSources w)
  oracle <- if envPureJvmOnly env
    then pure (Right (wExpect w))
    else buildNativeOracle (envGhc env) (dir </> "oracle") (workloadSources w) (wMainModule w)
  case (compiled, oracle) of
    (Left err, _) -> pure (failedTelemetry ("compile: " ++ err) "")
    (_, Left err) -> pure (failedTelemetry ("oracle: " ++ err) "")
    (Right pairs, Right out) -> do
      let userMods = sortOn mstgName (map snd pairs)
      bootRes <- loadBootFor env w dir
      case bootRes of
        Left err -> pure (failedTelemetry ("boot: " ++ err) out)
        Right (bootMods, bootSource) -> do
          passes <- forM [0, 6] (runPass dir out userMods bootMods w env)
          let ok = all ptExitOk passes && all ptMatchesOracle passes && all ptMatchesPinned passes
          pure (WorkloadTelemetry (wName w) (wDesc w) (wEntry w) passes out bootSource (length bootMods) ok)
  where
    failedTelemetry msg out =
      WorkloadTelemetry (wName w) (wDesc w ++ " [" ++ msg ++ "]") (wEntry w) [] out "none" 0 False

-- | Run one pass (defined at top level so both passes share it).
-- The entry slice is prepared first (merge, normalize, unbox, prune)
-- and 'MstgOpt' runs on that pruned slice, mirroring the link
-- pipeline.
runPass :: FilePath -> String -> [MstgModule] -> [MstgModule] -> Workload -> Env -> Int -> IO PassTelemetry
runPass dir oracleOut userMods bootMods w env opt = do
  let spec = defaultBootLinkSpec (wEntry w)
  case prepareEntrySlice spec userMods of
    Left _ -> pure (failedPass opt)
    Right sliced -> case optimizeMstg opt sliced of
      Left _ -> pure (failedPass opt)
      Right optMod -> case linkSlicedJar spec optMod bootMods of
        Left _ -> pure (failedPass opt)
        Right (jar, stats) -> do
          let jarPath = dir </> ("workload-" ++ show opt ++ ".jar")
          runRes <- runJarLive (envJava env) jarPath jar (blsMainClass stats)
          case runRes of
            Left _ -> pure (failedPass opt)
            Right run ->
              pure (PassTelemetry opt (blsClasses stats) (blsMethods stats)
                (blsClassBytes stats) (blsJarBytes stats) (blsManifestDigest stats)
                (blsMainClass stats) (jrStdout run) (jrExit run == ExitSuccess)
                (jrStdout run == oracleOut) (jrStdout run == wExpect w))
  where
    failedPass o = PassTelemetry o 0 0 0 0 "" "" "" False False False

-- | Load boot modules for boot-linked workloads: real @.bmstg@\/@.mstg@
-- docs when @--boot-docs@ points at them, else the embedded probe
-- fallback (a second compiled module linked as boot content).
loadBootFor :: Env -> Workload -> FilePath -> IO (Either String ([MstgModule], String))
loadBootFor env w dir
  | not (wBootLinked w) = pure (Right ([], "none"))
  | otherwise = do
      res <- loadBootModules (envBootDocs env) 207
      case res of
        Left err -> pure (Left err)
        Right (m : ms) -> pure (Right (m : ms, "archive-subset"))
        Right [] -> do
          helper <- compileHsToMstg (envToolchain env) (dir </> "boothelp") embeddedBootSources
          case helper of
            Left err -> pure (Left err)
            Right pairs -> pure (Right (map snd pairs, "embedded-fallback"))

-- | Embedded boot-probe fallback sources: a tiny library module that
-- rides along as boot content when no archive docs are available.
embeddedBootSources :: [(FilePath, String)]
embeddedBootSources = [("BootProbeLib.hs", unlines
  [ "module BootProbeLib where"
  , ""
  , "{-# NOINLINE probeAdd #-}"
  , "probeAdd :: Int -> Int -> Int"
  , "probeAdd x y = x + y"
  ])]

-- ---------------------------------------------------------------------------
-- Option comparison and main
-- ---------------------------------------------------------------------------

-- | Print one 0-pass versus 6-pass comparison line.
printComparison :: WorkloadTelemetry -> IO ()
printComparison t = case wtPasses t of
  [p0, p6] -> putStrLn (unwords
    [ "opt-comparison", wtName t ++ ":"
    , "classes", show (ptClasses p0) ++ "->" ++ show (ptClasses p6) ++ ","
    , "methods", show (ptMethods p0) ++ "->" ++ show (ptMethods p6) ++ ","
    , "classBytes", show (ptClassBytes p0) ++ "->" ++ show (ptClassBytes p6) ++ ","
    , "jarBytes", show (ptJarBytes p0) ++ "->" ++ show (ptJarBytes p6) ++ ","
    , "parity=" ++ if ptStdout p0 == ptStdout p6 then "PASS" else "FAIL"
    ])
  _ -> putStrLn ("opt-comparison " ++ wtName t ++ ": missing pass data")

-- | Resolve the GHC libdir: explicit flag wins, else @ghc --print-libdir@.
resolveLibdir :: Options -> IO (Either String FilePath)
resolveLibdir opts = case optLibdir opts of
  Just dir -> pure (Right dir)
  Nothing -> do
    res <- try (readProcess (optGhc opts) ["--print-libdir"] "") :: IO (Either SomeException String)
    pure (case res of
      Left ex -> Left ("ghc --print-libdir failed: " ++ show ex)
      Right out -> Right (trim out))
  where
    trim = reverse . dropWhile (== '\n') . reverse

-- | Entry point.
main :: IO ()
main = do
  args <- getArgs
  case parseOptions args of
    Left err -> do
      hPutStrLn stderr ("ghc-pure-jvm-suite: " ++ err)
      hPutStrLn stderr usage
      exitWith (ExitFailure 2)
    Right opts
      | optList opts -> forM_ workloadNames putStrLn
      | null (optWorkloads opts) && not (optRunAll opts) -> do
          hPutStrLn stderr usage
          exitWith (ExitFailure 2)
      | otherwise -> do
          -- Strict name-set probe (see Note [B3 Stackage Driver
          -- Perf]): O(log N) per wanted name instead of a linear
          -- 'notElem' scan over the corpus names.
          let wanted = if optRunAll opts then workloadNames else optWorkloads opts
              nameSet = Set.fromList workloadNames
          case filter (`Set.notMember` nameSet) wanted of
            (bad : _) -> do
              hPutStrLn stderr ("ghc-pure-jvm-suite: unknown workload: " ++ bad)
              exitWith (ExitFailure 2)
            [] -> runSelected opts wanted

-- | Run the selected workloads and report.
runSelected :: Options -> [String] -> IO ()
runSelected opts wanted = do
  libRes <- resolveLibdir opts
  case libRes of
    Left err -> do
      hPutStrLn stderr ("ghc-pure-jvm-suite: " ++ err)
      exitWith (ExitFailure 1)
    Right libdir -> do
      base <- case optWorkdir opts of
        Just dir -> createDirectoryIfMissing True dir >> pure dir
        Nothing -> getTemporaryDirectory
      root <- claimWorkdir base "pure-jvm-suite"
      let env = Env (optGhc opts) (optJava opts) (GhcToolchain libdir "-O1") (optBootDocs opts) (optPureJvmOnly opts) root
          selected = [w | name <- wanted, Just w <- [lookupWorkload name]]
      teles <- forM selected $ \w -> do
        tele <- runWorkload env w
        putStrLn ((if wtPass tele then "PASS " else "FAIL ") ++ wtName tele)
        when (optComparison opts) (printComparison tele)
        pure tele
      case optJsonOut opts of
        Just path -> writeFile path (renderJson teles)
        Nothing -> pure ()
      -- Work directories are always retained for inspection.
      if all wtPass teles
        then putStrLn ("pure-jvm-suite: " ++ show (length teles) ++ " workloads passed")
        else do
          hPutStrLn stderr ("pure-jvm-suite: " ++ show (length (filter (not . wtPass) teles)) ++ " workloads FAILED")
          exitWith (ExitFailure 1)
