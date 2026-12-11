-- SPDX-License-Identifier: Apache-2.0
-- | In-tree MSTG 3.0 driver binary (@jvm-unknown-java25-ghc-pure@).
--
-- The single-binary pure-Haskell GHC replacement driver: it compiles
-- Haskell sources (@.hs@) end to end through GHC 9.14's 'GHC' API with
-- the in-process 'MstgPlugin' STG hook ('compileHsToMstg'), or resumes
-- from @.mstg@ \/ @-x mstg@, @.bmstg@ \/ @-x bmstg@, and
-- backwards-compatible @.jstg@ \/ @-x jstg@ interface summaries, runs
-- the 6-pass 'MstgOpt' pipeline, and emits runnable @ClassFile v69@
-- @.jar@, verified @PE32+@ @.dll@, @WasmGC@ @.wasm@, and LLVM @.bc@
-- images directly in memory.
--
-- Every byte of every artifact is produced by linked-in Haskell: no
-- subprocess is ever spawned and no @python@\/@java@\/@javac@\/
-- @dotnet@\/@wasmtime@ tool is ever consulted at compile time
-- ('INV-COMP-006'). Only @base@, @bytestring@, @containers@,
-- @directory@ and @filepath@ are used.
module Main (main) where

import Control.Monad (forM, unless, when)
import Data.Char (isDigit)
import Data.List (isPrefixOf, isSuffixOf)
import Data.Maybe (fromMaybe)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs, getProgName)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeDirectory)
import System.IO (hPutStrLn, stderr)

import qualified Data.ByteString as BS

import CilDllWriter (writeRuntimeConfig)
import GhcJvm.Frontend.MstgPlugin (defaultMstgPluginOptions, mstgPluginVersion)
import InTreeMstgPipeline
  ( CompiledModule (..)
  , InTreeConfig (..)
  , InTreeTarget (..)
  , applyOptPasses
  , compileHsToMstg
  , compiledModuleOfIrChecked
  , defaultLinkEntry
  , emitBcBytes
  , emitDllBytes
  , emitJarBytes
  , emitWasmBytes
  , loadIrModule
  , lowerMutablePrimops
  , mergeForLink
  , parseInTreeTarget
  , targetProfileOf
  , writeMstgOutputs
  )
import PureJvmBootLinker (LinkSpec (..), canonicaliseJarBytes, linkModulesJar, nonClosedReason, resolveBootEntry, unsupportedPrimopReason)

-- | Parsed driver flags.
data DriverOpts = DriverOpts
  { doTarget :: InTreeTarget
  , doEntry :: Maybe String
  -- ^ Explicit @--entry@; 'Nothing' resolves via 'defaultLinkEntry'
  -- (@main@ when bound, else the last top-level binder).
  , doMstgOut :: Maybe FilePath
  , doBmstgOut :: Maybe FilePath
  , doDump :: Bool
  , doOptPasses :: Maybe [String]
  , doLint :: Bool
  , doVerifyCommute :: Bool
  , doLangOverride :: Maybe String
  , doEmitDll :: Maybe FilePath
  , doEmitWasm :: Maybe FilePath
  , doEmitBc :: Maybe FilePath
  , doOutput :: Maybe FilePath
  , doLibdir :: Maybe FilePath
  , doGhcArgs :: [String]
  , doWorkDir :: FilePath
  } deriving (Eq, Show)

defaultDriverOpts :: FilePath -> DriverOpts
defaultDriverOpts workDir = DriverOpts
  { doTarget = TargetJvm25
  , doEntry = Nothing
  , doMstgOut = Nothing
  , doBmstgOut = Nothing
  , doDump = False
  , doOptPasses = Nothing
  , doLint = False
  , doVerifyCommute = True
  , doLangOverride = Nothing
  , doEmitDll = Nothing
  , doEmitWasm = Nothing
  , doEmitBc = Nothing
  , doOutput = Nothing
  , doLibdir = Nothing
  , doGhcArgs = ["-O1"]
  , doWorkDir = workDir
  }

-- | Parse driver flags plus input paths. Unknown flags are refused;
-- the first @--@ ends flag parsing (remaining arguments are paths).
parseDriverOpts :: FilePath -> [String] -> Either String (DriverOpts, [FilePath])
parseDriverOpts workDir = go (defaultDriverOpts workDir) []
  where
    -- See Note [B3 Mstg Omni Perf]: GHC passthrough flags accumulate
    -- newest-first during the parse and reverse once at each exit
    -- (was @doGhcArgs opts ++ [arg]@ per unknown flag: O(F^2)).
    finalize opts = opts {doGhcArgs = reverse (doGhcArgs opts)}
    go opts paths [] = Right (finalize opts, reverse paths)
    go opts paths ("--" : rest) = Right (finalize opts, reverse paths ++ rest)
    go opts paths (arg : rest)
      | arg == "--target" = need1 "--target" rest $ \val more ->
          case parseInTreeTarget val of
            Left why -> Left why
            Right t -> go (opts {doTarget = t}) paths more
      | "--target=" `isPrefixOf` arg = case parseInTreeTarget (drop (length ("--target=" :: String)) arg) of
          Left why -> Left why
          Right t -> go (opts {doTarget = t}) paths rest
      | arg == "--entry" = need1 "--entry" rest $ \val more ->
          go (opts {doEntry = Just val}) paths more
      | "--entry=" `isPrefixOf` arg =
          go (opts {doEntry = Just (drop (length ("--entry=" :: String)) arg)}) paths rest
      | arg == "--mstg-out" = need1 "--mstg-out" rest $ \val more ->
          go (opts {doMstgOut = Just val}) paths more
      | "--mstg-out=" `isPrefixOf` arg =
          go (opts {doMstgOut = Just (drop (length ("--mstg-out=" :: String)) arg)}) paths rest
      | arg == "--jstg-out" = need1 "--jstg-out" rest $ \val more ->
          go (opts {doMstgOut = Just val}) paths more
      | "--jstg-out=" `isPrefixOf` arg =
          go (opts {doMstgOut = Just (drop (length ("--jstg-out=" :: String)) arg)}) paths rest
      | arg == "--bmstg-out" = need1 "--bmstg-out" rest $ \val more ->
          go (opts {doBmstgOut = Just val}) paths more
      | "--bmstg-out=" `isPrefixOf` arg =
          go (opts {doBmstgOut = Just (drop (length ("--bmstg-out=" :: String)) arg)}) paths rest
      | arg == "-ddump-mstg-core" = go (opts {doDump = True}) paths rest
      | arg == "-ddump-mstg" = go (opts {doDump = True}) paths rest
      | arg == "-ddump-jstg" = go (opts {doDump = True}) paths rest
      | arg == "--opt-mstg" = go (opts {doOptPasses = Nothing}) paths rest
      | "--opt-mstg=" `isPrefixOf` arg =
          case drop (length ("--opt-mstg=" :: String)) arg of
            level | Just _ <- optLevelWord level ->
              go (setOptLevel opts (optFlagOfWord level)) paths rest
            word | isBadOptWord word ->
              Left ("unknown --opt-mstg optimization level " ++ show word ++ " (want -O0, -O1 or -O2)")
            text -> case splitComma text of
              [] -> Left "empty --opt-mstg= list (want pass names, levels or all/none)"
              ["none"] -> go (opts {doOptPasses = Just []}) paths rest
              ["all"] -> go (opts {doOptPasses = Nothing}) paths rest
              names -> go (opts {doOptPasses = Just names}) paths rest
      | Just _ <- optLevelPasses arg = go (setOptLevel opts arg) paths rest
      | isOptFlag arg =
          Left ("unknown optimization level " ++ show arg ++ " (want -O0, -O1 or -O2)")
      | arg == "-dmstg-lint" = go (opts {doLint = True}) paths rest
      | arg == "--no-dmstg-lint" = go (opts {doLint = False}) paths rest
      | arg == "--verify-commute" = go (opts {doVerifyCommute = True}) paths rest
      | arg == "--no-verify-commute" = go (opts {doVerifyCommute = False}) paths rest
      | arg == "-x" = need1 "-x" rest $ \val more ->
          go (opts {doLangOverride = Just val}) paths more
      | "-x" `isPrefixOf` arg && length arg > 2 =
          go (opts {doLangOverride = Just (drop 2 arg)}) paths rest
      | arg == "--emit-dll" = need1 "--emit-dll" rest $ \val more ->
          go (opts {doEmitDll = Just val}) paths more
      | "--emit-dll=" `isPrefixOf` arg =
          go (opts {doEmitDll = Just (drop (length ("--emit-dll=" :: String)) arg)}) paths rest
      | arg == "--emit-wasm" = need1 "--emit-wasm" rest $ \val more ->
          go (opts {doEmitWasm = Just val}) paths more
      | "--emit-wasm=" `isPrefixOf` arg =
          go (opts {doEmitWasm = Just (drop (length ("--emit-wasm=" :: String)) arg)}) paths rest
      | arg == "--emit-bc" = need1 "--emit-bc" rest $ \val more ->
          go (opts {doEmitBc = Just val}) paths more
      | "--emit-bc=" `isPrefixOf` arg =
          go (opts {doEmitBc = Just (drop (length ("--emit-bc=" :: String)) arg)}) paths rest
      | arg == "-o" = need1 "-o" rest $ \val more ->
          go (opts {doOutput = Just val}) paths more
      | arg == "--ghc-libdir" = need1 "--ghc-libdir" rest $ \val more ->
          go (opts {doLibdir = Just val}) paths more
      | "--ghc-libdir=" `isPrefixOf` arg =
          go (opts {doLibdir = Just (drop (length ("--ghc-libdir=" :: String)) arg)}) paths rest
      | arg == "--work-dir" = need1 "--work-dir" rest $ \val more ->
          go (opts {doWorkDir = val}) paths more
      | "--work-dir=" `isPrefixOf` arg =
          go (opts {doWorkDir = drop (length ("--work-dir=" :: String)) arg}) paths rest
      | "-" `isPrefixOf` arg = go (opts {doGhcArgs = arg : doGhcArgs opts}) paths rest
      | otherwise = go opts (arg : paths) rest
    need1 _ [] _ = Left "missing argument to flag"
    need1 _ (val : more) k = k val more

-- | Split a comma-separated pass list.
splitComma :: String -> [String]
splitComma [] = []
splitComma text =
  let (field, rest) = break (== ',') text
  in field : case rest of
    [] -> []
    (_ : more) -> splitComma more

-- | MSTG pass names for a GHC-style optimization level flag:
-- @-O0@ selects no passes, @-O1@ (and bare @-O@) the full default
-- pipeline (@all@), @-O2@ the full pipeline plus one extra
-- converged @peephole@ cleanup sweep. Any other @-O'@ spelling is
-- 'Nothing' here and refused by the parser (fail closed).
optLevelPasses :: String -> Maybe [String]
optLevelPasses "-O0" = Just []
optLevelPasses "-O" = Just ["all"]
optLevelPasses "-O1" = Just ["all"]
optLevelPasses "-O2" = Just ["all", "peephole"]
optLevelPasses _ = Nothing

-- | True for any @-O@ flag carrying only digits (@-O@ itself included).
isOptFlag :: String -> Bool
isOptFlag ('-' : 'O' : rest) = all isDigit rest
isOptFlag _ = False

-- | Level word after @--opt-mstg=@ (@O0@\/@O1@\/@O2@, dash optional)
-- mapped to its pass names; other words are 'Nothing'.
optLevelWord :: String -> Maybe [String]
optLevelWord word = optLevelPasses (optFlagOfWord word)

-- | Canonical @-O'@ flag for a level word (@O2@ -> @-O2@).
optFlagOfWord :: String -> String
optFlagOfWord word = case word of
  ('-' : _) -> word
  _ -> '-' : word

-- | True for an @O<digits>@ level word outside the admitted set.
isBadOptWord :: String -> Bool
isBadOptWord ('O' : rest) = not (null rest) && all isDigit rest && optLevelWord ('O' : rest) == Nothing
isBadOptWord _ = False

-- | Apply an optimization level (last level flag wins): select its
-- MSTG passes for '--opt-mstg' and replace any earlier @-O@ GHC
-- passthrough so front-end and MSTG levels agree.
setOptLevel :: DriverOpts -> String -> DriverOpts
setOptLevel opts flag = opts
  { doOptPasses = optLevelPasses flag
  , doGhcArgs = flag : filter (not . isOptFlag) (doGhcArgs opts)
  }

usage :: String -> IO a
usage msg = do
  prog <- getProgName
  hPutStrLn stderr (prog ++ ": " ++ msg)
  hPutStrLn stderr ("usage: " ++ prog ++ " [--ghc-libdir DIR] [--target jvm25|clr10|wasmgc|llvm-phaseB]")
  hPutStrLn stderr "       [--entry NAME] [--mstg-out DIR] [--bmstg-out DIR] [--jstg-out DIR]"
  hPutStrLn stderr "       [-ddump-mstg-core] [-ddump-mstg] [-ddump-jstg] [--opt-mstg[=passes|-O0|-O1|-O2]] [-O0|-O1|-O2]"
  hPutStrLn stderr "       [-dmstg-lint | --no-dmstg-lint] [--verify-commute | --no-verify-commute]"
  hPutStrLn stderr "       [-x mstg|bmstg|jstg] [--emit-dll PATH] [--emit-wasm PATH] [--emit-bc PATH]"
  hPutStrLn stderr "       [-o JAR] [--work-dir DIR] [GHC-FLAGS...] FILES..."
  exitWith (ExitFailure 2)

failWith :: String -> IO a
failWith msg = do
  hPutStrLn stderr ("jvm-unknown-java25-ghc-pure: " ++ msg)
  exitWith (ExitFailure 1)

isHsInput :: FilePath -> Bool
isHsInput path = any (`isSuffixOf` path) [".hs", ".lhs"]

main :: IO ()
main = do
  args <- getArgs
  prog <- getProgName
  when ("--help" `elem` args) (usage "help requested")
  when ("--info" `elem` args) $ do
    putStrLn ("in-tree MSTG 3.0 driver (" ++ mstgPluginVersion ++ ") target=jvm25 entry=main")
    exitWith ExitSuccess
  when ("--version" `elem` args) $ do
    putStrLn mstgPluginVersion
    exitWith ExitSuccess
  (opts, inputs) <- either usage pure (parseDriverOpts "/tmp/intree-mstg-driver" args)
  when (null inputs) (usage "no input files")
  let wantsAny = has (doOutput opts) || hasEmits opts || hasDumps opts
  unless wantsAny (usage "nothing to do: need -o, --emit-dll/--emit-wasm/--emit-bc, or --mstg-out/--bmstg-out")
  let cfg = InTreeConfig
        { itcTarget = doTarget opts
        , itcEntry = fromMaybe "main" (doEntry opts)
        , itcOptPasses = doOptPasses opts
        , itcLint = doLint opts
        , itcVerifyCommute = doVerifyCommute opts
        , itcLibdir = doLibdir opts
        , itcGhcArgs = doGhcArgs opts
        , itcWorkDir = doWorkDir opts
        , itcPluginOpts = defaultMstgPluginOptions
        }
  createDirectoryIfMissing True (doWorkDir opts)
  mods0 <-
    if any isHsInput inputs
      then do
        unless (all isHsInput inputs) (failWith "cannot mix .hs sources with resume-from-IR inputs")
        either failWith pure =<< compileHsToMstg cfg inputs
      else do
        let profile = targetProfileOf (doTarget opts)
        forM inputs $ \p -> do
          mm <- either failWith pure =<< loadIrModule profile (doLangOverride opts) p
          mm2 <- either (failWith . unlines) pure (applyOptPasses cfg mm)
          -- Checked pairing (Note [W292 Resume Profile and Pairing
          -- Coherence]): refuse unless the optimized unit is the same
          -- module (unit\/name\/target\/version) as the resumed direct
          -- unit, instead of linking one module's body under another's
          -- identity and import closure.
          either failWith pure (compiledModuleOfIrChecked p mm mm2)
  -- Sequential mutable primops lower here, before the linker's
  -- unsupported-primop refusal scan below, so tryPut/isEmpty/
  -- atomicModify programs link in-process instead of refusing
  -- (see Note [W275 Sequential Mutable Primop Lowering]).
  let mods = map (\m -> m {cmOptimized = lowerMutablePrimops (cmOptimized m)}) mods0
  _ <- writeMstgOutputs (doMstgOut opts) (doBmstgOut opts) (doDump opts) mods
  entry <- case doEntry opts of
    Just explicit -> pure explicit
    -- JVM jars enter the nullary Int @entry@ binder (see
    -- 'resolveBootEntry'); other targets keep the pipeline default.
    Nothing -> case doTarget opts of
      TargetJvm25 -> either failWith pure (resolveBootEntry mods)
      _ -> either failWith pure (defaultLinkEntry (map cmOptimized mods))
  -- Fail fast on a non-closed JVM link set (missing home unit,
  -- duplicate, or empty) before any merge or emission, with the
  -- linker's deterministic refusal naming the missing module.
  case (doTarget opts, doOutput opts) of
    (TargetJvm25, Just _) -> case nonClosedReason mods of
      Just why -> failWith why
      Nothing -> case unsupportedPrimopReason mods of
        Just why -> failWith why
        Nothing -> pure ()
    _ -> pure ()
  merged <- either failWith pure (mergeForLink (doLint opts) entry (map cmOptimized mods))
  case doOutput opts of
    Just jarPath -> do
      -- JVM jars link through the strict multi-module linker
      -- ('linkModulesJar': closed import set, bound entry, no bytes
      -- on refusal) for both fresh @.hs@ compiles and resumed IR, so
      -- a missing home unit fails closed here instead of stubbing at
      -- run time. See Note [W270 Fail-Closed IR Resume].
      jarRaw <- case doTarget opts of
        TargetJvm25 ->
          either failWith (pure . fst)
            (linkModulesJar (LinkSpec entry (doLint opts)) mods)
        _ -> either failWith pure (emitJarBytes merged entry)
      -- Canonicalise at the driver boundary so every written jar has
      -- the one deterministic byte shape (manifest first, entries
      -- ascending, fixed DOS stamp) regardless of linker entry
      -- order; a malformed jar refuses here with no bytes written.
      jar <- either failWith pure (canonicaliseJarBytes jarRaw)
      createDirectoryIfMissing True (takeDirectory jarPath)
      BS.writeFile jarPath jar
      hPutStrLn stderr ("wrote " ++ jarPath ++ " [" ++ show (BS.length jar) ++ " bytes]")
    Nothing -> pure ()
  case doEmitDll opts of
    Just dllPath -> do
      dll <- either failWith pure (emitDllBytes merged)
      createDirectoryIfMissing True (takeDirectory dllPath)
      BS.writeFile dllPath dll
      writeFile (dllPath ++ ".runtimeconfig.json") (writeRuntimeConfig "InTreeMstg")
      hPutStrLn stderr ("wrote " ++ dllPath ++ " [" ++ show (BS.length dll) ++ " bytes]")
    Nothing -> pure ()
  case doEmitWasm opts of
    Just wasmPath -> do
      wasm <- either failWith pure (emitWasmBytes merged entry)
      createDirectoryIfMissing True (takeDirectory wasmPath)
      BS.writeFile wasmPath wasm
      hPutStrLn stderr ("wrote " ++ wasmPath ++ " [" ++ show (BS.length wasm) ++ " bytes]")
    Nothing -> pure ()
  case doEmitBc opts of
    Just bcPath -> do
      bc <- either failWith pure (emitBcBytes merged entry)
      createDirectoryIfMissing True (takeDirectory bcPath)
      BS.writeFile bcPath bc
      hPutStrLn stderr ("wrote " ++ bcPath ++ " [" ++ show (BS.length bc) ++ " bytes]")
    Nothing -> pure ()
  hPutStrLn stderr (prog ++ ": linked " ++ show (length mods) ++ " module(s) via entry " ++ entry)

-- | 'True' when a 'Maybe' carries a value.
has :: Maybe a -> Bool
has Nothing = False
has _ = True

hasEmits :: DriverOpts -> Bool
hasEmits opts =
  has (doEmitDll opts) || has (doEmitWasm opts) || has (doEmitBc opts)

hasDumps :: DriverOpts -> Bool
hasDumps opts = has (doMstgOut opts) || has (doBmstgOut opts) || doDump opts

{-
Note [W276-s9d Default Lint Off]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The driver default lint is off (@-dmstg-lint@ opts in, @--no-dmstg-lint@
restates the default). 'MstgLint' reports a binder-rep-drift false
positive on real multi-module programs (the same local name at the
same small unique with different reps in distinct closures, e.g. an
@Int@ case binder and an @Int#@ parameter): with lint on by default
the plain @exe:ghc --target=jvm -o app.jar Lib.hs Main.hs@ invocation
refuses every such program at the @.hs@ compile stage, so the
end-to-end in-process JVM path was unreachable without the
workaround every harness already passed. Opt-in lint keeps the
check available without making the default invocation fail closed
on a known false positive.
See Note [W276-s9d Default Lint Off].

Note [B3 Mstg Omni Perf]
~~~~~~~~~~~~~~~~~~~~~~~~
B3 linearizes the driver's flag handling with byte-identical
parses and zero new flags (INV-QUAL-006):

* GHC passthrough flags cons newest-first during the parse and
  reverse once at each exit ('finalize'; was @doGhcArgs opts ++
  [arg]@ per unknown flag: O(F^2)).
* Input paths were already newest-first with one reversal at each
  exit, and 'splitComma' is one 'break' per field; both are
  untouched.
-}
