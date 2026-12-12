-- SPDX-License-Identifier: Apache-2.0
-- | Standalone CLI and persistent compiler daemon for
-- @jvm-unknown-java25-ghc@: the Goal 0030 Phase 14 bound-corpus
-- driver plus the Goal 0034 Stage B zero-Python native Haskell/C
-- @ghcd@ daemon and thin @ghc@ client (@INV-COMP-006@).
--
-- It compiles Haskell sources and JSTG inputs via the pinned frontend
-- plus the pinned module-envelope producer and assembles a standalone
-- executable JAR, with no Python, JDK, JVM or @jar@ call on the
-- compilation host.
module Main (main) where

import CabalJvmSources
  ( CabalTarget (..)
  , CabalTargetSel (..)
  , resolveCabalJvmSources
  , resolveCabalTarget
  )
import CliHelpAndCompletions
  ( DriverKind (..)
  , classifyCompletion
  , completionError
  , completionEscape
  , helpEscape
  , parseCompletionEscape
  , parseHelpEscape
  , renderCompletion
  , renderDefaultHelp
  , renderTopicHelp
  , resolveUseColor
  , separateHelpTopic
  , suggestUnknownFlag
  )
import Control.Exception (IOException, bracket, try)
import Control.Monad (filterM, forM)
import Data.Char (isAlphaNum, isDigit, isSpace, toLower)
import Data.List (intercalate, isPrefixOf, isSuffixOf, sortOn)
import Data.Maybe (isJust, isNothing)
import qualified Data.Set as Set
import qualified Data.ByteString as BS
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , findExecutable
  , getCurrentDirectory
  , getTemporaryDirectory
  , makeAbsolute
  , removeDirectoryRecursive
  , removeFile
  )
import System.Environment (getArgs, getExecutablePath, getProgName, lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess, exitWith)
import System.FilePath ((</>), (<.>), replaceExtension, takeDirectory, takeFileName)
import System.IO (hClose, hPutStrLn, openTempFile, stderr)
import qualified System.Process as Process
import ExecutableJarAssembler (PreloadedBootCache, spliceExtraJarEntries)
import JarWriter (decodeNameBytes, encodeUtf8)
import PureCompilerDaemon
  ( DaemonCliMode (..)
  , DaemonConfig (..)
  , parseDaemonFlags
  , resolveClientPath
  , runDaemonClientCompile
  , runDaemonServe
  , runDaemonStatus
  , runDaemonStop
  , shouldUseDaemonByEnv
  )
import PureSourceToJar
  ( PureEnvelopeToJarSpec (..)
  , MstgDriveResult (..)
  , MstgDrivenInput (..)
  , MstgDriverRequest (..)
  , PureJvmBackendLink (..)
  , assembleRowsWithBootCachePureBytes
  , collectClassRowsPure
  , collectJarRowsPure
  , compileCompanionCSourcesPure
  , compileInputsWithBootCachePureBytes
  , compileJavaSourcesPure
  , compileJstgDocsWithBootCachePureBytes
  , compilePureJvmBackend
  , defaultMstgDriverRequest
  , driveMstgLabeled
  , emitJstgForSourcesWithPure
  , envelopesToClassRows
  , hasCppPragmaFor
  , isBmstgInput
  , isCabalInput
  , isClassInput
  , isHsInput
  , isJarInput
  , isJavaInput
  , isJstgInput
  , isMstgInput
  , mstgRequestEngaged
  , parseJstgDocsPure
  , parseJstgStreamDocs
  , pureJvmBackendFlag
  , readPrebuiltClassRowsPure
  , stageJstgDocsToEnvelopesPure
  , targetCppDefines
  , unlitForLhs
  )
import MstgDriverPipeline (InputFormat (..), parseOptMstg, resolveInputFormat, resolvePasses)
import StockTestsuiteHc
  ( isStandaloneGhcQuery
  , runStandaloneGhcQuery
  , runStockHcMode
  , shouldRunStockHcMode
  )

versionString :: String
versionString = "jvm-unknown-java25-ghc 0.1.0"

-- | Structured @--help@ text for direct CLI (color when TTY) and
-- daemon (always pipe-clean) paths.
directHelpText :: Maybe String -> Bool -> String
directHelpText Nothing useColor =
  renderDefaultHelp DriverJvm "jvm-unknown-java25-ghc" useColor
directHelpText (Just topic) useColor =
  renderTopicHelp DriverJvm "jvm-unknown-java25-ghc" useColor topic

-- | The daemon job has no TTY, so its help stays pipe-clean.
daemonHelpText :: Maybe String -> String
daemonHelpText topic = directHelpText topic False

usageString :: String
usageString =
  "usage: jvm-unknown-java25-ghc [--daemon|--no-daemon|--daemon-serve|--daemon-status|--daemon-stop]"
    ++ " [--socket PATH] [--daemon-cores K] [--idle-timeout-ms MS]"
    ++ " [--eval-cas --cas-dir DIR [--sandbox DIR] [--fuel N] [--alloc BYTES] [--wall-ms MS] < requests.txt]"
    ++ " [--prune] [-O0|-O1|-O2] [--frontend-cotune|--no-frontend-cotune] [-E | -c] [-cpp] [-DDEF ...] [-UUND ...] [-optPARG ...]"
    ++ " [-x LANG] [-fjvm-target=N] [-fjvm-cp PATH]"
    ++ " [--cabal-jvm-sources F.cabal | --cabal-file F.cabal]"
    ++ " [--cabal-flag=NAME[=BOOL]] [-fFLAG | -f-FLAG] [--flags=FLAGS]"
    ++ " [-fjvm-launcher | -fno-jvm-launcher] [-optjvm JVMARG]"
    ++ " [--print-cabal-jvm-sources F.cabal]"
    ++ " [-o OUT.jar] [-odir DIR] [--make-lib-jar | -shared] [-iDIR | -i DIR]"
    ++ " [--jstg-out DIR|-] [-ddump-jstg]"
    ++ " [--mstg-out DIR] [--bmstg-out DIR] [--opt-mstg[=PASSES]] [-ddump-mstg-raw|-ddump-mstg-core] [-ddump-mstg] [--pure-jvm-backend]"
    ++ " [-dmstg-lint|-fno-mstg-lint] [SRC.mstg|SRC.bmstg] [-x mstg|-x bmstg]"
    ++ " [--repo-root DIR] [--help] [--version] <Src1.hs|Src1.lhs|Doc1.jstg.json|Cls1.class|Src.java|Lib.jar|-> [...]"

-- | Where a one-shot pipeline stops (@UNIFIED-DESIGN.md@ §3):
-- 'StopPreprocess' (@-E@) stops after preprocessing, 'StopClasses'
-- (@-c@) stops after @.class@ emission before 'JarLink', and
-- 'StopLink' (the default) links the JAR.
data StopMode = StopLink | StopClasses | StopPreprocess
  deriving (Show, Eq)

-- | Parsed command line.
data Options = Options
  { optPrune :: !Bool
  , optOut :: !(Maybe FilePath)
  , optOutGiven :: !Bool
  , optIncludes :: ![FilePath]
  , optRepoRoot :: !(Maybe FilePath)
  , optSources :: ![FilePath]
  , optLevel :: !String
  , optJstgOut :: !(Maybe FilePath)
  , optDumpJstg :: !Bool
  , optMstgOut :: !(Maybe FilePath)
  , optBmstgOut :: !(Maybe FilePath)
  , optOptMstg :: !(Maybe (Maybe [String]))
  , optDumpMstgRaw :: !Bool
  , optDumpMstg :: !Bool
  , optMstgLint :: !Bool
  , optStop :: !StopMode
  , optCpp :: !Bool
  , optExtraArgs :: ![String]
  , optOdir :: !(Maybe FilePath)
  , optLib :: !Bool
  , optJvmTarget :: !String
  , optJvmCp :: ![FilePath]
  , optCabalFiles :: ![FilePath]
  , optCabalAbi :: !(Maybe String)
  , optCabalOs :: !(Maybe String)
  , optCabalFlags :: ![(String, Bool)]
  , optTargetTriple :: !(Maybe String)
  , optPrintCabal :: !(Maybe FilePath)
  , optXPending :: !(Maybe String)
  , optXOverrides :: ![(FilePath, String)]
  , optJvmLauncher :: !Bool
  , optOptJvm :: ![String]
  , optFrontendCotune :: !(Maybe Bool)
  , optPureJvmBackend :: !Bool
  } deriving (Show, Eq)

emptyOptions :: Options
emptyOptions = Options False Nothing False [] Nothing [] "-O1" Nothing False
  Nothing Nothing Nothing False False True StopLink False [] Nothing False
  "25" [] [] Nothing Nothing [] Nothing Nothing Nothing [] False [] Nothing False

-- | Env override for selective frontend co-tuning, mirroring the JVM
-- 'SourceDriver' contract: @GHC_JVM_FRONTEND_COTUNE=1@ enables,
-- @GHC_JVM_FRONTEND_COTUNE=0@ disables.
frontendCotuneEnv :: String
frontendCotuneEnv = "GHC_JVM_FRONTEND_COTUNE"

-- | W25 selective GHC frontend co-tuning passes, appended after the
-- opt level on the real frontend invocation. Byte-identical to
-- 'SourceDriver.FRONTEND_COTUNE_FLAGS'.
frontendCotuneFlags :: [String]
frontendCotuneFlags =
  ["-fdicts-strict", "-fspec-constr", "-flate-dmd-anal", "-funbox-small-strict-fields"]

-- | W30 full @-O2@ cross-module unfolding and specialization passes,
-- appended immediately after 'frontendCotuneFlags' when the frontend
-- runs co-tuned at @-O2@. Byte-identical to
-- 'SourceDriver.FRONTEND_O2_UNFOLDING_FLAGS'.
frontendO2UnfoldingFlags :: [String]
frontendO2UnfoldingFlags = ["-fexpose-all-unfoldings", "-fspecialise-aggressively"]

-- | Whether the frontend receives the co-tuning passes: an explicit
-- CLI choice wins; otherwise the default is level-gated (on at
-- @-O1@/@-O2@, never at @-O0@).
effectiveFrontendCotune :: Options -> Bool
effectiveFrontendCotune opts = case optFrontendCotune opts of
  Just explicit -> explicit
  Nothing -> optLevel opts /= "-O0"

-- | Env override for selective frontend co-tuning: when neither
-- @--frontend-cotune@ nor @--no-frontend-cotune@ is present,
-- @GHC_JVM_FRONTEND_COTUNE=1@ appends the former and
-- @GHC_JVM_FRONTEND_COTUNE=0@ the latter, so per-request argv (and
-- the daemon content key) carries the choice explicitly. An explicit
-- CLI flag wins over the environment; when neither is set the opt
-- level decides ('effectiveFrontendCotune').
applyFrontendCotuneEnv :: [String] -> IO [String]
applyFrontendCotuneEnv args
  | "--frontend-cotune" `elem` args = return args
  | "--no-frontend-cotune" `elem` args = return args
  | otherwise = do
      mEnv <- lookupEnv frontendCotuneEnv
      return (case mEnv of
        Just "1" -> args ++ ["--frontend-cotune"]
        Just "0" -> args ++ ["--no-frontend-cotune"]
        _ -> args)

-- | The CPP macro a @-D@/@-U@ flag names: the symbol before an
-- optional @=@ value.
macroNameOf :: String -> String
macroNameOf = takeWhile (/= '=')

-- | Refuse a @-Djvm_HOST_OS@ definition: there is no @jvm_HOST_OS@
-- predicate on this target (@UNIFIED-DESIGN.md@ §1 lines 55-65 name
-- @jvm_HOST_ARCH@ and @java25_HOST_OS@ only).
checkHostOsDefine :: String -> Either String ()
checkHostOsDefine def
  | macroNameOf def == "jvm_HOST_OS" =
      Left "refuses -Djvm_HOST_OS: there is no jvm_HOST_OS predicate on this target (jvm_HOST_ARCH and java25_HOST_OS only)"
  | otherwise = Right ()

-- | Validate an @-optP@ payload: when it names a preprocessor macro
-- definition (a @-D@ payload), the definition faces the same
-- host-OS refusal as a direct @-D@ flag.
checkOptPDefine :: String -> Either String ()
checkOptPDefine val
  | "-D" `isPrefixOf` val = checkHostOsDefine (drop 2 val)
  | otherwise = Right ()

-- | Refuse a combined preprocessor argument list that defines
-- @jvm_HOST_OS@: split @-optP@ forms (@-optP -D@ plus a second
-- @-optP@ value, or @-optP-D@ plus @-optP<val>@) pass the per-value
-- 'checkOptPDefine' individually yet combine into @-Djvm_HOST_OS...@
-- via 'toCppArgs'.
checkCombinedCppArgs :: [String] -> Either String ()
checkCombinedCppArgs [] = Right ()
checkCombinedCppArgs ("-D" : def : rest) =
  case checkHostOsDefine def of
    Left why -> Left why
    Right _ -> checkCombinedCppArgs rest
checkCombinedCppArgs (arg : rest)
  | "-D" `isPrefixOf` arg =
      case checkHostOsDefine (drop 2 arg) of
        Left why -> Left why
        Right _ -> checkCombinedCppArgs rest
  | otherwise = checkCombinedCppArgs rest

-- | Validate an @-x@ language override: one of the unified
-- driver input languages, or @none@ to return to suffix dispatch.
parseXLang :: String -> Either String (Maybe String)
parseXLang raw = case map toLower raw of
  "hs" -> Right (Just "hs")
  "lhs" -> Right (Just "lhs")
  "c" -> Right (Just "c")
  "jstg" -> Right (Just "jstg")
  "mstg" -> Right (Just "mstg")
  "bmstg" -> Right (Just "bmstg")
  "j" -> Right (Just "j")
  "class" -> Right (Just "class")
  "jar" -> Right (Just "jar")
  "java" -> Right (Just "java")
  "cabal" -> Right (Just "cabal")
  "none" -> Right Nothing
  _ -> Left ("unknown -x language: " ++ raw ++ " (want hs, lhs, c, jstg, mstg, bmstg, j, class, jar, java, cabal or none)")

-- | Validate @-fjvm-target=<N>@: digits only and @N >= 25@ (the
-- Java 25 baseline).
parseJvmTarget :: String -> Either String String
parseJvmTarget raw
  | null raw = Left "-fjvm-target needs a release (for example -fjvm-target=25)"
  | not (all isDigit raw) =
      Left ("bad -fjvm-target=<N> (want a Java release >= 25): " ++ raw)
  | length raw == 1 || (length raw == 2 && raw < "25") =
      Left ("bad -fjvm-target=<N> (releases below 25 are refused): " ++ raw)
  | otherwise = Right raw

-- | Validate @--cabal-flag=<name>[=<bool>]@: a bare name means true.
parseCabalFlag :: String -> Either String (String, Bool)
parseCabalFlag raw = case break (== '=') raw of
  (name, [])
    | validFlagName name -> Right (name, True)
  (name, '=' : val)
    | validFlagName name -> case map toLower val of
        lowered
          | lowered `elem` ["true", "1"] -> Right (name, True)
          | lowered `elem` ["false", "0"] -> Right (name, False)
          | otherwise -> Left ("bad --cabal-flag=<name>[=<bool>] (bool wants true or false): " ++ raw)
  _ -> Left ("bad --cabal-flag=<name>[=<bool>]: " ++ raw)
  where
    validFlagName name =
      not (null name) && all (\c -> isAlphaNum c || c == '_' || c == '-') name

-- | Validate a @-f<flag>@\/@-f-<flag>@ spelling: a leading @-@
-- disables, otherwise enables. A bare @-f@ needs a separate name.
parseDashFFlag :: String -> Either String (String, Bool)
parseDashFFlag raw = case raw of
  [] -> Left "-f needs a flag (for example -fdebug or -f-debug)"
  ('-' : name) -> case validFlagName name of
    True -> Right (name, False)
    False -> Left ("bad -f flag (want -f<name> or -f-<name>): -f" ++ raw)
  ('+' : name) -> case validFlagName name of
    True -> Right (name, True)
    False -> Left ("bad -f flag (want -f<name> or -f-<name>): -f" ++ raw)
  _ -> case validFlagName raw of
    True -> Right (raw, True)
    False -> Left ("bad -f flag (want -f<name> or -f-<name>): -f" ++ raw)
  where
    validFlagName name =
      not (null name) && all (\c -> isAlphaNum c || c == '_' || c == '-') name

-- | Validate a @--flags=<list>@ value: comma\/space-separated flag
-- tokens where a leading @-@ disables and a leading @+@ (or none)
-- enables (for example @--flags="foo -bar"@).
parseFlagsValue :: String -> Either String [(String, Bool)]
parseFlagsValue raw =
  case tokens of
    [] -> Left "--flags needs a flag list (for example --flags=\"foo -bar\")"
    _ -> mapM toPair tokens
  where
    tokens = words (map (\c -> if c == ',' then ' ' else c) raw)
    toPair tok = case tok of
      [] -> Left "--flags carries an empty flag"
      ('-' : name) -> case validFlagName name of
        True -> Right (name, False)
        False -> Left ("bad --flags entry (want [+-]<name>): " ++ tok)
      ('+' : name) -> case validFlagName name of
        True -> Right (name, True)
        False -> Left ("bad --flags entry (want [+-]<name>): " ++ tok)
      _ -> case validFlagName tok of
        True -> Right (tok, True)
        False -> Left ("bad --flags entry (want [+-]<name>): " ++ tok)
    validFlagName name =
      not (null name) && all (\c -> isAlphaNum c || c == '_' || c == '-') name

-- | A path-valued flag argument: non-empty and never dash-leading
-- (so a following flag is never swallowed as the value).
needPathArg :: String -> String -> String -> Either String String
needPathArg flag example raw
  | null raw = Left (flag ++ " needs a value (for example " ++ example ++ ")")
  | "-" `isPrefixOf` raw = Left (flag ++ " needs a value (for example " ++ example ++ ")")
  | otherwise = Right raw

-- | The effective input kind of a positional file: an @-x@ override
-- wins over the suffix (@jstg@ covers @.jstg@ and @.jstg.json@;
-- @lhs@ is literate Haskell, either via @-x lhs@ or a @.lhs@
-- suffix; @hs@ is plain Haskell), @class@ covers @.class@,
-- @.link.json@ and @entry.json@.
inputKindOf :: Options -> FilePath -> String
inputKindOf opts path = case lookup path (optXOverrides opts) of
  Just lang -> map toLower lang
  Nothing
    | isJstgInput path -> "jstg"
    | isBmstgInput path -> "bmstg"
    | isMstgInput path -> "mstg"
    | ".lhs" `isSuffixOf` map toLower path -> "lhs"
    | isHsInput path -> "hs"
    | ".link.json" `isSuffixOf` path -> "class"
    | takeFileName path == "entry.json" -> "class"
    | isClassInput path -> "class"
    | isJavaInput path -> "java"
    | isJarInput path -> "jar"
    | isCabalInput path -> "cabal"
    | ".c" `isSuffixOf` path -> "c"
    | otherwise -> "unknown"

-- | Whether a kind is a Haskell source kind (plain @hs@ or
-- literate @lhs@): every site that accepts Haskell sources accepts
-- both.
isHaskellKind :: String -> Bool
isHaskellKind kind = kind == "hs" || kind == "lhs"

-- Note [B3 Codegen Atoms Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- O(N log N) slice (@perf/native-codegen-atoms-b3@): envelope input
-- triage below filtered the input list three times, recomputing
-- 'inputKindOf' (suffix matching per input) on every pass.
-- 'partitionEnvelopeInputsB3' classifies each input once in a single
-- 'foldr' pass into Haskell, JSTG, and MSTG buckets with exactly the
-- original membership (including the @-@ stdin marker rules), so later
-- passes never re-derive a kind. Every other scan on this path tests
-- fixed kind spellings only.
-- See Note [B3 Codegen Atoms Perf].

-- | Single-pass input triage: exactly the @(hsFiles, jstgFiles,
-- mstgFiles)@ triple the three-comprehension triage below used to
-- compute, with one 'inputKindOf' evaluation per input.
-- See Note [B3 Codegen Atoms Perf].
partitionEnvelopeInputsB3 :: (FilePath -> String) -> [FilePath] -> ([FilePath], [FilePath], [FilePath])
partitionEnvelopeInputsB3 kindOf = foldr step ([], [], [])
  where
    step p (hs, jstg, mstg) = case kindOf p of
      k | k == "jstg" -> (hs, p : jstg, mstg)
        | p == "-" -> (hs, jstg, mstg)
        | isHaskellKind k -> (p : hs, jstg, mstg)
        | k == "mstg" || k == "bmstg" -> (hs, jstg, p : mstg)
        | otherwise -> (hs, jstg, mstg)

-- | Whether a positional input is literate Haskell: @-x lhs@ or a
-- @.lhs@ suffix. Such inputs are unliterated before preprocessing
-- and before reaching the frontend, whatever the file name.
inputIsLhs :: Options -> FilePath -> Bool
inputIsLhs opts path = inputKindOf opts path == "lhs"

parseArgs :: [String] -> Either String Options
parseArgs = go emptyOptions
  where
    -- See Note [HsCodegenCompileSpeed linear argv parsing] in
    -- @PureCompilerDaemon@: the six chronological lists below
    -- accumulate reversed (one '(:)' per flag) and 'finishParse'
    -- reverses each exactly once before 'checkStopCombo', keeping
    -- argv parsing linear in the module count with byte-identical
    -- results. 'optCabalFlags' and 'optXOverrides' already
    -- accumulate by '(:)' and are untouched.
    finishParse :: Options -> Either String Options
    finishParse = checkStopCombo . finalizeArgs
    finalizeArgs :: Options -> Options
    finalizeArgs o = o
      { optExtraArgs = reverse (optExtraArgs o)
      , optIncludes = reverse (optIncludes o)
      , optJvmCp = reverse (optJvmCp o)
      , optOptJvm = reverse (optOptJvm o)
      , optCabalFiles = reverse (optCabalFiles o)
      , optSources = reverse (optSources o)
      }
    go :: Options -> [String] -> Either String Options
    go opts [] = case optSources opts of
      -- A Cabal query or Cabal-resolved compile needs no positional
      -- inputs: the @.cabal@ file supplies the @jvm-sources@.
      [] | isJust (optPrintCabal opts) -> finishParse opts
      [] | not (null (optCabalFiles opts)) -> finishParse opts
      [] -> Left "no source files given"
      _ -> finishParse opts
    go opts ("--prune" : rest) = go (opts { optPrune = True }) rest
    go opts ("-O0" : rest) = go (opts { optLevel = "-O0" }) rest
    go opts ("-O1" : rest) = go (opts { optLevel = "-O1" }) rest
    go opts ("-O2" : rest) = go (opts { optLevel = "-O2" }) rest
    go opts ("--frontend-cotune" : rest) = go (opts { optFrontendCotune = Just True }) rest
    go opts ("--no-frontend-cotune" : rest) =
      go (opts { optFrontendCotune = Just False }) rest
    go _ ("--help" : rest) = Left (helpEscape (separateHelpTopic rest))
    go _ ("--version" : _) = Left "__version__"
    go opts ("--repo-root" : dir : rest) = go (opts { optRepoRoot = Just dir }) rest
    go _ ("--repo-root" : []) = Left "--repo-root needs a directory"
    go opts ("-o" : out : rest) = go (opts { optOut = Just out, optOutGiven = True }) rest
    go _ ("-o" : []) = Left "-o needs an output file"
    go opts ("--jstg-out" : dir : rest)
      | null dir = Left "--jstg-out needs a directory or -"
      | otherwise = go (opts { optJstgOut = Just dir }) rest
    go _ ("--jstg-out" : []) = Left "--jstg-out needs a directory or -"
    go opts ("-ddump-jstg" : rest) = go (opts { optDumpJstg = True }) rest
    go opts ("-ddump-to-file" : rest) = go opts rest
    go opts ("--mstg-out" : dir : rest)
      | null dir = Left "--mstg-out needs a directory"
      | dir == "-" = Left "--mstg-out needs a directory (not -)"
      | otherwise = go (opts { optMstgOut = Just dir }) rest
    go _ ("--mstg-out" : []) = Left "--mstg-out needs a directory"
    go opts ("--bmstg-out" : dir : rest)
      | null dir = Left "--bmstg-out needs a directory"
      | dir == "-" = Left "--bmstg-out needs a directory (not -)"
      | otherwise = go (opts { optBmstgOut = Just dir }) rest
    go _ ("--bmstg-out" : []) = Left "--bmstg-out needs a directory"
    go opts ("--opt-mstg" : rest) = go (opts { optOptMstg = Just Nothing }) rest
    go opts ("-ddump-mstg-raw" : rest) = go (opts { optDumpMstgRaw = True }) rest
    go opts ("-ddump-mstg-core" : rest) = go (opts { optDumpMstgRaw = True }) rest
    go opts ("-ddump-mstg" : rest) = go (opts { optDumpMstg = True }) rest
    go opts ("-dmstg-lint" : rest) = go (opts { optMstgLint = True }) rest
    go opts ("-fno-mstg-lint" : rest) = go (opts { optMstgLint = False }) rest
    -- @-fhpc@ is refused (ADR 0010 §1, T19667): no clause consumes it,
    -- so it falls through to the generic unknown-flag refusal below.
    go opts ("-E" : rest) = case optStop opts of
      StopLink -> go (opts { optStop = StopPreprocess }) rest
      _ -> Left "cannot combine -E with -c"
    go opts ("-c" : rest) = case optStop opts of
      StopLink -> go (opts { optStop = StopClasses }) rest
      _ -> Left "cannot combine -c with -E"
    go _ ("-C" : _) = Left "target jvm-unknown-java25 has no C (-C) or assembly (-S) phase"
    go _ ("-S" : _) = Left "target jvm-unknown-java25 has no C (-C) or assembly (-S) phase"
    go _ ("-prof" : _) =
      Left "refuses -prof: profiling is the separate ABI bindist jvm-unknown-java25-prof-ghc, not a flag on the vanilla compiler"
    go opts ("-cpp" : rest) = go (opts { optCpp = True }) rest
    go opts ("--make-lib-jar" : rest) = go (opts { optLib = True }) rest
    go opts ("-shared" : rest) = go (opts { optLib = True }) rest
    go opts ("-D" : def : rest)
      | "-" `isPrefixOf` def = Left "-D needs a macro to define (for example -DFOO=1)"
      | otherwise = case checkHostOsDefine def of
          Left why -> Left why
          Right _ -> go (opts { optExtraArgs = "-D" : def : optExtraArgs opts }) rest
    go _ ("-D" : []) = Left "-D needs a macro to define (for example -DFOO=1)"
    go opts ("-U" : undef : rest)
      | "-" `isPrefixOf` undef = Left "-U needs a macro to undefine"
      | otherwise =
          go (opts { optExtraArgs = "-U" : undef : optExtraArgs opts }) rest
    go _ ("-U" : []) = Left "-U needs a macro to undefine"
    go opts ("-optP" : val : rest) =
      case checkOptPDefine val of
        Left why -> Left why
        Right _ -> go (opts { optExtraArgs = "-optP" : val : optExtraArgs opts }) rest
    go _ ("-optP" : []) = Left "-optP needs a preprocessor argument"
    go opts ("-odir" : dir : rest)
      | "-" `isPrefixOf` dir = Left "-odir needs a directory"
      | otherwise = go (opts { optOdir = Just dir }) rest
    go _ ("-odir" : []) = Left "-odir needs a directory"
    go opts ("-i" : dir : rest)
      | "-" `isPrefixOf` dir = Left "-i needs a directory"
      | otherwise = go (opts { optIncludes = dir : optIncludes opts }) rest
    go _ ("-i" : []) = Left "-i needs a directory"
    go opts ("-I" : dir : rest)
      | "-" `isPrefixOf` dir = Left "-I needs a directory"
      | otherwise = go (opts { optIncludes = dir : optIncludes opts }) rest
    go _ ("-I" : []) = Left "-I needs a directory"
    go opts ("-x" : lang : rest) = case parseXLang lang of
      Left why -> Left why
      Right mLang -> go (opts { optXPending = mLang }) rest
    go _ ("-x" : []) = Left "-x needs a language (for example -x java)"
    go opts ("-fjvm-target" : rel : rest) = case parseJvmTarget rel of
      Left why -> Left why
      Right val -> go (opts { optJvmTarget = val }) rest
    go _ ("-fjvm-target" : []) = Left "-fjvm-target needs a release (for example -fjvm-target=25)"
    go opts ("-fjvm-cp" : path : rest) = case needPathArg "-fjvm-cp" "libs/extra.jar" path of
      Left why -> Left why
      Right val -> go (opts { optJvmCp = val : optJvmCp opts }) rest
    go _ ("-fjvm-cp" : []) = Left "-fjvm-cp needs a path"
    go opts ("-fjvm-launcher" : rest) = go (opts { optJvmLauncher = True }) rest
    go opts ("-fno-jvm-launcher" : rest) = go (opts { optJvmLauncher = False }) rest
    go opts ("-optjvm" : val : rest)
      | null val = Left "-optjvm needs a JVM flag argument"
      | otherwise = go (opts { optOptJvm = val : optOptJvm opts }) rest
    go _ ("-optjvm" : []) = Left "-optjvm needs a JVM flag argument"
    go _ ("--target" : _ : _) = Left "refuses --target: bindist identity comes from the program name (jvm-unknown-java25-ghc is vanilla, jvm-unknown-java25-graal-ghc is graal, jvm-unknown-java25-prof-ghc is prof); neither lets the vanilla compiler swap the file in with a flag"
    go _ ("--target" : []) = Left "refuses --target: bindist identity comes from the program name (jvm-unknown-java25-ghc is vanilla, jvm-unknown-java25-graal-ghc is graal, jvm-unknown-java25-prof-ghc is prof); neither lets the vanilla compiler swap the file in with a flag"
    go opts ("--cabal-jvm-sources" : file : rest) = case needPathArg "--cabal-jvm-sources" "pkg.cabal" file of
      Left why -> Left why
      Right val -> go (opts { optCabalFiles = val : optCabalFiles opts }) rest
    go _ ("--cabal-jvm-sources" : []) = Left "--cabal-jvm-sources needs a .cabal file"
    go opts ("--cabal-file" : file : rest) = case needPathArg "--cabal-file" "pkg.cabal" file of
      Left why -> Left why
      Right val -> go (opts { optCabalFiles = val : optCabalFiles opts }) rest
    go _ ("--cabal-file" : []) = Left "--cabal-file needs a .cabal file"
    go opts ("--print-cabal-jvm-sources" : file : rest) = case needPathArg "--print-cabal-jvm-sources" "pkg.cabal" file of
      Left why -> Left why
      Right val -> go (opts { optPrintCabal = Just val }) rest
    go _ ("--print-cabal-jvm-sources" : []) = Left "--print-cabal-jvm-sources needs a .cabal file"
    go _ ("--cabal-abi" : _ : _) = Left "refuses --cabal-abi: bindist identity comes from the program name (jvm-unknown-java25-ghc is vanilla, jvm-unknown-java25-graal-ghc is graal, jvm-unknown-java25-prof-ghc is prof); neither lets the vanilla compiler swap the file in with a flag"
    go _ ("--cabal-abi" : []) = Left "refuses --cabal-abi: bindist identity comes from the program name (jvm-unknown-java25-ghc is vanilla, jvm-unknown-java25-graal-ghc is graal, jvm-unknown-java25-prof-ghc is prof); neither lets the vanilla compiler swap the file in with a flag"
    go _ ("--cabal-os" : _ : _) = Left "refuses --cabal-os: bindist identity comes from the program name (jvm-unknown-java25-ghc is vanilla, jvm-unknown-java25-graal-ghc is graal, jvm-unknown-java25-prof-ghc is prof); neither lets the vanilla compiler swap the file in with a flag"
    go _ ("--cabal-os" : []) = Left "refuses --cabal-os: bindist identity comes from the program name (jvm-unknown-java25-ghc is vanilla, jvm-unknown-java25-graal-ghc is graal, jvm-unknown-java25-prof-ghc is prof); neither lets the vanilla compiler swap the file in with a flag"
    go opts ("--cabal-flag" : flag : rest) = case parseCabalFlag flag of
      Left why -> Left why
      Right pair -> go (opts { optCabalFlags = pair : optCabalFlags opts }) rest
    go _ ("--cabal-flag" : []) = Left "--cabal-flag needs a flag (for example --cabal-flag=debug)"
    go opts ("-f" : name : rest) = case parseDashFFlag name of
      Left why -> Left why
      Right pair -> go (opts { optCabalFlags = pair : optCabalFlags opts }) rest
    go _ ("-f" : []) = Left "-f needs a flag (for example -fdebug or -f-debug)"
    go opts ("--flags" : val : rest) = case parseFlagsValue val of
      Left why -> Left why
      Right pairs -> go (opts { optCabalFlags = reverse pairs ++ optCabalFlags opts }) rest
    go _ ("--flags" : []) = Left "--flags needs a flag list (for example --flags=\"foo -bar\")"
    -- Structured help aliases and completion callbacks: these heads
    -- collide with no value-taking flag above, so an operand in value
    -- position (for example @-o --completions@) still parses as a
    -- value exactly as before.
    go _ ("-help" : rest) = Left (helpEscape (separateHelpTopic rest))
    go _ ("-h" : rest) = Left (helpEscape (separateHelpTopic rest))
    go _ ("-?" : rest) = Left (helpEscape (separateHelpTopic rest))
    go _ args
      | Just (req, _) <- classifyCompletion args = Left (completionEscape req)
    go opts (arg : rest)
      | arg == "-o" = Left "-o needs an output file"
      | arg == "-i" = Left "-i needs a directory"
      | arg == "-I" = Left "-I needs a directory"
      | arg == "-D" = Left "-D needs a macro to define (for example -DFOO=1)"
      | arg == "-U" = Left "-U needs a macro to undefine"
      | arg == "-optP" = Left "-optP needs a preprocessor argument"
      | arg == "-odir" = Left "-odir needs a directory"
      -- @-odir@ precedes @-o@: the attached directory form shares
      -- the @-o@ prefix. @-optP@ precedes @-o@ for the same reason:
      -- @-optP...@ starts with @-o@. @-optjvm@ precedes @-o@ likewise.
      | "-optjvm" `isPrefixOf` arg && length arg > 7 =
          let raw = drop 7 arg
              val = if "=" `isPrefixOf` raw then drop 1 raw else raw
          in if null val
            then Left "-optjvm needs a JVM flag argument"
            else go (opts { optOptJvm = val : optOptJvm opts }) rest
      | "-odir" `isPrefixOf` arg && length arg > 5 =
          go (opts { optOdir = Just (drop 5 arg) }) rest
      | "-optP" `isPrefixOf` arg && length arg > 5 =
          case checkOptPDefine (drop 5 arg) of
            Left why -> Left why
            Right _ -> go (opts { optExtraArgs = arg : optExtraArgs opts }) rest
      | "-o" `isPrefixOf` arg && length arg > 2 =
          go (opts { optOut = Just (drop 2 arg), optOutGiven = True }) rest
      | "-D" `isPrefixOf` arg && length arg > 2 =
          let def = drop 2 arg
          in case checkHostOsDefine def of
            Left why -> Left why
            Right _ -> go (opts { optExtraArgs = arg : optExtraArgs opts }) rest
      | "-U" `isPrefixOf` arg && length arg > 2 =
          go (opts { optExtraArgs = arg : optExtraArgs opts }) rest
      | "-i" `isPrefixOf` arg && length arg > 2 =
          go (opts { optIncludes = drop 2 arg : optIncludes opts }) rest
      | "-I" `isPrefixOf` arg && length arg > 2 =
          go (opts { optIncludes = drop 2 arg : optIncludes opts }) rest
      -- Attached @-x@, JVM and Cabal forms precede the generic
      -- @--@ refusal below (@--target=@ starts with @--@).
      | "-x" `isPrefixOf` arg && length arg > 2 =
          case parseXLang (drop 2 arg) of
            Left why -> Left why
            Right mLang -> go (opts { optXPending = mLang }) rest
      | "--target=" `isPrefixOf` arg =
          Left "refuses --target: bindist identity comes from the program name (jvm-unknown-java25-ghc is vanilla, jvm-unknown-java25-graal-ghc is graal, jvm-unknown-java25-prof-ghc is prof); neither lets the vanilla compiler swap the file in with a flag"
      | "-fjvm-target=" `isPrefixOf` arg =
          case parseJvmTarget (drop 13 arg) of
            Left why -> Left why
            Right val -> go (opts { optJvmTarget = val }) rest
      | "-fjvm-target" `isPrefixOf` arg && length arg > 12 =
          case parseJvmTarget (drop 12 arg) of
            Left why -> Left why
            Right val -> go (opts { optJvmTarget = val }) rest
      | "-fjvm-cp=" `isPrefixOf` arg =
          case needPathArg "-fjvm-cp" "libs/extra.jar" (drop 9 arg) of
            Left why -> Left why
            Right val -> go (opts { optJvmCp = val : optJvmCp opts }) rest
      | "-fjvm-cp" `isPrefixOf` arg && length arg > 8 =
          case needPathArg "-fjvm-cp" "libs/extra.jar" (drop 8 arg) of
            Left why -> Left why
            Right val -> go (opts { optJvmCp = val : optJvmCp opts }) rest
      | "--cabal-jvm-sources=" `isPrefixOf` arg =
          case needPathArg "--cabal-jvm-sources" "pkg.cabal" (drop 20 arg) of
            Left why -> Left why
            Right val -> go (opts { optCabalFiles = val : optCabalFiles opts }) rest
      | "--cabal-file=" `isPrefixOf` arg =
          case needPathArg "--cabal-file" "pkg.cabal" (drop 13 arg) of
            Left why -> Left why
            Right val -> go (opts { optCabalFiles = val : optCabalFiles opts }) rest
      | "--print-cabal-jvm-sources=" `isPrefixOf` arg =
          case needPathArg "--print-cabal-jvm-sources" "pkg.cabal" (drop 26 arg) of
            Left why -> Left why
            Right val -> go (opts { optPrintCabal = Just val }) rest
      | "--mstg-out=" `isPrefixOf` arg =
          case needPathArg "--mstg-out" "out/mstg" (drop 11 arg) of
            Left why -> Left why
            Right val -> go (opts { optMstgOut = Just val }) rest
      | "--bmstg-out=" `isPrefixOf` arg =
          case needPathArg "--bmstg-out" "out/bmstg" (drop 12 arg) of
            Left why -> Left why
            Right val -> go (opts { optBmstgOut = Just val }) rest
      | "--opt-mstg=" `isPrefixOf` arg = case parseOptMstg arg of
          Left why -> Left why
          Right sel -> case resolvePasses sel of
            Left why -> Left why
            Right _ -> go (opts { optOptMstg = Just sel }) rest
      | "--cabal-abi=" `isPrefixOf` arg =
          Left "refuses --cabal-abi: bindist identity comes from the program name (jvm-unknown-java25-ghc is vanilla, jvm-unknown-java25-graal-ghc is graal, jvm-unknown-java25-prof-ghc is prof); neither lets the vanilla compiler swap the file in with a flag"
      | "--cabal-os=" `isPrefixOf` arg =
          Left "refuses --cabal-os: bindist identity comes from the program name (jvm-unknown-java25-ghc is vanilla, jvm-unknown-java25-graal-ghc is graal, jvm-unknown-java25-prof-ghc is prof); neither lets the vanilla compiler swap the file in with a flag"
      | "--cabal-flag=" `isPrefixOf` arg =
          case parseCabalFlag (drop 13 arg) of
            Left why -> Left why
            Right pair -> go (opts { optCabalFlags = pair : optCabalFlags opts }) rest
      | "--flags=" `isPrefixOf` arg =
          case parseFlagsValue (drop 8 arg) of
            Left why -> Left why
            Right pairs -> go (opts { optCabalFlags = reverse pairs ++ optCabalFlags opts }) rest
      | "-f" `isPrefixOf` arg && length arg > 2
      , not ("-fjvm-" `isPrefixOf` arg) =
          case parseDashFFlag (drop 2 arg) of
            Left why -> Left why
            Right pair -> go (opts { optCabalFlags = pair : optCabalFlags opts }) rest
      | arg == pureJvmBackendFlag = go (opts { optPureJvmBackend = True }) rest
      | "--pure-jvm-backend=" `isPrefixOf` arg =
          Left "--pure-jvm-backend takes no value"
      | "--help=" `isPrefixOf` arg = Left (helpEscape (Just (drop 7 arg)))
      | "--" `isPrefixOf` arg =
          Left ("unknown flag: " ++ arg ++ suggestUnknownFlag DriverJvm arg)
      | "-" `isPrefixOf` arg && length arg > 1 =
          Left ("unknown flag: " ++ arg ++ suggestUnknownFlag DriverJvm arg)
      | otherwise = go
          (opts
            { optSources = arg : optSources opts
            , optXOverrides = case optXPending opts of
                Nothing -> optXOverrides opts
                Just lang -> (arg, lang) : optXOverrides opts
            })
          rest
    -- | A preprocessing stop composes with no later phase: JSTG
    -- emission, dumps and library-archive requests contradict it.
    checkStopCombo :: Options -> Either String Options
    checkStopCombo opts
      | optJvmLauncher opts
      , optStop opts == StopPreprocess =
          Left "cannot combine -fjvm-launcher with -E"
      | optJvmLauncher opts
      , optStop opts == StopClasses =
          Left "cannot combine -fjvm-launcher with -c"
      | optJvmLauncher opts
      , optLib opts =
          Left "cannot combine -fjvm-launcher with --make-lib-jar"
      | optStop opts == StopPreprocess
      , isJust (optJstgOut opts) =
          Left "cannot combine -E with --jstg-out"
      | optStop opts == StopPreprocess
      , optDumpJstg opts =
          Left "cannot combine -E with -ddump-jstg"
      | optStop opts == StopPreprocess
      , isJust (optMstgOut opts) =
          Left "cannot combine -E with --mstg-out"
      | optStop opts == StopPreprocess
      , isJust (optBmstgOut opts) =
          Left "cannot combine -E with --bmstg-out"
      | optStop opts == StopPreprocess
      , isJust (optOptMstg opts) =
          Left "cannot combine -E with --opt-mstg"
      | optStop opts == StopPreprocess
      , optDumpMstgRaw opts || optDumpMstg opts =
          Left "cannot combine -E with -ddump-mstg-raw/-ddump-mstg"
      | optStop opts == StopPreprocess
      , optLib opts =
          Left "cannot combine -E with --make-lib-jar"
      | optPureJvmBackend opts
      , optStop opts == StopPreprocess =
          Left "cannot combine --pure-jvm-backend with -E"
      | optPureJvmBackend opts
      , optStop opts == StopClasses =
          Left "cannot combine --pure-jvm-backend with -c"
      | optPureJvmBackend opts
      , optLib opts =
          Left "cannot combine --pure-jvm-backend with --make-lib-jar"
      | optPureJvmBackend opts
      , optPrune opts =
          Left "cannot combine --pure-jvm-backend with --prune"
      | optPureJvmBackend opts
      , optJvmLauncher opts =
          Left "cannot combine --pure-jvm-backend with -fjvm-launcher"
      | optPureJvmBackend opts
      , isJust (optJstgOut opts) =
          Left "cannot combine --pure-jvm-backend with --jstg-out"
      | optPureJvmBackend opts
      , optDumpJstg opts =
          Left "cannot combine --pure-jvm-backend with -ddump-jstg"
      -- Split @-optP@ combinations that form @-Djvm_HOST_OS...@
      -- only after 'toCppArgs' are refused here at 'parseArgs'
      -- time (exit code 2).
      | otherwise = case checkCombinedCppArgs (toCppArgs (optExtraArgs opts)) of
          Left why -> Left why
          Right _ -> Right opts

-- | Strip leading and trailing whitespace (for example the trailing
-- newline of @frontend-tools-path.txt@).
trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | Walk up from @start@ until @rel@ exists, returning the root
-- directory or 'Nothing'.
walkUp :: FilePath -> FilePath -> IO (Maybe FilePath)
walkUp start rel = do
  let candidates = start : parents start
  found <- findFirst candidates
  return found
  where
    parents :: FilePath -> [FilePath]
    parents dir =
      let parent = takeDirectory dir
      in if parent == dir then [] else parent : parents parent
    findFirst :: [FilePath] -> IO (Maybe FilePath)
    findFirst [] = return Nothing
    findFirst (dir : rest) = do
      exists <- doesFileExist (dir </> rel)
      if exists then return (Just dir) else findFirst rest

frontendRel :: FilePath
frontendRel = ".build/boot-archive/frontend/bin/ghc-jvm-frontend"

-- | Locate the repository root: @--repo-root@ wins, otherwise walk
-- up from the executable path and the current directory.
findRepoRoot :: Maybe FilePath -> IO (Either String FilePath)
findRepoRoot (Just dir) = do
  exists <- doesFileExist (dir </> frontendRel)
  if exists
    then return (Right dir)
    else return (Left ("repo root does not contain " ++ frontendRel ++ ": " ++ dir))
findRepoRoot Nothing = do
  exeResult <- try getExecutablePath :: IO (Either IOException FilePath)
  cwd <- getCurrentDirectory
  let starts = case exeResult of
        Right exe -> [takeDirectory exe, cwd]
        Left _ -> [cwd]
  found <- findFrom starts
  case found of
    Just root -> return (Right root)
    Nothing -> return (Left ("cannot locate " ++ frontendRel ++ " from the executable or working directory"))
  where
    findFrom :: [FilePath] -> IO (Maybe FilePath)
    findFrom [] = return Nothing
    findFrom (start : rest) = do
      hit <- walkUp start frontendRel
      case hit of
        Just root -> return (Just root)
        Nothing -> findFrom rest

readTrimmed :: FilePath -> IO (Either String String)
readTrimmed path = do
  result <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  case result of
    Left err -> return (Left ("cannot read " ++ path ++ ": " ++ show err))
    Right bytes -> case decodeNameBytes bytes of
      Left why -> return (Left ("cannot decode " ++ path ++ ": " ++ why))
      Right content -> return (Right (trim content))

buildSpec :: FilePath -> Options -> IO (Either String PureEnvelopeToJarSpec)
buildSpec repo opts = do
  toolsResult <- readTrimmed (repo </> ".build/boot-archive/frontend-tools-path.txt")
  case toolsResult of
    Left why -> return (Left why)
    Right toolsDir -> do
      shaResult <- readTrimmed (repo </> ".build/boot-archive/sha256sum-path.txt")
      case shaResult of
        Left why -> return (Left why)
        Right shaExe ->
          if null toolsDir
            then return (Left "frontend tools directory is empty")
            else return (Right PureEnvelopeToJarSpec
              { petjFrontendExe = repo </> frontendRel
              , petjFrontendToolsDir = toolsDir
              , petjModuleEnvelopeExe = repo </> ".build/boot-archive/module-envelope"
              , petjSha256SumExe = shaExe
              , petjBootArchiveJar = repo </> ".build/boot-archive/boot-archive.jar"
              , petjBootLinksStoredJar = Just (repo </> ".build/boot-archive/boot-links-stored.jar")
              , petjRtsClassesDir = repo </> ".build/jvm/rts"
              , petjBcprovJar = repo </> ".build/deps/bcprov-jdk18on-1.83.jar"
              , petjNativeDir = Just (repo </> ".build/boot-archive/native")
              , petjLicensesDir = Just (repo </> ".build/boot-archive/licenses")
              , petjPrune = optPrune opts
              , petjIncludeDirs = optIncludes opts
              , petjOptLevel = optLevel opts
              , petjExtraFrontendArgs =
                  (if optCpp opts then ["-cpp"] else []) ++ optExtraArgs opts
                    ++ (if effectiveFrontendCotune opts then frontendCotuneFlags else [])
                    ++ (if effectiveFrontendCotune opts && optLevel opts == "-O2"
                        then frontendO2UnfoldingFlags else [])
              })

-- | Report a fatal diagnostic and exit non-zero.
die :: String -> IO a
die why = do
  hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ why)
  exitFailure

-- | Report a usage diagnostic and exit 2, as GHC does for flag and
-- phase errors (compilation failures keep exit 1 via 'die').
dieUsage :: String -> IO a
dieUsage why = do
  hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ why)
  exitWith (ExitFailure 2)

-- | A phase-job failure: 'JobUsage' is a flag/phase error (exit 2),
-- 'JobFailed' a compilation failure (exit 1).
data JobError = JobUsage String | JobFailed String
  deriving (Show, Eq)

-- | Run one phase job, mapping 'JobError' to the CLI exit codes.
-- The payload is the stdout bytes (for @-@ outputs); the flag
-- records whether the warm boot cache was used (only the daemon
-- observes it).
runJobCli :: IO (Either JobError (Maybe BS.ByteString, Bool)) -> IO ()
runJobCli job = do
  result <- job
  case result of
    Left (JobUsage why) -> dieUsage why
    Left (JobFailed why) -> die why
    Right (Just out, _) -> BS.putStr out
    Right (Nothing, _) -> return ()

-- | Default output JAR path when @-o@ is omitted: the LAST input
-- wins, so @CatchStmEntry.hs CatchStmNativeMain.hs@ still defaults to
-- @CatchStmNativeMain.jar@. Stdin @-@ maps to @Main.jar@,
-- @.jstg.json@ inputs strip the double suffix, and everything else
-- replaces the extension with @.jar@.
defaultOutputJar :: [FilePath] -> FilePath
defaultOutputJar [] = "Main.jar"
defaultOutputJar sources = case reverse sources of
  (lastSrc : _)
    | lastSrc == "-" -> "Main.jar"
    | ".jstg.json" `isSuffixOf` lastSrc ->
        take (length lastSrc - length ".jstg.json") lastSrc ++ ".jar"
    | ".jstg" `isSuffixOf` lastSrc -> replaceExtension lastSrc ".jar"
    | otherwise -> replaceExtension lastSrc ".jar"
  [] -> "Main.jar"

-- | Ensure one JSTG document ends with a newline so multi-module
-- output stays clean newline-delimited JSON on stdout.
ensureNewline :: BS.ByteString -> BS.ByteString
ensureNewline bs = case BS.unsnoc bs of
  Nothing -> bs
  Just (_, 10) -> bs
  Just _ -> BS.snoc bs 10

-- | Read stdin bytes when @-@ is among the inputs.
readStdinInput :: [FilePath] -> IO (Either String (Maybe BS.ByteString))
readStdinInput inputs
  | "-" `elem` inputs = do
      result <- try BS.getContents :: IO (Either IOException BS.ByteString)
      case result of
        Left err -> return (Left ("cannot read stdin: " ++ show err))
        Right bs -> return (Right (Just bs))
  | otherwise = return (Right Nothing)

-- | The MSTG driver request carried by the parsed options.
mstgRequestOf :: Options -> MstgDriverRequest
mstgRequestOf opts =
  defaultMstgDriverRequest
    { mdrOptPasses = optOptMstg opts
    , mdrLint = optMstgLint opts
    , mdrDumpRaw = optDumpMstgRaw opts
    , mdrDump = optDumpMstg opts
    , mdrMstgOut = optMstgOut opts
    , mdrBmstgOut = optBmstgOut opts
    }

-- | Resolve the MSTG input format of one file: an explicit @-x@
-- override wins, otherwise the suffix decides. A @Left@ here is an
-- internal error (the caller classified the kind already).
resolveMstgFormat :: Options -> FilePath -> Either String InputFormat
resolveMstgFormat opts path =
  resolveInputFormat (lookup path (optXOverrides opts)) path

-- | Whether one positional input is MSTG-phase: kind @mstg@ or
-- @bmstg@ (@-@ included, resolved through its @-x@ override).
isMstgPhaseInput :: Options -> FilePath -> Bool
isMstgPhaseInput opts path = inputKindOf opts path `elem` ["mstg", "bmstg"]

-- | Write the file payloads of a driven MSTG result: @--mstg-out@ /
-- @--bmstg-out@ payloads land in their own directories, dump payloads
-- in the caller-chosen dump directory. Empty payload lists write
-- nothing (so an unrelated flag never creates stray directories).
writeMstgOutputs :: Options -> FilePath -> MstgDriveResult -> IO (Either String ())
writeMstgOutputs opts dumpDir result = do
  textRes <- writeOptDir (optMstgOut opts) (mdvMstgTextFiles result)
  case textRes of
    Left why -> return (Left why)
    Right _ -> do
      binRes <- writeOptDir (optBmstgOut opts) (mdvMstgBinaryFiles result)
      case binRes of
        Left why -> return (Left why)
        Right _ -> writeOptDir (Just dumpDir) (mdvDumpFiles result)
  where
    writeOptDir :: Maybe FilePath -> [(FilePath, BS.ByteString)] -> IO (Either String ())
    writeOptDir _ [] = return (Right ())
    writeOptDir Nothing _ = return (Right ())
    writeOptDir (Just dir) files = do
      mkResult <- try (createDirectoryIfMissing True dir) :: IO (Either IOException ())
      case mkResult of
        Left err -> return (Left ("cannot create MSTG output dir " ++ dir ++ ": " ++ show err))
        Right _ -> writeDocs dir files

-- | Drive labeled MSTG inputs (plus JSTG/Haskell inputs when the
-- pipeline is engaged) to lowered JSTG docs, writing @--mstg-out@ /
-- @--bmstg-out@ / dump artifacts. Returns the lowered
-- @(moduleName, canonicalBytes)@ docs.
driveMstgInputs
  :: Options
  -> FilePath
  -> [(FilePath, BS.ByteString, InputFormat)]
  -> IO (Either JobError [(String, BS.ByteString)])
driveMstgInputs opts dumpDir labeled =
  case driveMstgLabeled (mstgRequestOf opts) labeled of
    Left why -> return (Left (JobFailed why))
    Right result -> do
      outResult <- writeMstgOutputs opts dumpDir result
      case outResult of
        Left why -> return (Left (JobFailed why))
        Right _ -> return (Right [(mdiModule input, mdiJstgBytes input) | input <- mdvInputs result])

-- | Gather validated JSTG documents for @--jstg-out@ and
-- @-ddump-jstg@: @.hs@ files are emitted through the frontend,
-- @.jstg@ / @.jstg.json@ files are read and validated, and @-@
-- contributes the stdin bytes. Returns @fileName@-sorted
-- @(\<Module\>.jstg.json, bytes)@ pairs.
--
-- When the MSTG pipeline engages (@.mstg@\/@.bmstg@ inputs or
-- @--mstg-out@\/@--bmstg-out@\/@--opt-mstg@\/@-ddump-mstg-raw@\/
-- @-ddump-mstg@), every input instead runs through
-- 'driveMstgLabeled' (decode, fail-closed lint, selected passes,
-- lower back to JSTG) and the requested MSTG artifacts are written
-- (@--mstg-out@\/@--bmstg-out@ to their own directories, dumps to
-- @dumpDir@). Otherwise the legacy path runs byte-identically.
gatherJstgDocs :: PureEnvelopeToJarSpec -> Options -> [FilePath] -> Maybe BS.ByteString -> FilePath -> IO (Either String [(FilePath, BS.ByteString)])
gatherJstgDocs spec opts inputs mStdin dumpDir = do
  let kindOf = inputKindOf opts
  case [p | p <- inputs, p /= "-", kindOf p `notElem` ["hs", "lhs", "jstg", "mstg", "bmstg"]] of
    (bad : _) -> return (Left ("pure envelope-to-jar: unsupported input file extension: " ++ bad))
    [] -> do
      -- See Note [B3 Codegen Atoms Perf]: one kind evaluation per input.
      let (hsFiles, jstgFiles, mstgFiles) = partitionEnvelopeInputsB3 kindOf inputs
          hasMstg = any (isMstgPhaseInput opts) inputs
          engaged = mstgRequestEngaged (mstgRequestOf opts) hasMstg
      stdinDocs <- case ("-" `elem` inputs, mStdin) of
        (False, _) -> return (Right [] :: Either String [(String, BS.ByteString)])
        (True, Just bs) -> return (Right [("stdin", bs)])
        (True, Nothing) -> return (Left "pure envelope-to-jar: no stdin bytes provided for stdin")
      case stdinDocs of
        Left why -> return (Left why)
        Right stdinPairs -> do
          fileResults <- forM (jstgFiles ++ mstgFiles) $ \p -> do
            bytesResult <- try (BS.readFile p) :: IO (Either IOException BS.ByteString)
            case bytesResult of
              Left err -> return (Left ("pure envelope-to-jar: cannot read input " ++ p ++ ": " ++ show err) :: Either String (String, BS.ByteString))
              Right bs -> return (Right (p, bs))
          case sequence fileResults of
            Left why -> return (Left why)
            Right filePairs -> do
              hsResult <- if null hsFiles
                then return (Right [])
                else emitJstgForSourcesWithPure spec [(p, inputIsLhs opts p) | p <- hsFiles]
              case hsResult of
                Left why -> return (Left why)
                Right emitted
                  | not engaged -> case sequence [parseJstgStreamDocs label bs | (label, bs) <- stdinPairs ++ filePairs ++ emitted] of
                      Left why -> return (Left why)
                      Right nested -> do
                        let flat = concat nested
                            mods = [modName | (modName, _) <- flat]
                        -- See Note [HsCodegenCompileSpeed linear module checks]
                        -- in @PureSourceToJar@: 'Set'-backed duplicate test.
                        case Set.size (Set.fromList mods) == length mods of
                          False -> return (Left "pure jstg-emit: duplicate module across JSTG documents")
                          True -> return (Right (sortOn fst [(modName <.> "jstg.json", canonical) | (modName, canonical) <- flat]))
                  | otherwise -> do
                      let jstgLabeled =
                            [(label, bs, InJstg) | (label, bs) <- emitted]
                              ++ [(p, bs, InJstg) | (p, bs) <- filePairs, kindOf p == "jstg"]
                          mstgPairs = [(p, bs) | (p, bs) <- filePairs, kindOf p `elem` ["mstg", "bmstg"]]
                      case sequence [(\fmt -> (p, bs, fmt)) <$> resolveMstgFormat opts p | (p, bs) <- mstgPairs] of
                        Left why -> return (Left ("pure envelope-to-jar: cannot resolve MSTG input format: " ++ why))
                        Right mstgLabeled -> do
                          driveResult <- driveMstgInputs opts dumpDir (addStdinFormat stdinPairs (jstgLabeled ++ mstgLabeled))
                          case driveResult of
                            Left (JobFailed why) -> return (Left why)
                            Left (JobUsage why) -> return (Left why)
                            Right flat ->
                              return (Right (sortOn fst [(modName <.> "jstg.json", canonical) | (modName, canonical) <- flat]))
  where
    -- | Stdin carries no suffix: its format comes from the @-x@
    -- override alone (@-x mstg -@), defaulting to JSTG. The list
    -- comprehension above already covers file inputs.
    addStdinFormat :: [(String, BS.ByteString)] -> [(FilePath, BS.ByteString, InputFormat)] -> [(FilePath, BS.ByteString, InputFormat)]
    addStdinFormat stdinPairs labeled =
      [ (label, bs, fmt)
      | (label, bs) <- stdinPairs
      , fmt <-
          [ case (inputKindOf opts "-", resolveMstgFormat opts "-") of
              ("mstg", Right InMstg) -> InMstg
              ("bmstg", Right InBmstg) -> InBmstg
              _ -> InJstg
          ]
      ]
        ++ [entry | entry@(label, _, _) <- labeled, label /= "stdin"]

-- ------------------------------------------------------------ Cabal jvm-sources expansion

-- | The Cabal target selection carried by the parsed options.
optionsTargetSel :: Options -> CabalTargetSel
optionsTargetSel opts = CabalTargetSel
  { selTriple = optTargetTriple opts
  , selAbi = optCabalAbi opts
  , selOs = optCabalOs opts
  , selFlags = optCabalFlags opts
  }

-- | Resolve the driver target for Cabal condition evaluation from
-- the bindist program identity: @GHC_JVM_ARGV0@ when the daemon
-- forwards the client program name, otherwise @getProgName@
-- (which preserves a @jvm-unknown-java25-graal-ghc@ symlink
-- basename), falling back to the executable path. A basename
-- containing @java25-graal@ selects graal, @java25-prof@ selects
-- prof, otherwise vanilla.
resolveOptionsTarget :: Options -> IO CabalTarget
resolveOptionsTarget opts = do
  mForwarded <- lookupEnv "GHC_JVM_ARGV0"
  progResult <- try getProgName :: IO (Either IOException String)
  exeResult <- try getExecutablePath :: IO (Either IOException FilePath)
  let argv0 = case mForwarded of
        Just s | not (null s) -> s
        _ -> case progResult of
          Right prog | not (null prog) -> prog
          _ -> case exeResult of
            Right exe -> exe
            Left _ -> ""
  resolveCabalTarget (optionsTargetSel opts) argv0

-- | Expand the @.cabal@ inputs (positional @.cabal@ files plus
-- @--cabal-jvm-sources@\/@--cabal-file@ flags) into @.java@ source
-- files and @(rowPath, diskPath)@ prebuilt @.class@ pairs, where the
-- row path is the entry relative to its @.cabal@ file's directory
-- (the Java package hierarchy the entry names).
expandCabalInputs :: Options -> IO (Either String ([FilePath], [(FilePath, FilePath)]))
expandCabalInputs opts = do
  let positionalCabal = [p | p <- optSources opts, inputKindOf opts p == "cabal"]
      cabalFiles = optCabalFiles opts ++ positionalCabal
  case cabalFiles of
    [] -> return (Right ([], []))
    _ -> do
      target <- resolveOptionsTarget opts
      results <- forM cabalFiles $ \cab -> do
        entries <- resolveCabalJvmSources cab target
        case entries of
          Left why -> return (Left why :: Either String ([FilePath], String))
          Right paths -> return (Right (paths, takeDirectory cab))
      case sequence results of
        Left why -> return (Left why)
        Right nested ->
          let javaFiles =
                [ path
                | (paths, _) <- nested
                , path <- paths
                , ".java" `isSuffixOf` map toLower path
                ]
              classPairs =
                [ (rowPath base path, path)
                | (paths, base) <- nested
                , path <- paths
                , ".class" `isSuffixOf` map toLower path
                ]
          in return (Right (javaFiles, classPairs))
  where
    rowPath :: FilePath -> FilePath -> FilePath
    rowPath base disk
      | not (null base), base /= ".", (base </> "") `isPrefixOf` disk =
          drop (length base + 1) disk
      | "/" `isPrefixOf` disk = takeFileName disk
      | otherwise = disk

-- | Compile the JVM extra rows for a @-c@ or link job: @.jar@
-- inputs contribute their entries, Cabal @.class@ pairs are read at
-- their binary class paths, and @.java@ files are compiled with
-- @javac --release < -fjvm-target>@. Before invoking @javac@, all
-- accompanying prebuilt @.class@ files (Cabal and positional) are
-- staged into a temporary classpath directory at their true
-- @\<binary\>.class@ paths, and that directory (plus @.jar@ inputs,
-- directory inputs and @-fjvm-cp@ entries) joins the @javac@
-- classpath. Returns the combined rows in a deterministic order.
resolveJvmExtraRows
  :: PureEnvelopeToJarSpec
  -> Options
  -> [FilePath]
  -> [(FilePath, FilePath)]
  -> [FilePath]
  -> [FilePath]
  -> IO (Either JobError [(FilePath, BS.ByteString)])
resolveJvmExtraRows spec opts javaFiles classPairs jarInputs cpDirs = do
  jarResult <- collectJarRowsPure jarInputs
  case jarResult of
    Left why -> return (Left (JobFailed why))
    Right jarRows -> do
      classResult <- readPrebuiltClassRowsPure classPairs
      case classResult of
        Left why -> return (Left (JobFailed why))
        Right cabalClassRows -> case javaFiles of
          [] -> return (Right (jarRows ++ cabalClassRows))
          _ -> do
            dirInputs <- filterM doesDirectoryExist cpDirs
            let positionalClassFiles =
                  [ p
                  | p <- cpDirs
                  , ".class" `isSuffixOf` map toLower p
                  ]
            posResult <- readPrebuiltClassRowsPure [(p, p) | p <- positionalClassFiles]
            case posResult of
              Left why
                | null positionalClassFiles -> stageAndCompile jarRows cabalClassRows [] dirInputs
                | otherwise -> return (Left (JobFailed why))
              Right positionalRows -> stageAndCompile jarRows cabalClassRows positionalRows dirInputs
  where
    stageAndCompile jarRows cabalClassRows positionalRows dirInputs = do
      let stagingRows = cabalClassRows ++ positionalRows
      case stagingRows of
        [] -> do
          javaResult <- compileJavaSourcesPure spec (optJvmTarget opts) (optJvmCp opts)
            (jarInputs ++ dirInputs) javaFiles
          case javaResult of
            Left why -> return (Left (JobFailed why))
            Right javaRows -> return (Right (jarRows ++ cabalClassRows ++ javaRows))
        _ -> do
          stageResult <- try mintStageDir :: IO (Either IOException FilePath)
          case stageResult of
            Left err -> return (Left (JobFailed ("cannot create javac classpath stage: " ++ show err)))
            Right stageTmp -> do
              writeResult <- writeStagingRows stageTmp stagingRows
              case writeResult of
                Left why -> do
                  _ <- try (removeDirectoryRecursive stageTmp) :: IO (Either IOException ())
                  return (Left (JobFailed why))
                Right _ -> do
                  javaResult <- compileJavaSourcesPure spec (optJvmTarget opts) (optJvmCp opts)
                    (jarInputs ++ dirInputs ++ [stageTmp]) javaFiles
                  _ <- try (removeDirectoryRecursive stageTmp) :: IO (Either IOException ())
                  case javaResult of
                    Left why -> return (Left (JobFailed why))
                    Right javaRows -> return (Right (jarRows ++ cabalClassRows ++ javaRows))
    mintStageDir :: IO FilePath
    mintStageDir = do
      tmp <- getTemporaryDirectory
      (path, handle) <- openTempFile tmp "ghc-jvm-javac-cp"
      hClose handle
      removeFile path
      createDirectory path
      return path
    writeStagingRows :: FilePath -> [(FilePath, BS.ByteString)] -> IO (Either String ())
    writeStagingRows stage rows = do
      results <- forM rows $ \(rel, bytes) -> do
        case isSafeRowPath rel of
          False -> return (Left ("refuses unsafe classpath row: " ++ rel) :: Either String ())
          True -> do
            let full = stage </> rel
            mkResult <- try (createDirectoryIfMissing True (takeDirectory full)) :: IO (Either IOException ())
            case mkResult of
              Left err -> return (Left ("cannot create classpath stage dir: " ++ show err) :: Either String ())
              Right _ -> do
                wResult <- try (BS.writeFile full bytes) :: IO (Either IOException ())
                case wResult of
                  Left err -> return (Left ("cannot stage classpath row " ++ rel ++ ": " ++ show err) :: Either String ())
                  Right _ -> return (Right ())
      case [why | Left why <- results] of
        (why : _) -> return (Left why)
        [] -> return (Right ())

-- | Print the resolved @jvm-sources@ entries of
-- @--print-cabal-jvm-sources@ (one path per line) without compiling.
runPrintCabalJob :: Options -> IO (Either JobError (Maybe BS.ByteString, Bool))
runPrintCabalJob opts = case optPrintCabal opts of
  Nothing -> return (Left (JobUsage "no --print-cabal-jvm-sources file given"))
  Just cab -> do
    target <- resolveOptionsTarget opts
    result <- resolveCabalJvmSources cab target
    case result of
      Left why -> return (Left (JobFailed why))
      Right paths -> case encodeUtf8 (unlines paths) of
        Left why -> return (Left (JobFailed ("cannot encode cabal entries: " ++ why)))
        Right bytes -> return (Right (Just bytes, False))

-- | Write gathered JSTG documents into a directory.
writeDocs :: FilePath -> [(FilePath, BS.ByteString)] -> IO (Either String ())
writeDocs dir docs = do
  results <- forM docs $ \(fileName, bytes) -> do
    writeResult <- try (BS.writeFile (dir </> fileName) bytes) :: IO (Either IOException ())
    case writeResult of
      Left err -> return (Left ("cannot write " ++ (dir </> fileName) ++ ": " ++ show err) :: Either String ())
      Right _ -> return (Right ())
  case [why | Left why <- results] of
    (why : _) -> return (Left why)
    [] -> return (Right ())

-- | Write JAR bytes to @outJar@, creating parent directories as
-- needed, returning an error string on failure.
writeJarBytesEither :: FilePath -> BS.ByteString -> IO (Either String ())
writeJarBytesEither outJar content = do
  let outDir = takeDirectory outJar
  dirOk <- if outDir /= ""
    then do
      mkResult <- try (createDirectoryIfMissing True outDir) :: IO (Either IOException ())
      case mkResult of
        Left err -> return (Left ("cannot create output dir: " ++ show err))
        Right _ -> return (Right ())
    else return (Right ())
  case dirOk of
    Left why -> return (Left why)
    Right () -> do
      writeResult <- try (BS.writeFile outJar content) :: IO (Either IOException ())
      case writeResult of
        Left err -> return (Left ("cannot write " ++ outJar ++ ": " ++ show err))
        Right _ -> return (Right ())

-- ------------------------------------------------------------ Thin native launcher (-fjvm-launcher)

-- | Split @-o@ into @(jarPath, exePath)@ for @-fjvm-launcher@: a
-- @.jar@ output keeps the JAR there and strips the suffix for the
-- native stub, otherwise the JAR gains a @.jar@ suffix and the stub
-- takes the name itself. Without @-o@ the caller passes the
-- 'defaultOutputJar' (@Main.jar@), so the stub is @Main@.
launcherPaths :: FilePath -> (FilePath, FilePath)
launcherPaths outJar
  | ".jar" `isSuffixOf` outJar = (outJar, take (length outJar - 4) outJar)
  | otherwise = (outJar ++ ".jar", outJar)

-- | Escape a Haskell string for a C string literal body (the
-- surrounding quotes are added by the caller): backslashes, quotes
-- and line/tab controls gain their C escape; everything else passes
-- through byte-identical.
escapeCDef :: String -> String
escapeCDef = concatMap esc
  where
    esc '\\' = "\\\\"
    esc '"' = "\\\""
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    esc c = [c]

-- | The launcher source relative to the repository root.
launcherRel :: FilePath
launcherRel = "jvm/rts/native/ghcjvm_launcher.c"

-- BEGIN-EMBEDDED-LAUNCHER-C (generated from jvm/rts/native/ghcjvm_launcher.c; do not hand-edit)
-- | Embedded fallback of 'launcherRel' for installed standalone
-- binaries shipped without the source tree: 'findLauncherCSource'
-- stages this when the checked-in file is absent, and refuses when a
-- present file differs from it, so the two can never drift.
launcherCSource :: String
launcherCSource = unlines
  [ "// SPDX-License-Identifier: Apache-2.0"
  , "// ghcjvm_launcher.c: thin native stub for compiler-emitted executables."
  , "// The stub `<base>` beside `<base>.jar` resolves a `java` binary,"
  , "// forwards the owned TMPDIR plus baked `-optjvm` flags and runtime"
  , "// `GHC_JVM_EXTRA_JAVA_OPTS`, applies `Reexec`'s per-dimension defaults"
  , "// only when unoverridden, and `execv`s (same PID, true signal death):"
  , "//   java -Xrs -Dghcjvm.reexec.xrs=true [-Djava.io.tmpdir=...] [user opts]"
  , "//     [-Xmx1g] [-XX:ActiveProcessorCount=4] [-XX:-DontCompileHugeMethods]"
  , "//     [-XX:+UseCompactObjectHeaders] [-XX:AOTCache=<cache>]"
  , "//     [-Xlog:aot:stderr] -jar <jar> [args...]"
  , "// Shared-cache Leyden mode (Wave 19-5): with `GHC_JVM_AOT_CACHE` naming an"
  , "// existing `.aot` file (plus `GHC_JVM_SHARED_JAR` naming the shared"
  , "// RTS+boot JAR), the stub instead execs:"
  , "//   java ... [-XX:AOTCache=<cache>] -cp <shared>:<jar>"
  , "//     -Dghcjvm.app.jar=<jar> ghcjvm.rts.JarMain [args...]"
  , "// so HotSpot maps the content-hashed RTS+boot AOT cache while `JarMain`"
  , "// links user modules from the program JAR. `GHC_JVM_NO_AOT=1` (or"
  , "// `-Dghcjvm.aot=false` among baked/env opts) disables both AOT shapes"
  , "// with zero warnings. `Reexec` then sees marker plus real `-Xrs` and"
  , "// continues in process: one JVM. Bare `java -jar` keeps the double-JVM"
  , "// fallback. Cache diagnostics ride `-Xlog:aot:stderr` so a fallback"
  , "// refusal never pollutes the program's stdout. Refusals exit 5"
  , "// (`Abi.EXIT_LOAD`). No `system()`, no shell."
  , "// Build: cc -O2 -std=c11 -Wall -Wextra -Werror"
  , "//   -DGHCJVM_JAR_REL_NAME='\"prog.jar\"' [-DGHCJVM_DEFAULT_JAVA='\"/j/bin/java\"']"
  , "//   [-DGHCJVM_BAKED_ARGS='\"-Xmx512m\", ...'] ghcjvm_launcher.c -o prog"
  , "#define _POSIX_C_SOURCE 200809L"
  , "#include <ctype.h>"
  , "#include <errno.h>"
  , "#include <stdint.h>"
  , "#include <stdio.h>"
  , "#include <stdlib.h>"
  , "#include <string.h>"
  , "#include <sys/stat.h>"
  , "#include <unistd.h>"
  , "#ifdef __APPLE__"
  , "#include <mach-o/dyld.h>"
  , "#endif"
  , "#ifdef PATH_MAX"
  , "#define LAUNCHER_PATH_MAX PATH_MAX"
  , "#else"
  , "#define LAUNCHER_PATH_MAX 4096"
  , "#endif"
  , "#define LAUNCHER_EXIT_LOAD 5"
  , "enum { MAX_USER_TOKENS = 1024 };"
  , "#ifndef GHCJVM_JAR_REL_NAME"
  , "#define GHCJVM_JAR_REL_NAME \"\""
  , "#endif"
  , "#ifndef GHCJVM_DEFAULT_JAVA"
  , "#define GHCJVM_DEFAULT_JAVA \"\""
  , "#endif"
  , "// Baked `-optjvm` flags with exact per-flag boundaries: the driver passes"
  , "// `-DGHCJVM_BAKED_ARGS='\"flag1\", \"flag2\",'` (each flag one C string"
  , "// literal, C-escaped, with a trailing comma; empty when no flags were"
  , "// given). The array below is always NULL-terminated and is never re-split"
  , "// on whitespace, so an embedded space survives inside a single JVM flag."
  , "#ifndef GHCJVM_BAKED_ARGS"
  , "#define GHCJVM_BAKED_ARGS /* empty */"
  , "#endif"
  , "static const char *const GHCJVM_BAKED_ARGV[] = { GHCJVM_BAKED_ARGS NULL };"
  , "static void die(const char *msg) {"
  , "  fprintf(stderr, \"ghcjvm-launcher: %s\\n\", msg != NULL ? msg : \"fatal error\");"
  , "  exit(LAUNCHER_EXIT_LOAD);"
  , "}"
  , "static int starts_with(const char *s, const char *prefix) {"
  , "  return strncmp(s, prefix, strlen(prefix)) == 0;"
  , "}"
  , "static int is_blank(const char *s) {"
  , "  for (; *s != '\\0'; s++) {"
  , "    if (!isspace((unsigned char)*s)) {"
  , "      return 0;"
  , "    }"
  , "  }"
  , "  return 1;"
  , "}"
  , "static int is_exec_file(const char *path) {"
  , "  struct stat st;"
  , "  if (path == NULL || *path == '\\0' || stat(path, &st) != 0) {"
  , "    return 0;"
  , "  }"
  , "  return S_ISREG(st.st_mode) && access(path, X_OK) == 0;"
  , "}"
  , "// 0 on success, -1 when `src` does not fit."
  , "static int copy_bounded(char *dst, size_t cap, const char *src) {"
  , "  size_t len = strlen(src);"
  , "  if (cap == 0 || len >= cap) {"
  , "    return -1;"
  , "  }"
  , "  memcpy(dst, src, len + 1);"
  , "  return 0;"
  , "}"
  , "// PATH search (empty components mean \".\", as with execvp)."
  , "static int search_path(const char *name, char *buf, size_t cap) {"
  , "  const char *env = getenv(\"PATH\");"
  , "  const char *p = env != NULL ? env : \"\";"
  , "  for (;;) {"
  , "    const char *colon = strchr(p, ':');"
  , "    size_t len = colon != NULL ? (size_t)(colon - p) : strlen(p);"
  , "    char cand[LAUNCHER_PATH_MAX];"
  , "    int n;"
  , "    if (len == 0) {"
  , "      n = snprintf(cand, sizeof cand, \"./%s\", name);"
  , "    } else if (len < sizeof cand) {"
  , "      char dir[LAUNCHER_PATH_MAX];"
  , "      memcpy(dir, p, len);"
  , "      dir[len] = '\\0';"
  , "      n = snprintf(cand, sizeof cand, \"%s/%s\", dir, name);"
  , "    } else {"
  , "      n = -1; // Skip overlong components, never truncate."
  , "    }"
  , "    if (n >= 0 && (size_t)n < sizeof cand && is_exec_file(cand)) {"
  , "      return copy_bounded(buf, cap, cand) == 0;"
  , "    }"
  , "    if (colon == NULL) {"
  , "      return 0;"
  , "    }"
  , "    p = colon + 1;"
  , "  }"
  , "}"
  , "static void absolutize_cwd(char *buf, size_t cap) {"
  , "  char cwd[LAUNCHER_PATH_MAX];"
  , "  char joined[LAUNCHER_PATH_MAX];"
  , "  int n;"
  , "  if (buf[0] == '/') {"
  , "    return;"
  , "  }"
  , "  if (getcwd(cwd, sizeof cwd) == NULL) {"
  , "    die(\"cannot read working directory\");"
  , "  }"
  , "  n = snprintf(joined, sizeof joined, \"%s/%s\", cwd, buf);"
  , "  if (n < 0 || (size_t)n >= sizeof joined || copy_bounded(buf, cap, joined) != 0) {"
  , "    die(\"own executable path too long\");"
  , "  }"
  , "}"
  , "// Best-effort own path: macOS dyld, /proc/self/exe on Linux, argv[0]."
  , "static void exe_path_into(char *buf, size_t cap, const char *argv0) {"
  , "#ifdef __APPLE__"
  , "  {"
  , "    uint32_t size = (uint32_t)cap;"
  , "    if (_NSGetExecutablePath(buf, &size) == 0) {"
  , "      absolutize_cwd(buf, cap);"
  , "      return;"
  , "    }"
  , "  }"
  , "#endif"
  , "#ifdef __linux__"
  , "  {"
  , "    ssize_t n = readlink(\"/proc/self/exe\", buf, cap - 1);"
  , "    if (n > 0 && (size_t)n < cap - 1) {"
  , "      buf[n] = '\\0';"
  , "      return;"
  , "    }"
  , "  }"
  , "#endif"
  , "  if (argv0 != NULL && *argv0 != '\\0') {"
  , "    if (strchr(argv0, '/') != NULL) {"
  , "      if (copy_bounded(buf, cap, argv0) != 0) {"
  , "        die(\"own executable path too long\");"
  , "      }"
  , "      absolutize_cwd(buf, cap);"
  , "      return;"
  , "    }"
  , "    if (search_path(argv0, buf, cap)) {"
  , "      absolutize_cwd(buf, cap);"
  , "      return;"
  , "    }"
  , "  }"
  , "  die(\"cannot resolve own executable path\");"
  , "}"
  , "static void jar_path_into(char *buf, size_t cap, const char *argv0) {"
  , "  char exe[LAUNCHER_PATH_MAX];"
  , "  char *slash;"
  , "  int n;"
  , "  if (GHCJVM_JAR_REL_NAME[0] == '\\0' || strchr(GHCJVM_JAR_REL_NAME, '/') != NULL) {"
  , "    die(\"bad baked jar name (empty or not a basename)\");"
  , "  }"
  , "  exe_path_into(exe, sizeof exe, argv0);"
  , "  slash = strrchr(exe, '/');"
  , "  if (slash == NULL) {"
  , "    n = snprintf(buf, cap, \"%s\", GHCJVM_JAR_REL_NAME);"
  , "  } else if (slash == exe) {"
  , "    n = snprintf(buf, cap, \"/%s\", GHCJVM_JAR_REL_NAME);"
  , "  } else {"
  , "    *slash = '\\0';"
  , "    n = snprintf(buf, cap, \"%s/%s\", exe, GHCJVM_JAR_REL_NAME);"
  , "  }"
  , "  if (n < 0 || (size_t)n >= cap) {"
  , "    die(\"companion jar path too long\");"
  , "  }"
  , "}"
  , "// GHC_JVM_JAVA, $JAVA_HOME/bin/java, compile-time default, PATH."
  , "static int find_java_into(char *buf, size_t cap) {"
  , "  const char *override = getenv(\"GHC_JVM_JAVA\");"
  , "  const char *home = getenv(\"JAVA_HOME\");"
  , "  char cand[LAUNCHER_PATH_MAX];"
  , "  int n;"
  , "  if (override != NULL && is_exec_file(override)) {"
  , "    return copy_bounded(buf, cap, override) == 0;"
  , "  }"
  , "  if (home != NULL && *home != '\\0') {"
  , "    n = snprintf(cand, sizeof cand, \"%s/bin/java\", home);"
  , "    if (n >= 0 && (size_t)n < sizeof cand && is_exec_file(cand)) {"
  , "      return copy_bounded(buf, cap, cand) == 0;"
  , "    }"
  , "  }"
  , "  if (GHCJVM_DEFAULT_JAVA[0] != '\\0' && is_exec_file(GHCJVM_DEFAULT_JAVA)) {"
  , "    return copy_bounded(buf, cap, GHCJVM_DEFAULT_JAVA) == 0;"
  , "  }"
  , "  return search_path(\"java\", buf, cap);"
  , "}"
  , "static size_t count_tokens(const char *s) {"
  , "  size_t n = 0;"
  , "  int in_token = 0;"
  , "  for (; *s != '\\0'; s++) {"
  , "    if (isspace((unsigned char)*s)) {"
  , "      in_token = 0;"
  , "    } else if (!in_token) {"
  , "      in_token = 1;"
  , "      n++;"
  , "    }"
  , "  }"
  , "  return n;"
  , "}"
  , "// In-place whitespace split; (size_t)-1 when `out` overflows."
  , "static size_t split_tokens(char *s, char **out, size_t outcap) {"
  , "  size_t n = 0;"
  , "  int in_token = 0;"
  , "  for (; *s != '\\0'; s++) {"
  , "    if (isspace((unsigned char)*s)) {"
  , "      *s = '\\0';"
  , "      in_token = 0;"
  , "    } else if (!in_token) {"
  , "      in_token = 1;"
  , "      if (n >= outcap) {"
  , "        return (size_t)-1;"
  , "      }"
  , "      out[n++] = s;"
  , "    }"
  , "  }"
  , "  return n;"
  , "}"
  , "static char *dup_or_die(const char *s) {"
  , "  size_t len = strlen(s);"
  , "  char *copy = (char *)malloc(len + 1);"
  , "  if (copy == NULL) {"
  , "    die(\"out of memory\");"
  , "  }"
  , "  memcpy(copy, s, len + 1);"
  , "  return copy;"
  , "}"
  , "// Baked `-optjvm` element count (the array is NULL-terminated)."
  , "static size_t baked_argc(void) {"
  , "  size_t n = 0;"
  , "  while (GHCJVM_BAKED_ARGV[n] != NULL) {"
  , "    n++;"
  , "  }"
  , "  return n;"
  , "}"
  , "// Overflow-checked addition for the `child_argv` capacity."
  , "static size_t checked_add(size_t a, size_t b) {"
  , "  if (a > SIZE_MAX - b) {"
  , "    die(\"argument list too long\");"
  , "  }"
  , "  return a + b;"
  , "}"
  , "// Bounds-checked push: every store verifies `*k < cap` first."
  , "static void push_arg(char **vec, size_t cap, size_t *k, char *arg) {"
  , "  if (*k >= cap) {"
  , "    die(\"argument list too long\");"
  , "  }"
  , "  vec[(*k)++] = arg;"
  , "}"
  , "// `-Xmx<digits>[unit]` (Reexec SIZE_FLAG heap shape; -Xms never counts)."
  , "static int is_xmx_cap(const char *t) {"
  , "  const char *p = t + 4;"
  , "  if (!starts_with(t, \"-Xmx\") || !isdigit((unsigned char)*p)) {"
  , "    return 0;"
  , "  }"
  , "  while (isdigit((unsigned char)*p)) {"
  , "    p++;"
  , "  }"
  , "  if (*p == '\\0') {"
  , "    return 1;"
  , "  }"
  , "  return (*p == 'k' || *p == 'K' || *p == 'm' || *p == 'M' || *p == 'g' ||"
  , "          *p == 'G' || *p == 't' || *p == 'T') &&"
  , "      p[1] == '\\0';"
  , "}"
  , "// Wave 19-5 shared Leyden `-XX:AOTCache` (Reexec AOT contract): `1`,"
  , "// `true` or `yes` (ASCII case-insensitive, blank-padded tolerated)."
  , "static int is_no_aot_env(const char *v) {"
  , "  const char *p;"
  , "  char lower[16];"
  , "  size_t n = 0;"
  , "  size_t i;"
  , "  if (v == NULL) {"
  , "    return 0;"
  , "  }"
  , "  while (*v == ' ' || *v == '\\t') {"
  , "    v++;"
  , "  }"
  , "  p = v + strlen(v);"
  , "  while (p > v && (p[-1] == ' ' || p[-1] == '\\t')) {"
  , "    p--;"
  , "  }"
  , "  if ((size_t)(p - v) >= sizeof lower) {"
  , "    return 0;"
  , "  }"
  , "  for (i = 0; v + i < (const char *)p; i++) {"
  , "    char c = v[i];"
  , "    lower[n++] = (c >= 'A' && c <= 'Z') ? (char)(c + 32) : c;"
  , "  }"
  , "  lower[n] = '\\0';"
  , "  return strcmp(lower, \"1\") == 0 || strcmp(lower, \"true\") == 0 ||"
  , "      strcmp(lower, \"yes\") == 0;"
  , "}"
  , ""
  , "// Wave 19-5: strict single-token `.aot` cache path (mirrors"
  , "// Reexec.allowlistedAotPathFlag): 1..4096 chars, `.aot` suffix, no `..`,"
  , "// no whitespace/control, no shell metacharacters (including `=`)."
  , "static int is_valid_aot_path(const char *p) {"
  , "  size_t len;"
  , "  size_t i;"
  , "  static const char bad[] = \";|&$`'\\\"\\\\(){}[]<>*?!~#^=\";"
  , "  if (p == NULL || *p == '\\0') {"
  , "    return 0;"
  , "  }"
  , "  len = strlen(p);"
  , "  if (len > 4096 || len <= 4 || strcmp(p + len - 4, \".aot\") != 0) {"
  , "    return 0;"
  , "  }"
  , "  if (strstr(p, \"..\") != NULL) {"
  , "    return 0;"
  , "  }"
  , "  for (i = 0; i < len; i++) {"
  , "    unsigned char c = (unsigned char)p[i];"
  , "    if (c <= 0x20 || c == 0x7f) {"
  , "      return 0;"
  , "    }"
  , "    if (strchr(bad, (char)c) != NULL) {"
  , "      return 0;"
  , "    }"
  , "  }"
  , "  return 1;"
  , "}"
  , ""
  , "static int is_regular_file(const char *path) {"
  , "  struct stat st;"
  , "  if (path == NULL || *path == '\\0' || stat(path, &st) != 0) {"
  , "    return 0;"
  , "  }"
  , "  return S_ISREG(st.st_mode);"
  , "}"
  , ""
  , "// `-XX:MaxRAMPercentage=<0..100]` (Reexec allowlisted range)."
  , "static int is_ram_pct_cap(const char *t) {"
  , "  const char *p;"
  , "  double v;"
  , "  if (!starts_with(t, \"-XX:MaxRAMPercentage=\")) {"
  , "    return 0;"
  , "  }"
  , "  p = t + strlen(\"-XX:MaxRAMPercentage=\");"
  , "  if (!isdigit((unsigned char)*p)) {"
  , "    return 0;"
  , "  }"
  , "  while (isdigit((unsigned char)*p)) {"
  , "    p++;"
  , "  }"
  , "  if (*p == '.') {"
  , "    if (!isdigit((unsigned char)*++p)) {"
  , "      return 0;"
  , "    }"
  , "    while (isdigit((unsigned char)*p)) {"
  , "      p++;"
  , "    }"
  , "  }"
  , "  if (*p != '\\0') {"
  , "    return 0;"
  , "  }"
  , "  v = strtod(t + strlen(\"-XX:MaxRAMPercentage=\"), NULL);"
  , "  return v > 0.0 && v <= 100.0;"
  , "}"
  , "// `-XX:ActiveProcessorCount=<1..>`."
  , "static int is_cpu_cap(const char *t) {"
  , "  const char *p;"
  , "  if (!starts_with(t, \"-XX:ActiveProcessorCount=\")) {"
  , "    return 0;"
  , "  }"
  , "  p = t + strlen(\"-XX:ActiveProcessorCount=\");"
  , "  if (*p < '1' || *p > '9') {"
  , "    return 0;"
  , "  }"
  , "  for (p++; *p != '\\0'; p++) {"
  , "    if (!isdigit((unsigned char)*p)) {"
  , "      return 0;"
  , "    }"
  , "  }"
  , "  return 1;"
  , "}"
  , "int main(int argc, char *argv[]) {"
  , "  char jar[LAUNCHER_PATH_MAX];"
  , "  char java[LAUNCHER_PATH_MAX];"
  , "  char *user_toks[MAX_USER_TOKENS];"
  , "  char **child_argv;"
  , "  const char *env_opts = getenv(\"GHC_JVM_EXTRA_JAVA_OPTS\");"
  , "  const char *tmpdir = getenv(\"TMPDIR\");"
  , "  const char *aot_cache_env = getenv(\"GHC_JVM_AOT_CACHE\");"
  , "  const char *shared_jar_env = getenv(\"GHC_JVM_SHARED_JAR\");"
  , "  char *env_copy;"
  , "  size_t baked_count;"
  , "  size_t env_count;"
  , "  size_t n_extra;"
  , "  size_t cap;"
  , "  size_t prog_count;"
  , "  size_t k = 0;"
  , "  size_t i;"
  , "  int want_tmpdir = 0;"
  , "  int want_heap = 1;"
  , "  int want_cpu = 1;"
  , "  int want_huge = 1;"
  , "  int want_compact = 1;"
  , "  int aot_disabled = 0;"
  , "  int explicit_aot = 0;"
  , "  int explicit_xlog = 0;"
  , "  int want_aot = 0;"
  , "  int want_shared = 0;"
  , "  int n;"
  , "  struct stat jar_st;"
  , "  static char aot_flag[LAUNCHER_PATH_MAX + 32];"
  , "  static char cp_value[2 * LAUNCHER_PATH_MAX + 2];"
  , "  static char app_jar_flag[LAUNCHER_PATH_MAX + 32];"
  , "  static const char jar_main_class[] = \"ghcjvm.rts.JarMain\";"
  , "  static const char aot_log_flag[] = \"-Xlog:aot:stderr\";"
  , "  if (argc < 1 || argv == NULL || argv[0] == NULL) {"
  , "    die(\"no argv[0]\");"
  , "  }"
  , "  if (env_opts == NULL) {"
  , "    env_opts = \"\";"
  , "  }"
  , "  baked_count = baked_argc();"
  , "  env_count = count_tokens(env_opts);"
  , "  if (env_count > MAX_USER_TOKENS) {"
  , "    die(\"too many JVM options (GHC_JVM_EXTRA_JAVA_OPTS)\");"
  , "  }"
  , "  env_copy = dup_or_die(env_opts);"
  , "  if (split_tokens(env_copy, user_toks, MAX_USER_TOKENS) == (size_t)-1) {"
  , "    die(\"too many JVM options (GHC_JVM_EXTRA_JAVA_OPTS)\");"
  , "  }"
  , "  if (baked_count > SIZE_MAX - env_count) {"
  , "    die(\"too many JVM options (baked plus GHC_JVM_EXTRA_JAVA_OPTS)\");"
  , "  }"
  , "  n_extra = baked_count + env_count;"
  , "  jar_path_into(jar, sizeof jar, argv[0]);"
  , "  if (stat(jar, &jar_st) != 0 || !S_ISREG(jar_st.st_mode)) {"
  , "    fprintf(stderr, \"ghcjvm-launcher: companion jar not found: %s\\n\", jar);"
  , "    exit(LAUNCHER_EXIT_LOAD);"
  , "  }"
  , "  if (!find_java_into(java, sizeof java)) {"
  , "    fprintf(stderr,"
  , "            \"ghcjvm-launcher: no executable java found \""
  , "            \"(GHC_JVM_JAVA, $JAVA_HOME/bin/java, default, PATH)\\n\");"
  , "    exit(LAUNCHER_EXIT_LOAD);"
  , "  }"
  , "  for (i = 0; i < n_extra; i++) {"
  , "    const char *t ="
  , "        i < baked_count ? GHCJVM_BAKED_ARGV[i] : user_toks[i - baked_count];"
  , "    if (is_xmx_cap(t) || is_ram_pct_cap(t)) {"
  , "      want_heap = 0;"
  , "    }"
  , "    if (is_cpu_cap(t)) {"
  , "      want_cpu = 0;"
  , "    }"
  , "    if (strstr(t, \"DontCompileHugeMethods\") != NULL) {"
  , "      want_huge = 0;"
  , "    }"
  , "    if (strstr(t, \"UseCompactObjectHeaders\") != NULL) {"
  , "      want_compact = 0;"
  , "    }"
  , "    if (starts_with(t, \"-Djava.io.tmpdir=\")) {"
  , "      want_tmpdir = -1;"
  , "    }"
  , "    if (strcmp(t, \"-Dghcjvm.aot=false\") == 0) {"
  , "      aot_disabled = 1;"
  , "    }"
  , "    if (starts_with(t, \"-XX:AOTCache=\")) {"
  , "      explicit_aot = 1;"
  , "    }"
  , "    if (starts_with(t, \"-Xlog\")) {"
  , "      explicit_xlog = 1;"
  , "    }"
  , "  }"
  , "  if (is_no_aot_env(getenv(\"GHC_JVM_NO_AOT\"))) {"
  , "    aot_disabled = 1;"
  , "  }"
  , "  // Wave 19-5 shared Leyden mode: an explicit baked/env -XX:AOTCache="
  , "  // wins over GHC_JVM_AOT_CACHE (never duplicated); otherwise the env"
  , "  // cache applies only when it is a valid existing .aot file. The"
  , "  // -cp shared:program shape additionally needs GHC_JVM_SHARED_JAR to"
  , "  // name an existing regular file. Every miss falls back silently"
  , "  // (zero warnings) to the plain -jar launch below."
  , "  if (!aot_disabled && !explicit_aot && is_valid_aot_path(aot_cache_env) &&"
  , "      is_regular_file(aot_cache_env)) {"
  , "    want_aot = 1;"
  , "    n = snprintf(aot_flag, sizeof aot_flag, \"-XX:AOTCache=%s\", aot_cache_env);"
  , "    if (n < 0 || (size_t)n >= sizeof aot_flag) {"
  , "      want_aot = 0;"
  , "    }"
  , "  }"
  , "  if (want_aot && shared_jar_env != NULL && shared_jar_env[0] != '\\0' &&"
  , "      !is_blank(shared_jar_env) && is_regular_file(shared_jar_env)) {"
  , "    n = snprintf(cp_value, sizeof cp_value, \"%s:%s\", shared_jar_env, jar);"
  , "    if (n >= 0 && (size_t)n < sizeof cp_value) {"
  , "      n = snprintf(app_jar_flag, sizeof app_jar_flag, \"-Dghcjvm.app.jar=%s\", jar);"
  , "      if (n >= 0 && (size_t)n < sizeof app_jar_flag) {"
  , "        want_shared = 1;"
  , "      }"
  , "    }"
  , "  }"
  , "  // Owned TMPDIR forwarding (mirrors Reexec.orOwnedTmpDir): an absolute"
  , "  // non-blank TMPDIR wins unless -Djava.io.tmpdir= was set explicitly."
  , "  if (want_tmpdir == 0 && tmpdir != NULL && tmpdir[0] == '/' &&"
  , "      !is_blank(tmpdir)) {"
  , "    want_tmpdir = 1;"
  , "  }"
  , "  // Fixed slots: java, -Xrs, marker, tmpdir?, heap?, cpu?, huge?,"
  , "  // compact?, aot?, then -jar+jar (2) or -cp+cpval+appjar+main (4) — 17"
  , "  // headroom covers every combination — plus baked/env extras, program"
  , "  // args, and the terminating NULL. Overflow-checked, heap-allocated, so"
  , "  // an arbitrary program argc can never smash a fixed stack array."
  , "  prog_count = (argc > 1) ? (size_t)(argc - 1) : 0;"
  , "  cap = checked_add(17, n_extra);"
  , "  cap = checked_add(cap, prog_count);"
  , "  cap = checked_add(cap, 1);"
  , "  child_argv = (char **)calloc(cap, sizeof *child_argv);"
  , "  if (child_argv == NULL) {"
  , "    die(\"out of memory\");"
  , "  }"
  , "  push_arg(child_argv, cap, &k, java);"
  , "  push_arg(child_argv, cap, &k, \"-Xrs\");"
  , "  push_arg(child_argv, cap, &k, \"-Dghcjvm.reexec.xrs=true\");"
  , "  if (want_tmpdir == 1) {"
  , "    static char tmpdir_flag[LAUNCHER_PATH_MAX + 32];"
  , "    n = snprintf(tmpdir_flag, sizeof tmpdir_flag, \"-Djava.io.tmpdir=%s\","
  , "                 tmpdir);"
  , "    if (n < 0 || (size_t)n >= sizeof tmpdir_flag) {"
  , "      die(\"TMPDIR too long\");"
  , "    }"
  , "    push_arg(child_argv, cap, &k, tmpdir_flag);"
  , "  }"
  , "  for (i = 0; i < baked_count; i++) {"
  , "    push_arg(child_argv, cap, &k, (char *)GHCJVM_BAKED_ARGV[i]);"
  , "  }"
  , "  for (i = 0; i < env_count; i++) {"
  , "    push_arg(child_argv, cap, &k, user_toks[i]);"
  , "  }"
  , "  if (want_heap) {"
  , "    push_arg(child_argv, cap, &k, \"-Xmx1g\");"
  , "  }"
  , "  if (want_cpu) {"
  , "    push_arg(child_argv, cap, &k, \"-XX:ActiveProcessorCount=4\");"
  , "  }"
  , "  if (want_huge) {"
  , "    push_arg(child_argv, cap, &k, \"-XX:-DontCompileHugeMethods\");"
  , "  }"
  , "  if (want_compact) {"
  , "    push_arg(child_argv, cap, &k, \"-XX:+UseCompactObjectHeaders\");"
  , "  }"
  , "  if (want_aot) {"
  , "    push_arg(child_argv, cap, &k, aot_flag);"
  , "    // Cache diagnostics to stderr: a graceful-fallback refusal must never"
  , "    // pollute the program's byte-exact stdout. An explicit -Xlog owns the"
  , "    // logging configuration instead (never duplicated)."
  , "    if (!explicit_xlog) {"
  , "      push_arg(child_argv, cap, &k, (char *)aot_log_flag);"
  , "    }"
  , "  }"
  , "  if (want_shared) {"
  , "    push_arg(child_argv, cap, &k, \"-cp\");"
  , "    push_arg(child_argv, cap, &k, cp_value);"
  , "    push_arg(child_argv, cap, &k, app_jar_flag);"
  , "    push_arg(child_argv, cap, &k, (char *)jar_main_class);"
  , "  } else {"
  , "    push_arg(child_argv, cap, &k, \"-jar\");"
  , "    push_arg(child_argv, cap, &k, jar);"
  , "  }"
  , "  for (i = 1; i < (size_t)argc; i++) {"
  , "    push_arg(child_argv, cap, &k, argv[i]);"
  , "  }"
  , "  push_arg(child_argv, cap, &k, NULL);"
  , "  execv(java, child_argv);"
  , "  fprintf(stderr, \"ghcjvm-launcher: execv failed for %s: %s\\n\", java,"
  , "          strerror(errno));"
  , "  exit(LAUNCHER_EXIT_LOAD);"
  , "  return LAUNCHER_EXIT_LOAD;"
  , "}"
  ]
-- END-EMBEDDED-LAUNCHER-C

-- | Locate the launcher source: the checked-in file found by walking
-- up from the executable and working directories, else the embedded
-- fallback staged into a temporary file. A checked-in file that
-- differs from the embedded fallback refuses loudly so the two can
-- never drift. Returns the path and whether it is staged (needs
-- cleanup after the compile).
findLauncherCSource :: IO (Either String (FilePath, Bool))
findLauncherCSource = do
  exeResult <- try getExecutablePath :: IO (Either IOException FilePath)
  cwd <- getCurrentDirectory
  let starts = case exeResult of
        Right exe -> [takeDirectory exe, cwd]
        Left _ -> [cwd]
  found <- findFrom starts
  case found of
    Just src -> do
      bytesResult <- try (BS.readFile src) :: IO (Either IOException BS.ByteString)
      case bytesResult of
        Left err -> return (Left ("cannot read launcher source " ++ src ++ ": " ++ show err))
        Right bs -> case decodeNameBytes bs of
          Left why -> return (Left ("cannot decode launcher source " ++ src ++ ": " ++ why))
          Right content
            | content == launcherCSource -> return (Right (src, False))
            | otherwise -> return (Left ("launcher source mismatch: " ++ src ++ " differs from the embedded fallback (sync them)"))
    Nothing -> do
      tmp <- getTemporaryDirectory
      stageResult <- try (stageEmbedded tmp) :: IO (Either IOException FilePath)
      case stageResult of
        Left err -> return (Left ("cannot stage embedded launcher source: " ++ show err))
        Right path -> return (Right (path, True))
  where
    findFrom :: [FilePath] -> IO (Maybe FilePath)
    findFrom [] = return Nothing
    findFrom (start : rest) = do
      hit <- walkUp start launcherRel
      case hit of
        Just root -> return (Just (root </> launcherRel))
        Nothing -> findFrom rest
    stageEmbedded :: FilePath -> IO FilePath
    stageEmbedded tmp = do
      (path, handle) <- openTempFile tmp "ghcjvm_launcher.c"
      hClose handle
      writeFile path launcherCSource
      return path

-- | Locate the C compiler for the stub: @CC@ wins, then the frontend
-- tools @clang@, then @cc@ on @PATH@.
findLauncherCC :: PureEnvelopeToJarSpec -> IO (Either String FilePath)
findLauncherCC spec = do
  mCC <- lookupEnv "CC"
  case mCC of
    Just cc | not (null (trim cc)) -> return (Right (trim cc))
    _ -> do
      let cand = petjFrontendToolsDir spec </> "clang"
      hasClang <- doesFileExist cand
      if hasClang
        then return (Right cand)
        else do
          mCc <- findExecutable "cc"
          case mCc of
            Just cc -> return (Right cc)
            Nothing -> return (Left "cannot locate a C compiler for -fjvm-launcher (CC unset, no clang in the frontend tools directory and no cc on PATH)")

-- | Compile the thin native stub for an already-linked JAR: bakes the
-- JAR basename plus any @-optjvm@ flags, then @cc -O2 -std=c11
-- -Wall -Wextra -Werror -o <exePath>@. Each @-optjvm@ flag becomes one
-- @GHCJVM_BAKED_ARGV@ element (C string literals, trailing comma, never
-- re-split on whitespace). The default @-o@ output is byte-identical pure
-- JAR; only the stub is new.
buildThinLauncher :: PureEnvelopeToJarSpec -> Options -> FilePath -> FilePath -> IO (Either JobError ())
buildThinLauncher spec opts jarPath exePath
  | null (takeFileName jarPath) =
      return (Left (JobUsage "-fjvm-launcher needs a file -o (not a directory)"))
  | otherwise = do
      absExeResult <- try (makeAbsolute exePath) :: IO (Either IOException FilePath)
      case absExeResult of
        Left err -> return (Left (JobFailed ("cannot resolve launcher output path: " ++ show err)))
        Right absExe -> do
          srcResult <- findLauncherCSource
          case srcResult of
            Left why -> return (Left (JobFailed why))
            Right (cSrc, staged) -> do
              ccResult <- findLauncherCC spec
              case ccResult of
                Left why -> do
                  cleanupStaged staged cSrc
                  return (Left (JobFailed why))
                Right ccExe -> do
                  mDefJava <- lookupEnv "GHCJVM_DEFAULT_JAVA"
                  let defJavaArgs = case mDefJava of
                        Just s | not (null (trim s)) ->
                          ["-DGHCJVM_DEFAULT_JAVA=\"" ++ escapeCDef (trim s) ++ "\""]
                        _ -> []
                      bakedArgs = case optOptJvm opts of
                        [] -> []
                        flags ->
                          [ "-DGHCJVM_BAKED_ARGS="
                            ++ intercalate ", " (map (\f -> "\"" ++ escapeCDef f ++ "\"") flags)
                            ++ ","
                          ]
                      cArgs =
                        [ cSrc, "-O2", "-std=c11", "-Wall", "-Wextra", "-Werror"
                        , "-DGHCJVM_JAR_REL_NAME=\"" ++ escapeCDef (takeFileName jarPath) ++ "\""
                        ] ++ bakedArgs ++ defJavaArgs ++ ["-o", absExe]
                  mkResult <- try (createDirectoryIfMissing True (exeDir absExe)) :: IO (Either IOException ())
                  case mkResult of
                    Left err -> do
                      cleanupStaged staged cSrc
                      return (Left (JobFailed ("cannot create launcher output dir: " ++ show err)))
                    Right _ -> do
                      oldPath <- lookupEnv "PATH"
                      let combined = case oldPath of
                            Just parent | not (null parent) ->
                              petjFrontendToolsDir spec ++ ":" ++ parent
                            _ -> petjFrontendToolsDir spec
                          cp = (Process.proc ccExe cArgs)
                            { Process.env = Just [("PATH", combined)]
                            , Process.cwd = Just (exeDir absExe)
                            , Process.close_fds = True
                            }
                      procResult <- try (Process.readCreateProcessWithExitCode cp "") ::
                        IO (Either IOException (ExitCode, String, String))
                      cleanupStaged staged cSrc
                      case procResult of
                        Left err -> return (Left (JobFailed ("launcher C compilation failed to spawn: " ++ show err)))
                        Right (ExitSuccess, _, _) -> do
                          exeExists <- doesFileExist absExe
                          case exeExists of
                            True -> return (Right ())
                            False -> return (Left (JobFailed ("launcher C compilation produced no stub at " ++ absExe)))
                        Right (_, _, errText) ->
                          return (Left (JobFailed ("launcher C compilation failed: " ++ errText)))
  where
    exeDir :: FilePath -> FilePath
    exeDir path = case takeDirectory path of
      "" -> "."
      dir -> dir
    cleanupStaged :: Bool -> FilePath -> IO ()
    cleanupStaged False _ = return ()
    cleanupStaged True path = do
      _ <- try (removeFile path) :: IO (Either IOException ())
      return ()

-- ------------------------------------------------------------ -E preprocessing stop

-- | Translate driver preprocessor tokens to direct @clang -E@
-- arguments: @-optP@ prefixes are stripped (their payload already
-- names a preprocessor argument), and a stray @-cpp@ never reaches
-- the preprocessor.
toCppArgs :: [String] -> [String]
toCppArgs [] = []
toCppArgs ("-optP" : val : rest) = val : toCppArgs rest
toCppArgs ("-cpp" : rest) = toCppArgs rest
toCppArgs (tok : rest)
  | "-optP" `isPrefixOf` tok = drop 5 tok : toCppArgs rest
  | otherwise = tok : toCppArgs rest

-- | Locate the C preprocessor: the recorded frontend @clang@ first,
-- then @cc@ on @PATH@.
findPreprocessor :: FilePath -> IO (Either String FilePath)
findPreprocessor toolsDir = do
  let cand = toolsDir </> "clang"
  hasClang <- doesFileExist cand
  if hasClang
    then return (Right cand)
    else do
      mCc <- findExecutable "cc"
      case mCc of
        Just cc -> return (Right cc)
        Nothing -> return (Left "cannot locate a C preprocessor (no clang in the frontend tools directory and no cc on PATH)")

-- | Run the C preprocessor over already-unliterated Haskell source
-- text with the target predicates (@-Djvm_HOST_ARCH=1@,
-- @-Djava25_HOST_OS=1@) plus the caller @-I@/@-D@/@-U@/@-optP@
-- flags. @srcPath@ locates the source file (its directory is
-- prepended to the @-I@ search path so @#include "local.h"@ beside
-- the source resolves) and @clientCwd@ resolves relative @-I@
-- directories. Both stages run through owned temporary files, so no
-- pipe deadlock is possible; the stage directory is removed
-- afterwards. @-traditional-cpp@ keeps @//@ from ever lexing as a
-- C99 comment, so operators like @xs // [...]@ survive.
runCPreprocessor
  :: PureEnvelopeToJarSpec -> Options -> FilePath -> FilePath -> String -> IO (Either String String)
runCPreprocessor spec opts srcPath clientCwd content = do
  cppResult <- findPreprocessor (petjFrontendToolsDir spec)
  case cppResult of
    Left why -> return (Left why)
    Right cppExe -> do
      absPathResult <- try (makeAbsolute (resolveClientPath clientCwd srcPath)) :: IO (Either IOException FilePath)
      case absPathResult of
        Left err -> return (Left ("cannot resolve source path: " ++ show err))
        Right absSrcPath -> do
          absIncResults <- forM (optIncludes opts) $ \dir -> do
            absResult <- try (makeAbsolute (resolveClientPath clientCwd dir)) :: IO (Either IOException FilePath)
            case absResult of
              Left err -> return (Left ("cannot resolve include dir: " ++ show err))
              Right absDir -> return (Right absDir)
          case sequence absIncResults of
            Left why -> return (Left why)
            Right absIncDirs -> do
              stageResult <- try mintCppStage :: IO (Either IOException FilePath)
              case stageResult of
                Left err -> return (Left ("cannot create preprocessor stage: " ++ show err))
                Right stageDir -> do
                  let inFile = stageDir </> "input.hs"
                      outFile = stageDir </> "output.hspp"
                  writeResult <- try (writeFile inFile content) :: IO (Either IOException ())
                  case writeResult of
                    Left err -> do
                      cleanupCppStage stageDir
                      return (Left ("cannot stage preprocessor input: " ++ show err))
                    Right _ -> do
                      oldPath <- lookupEnv "PATH"
                      let combined = case oldPath of
                            Just parent | not (null parent) ->
                              petjFrontendToolsDir spec ++ ":" ++ parent
                            _ -> petjFrontendToolsDir spec
                          args =
                            ["-E", "-undef", "-traditional-cpp", "-x", "c", "-P", inFile, "-o", outFile]
                              ++ ["-I" ++ takeDirectory absSrcPath]
                              ++ ["-I" ++ dir | dir <- absIncDirs]
                              ++ toCppArgs (optExtraArgs opts)
                              ++ targetCppDefines
                          cp = (Process.proc cppExe args)
                            { Process.env = Just [("PATH", combined)]
                            , Process.cwd = Just stageDir
                            , Process.close_fds = True
                            }
                      procResult <- try (Process.readCreateProcessWithExitCode cp "") ::
                        IO (Either IOException (ExitCode, String, String))
                      case procResult of
                        Left err -> do
                          cleanupCppStage stageDir
                          return (Left ("preprocessor spawn failed: " ++ show err))
                        Right (exitCode, _, errText) -> case exitCode of
                          ExitSuccess -> do
                            outResult <- try (readFile outFile) :: IO (Either IOException String)
                            cleanupCppStage stageDir
                            case outResult of
                              Left err -> return (Left ("cannot read preprocessor output: " ++ show err))
                              Right out -> return (Right out)
                          _ -> do
                            cleanupCppStage stageDir
                            return (Left ("preprocessing failed: " ++ errText))
  where
    -- | A fresh unique stage directory under the temporary
    -- directory (one per @-E@ input, so concurrent daemon jobs
    -- never share it).
    mintCppStage :: IO FilePath
    mintCppStage = do
      tmp <- getTemporaryDirectory
      (path, handle) <- openTempFile tmp "ghc-jvm-cpp-stage"
      hClose handle
      removeFile path
      createDirectory path
      return path
    cleanupCppStage :: FilePath -> IO ()
    cleanupCppStage dir = do
      _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
      return ()

-- | Stop after preprocessing (@-E@): no JSTG or JAR is produced.
-- Each @.hs@/@.lhs@ input is unliterated and, when @-cpp@ was given
-- or the module enables CPP itself, preprocessed with the target
-- predicates (@-Djvm_HOST_ARCH=1@, @-Djava25_HOST_OS=1@). Output goes
-- to @-o <file>@ (@-@ for stdout), or to @<input>.hspp@ beside the
-- input as GHC does. Returns the stdout payload when it is @-@.
runPreprocessJob :: PureEnvelopeToJarSpec -> FilePath -> Options -> IO (Either JobError (Maybe BS.ByteString, Bool))
runPreprocessJob spec clientCwd opts = do
  let inputs = optSources opts
  dirs <- filterM doesDirectoryExist inputs
  case dirs of
    (bad : _) ->
      return (Left (JobUsage ("-E takes Haskell source files, not directories: " ++ bad)))
    [] -> case [p | p <- inputs, not (isHaskellKind (inputKindOf opts p))] of
      (bad : _) ->
        return (Left (JobUsage ("-E stops after preprocessing Haskell sources; unsupported input: " ++ bad)))
      [] -> case (inputs, optOut opts) of
        (_ : _ : _, Just out) | out /= "-" ->
          return (Left (JobUsage "-E with multiple inputs writes <input>.hspp beside each input; -o names one output only"))
        _ -> do
          results <- forM inputs (preprocessOne spec opts)
          case sequence results of
            Left why -> return (Left (JobFailed why))
            Right outs -> case optOut opts of
              -- Preprocessing never touches the boot cache.
              Just "-" -> case outs of
                [single] -> return (Right (Just single, False))
                _ -> return (Left (JobUsage "-o - writes one preprocessed output; -E has several inputs"))
              Just out -> do
                writeResult <- writeJarBytesEither out (BS.concat outs)
                case writeResult of
                  Left why -> return (Left (JobFailed why))
                  Right _ -> return (Right (Nothing, False))
              Nothing -> do
                writeResult <- writeHspp inputs outs
                case writeResult of
                  Left why -> return (Left (JobFailed why))
                  Right _ -> return (Right (Nothing, False))
  where
    preprocessOne :: PureEnvelopeToJarSpec -> Options -> FilePath -> IO (Either String BS.ByteString)
    preprocessOne cppSpec cppOpts path = do
      bytesResult <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
      case bytesResult of
        Left err -> return (Left ("cannot read " ++ path ++ ": " ++ show err))
        Right bytes -> case decodeNameBytes bytes of
          Left why -> return (Left ("source file is not valid UTF-8: " ++ path ++ ": " ++ why))
          Right content -> do
            -- Literate Haskell is decided by the input kind (@-x
            -- lhs@ or a @.lhs@ suffix), never by the file-name
            -- suffix alone, so bird tracks in @input.txt@ unlit.
            let isLhs = inputIsLhs cppOpts path
                unlit = unlitForLhs isLhs content
            processed <- if optCpp cppOpts || hasCppPragmaFor isLhs content
              then runCPreprocessor cppSpec cppOpts path clientCwd unlit
              else return (Right unlit)
            case processed of
              Left why -> return (Left why)
              Right out -> case encodeUtf8 out of
                Left why -> return (Left ("preprocessed output is not valid UTF-8 (" ++ path ++ "): " ++ why))
                Right outBytes -> return (Right outBytes)
    writeHspp :: [FilePath] -> [BS.ByteString] -> IO (Either String ())
    writeHspp paths outs = do
      results <- forM (zip paths outs) $ \(path, bytes) ->
        writeJarBytesEither (replaceExtension path ".hspp") bytes
      case [why | Left why <- results] of
        (why : _) -> return (Left why)
        [] -> return (Right ())

-- | The @-c@ class output directory: @-odir <dir>@ wins, else the
-- directory of @-o <path>@, else the current directory.
classOutputDir :: Options -> FilePath
classOutputDir opts = case optOdir opts of
  Just d -> normDir d
  Nothing -> case optOut opts of
    Just out -> normDir (takeDirectory out)
    Nothing -> "."
  where
    normDir "" = "."
    normDir d = d

-- | Whether a row path is safe to stage under @-odir@: nonempty,
-- no leading @/@, no backslash, no NUL, and no empty, @.@ or @..@
-- segments, so @output/../Support.class@ can never escape @-odir@.
isSafeRowPath :: FilePath -> Bool
isSafeRowPath rel =
  not (null rel)
    && not ("/" `isPrefixOf` rel)
    && '\\' `notElem` rel
    && '\0' `notElem` rel
    && not (any null segs)
    && not (any (`elem` [".", ".."]) segs)
  where
    segs = splitSlash rel
    splitSlash [] = [""]
    splitSlash ('/' : rest) = "" : splitSlash rest
    splitSlash (c : rest) = case splitSlash rest of
      piece : pieces -> (c : piece) : pieces
      [] -> [[c]]

-- | Write Class-phase product rows, creating parent directories
-- (the entry record travels under @META-INF/ghcjvm/@). Every row
-- path is confined to the output directory: absolute paths, @..@
-- segments and other unsafe rows refuse instead of escaping
-- @-odir@.
writeClassRows :: FilePath -> [(FilePath, BS.ByteString)] -> IO (Either JobError ())
writeClassRows dir rows = do
  mkResult <- try (createDirectoryIfMissing True dir) :: IO (Either IOException ())
  case mkResult of
    Left err -> return (Left (JobFailed ("cannot create class output dir " ++ dir ++ ": " ++ show err)))
    Right _ -> do
      results <- forM rows $ \(rel, bytes) -> do
        case isSafeRowPath rel of
          False -> return (Left (JobFailed ("refuses unsafe row path (would escape -odir): " ++ rel)) :: Either JobError ())
          True -> do
            let path = dir </> rel
            mkParent <- try (createDirectoryIfMissing True (takeDirectory path)) :: IO (Either IOException ())
            case mkParent of
              Left err -> return (Left (JobFailed ("cannot create output dir: " ++ show err)) :: Either JobError ())
              Right _ -> do
                writeResult <- try (BS.writeFile path bytes) :: IO (Either IOException ())
                case writeResult of
                  Left err -> return (Left (JobFailed ("cannot write " ++ path ++ ": " ++ show err)) :: Either JobError ())
                  Right _ -> return (Right ())
      case [why | Left why <- results] of
        (why : _) -> return (Left why)
        [] -> return (Right ())

-- | Stop after @.class@ emission (@-c@), before 'JarLink': the
-- compiled @.class@ files (with @.link.json@ rows, plus the entry
-- record when an entry module is present) land in the class output
-- directory. No JAR is linked and no entry module is required:
-- linking decides. With @--jstg-out <dir|->@ the documents are
-- written first; without @-o@ that stop wins and no classes are
-- emitted, while @-ddump-jstg@ writes beside the classes and
-- continues through them. MSTG inputs and flags behave the same:
-- the pipeline drives first, @--mstg-out@\/@--bmstg-out@ land in
-- their own directories, and dumps land beside the classes.
runClassesJob
  :: PureEnvelopeToJarSpec
  -> FilePath
  -> Options
  -> Maybe BS.ByteString
  -> IO (Either JobError (Maybe BS.ByteString, Bool))
runClassesJob spec _clientCwd opts mStdin = do
  let inputs = optSources opts
      kindOf = inputKindOf opts
      classOutDir = classOutputDir opts
  dirs <- filterM doesDirectoryExist inputs
  case dirs of
    (bad : _) ->
      return (Left (JobUsage ("-c takes source files, not directories: " ++ bad)))
    [] -> case [p | p <- inputs, kindOf p == "class"] of
      (bad : _) ->
        return (Left (JobUsage ("-c with .class inputs is already past the Class phase; drop -c to link them: " ++ bad)))
      [] -> case [p | p <- inputs, kindOf p == "jar"] of
        (bad : _) ->
          return (Left (JobUsage ("-c with .jar inputs is already past the Class phase; drop -c to link them: " ++ bad)))
        [] -> case [p | p <- inputs, p /= "-", kindOf p `elem` ["unknown", "j", "c"]] of
          (bad : _) ->
            return (Left (JobFailed ("pure envelope-to-jar: unsupported input file extension: " ++ bad)))
          [] -> do
            cabalResult <- expandCabalInputs opts
            case cabalResult of
              Left why -> return (Left (JobFailed why))
              Right (cabalJava, cabalClassPairs) -> do
                let javaFiles = [p | p <- inputs, kindOf p == "java"] ++ cabalJava
                    hjInputs = [p | p <- inputs, p == "-" || kindOf p `elem` ["hs", "lhs", "jstg", "mstg", "bmstg"]]
                    pruneWithRows = optPrune opts && (not (null javaFiles) || not (null cabalClassPairs))
                if pruneWithRows
                  then return (Left (JobFailed "pure envelope-to-jar: --prune is only supported on pure JSTG/Haskell envelope links (refusing --prune with .java/Cabal jvm-sources inputs)"))
                  else do
                    docsResult <- gatherJstgDocs spec opts hjInputs mStdin (classOutputDir opts)
                    case docsResult of
                      Left why -> return (Left (JobFailed why))
                      Right docs -> case optJstgOut opts of
                        Just "-" -> do
                          let payload = BS.concat [ensureNewline bytes | (_, bytes) <- docs]
                          -- @optOutGiven@: without @-o@ the JSTG stop wins and
                          -- no classes are emitted. Class emission never touches
                          -- the boot cache.
                          if optOutGiven opts
                            then emitClasses payload docs javaFiles cabalClassPairs
                            else return (Right (Just payload, False))
                        Just dir -> do
                          mkResult <- try (createDirectoryIfMissing True dir) :: IO (Either IOException ())
                          case mkResult of
                            Left err -> return (Left (JobFailed ("cannot create JSTG output dir " ++ dir ++ ": " ++ show err)))
                            Right _ -> do
                              writeResult <- writeDocs dir docs
                              case writeResult of
                                Left why -> return (Left (JobFailed why))
                                Right _ -> if optOutGiven opts
                                  then emitClasses BS.empty docs javaFiles cabalClassPairs
                                  else return (Right (Nothing, False))
                        Nothing
                          | optDumpJstg opts -> do
                              mkResult <- try (createDirectoryIfMissing True classOutDir) :: IO (Either IOException ())
                              case mkResult of
                                Left err -> return (Left (JobFailed ("cannot create JSTG dump dir " ++ classOutDir ++ ": " ++ show err)))
                                Right _ -> do
                                  writeResult <- writeDocs classOutDir docs
                                  case writeResult of
                                    Left why -> return (Left (JobFailed why))
                                    Right _ -> emitClasses BS.empty docs javaFiles cabalClassPairs
                          | otherwise -> emitClasses BS.empty docs javaFiles cabalClassPairs
  where
    emitClasses
      :: BS.ByteString
      -> [(FilePath, BS.ByteString)]
      -> [FilePath]
      -> [(FilePath, FilePath)]
      -> IO (Either JobError (Maybe BS.ByteString, Bool))
    emitClasses payload docs javaFiles cabalClassPairs = do
      envResult <- if null docs
        then return (Right [] :: Either String [(FilePath, BS.ByteString)])
        else case parseJstgDocsPure "pure jstg-to-jar: " docs of
          Left why -> return (Left why)
          Right flat -> do
            envsResult <- stageJstgDocsToEnvelopesPure spec flat
            case envsResult of
              Left why -> return (Left why)
              Right envs -> case envelopesToClassRows False envs of
                Left why -> return (Left why)
                Right rows -> return (Right rows)
      case envResult of
        Left why -> return (Left (JobFailed why))
        Right envRows -> do
          extraResult <- resolveJvmExtraRows spec opts javaFiles cabalClassPairs [] []
          case extraResult of
            Left err -> return (Left err)
            Right extraRows -> case envRows ++ extraRows of
              [] -> return (Left (JobFailed "pure envelope-to-jar: no Haskell, Java or jvm-sources inputs produced any .class rows"))
              allRows -> do
                writeResult <- writeClassRows (classOutputDir opts) allRows
                case writeResult of
                  Left why -> return (Left why)
                  Right _
                    | BS.null payload -> return (Right (Nothing, False))
                    | otherwise -> return (Right (Just payload, False))

-- | Read labeled JSTG inputs for the rows link: @.jstg@ /
-- @.jstg.json@ files plus the stdin @-@ stream when @hasStdin@
-- holds (refusing a missing stdin payload as the envelope route
-- does).
readJstgLabeled :: [FilePath] -> Bool -> Maybe BS.ByteString -> IO (Either String [(String, BS.ByteString)])
readJstgLabeled jstgFiles hasStdin mStdin = do
  stdinDocs <- case (hasStdin, mStdin) of
    (False, _) -> return (Right [] :: Either String [(String, BS.ByteString)])
    (True, Just bs) -> return (Right [("stdin", bs)])
    (True, Nothing) -> return (Left "pure envelope-to-jar: no stdin bytes provided for stdin")
  case stdinDocs of
    Left why -> return (Left why)
    Right stdinPairs -> do
      fileResults <- forM jstgFiles $ \p -> do
        bytesResult <- try (BS.readFile p) :: IO (Either IOException BS.ByteString)
        case bytesResult of
          Left err -> return (Left ("pure envelope-to-jar: cannot read JSTG input " ++ p ++ ": " ++ show err) :: Either String (String, BS.ByteString))
          Right bs -> return (Right (p, bs))
      case sequence fileResults of
        Left why -> return (Left why)
        Right filePairs -> return (Right (stdinPairs ++ filePairs))

-- | Link through 'JarLink' from Class-phase rows: envelopes lowered
-- from @.hs@/@.lhs@/@.jstg@/stdin sources combine with the given
-- @.class@ rows, then assemble. Without @--make-lib-jar@/@-shared@
-- an entry record is required; with it a library JAR with no entry
-- point is linked.
linkRowsMode
  :: PureEnvelopeToJarSpec
  -> Maybe PreloadedBootCache
  -> FilePath
  -> Options
  -> Maybe BS.ByteString
  -> FilePath
  -> [FilePath]
  -> [(FilePath, FilePath)]
  -> [FilePath]
  -> [FilePath]
  -> IO (Either JobError (Maybe BS.ByteString, Bool))
linkRowsMode spec mCache clientCwd opts mStdin outJar javaFiles cabalClassPairs jarInputs classPaths
  -- The rows link never prunes ('assembleRowsWithBootCachePureBytes'
  -- assembles rows unpruned): a @--prune@ request that still reaches
  -- this mode (rows, library, Cabal or override inputs) is refused
  -- rather than silently linked unpruned.
  | optPrune opts =
      return (Left (JobFailed "pure envelope-to-jar: --prune is only supported on pure JSTG/Haskell envelope links (refusing --prune with rows, library, .java/.jar/Cabal or override inputs)"))
  | otherwise = do
  let inputs = optSources opts
      kindOf = inputKindOf opts
  dirs <- filterM doesDirectoryExist inputs
  let isDirInput p = p `elem` dirs
      hsFiles = [p | p <- inputs, not (isDirInput p), p /= "-", isHaskellKind (kindOf p)]
      jstgFiles = [p | p <- inputs, not (isDirInput p), kindOf p == "jstg"]
      mstgFiles = [p | p <- inputs, not (isDirInput p), p /= "-", kindOf p `elem` ["mstg", "bmstg"]]
      classInputs = [p | p <- inputs, isDirInput p || kindOf p == "class"]
      cFiles = [p | p <- inputs, not (isDirInput p), p /= "-", kindOf p == "c"]
      hasLibRows = not (null classInputs)
      -- The JVM extra rows (@javac@ over @.java@, Cabal @.class@
      -- pairs, @.jar@ entries) compile lazily: a JSTG stop that wins
      -- never runs @javac@.
      extraRowsJob = resolveJvmExtraRows spec opts javaFiles cabalClassPairs jarInputs
        ([p | p <- inputs, isDirInput p] ++ classPaths)
  cLibRes <- if null cFiles
    then return (Right Nothing)
    else fmap Just <$> compileCompanionCSourcesPure spec [] cFiles
  case cLibRes of
    Left why -> return (Left (JobFailed why))
    Right mCEntry
      | not hasLibRows && (isJust (optJstgOut opts) || optDumpJstg opts) ->
          linkLibJstgMode spec mCache clientCwd opts mStdin outJar mCEntry extraRowsJob
      | otherwise ->
          linkHsJstgRowsMode spec mCache opts mStdin outJar mCEntry extraRowsJob jstgFiles hsFiles mstgFiles classInputs

-- | Lower already-parsed JSTG documents to envelopes, combine with
-- the given Class-phase rows and link the JAR. In library mode
-- (@optLib@) the whole-program entry record never reaches the
-- library JAR: a @-c@ directory of an executable program still
-- carries @META-INF/ghcjvm/entry.json@, which is filtered out here.
linkDocsRowsMode
  :: PureEnvelopeToJarSpec
  -> Maybe PreloadedBootCache
  -> Options
  -> FilePath
  -> Maybe (FilePath, BS.ByteString)
  -> [(FilePath, BS.ByteString)]
  -> [FilePath]
  -> [(FilePath, BS.ByteString)]
  -> IO (Either JobError Bool)
linkDocsRowsMode spec mCache opts outJar mCEntry extraRows classInputs docs = do
  envsResult <- if null docs
    then return (Right [])
    else stageJstgDocsToEnvelopesPure spec docs
  case envsResult of
    Left why -> return (Left (JobFailed why))
    Right envs -> case envelopesToClassRows (optLib opts) envs of
      Left why -> return (Left (JobFailed why))
      Right envRows -> do
        rowsResult <- if null classInputs
          then return (Right [])
          else collectClassRowsPure classInputs
        case rowsResult of
          Left why -> return (Left (JobFailed why))
          Right classRows -> do
            let allRows
                  | optLib opts =
                      [(path, bytes) | (path, bytes) <- envRows ++ classRows ++ extraRows, path /= "META-INF/ghcjvm/entry.json"]
                  | otherwise = envRows ++ classRows ++ extraRows
                requireEntry = not (optLib opts)
            jarRes <- assembleRowsWithBootCachePureBytes spec mCache requireEntry allRows
            case jarRes of
              Left why -> return (Left (JobFailed why))
              Right jarBytes -> do
                let finalRes = case mCEntry of
                      Nothing -> Right jarBytes
                      Just cEntry -> spliceExtraJarEntries [cEntry] jarBytes
                case finalRes of
                  Left why -> return (Left (JobFailed why))
                  Right content -> do
                    wRes <- writeJarBytesEither outJar content
                    case wRes of
                      Left why -> return (Left (JobFailed why))
                      Right () -> return (Right (isJust mCache))

-- | Link through 'JarLink' from @.hs@/@.lhs@/@.jstg@/@.mstg@/@.bmstg@/
-- stdin sources combined with the given @.class@ rows, then
-- assemble. When the MSTG pipeline engages (@.mstg@\/@.bmstg@ inputs
-- or @--mstg-out@\/@--bmstg-out@\/@--opt-mstg@\/dumps), every
-- Haskell/JSTG/MSTG input runs through the drive (decode, fail-closed
-- lint, selected passes, lower back to JSTG) with the requested
-- artifacts written beside the output JAR directory.
linkHsJstgRowsMode
  :: PureEnvelopeToJarSpec
  -> Maybe PreloadedBootCache
  -> Options
  -> Maybe BS.ByteString
  -> FilePath
  -> Maybe (FilePath, BS.ByteString)
  -> IO (Either JobError [(FilePath, BS.ByteString)])
  -> [FilePath]
  -> [FilePath]
  -> [FilePath]
  -> [FilePath]
  -> IO (Either JobError (Maybe BS.ByteString, Bool))
linkHsJstgRowsMode spec mCache opts mStdin outJar mCEntry extraRowsJob jstgFiles hsFiles mstgFiles classInputs = do
  extraResult <- extraRowsJob
  case extraResult of
    Left err -> return (Left err)
    Right extraRows -> do
      let kindOf = inputKindOf opts
          hasStdin = "-" `elem` optSources opts
          engaged = mstgRequestEngaged (mstgRequestOf opts)
            (not (null mstgFiles) || (hasStdin && kindOf "-" `elem` ["mstg", "bmstg"]))
          dumpDir = case takeDirectory outJar of
            "" -> "."
            d -> d
      if not engaged
        then case mstgFiles of
          (_ : _) -> return (Left (JobFailed "pure envelope-to-jar: MSTG inputs without an engaged MSTG pipeline (internal error)"))
          [] -> do
            labeledResult <- readJstgLabeled jstgFiles hasStdin mStdin
            case labeledResult of
              Left why -> return (Left (JobFailed why))
              Right filePairs -> do
                emitResult <- if null hsFiles
                  then return (Right [])
                  else emitJstgForSourcesWithPure spec [(p, inputIsLhs opts p) | p <- hsFiles]
                case emitResult of
                  Left why -> return (Left (JobFailed why))
                  Right emitted -> do
                    let labeled = filePairs ++ emitted
                    case parseJstgDocsPure "pure jstg-to-jar: " labeled of
                      Left why -> return (Left (JobFailed why))
                      Right docs -> do
                        linkResult <- linkDocsRowsMode spec mCache opts outJar mCEntry extraRows classInputs docs
                        case linkResult of
                          Left err -> return (Left err)
                          Right usedCache -> return (Right (Nothing, usedCache))
        else do
          stdinLabeled <- case (hasStdin, mStdin, kindOf "-") of
            (False, _, _) -> return (Right [] :: Either String [(FilePath, BS.ByteString, InputFormat)])
            (True, Just bs, "mstg") -> return (Right [("stdin", bs, InMstg)])
            (True, Just bs, "bmstg") -> return (Right [("stdin", bs, InBmstg)])
            (True, Just bs, _) -> return (Right [("stdin", bs, InJstg)])
            (True, Nothing, _) -> return (Left "pure envelope-to-jar: no stdin bytes provided for stdin")
          case stdinLabeled of
            Left why -> return (Left (JobFailed why))
            Right stdinEntries -> do
              fileResult <- readMstgModeFiles (jstgFiles ++ mstgFiles)
              case fileResult of
                Left why -> return (Left (JobFailed why))
                Right fileEntries -> do
                  emitResult <- if null hsFiles
                    then return (Right [])
                    else emitJstgForSourcesWithPure spec [(p, inputIsLhs opts p) | p <- hsFiles]
                  case emitResult of
                    Left why -> return (Left (JobFailed why))
                    Right emitted -> do
                      let labeled = stdinEntries ++ fileEntries ++ [(label, bs, InJstg) | (label, bs) <- emitted]
                      driveResult <- driveMstgInputs opts dumpDir labeled
                      case driveResult of
                        Left err -> return (Left err)
                        Right docs -> do
                          linkResult <- linkDocsRowsMode spec mCache opts outJar mCEntry extraRows classInputs docs
                          case linkResult of
                            Left err -> return (Left err)
                            Right usedCache -> return (Right (Nothing, usedCache))
  where
    -- | Read JSTG/MSTG input files with their drive formats. JSTG
    -- files keep the legacy read error; MSTG formats resolve through
    -- @-x@ overrides (fail closed).
    readMstgModeFiles :: [FilePath] -> IO (Either String [(FilePath, BS.ByteString, InputFormat)])
    readMstgModeFiles paths = do
      results <- forM paths $ \p -> do
        bytesResult <- try (BS.readFile p) :: IO (Either IOException BS.ByteString)
        case bytesResult of
          Left err -> return (Left ("pure envelope-to-jar: cannot read input " ++ p ++ ": " ++ show err) :: Either String (FilePath, BS.ByteString, InputFormat))
          Right bs
            | inputKindOf opts p == "jstg" -> return (Right (p, bs, InJstg))
            | otherwise -> case resolveMstgFormat opts p of
                Left why -> return (Left ("pure envelope-to-jar: cannot resolve MSTG input format: " ++ why) :: Either String (FilePath, BS.ByteString, InputFormat))
                Right fmt -> return (Right (p, bs, fmt))
      return (sequence results)

-- | Library link from JSTG-phase inputs with @--jstg-out@ or
-- @-ddump-jstg@: the documents are emitted first; without @-o@ the
-- JSTG stop wins and no library JAR is linked, otherwise the
-- library JAR links too.
linkLibJstgMode
  :: PureEnvelopeToJarSpec
  -> Maybe PreloadedBootCache
  -> FilePath
  -> Options
  -> Maybe BS.ByteString
  -> FilePath
  -> Maybe (FilePath, BS.ByteString)
  -> IO (Either JobError [(FilePath, BS.ByteString)])
  -> IO (Either JobError (Maybe BS.ByteString, Bool))
linkLibJstgMode spec mCache clientCwd opts mStdin outJar mCEntry extraRowsJob = do
  -- 'linkRowsMode' already compiled companion @.c@ inputs into
  -- @mCEntry@: only the Haskell/JSTG/MSTG inputs reach 'gatherJstgDocs'
  -- (which refuses @.c@, @.java@, @.jar@ and @.cabal@ files).
  let hjInputs =
        [p | p <- optSources opts, p == "-" || inputKindOf opts p `elem` ["hs", "lhs", "jstg", "mstg", "bmstg"]]
      outDumpDir = case takeDirectory outJar of
        "" -> clientCwd
        d -> d
  docsResult <- gatherJstgDocs spec opts hjInputs mStdin outDumpDir
  case docsResult of
    Left why -> return (Left (JobFailed why))
    Right docs -> case optJstgOut opts of
      Just "-" -> do
        let payload = BS.concat [ensureNewline bytes | (_, bytes) <- docs]
        if optOutGiven opts
          then linkDocsAndReport payload docs
          else return (Right (Just payload, False))
      Just dir -> do
        mkResult <- try (createDirectoryIfMissing True dir) :: IO (Either IOException ())
        case mkResult of
          Left err -> return (Left (JobFailed ("cannot create JSTG output dir " ++ dir ++ ": " ++ show err)))
          Right _ -> do
            writeResult <- writeDocs dir docs
            case writeResult of
              Left why -> return (Left (JobFailed why))
              Right _ -> if optOutGiven opts
                then linkDocsAndReport BS.empty docs
                else return (Right (Nothing, False))
      Nothing -> do
        mkResult <- try (createDirectoryIfMissing True outDumpDir) :: IO (Either IOException ())
        case mkResult of
          Left err -> return (Left (JobFailed ("cannot create JSTG dump dir " ++ outDumpDir ++ ": " ++ show err)))
          Right _ -> do
            writeResult <- writeDocs outDumpDir docs
            case writeResult of
              Left why -> return (Left (JobFailed why))
              Right _ -> linkDocsAndReport BS.empty docs
  where
    linkDocsAndReport :: BS.ByteString -> [(FilePath, BS.ByteString)] -> IO (Either JobError (Maybe BS.ByteString, Bool))
    linkDocsAndReport payload docs =
      -- 'gatherJstgDocs' keys documents by file name
      -- (@\<Module\>.jstg.json@): parse them back to bare module names
      -- first, exactly like 'emitClasses' does, or
      -- 'stageJstgDocsToEnvelopesPure' would stage
      -- @Main.jstg.json.jstg.json@ and miss the @:Main@ entry.
      case parseJstgDocsPure "pure jstg-to-jar: " docs of
        Left why -> return (Left (JobFailed why))
        Right flat -> do
          extraResult <- extraRowsJob
          case extraResult of
            Left err -> return (Left err)
            Right extraRows -> do
              linkResult <- linkDocsRowsMode spec mCache opts outJar mCEntry extraRows [] flat
              case linkResult of
                Left err -> return (Left err)
                Right usedCache
                  | BS.null payload -> return (Right (Nothing, usedCache))
                  | otherwise -> return (Right (Just payload, usedCache))

-- | Link through 'JarLink' from Haskell and JSTG/MSTG inputs with
-- no @.class@ rows and no library request: @-x jstg@ (or @-x lhs@ on
-- a non-@.lhs@ name, @-x mstg@\/@-x bmstg@ on a non-@.mstg@\/
-- non-@.bmstg@ name) inputs whose file name carries no usable
-- suffix are staged to temporary @.jstg@ (respectively @.lhs@,
-- @.mstg@, @.bmstg@) files first, so the suffix-driven envelope
-- route processes and prunes them.
linkEnvelopesMode
  :: PureEnvelopeToJarSpec
  -> Maybe PreloadedBootCache
  -> FilePath
  -> Options
  -> Maybe BS.ByteString
  -> FilePath
  -> IO (Either JobError (Maybe BS.ByteString, Bool))
linkEnvelopesMode spec mCache clientCwd opts mStdin outJar = do
  let toStage = [p | p <- optSources opts, needsStage p]
      needsStage p =
        p /= "-"
          && ((inputKindOf opts p == "jstg" && not (isJstgInput p))
            || (inputKindOf opts p == "lhs" && not (".lhs" `isSuffixOf` map toLower p))
            || (inputKindOf opts p == "mstg" && not (isMstgInput p) && not (isBmstgInput p))
            || (inputKindOf opts p == "bmstg" && not (isBmstgInput p)))
  case toStage of
    [] -> linkEnvelopesStaged spec mCache clientCwd opts mStdin outJar
    _ -> bracket mintInputStage cleanupInputStage $ \stageDir -> do
      staged <- forM (zip toStage [(1 :: Int) ..]) $ \(p, n) -> do
        bytesResult <- try (BS.readFile p) :: IO (Either IOException BS.ByteString)
        case bytesResult of
          Left err -> return (Left ("pure envelope-to-jar: cannot read input " ++ p ++ ": " ++ show err) :: Either String (FilePath, FilePath))
          Right bs -> do
            let ext = case inputKindOf opts p of
                  "lhs" -> ".lhs"
                  "mstg" -> ".mstg"
                  "bmstg" -> ".bmstg"
                  _ -> ".jstg"
                stagedPath = stageDir </> (show n ++ "-" ++ replaceExtension (takeFileName p) ext)
            writeResult <- try (BS.writeFile stagedPath bs) :: IO (Either IOException ())
            case writeResult of
              Left err -> return (Left ("pure envelope-to-jar: cannot stage input " ++ p ++ ": " ++ show err) :: Either String (FilePath, FilePath))
              Right _ -> return (Right (p, stagedPath))
      case sequence staged of
        Left why -> return (Left (JobFailed why))
        Right pairs -> do
          let remap q = case lookup q pairs of
                Just stagedPath -> stagedPath
                Nothing -> q
              opts' = opts { optSources = map remap (optSources opts) }
          linkEnvelopesStaged spec mCache clientCwd opts' mStdin outJar
  where
    mintInputStage :: IO FilePath
    mintInputStage = do
      tmp <- getTemporaryDirectory
      (path, handle) <- openTempFile tmp "ghc-jvm-input-stage"
      hClose handle
      removeFile path
      createDirectory path
      return path
    cleanupInputStage :: FilePath -> IO ()
    cleanupInputStage dir = do
      _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
      return ()

-- | The envelope link once every @-x@-overridden input carries a
-- usable suffix: the established executable route, preserving its
-- stops, messages and bytes.
linkEnvelopesStaged
  :: PureEnvelopeToJarSpec
  -> Maybe PreloadedBootCache
  -> FilePath
  -> Options
  -> Maybe BS.ByteString
  -> FilePath
  -> IO (Either JobError (Maybe BS.ByteString, Bool))
linkEnvelopesStaged spec mCache clientCwd opts mStdin outJar = do
  let inputs = optSources opts
      kindOf = inputKindOf opts
      -- @optOutGiven@ (not @isJust optOut@): the daemon resolves a
      -- default output into @optOut@, so only the flag records
      -- whether @-o@ was passed. Like @--jstg-out@, an MSTG output
      -- directory without @-o@ is a stop: the artifacts are emitted
      -- and no JAR is linked.
      shouldCompileJar =
        optOutGiven opts
          || (isNothing (optJstgOut opts) && isNothing (optMstgOut opts) && isNothing (optBmstgOut opts))
      outDumpDir = case takeDirectory outJar of
        "" -> clientCwd
        d -> d
  case optJstgOut opts of
    Just "-" -> do
      docsResult <- gatherJstgDocs spec opts inputs mStdin clientCwd
      case docsResult of
        Left why -> return (Left (JobFailed why))
        Right docs -> do
          let payload = BS.concat [ensureNewline bytes | (_, bytes) <- docs]
          if not shouldCompileJar
            then return (Right (Just payload, False))
            else do
              jarRes <- compileJstgDocsWithBootCachePureBytes spec mCache docs
              case jarRes of
                Left why -> return (Left (JobFailed why))
                Right jarBytes -> do
                  wRes <- writeJarBytesEither outJar jarBytes
                  case wRes of
                    Left why -> return (Left (JobFailed why))
                    Right () -> return (Right (Just payload, isJust mCache))
    Just dir -> do
      docsResult <- gatherJstgDocs spec opts inputs mStdin dir
      case docsResult of
        Left why -> return (Left (JobFailed why))
        Right docs -> do
          mkResult <- try (createDirectoryIfMissing True dir) :: IO (Either IOException ())
          case mkResult of
            Left err -> return (Left (JobFailed ("cannot create JSTG output dir " ++ dir ++ ": " ++ show err)))
            Right _ -> do
              writeResult <- writeDocs dir docs
              case writeResult of
                Left why -> return (Left (JobFailed why))
                Right _ -> if not shouldCompileJar
                  then return (Right (Nothing, False))
                  else do
                    jarRes <- compileJstgDocsWithBootCachePureBytes spec mCache docs
                    case jarRes of
                      Left why -> return (Left (JobFailed why))
                      Right jarBytes -> do
                        wRes <- writeJarBytesEither outJar jarBytes
                        case wRes of
                          Left why -> return (Left (JobFailed why))
                          Right () -> return (Right (Nothing, isJust mCache))
    Nothing -> case optDumpJstg opts of
      True -> do
        docsResult <- gatherJstgDocs spec opts inputs mStdin outDumpDir
        case docsResult of
          Left why -> return (Left (JobFailed why))
          Right docs -> do
            mkResult <- try (createDirectoryIfMissing True outDumpDir) :: IO (Either IOException ())
            case mkResult of
              Left err -> return (Left (JobFailed ("cannot create JSTG dump dir " ++ outDumpDir ++ ": " ++ show err)))
              Right _ -> do
                writeResult <- writeDocs outDumpDir docs
                case writeResult of
                  Left why -> return (Left (JobFailed why))
                  Right _ -> do
                    jarRes <- compileJstgDocsWithBootCachePureBytes spec mCache docs
                    case jarRes of
                      Left why -> return (Left (JobFailed why))
                      Right jarBytes -> do
                        wRes <- writeJarBytesEither outJar jarBytes
                        case wRes of
                          Left why -> return (Left (JobFailed why))
                          Right () -> return (Right (Nothing, isJust mCache))
      False
        | mstgRequestEngaged (mstgRequestOf opts) (any (isMstgPhaseInput opts) inputs) ->
            -- MSTG engaged with no JSTG stop: companion @.c@ inputs
            -- are compiled beside the driven link, exactly like
            -- 'compileInputsWithBootCachePureBytes' splices them.
            linkMstgEnvelopes spec mCache opts mStdin outJar outDumpDir
              [p | p <- inputs, p /= "-", kindOf p == "c"]
              [p | p <- inputs, p == "-" || kindOf p `elem` ["hs", "lhs", "jstg", "mstg", "bmstg"]]
        | otherwise -> do
            jarRes <- compileInputsWithBootCachePureBytes spec mCache inputs mStdin
            case jarRes of
              Left why -> return (Left (JobFailed why))
              Right jarBytes -> do
                wRes <- writeJarBytesEither outJar jarBytes
                case wRes of
                  Left why -> return (Left (JobFailed why))
                  Right () -> return (Right (Nothing, isJust mCache))
  where
    -- | MSTG-engaged envelope link: drive Haskell/JSTG/MSTG inputs
    -- through 'gatherJstgDocs' (frontend emission plus the MSTG
    -- pipeline with its artifact writes), compile the lowered docs,
    -- and splice any companion @.c@ entry.
    linkMstgEnvelopes
      :: PureEnvelopeToJarSpec
      -> Maybe PreloadedBootCache
      -> Options
      -> Maybe BS.ByteString
      -> FilePath
      -> FilePath
      -> [FilePath]
      -> [FilePath]
      -> IO (Either JobError (Maybe BS.ByteString, Bool))
    linkMstgEnvelopes specQ mCacheQ optsQ mStdinQ outJarQ dumpDirQ cFilesQ hjInputsQ = do
      cLibRes <- if null cFilesQ
        then return (Right Nothing)
        else fmap Just <$> compileCompanionCSourcesPure specQ [] cFilesQ
      case cLibRes of
        Left why -> return (Left (JobFailed why))
        Right mCEntryQ -> do
          docsResult <- gatherJstgDocs specQ optsQ hjInputsQ mStdinQ dumpDirQ
          let shouldLinkJar =
                optOutGiven optsQ
                  || (isNothing (optJstgOut optsQ) && isNothing (optMstgOut optsQ) && isNothing (optBmstgOut optsQ))
          case docsResult of
            Left why -> return (Left (JobFailed why))
            Right docs -> if not shouldLinkJar
              then return (Right (Nothing, False))
              else do
              jarRes <- compileJstgDocsWithBootCachePureBytes specQ mCacheQ docs
              case jarRes of
                Left why -> return (Left (JobFailed why))
                Right jarBytes -> do
                  let finalRes = case mCEntryQ of
                        Nothing -> Right jarBytes
                        Just cEntry -> spliceExtraJarEntries [cEntry] jarBytes
                  case finalRes of
                    Left why -> return (Left (JobFailed why))
                    Right content -> do
                      wRes <- writeJarBytesEither outJarQ content
                      case wRes of
                        Left why -> return (Left (JobFailed why))
                        Right () -> return (Right (Nothing, isJust mCacheQ))

-- | Link MSTG-phase inputs through the pure JVM backend
-- ('compilePureJvmBackend'): @.mstg@\/@.bmstg@\/@.jstg@ inputs
-- (plus @-@ with an @-x@ override) drive through the unified
-- pipeline and link straight to the output JAR. Any envelope or
-- rows input (@.hs@, @.c@, @.class@, @.java@, @.jar@, @.cabal@,
-- directories, class-path entries) is refused: those lanes need
-- host tools, which never run on this path.
runPureJvmBackendJob
  :: Options
  -> Maybe BS.ByteString
  -> FilePath
  -> FilePath
  -> IO (Either JobError (Maybe BS.ByteString, Bool))
runPureJvmBackendJob opts mStdin clientCwd outJar = do
  case positionalBad of
    (bad : _) ->
      return
        ( Left
            ( JobFailed
                ( "pure jvm-backend: unsupported input with "
                    ++ pureJvmBackendFlag
                    ++ ": "
                    ++ bad
                )
            )
        )
    [] -> case extraBad of
      Just why -> return (Left (JobFailed why))
      Nothing -> do
        fileResult <- forM fileInputs readOne
        case sequence fileResult of
          Left why -> return (Left (JobFailed why))
          Right fileEntries -> case stdinEntry of
            Left why -> return (Left (JobFailed why))
            Right stdinEntries -> do
              case compilePureJvmBackend (mstgRequestOf opts) (stdinEntries ++ fileEntries) of
                Left why -> return (Left (JobFailed why))
                Right link -> do
                  let dumpDir = case takeDirectory outJar of
                        "" -> clientCwd
                        d -> d
                  outResult <- writeMstgOutputs opts dumpDir (pjblDrive link)
                  case outResult of
                    Left why -> return (Left (JobFailed why))
                    Right _ -> do
                      wRes <- writeJarBytesEither outJar (pjblJar link)
                      case wRes of
                        Left why -> return (Left (JobFailed why))
                        Right () -> return (Right (Nothing, False))
  where
    kindOf = inputKindOf opts
    positionalBad =
      [p | p <- optSources opts, p /= "-", kindOf p `notElem` ["mstg", "bmstg", "jstg"]]
    extraBad
      | not (null (optJvmCp opts)) =
          Just
            ("pure jvm-backend: -fjvm-cp needs the envelope link (refused with "
              ++ pureJvmBackendFlag
              ++ ")")
      | not (null (optCabalFiles opts)) =
          Just
            ("pure jvm-backend: .cabal inputs need the envelope link (refused with "
              ++ pureJvmBackendFlag
              ++ ")")
      | optJvmTarget opts /= "25" =
          Just
            ("pure jvm-backend: -fjvm-target="
              ++ optJvmTarget opts
              ++ " is not honoured on the pure JVM backend, which pins ClassFile v69 (jvm25); refusing rather than silently emitting v69 (refused with "
              ++ pureJvmBackendFlag
              ++ ")")
      | not (null (optOptJvm opts)) =
          Just
            ("pure jvm-backend: -optjvm needs the -fjvm-launcher stub (refused with "
              ++ pureJvmBackendFlag
              ++ ")")
      | not (null (optCabalFlags opts)) =
          Just
            ("pure jvm-backend: --cabal-flag/-f flags need the envelope link (refused with "
              ++ pureJvmBackendFlag
              ++ ")")
      | otherwise = Nothing
    fileInputs = [p | p <- optSources opts, p /= "-"]
    stdinEntry = case ("-" `elem` optSources opts, mStdin, kindOf "-") of
      (False, _, _) -> Right [] :: Either String [(FilePath, BS.ByteString, InputFormat)]
      (True, Just bs, "mstg") -> Right [("stdin", bs, InMstg)]
      (True, Just bs, "bmstg") -> Right [("stdin", bs, InBmstg)]
      (True, Just bs, "jstg") -> Right [("stdin", bs, InJstg)]
      (True, Just _, other) ->
        Left
          ("pure jvm-backend: stdin needs -x mstg|bmstg|jstg with "
            ++ pureJvmBackendFlag
            ++ " (got -x "
            ++ other
            ++ ")")
      (True, Nothing, _) ->
        Left "pure jvm-backend: no stdin bytes provided for stdin"
    readOne p = do
      bytesResult <- try (BS.readFile p) :: IO (Either IOException BS.ByteString)
      case bytesResult of
        Left err ->
          return
            ( Left ("pure jvm-backend: cannot read input " ++ p ++ ": " ++ show err) ::
                Either String (FilePath, BS.ByteString, InputFormat)
            )
        Right bs
          | kindOf p == "jstg" -> return (Right (p, bs, InJstg))
          | otherwise -> case resolveMstgFormat opts p of
              Left why ->
                return
                  ( Left ("pure jvm-backend: cannot resolve MSTG input format: " ++ why) ::
                      Either String (FilePath, BS.ByteString, InputFormat)
                  )
              Right fmt -> return (Right (p, bs, fmt))

-- | Link through 'JarLink': @.hs@/@.lhs@ files go through the
-- frontend, @.jstg@/@.jstg.json@ files and stdin @-@ enter at
-- 'Jstg', @.mstg@/@.bmstg@ files (or @-x mstg@\/@-x bmstg@
-- overrides) enter at the MSTG drive, and @.class@ files (or
-- directories of them, as written by @-c@) enter at 'JarLink'.
-- Without @--make-lib-jar@/@-shared@ an entry point is required;
-- with it (or when bare @.class@ rows carry no entry record) a
-- library JAR with no entry point is linked.
runLinkJob
  :: PureEnvelopeToJarSpec
  -> Maybe PreloadedBootCache
  -> FilePath
  -> Options
  -> Maybe BS.ByteString
  -> IO (Either JobError (Maybe BS.ByteString, Bool))
runLinkJob spec mCache clientCwd opts mStdin = do
  let inputs = optSources opts
      kindOf = inputKindOf opts
  dirs <- filterM doesDirectoryExist inputs
  let isDirInput p = p `elem` dirs
      kindOfInput p
        | isDirInput p = "dir"
        | p == "-" = "stdin"
        | otherwise = kindOf p
      hasRows = any (\p -> kindOfInput p `elem` ["dir", "class"]) inputs
      badExts =
        [ p
        | p <- inputs
        , kindOfInput p `elem` ["unknown", "j"]
        ]
  case badExts of
    (bad : _) ->
      return (Left (JobFailed ("pure envelope-to-jar: unsupported input file extension: " ++ bad)))
    []
      | hasRows && (isJust (optJstgOut opts) || optDumpJstg opts) ->
          return (Left (JobUsage "--jstg-out and -ddump-jstg need JSTG-phase inputs; .class inputs start at JarLink"))
      | hasRows && optPrune opts ->
          return (Left (JobFailed "pure class-to-jar: --prune with .class inputs is unsupported (pruning plans from envelopes only)"))
      | optLib opts && optPrune opts ->
          return (Left (JobFailed "pure envelope-to-jar: prune needs an executable entry (library JARs link unpruned)"))
      | any isDirInput inputs && not (optOutGiven opts) ->
          return (Left (JobUsage "directory input requires -o <out.jar>"))
      | otherwise -> do
          cabalResult <- expandCabalInputs opts
          case cabalResult of
            Left why -> return (Left (JobFailed why))
            Right (cabalJava, cabalClassPairs) -> do
              let outJar = case optOut opts of
                    Just out -> out
                    Nothing -> defaultOutputJar inputs
                  javaFiles = [p | p <- inputs, kindOfInput p == "java"] ++ cabalJava
                  jarInputs = [p | p <- inputs, kindOfInput p == "jar"]
                  classPaths = [p | p <- inputs, kindOfInput p == "class"]
                  -- A .cabal input that resolves empty still routes
                  -- through the rows link: the legacy envelope route
                  -- would refuse the .cabal file itself.
                  hasCabal =
                    not (null (optCabalFiles opts))
                      || any (\p -> kindOfInput p == "cabal") inputs
                  hasExtra =
                    not (null javaFiles) || not (null jarInputs) || not (null cabalClassPairs)
                  -- An @-x hs@\/@-x lhs@ override on a nonstandard
                  -- filename (for example @-x lhs input.txt@, whose
                  -- kind is literate Haskell without a @.lhs@
                  -- suffix) routes through the rows link, which
                  -- unliterates overrides via their kind. A pure
                  -- @-x jstg@ (respectively @-x mstg@\/@-x bmstg@)
                  -- override (for example @-x jstg input.txt@) routes
                  -- through the envelope link, which stages
                  -- non-@.jstg@-named inputs to temporary files with
                  -- the override suffix so it prunes them.
                  hasHsOverride =
                    any (\p -> kindOfInput p `elem` ["hs", "lhs"] && p /= "-"
                      && not (isHsInput p)) inputs
              case optPrune opts && hasExtra of
                True -> return (Left (JobFailed "pure envelope-to-jar: --prune is only supported on pure JSTG/Haskell envelope links (refusing --prune with .java/.jar/.class/Cabal inputs)"))
                False
                  | optJvmLauncher opts && outJar == "-" ->
                      return (Left (JobUsage "-fjvm-launcher needs a file -o (not -)"))
                  | otherwise -> do
                      -- With @-fjvm-launcher@ the link writes the
                      -- companion JAR while the native stub takes the
                      -- @-o@ name; the default @-o@ path is untouched.
                      let (jarPath, exePath) =
                            if optJvmLauncher opts
                              then launcherPaths outJar
                              else (outJar, outJar)
                      -- Canonicalize both outputs against the client cwd
                      -- BEFORE linking or invoking the C compiler: the
                      -- stub compile runs with its own working directory,
                      -- so a relative @-o bin/hello@ must already be
                      -- absolute here (else the stub lands at
                      -- @bin/bin/hello@).
                      absPathsResult <- try (
                        do
                          absJar <- makeAbsolute (resolveClientPath clientCwd jarPath)
                          absExe <- makeAbsolute (resolveClientPath clientCwd exePath)
                          return (absJar, absExe)
                        ) :: IO (Either IOException (FilePath, FilePath))
                      case absPathsResult of
                        Left err ->
                          return (Left (JobFailed ("cannot resolve launcher output paths: " ++ show err)))
                        Right (absJarPath, absExePath) -> do
                          linkResult <-
                            if optPureJvmBackend opts
                              then runPureJvmBackendJob opts mStdin clientCwd absJarPath
                              else if hasRows || optLib opts || hasExtra || hasCabal || hasHsOverride
                                then linkRowsMode spec mCache clientCwd opts mStdin absJarPath
                                  javaFiles cabalClassPairs jarInputs classPaths
                                else linkEnvelopesMode spec mCache clientCwd opts mStdin absJarPath
                          case linkResult of
                            Left err -> return (Left err)
                            Right ok
                              | not (optJvmLauncher opts) -> return (Right ok)
                              | null absExePath ->
                                  return (Left (JobUsage "-fjvm-launcher needs a file -o with a non-empty name"))
                              | otherwise -> do
                                  jarExists <- doesFileExist absJarPath
                                  if not jarExists
                                    then return (Left (JobUsage "-fjvm-launcher produced no JAR to wrap (a JSTG stop without -o writes no JAR; pass -o or drop the stop)"))
                                    else do
                                      buildResult <- buildThinLauncher spec opts absJarPath absExePath
                                      case buildResult of
                                        Left err -> return (Left err)
                                        Right _ -> return (Right ok)

-- | Run the compiler once the repository root and spec are known.
runCompiler :: PureEnvelopeToJarSpec -> Options -> IO ()
runCompiler spec opts
  | isJust (optPrintCabal opts) = runJobCli (runPrintCabalJob opts)
  | optStop opts == StopPreprocess = runJobCli (runPreprocessJob spec "." opts)
  | otherwise = do
      let inputs = optSources opts
      stdinResult <- readStdinInput inputs
      case stdinResult of
        Left why -> die why
        Right mStdin -> case optStop opts of
          StopClasses -> runJobCli (runClassesJob spec "." opts mStdin)
          _ -> runJobCli (runLinkJob spec Nothing "." opts mStdin)

-- | Execute one compiler job inside the persistent daemon using its
-- warm 'PreloadedBootCache' without mutating process-global @cwd@,
-- @stdout@ or @stderr@.
executeDaemonCompileJob
  :: FilePath
  -> Maybe PreloadedBootCache
  -> FilePath
  -> [String]
  -> BS.ByteString
  -> IO (Int, BS.ByteString, BS.ByteString, Bool)
executeDaemonCompileJob daemonRepo mBootCache clientCwd normArgs stdinBytes =
  case parseArgs normArgs of
    Left err -> case parseHelpEscape err of
      Just topic ->
        return (0, encodeUtf8Bs (daemonHelpText topic), BS.empty, False)
      Nothing -> case parseCompletionEscape err of
        Just req -> case completionError req of
          Just msg ->
            return (2, BS.empty, encodeUtf8Bs ("jvm-unknown-java25-ghc: " ++ msg ++ "\n"), False)
          Nothing ->
            return
              ( 0
              , encodeUtf8Bs (renderCompletion DriverJvm "jvm-unknown-java25-ghc" req)
              , BS.empty
              , False
              )
        Nothing
          | err == "__version__" ->
              return (0, encodeUtf8Bs (versionString ++ "\n"), BS.empty, False)
          | otherwise ->
              return
                ( 2
                , BS.empty
                , encodeUtf8Bs ("jvm-unknown-java25-ghc: " ++ err ++ "\n" ++ usageString ++ "\n")
                , False
                )
    Right rawOpts -> do
      let rawInputs = optSources rawOpts
          -- Non-link stops produce no JAR: without @-o@ there is no
          -- output (preprocessing writes @.hspp@ beside the input,
          -- @-c@ writes into the output directory), so the link
          -- default (@Main.jar@) must not leak into them.
          resolvedOutOpt = case optOut rawOpts of
            Just "-" -> Just "-"
            Just out -> Just (resolveClientPath clientCwd out)
            Nothing -> case optStop rawOpts of
              StopLink -> Just (resolveClientPath clientCwd (defaultOutputJar rawInputs))
              _ -> Nothing
          resolvedInputs = map (resolveClientPath clientCwd) rawInputs
          resolvedIncludes = map (resolveClientPath clientCwd) (optIncludes rawOpts)
          resolvedJstgOut = case optJstgOut rawOpts of
            Nothing -> Nothing
            Just "-" -> Just "-"
            Just dir -> Just (resolveClientPath clientCwd dir)
          resolvedMstgOut = case optMstgOut rawOpts of
            Nothing -> Nothing
            Just dir -> Just (resolveClientPath clientCwd dir)
          resolvedBmstgOut = case optBmstgOut rawOpts of
            Nothing -> Nothing
            Just dir -> Just (resolveClientPath clientCwd dir)
          resolvedOdir = case optOdir rawOpts of
            Just d -> Just (resolveClientPath clientCwd d)
            Nothing
              | optStop rawOpts == StopClasses && isNothing (optOut rawOpts) -> Just clientCwd
              | otherwise -> Nothing
          resolvedJvmCp = map (resolveClientPath clientCwd) (optJvmCp rawOpts)
          resolvedCabalFiles = map (resolveClientPath clientCwd) (optCabalFiles rawOpts)
          resolvedPrintCabal = case optPrintCabal rawOpts of
            Nothing -> Nothing
            Just cab -> Just (resolveClientPath clientCwd cab)
          -- @-x@ overrides key positional paths: remap them with the
          -- resolved inputs so the override still matches.
          resolvedOverrides =
            [(resolveClientPath clientCwd path, lang) | (path, lang) <- optXOverrides rawOpts]
          opts = rawOpts
            { optOut = resolvedOutOpt
            , optIncludes = resolvedIncludes
            , optSources = resolvedInputs
            , optJstgOut = resolvedJstgOut
            , optMstgOut = resolvedMstgOut
            , optBmstgOut = resolvedBmstgOut
            , optOdir = resolvedOdir
            , optJvmCp = resolvedJvmCp
            , optCabalFiles = resolvedCabalFiles
            , optPrintCabal = resolvedPrintCabal
            , optXOverrides = resolvedOverrides
            }
          -- @optOutGiven@ still records whether the client passed
          -- @-o@: the fused default above must not count as one.
          mStdin = if "-" `elem` resolvedInputs then Just stdinBytes else Nothing
          hasCache = isJust mBootCache
      -- The Cabal query flag needs no repository chain.
      case optPrintCabal opts of
        Just _ -> runJobTuple (runPrintCabalJob opts) hasCache
        Nothing -> do
          repoResult <- case optRepoRoot rawOpts of
            Nothing -> return (Right daemonRepo)
            Just r -> findRepoRoot (Just (resolveClientPath clientCwd r))
          case repoResult of
            Left why -> return (1, BS.empty, errLine why, False)
            Right repo -> do
              specResult <- buildSpec repo opts
              case specResult of
                Left why -> return (1, BS.empty, errLine why, False)
                Right spec -> case optStop opts of
                  StopPreprocess -> runJobTuple (runPreprocessJob spec clientCwd opts) hasCache
                  StopClasses -> runJobTuple (runClassesJob spec clientCwd opts mStdin) hasCache
                  StopLink -> runJobTuple (runLinkJob spec mBootCache clientCwd opts mStdin) hasCache
  where
    encodeUtf8Bs :: String -> BS.ByteString
    encodeUtf8Bs s = case encodeUtf8 s of
      Right bs -> bs
      Left _ -> BS.empty
    errLine :: String -> BS.ByteString
    errLine why = encodeUtf8Bs ("jvm-unknown-java25-ghc: " ++ why ++ "\n")
    runJobTuple
      :: IO (Either JobError (Maybe BS.ByteString, Bool))
      -> Bool
      -> IO (Int, BS.ByteString, BS.ByteString, Bool)
    runJobTuple job hasCache = do
      result <- job
      case result of
        Left err -> case err of
          JobUsage why -> return (2, BS.empty, errLine why, False)
          JobFailed why -> return (1, BS.empty, errLine why, False)
        Right (payload, usedCache) -> case payload of
          Just out -> return (0, out, BS.empty, usedCache && hasCache)
          Nothing -> return (0, BS.empty, BS.empty, usedCache && hasCache)

main :: IO ()
main = do
  rawArgs <- getArgs
  stockMode <- shouldRunStockHcMode
  if stockMode
    then runStockHcMode rawArgs
    else case parseDaemonFlags rawArgs of
      Left why -> do
        hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ why)
        hPutStrLn stderr usageString
        exitWith (ExitFailure 2)
      Right daemonCfg -> case dcMode daemonCfg of
        ModeDaemonServe ->
          runDaemonServe findRepoRoot executeDaemonCompileJob daemonCfg
        ModeDaemonStatus ->
          runDaemonStatus daemonCfg
        ModeDaemonStop ->
          runDaemonStop daemonCfg
        ModeDaemonClient -> do
          normClientArgs <- applyFrontendCotuneEnv (dcRemainingArgs daemonCfg)
          runDaemonClientCompile findRepoRoot (daemonCfg { dcRemainingArgs = normClientArgs })
        ModeDirectCompile -> do
          let remArgs = dcRemainingArgs daemonCfg
          if isStandaloneGhcQuery remArgs
            then do
              rootResult <- findRepoRoot (dcRepoRoot daemonCfg)
              case rootResult of
                Left why -> die why
                Right repo -> runStandaloneGhcQuery repo remArgs
            else do
              normRemArgs <- applyFrontendCotuneEnv remArgs
              useDaemonEnv <- shouldUseDaemonByEnv daemonCfg
              if useDaemonEnv
                then runDaemonClientCompile findRepoRoot (daemonCfg { dcRemainingArgs = normRemArgs })
                else runDirectCli normRemArgs

-- | Slice 2 (ADR 0031): @--eval-cas@ hot-evaluation forwarding.
-- True when the client asks for the persistent CAS hot evaluator instead
-- of a one-shot compilation.
isEvalCas :: [String] -> Bool
isEvalCas = ("--eval-cas" `elem`)

-- | Slice 2 (ADR 0031): forward to the JVM hot-evaluation worker
-- (@ghcjvm.compiler.cas.CasHotEvalWorker@), inheriting stdin so the
-- persistent @DOC_PATH [TARGET] [ARGS...]@ request loop stays alive.
-- The classpath defaults to the worktree @.build@ outputs and honours
-- @GHC_JVM_CP@ when set.
runEvalCas :: [String] -> IO ()
runEvalCas args = do
  let rest = filter (/= "--eval-cas") args
  mJava <- findExecutable "java"
  case mJava of
    Nothing -> die "jvm-unknown-java25-ghc: --eval-cas needs a `java` executable on PATH"
    Just java -> do
      mCp <- lookupEnv "GHC_JVM_CP"
      cwd <- getCurrentDirectory
      let defCp = cwd </> ".build" </> "jvm" </> "rts"
            ++ ":" ++ cwd </> ".build" </> "jvm" </> "compiler"
          cp = case mCp of
            Just v | not (null v) -> v
            _ -> defCp
          spec = (Process.proc java
            ("-cp" : cp : "ghcjvm.compiler.cas.CasHotEvalWorker" : rest))
            { Process.std_in = Process.Inherit
            , Process.std_out = Process.Inherit
            , Process.std_err = Process.Inherit
            }
      (_, _, _, h) <- Process.createProcess spec
      code <- Process.waitForProcess h
      case code of
        ExitSuccess -> return ()
        ExitFailure n -> exitWith (ExitFailure n)

runDirectCli :: [String] -> IO ()
runDirectCli args = do
  normArgs <- applyFrontendCotuneEnv args
  if isEvalCas normArgs then runEvalCas normArgs else case parseArgs normArgs of
    Left err -> case parseHelpEscape err of
      Just topic -> do
        useColor <- resolveUseColor
        putStr (directHelpText topic useColor)
        exitSuccess
      Nothing -> case parseCompletionEscape err of
        Just req -> case completionError req of
          Just msg -> do
            hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ msg)
            exitWith (ExitFailure 2)
          Nothing -> do
            putStr (renderCompletion DriverJvm "jvm-unknown-java25-ghc" req)
            exitSuccess
        Nothing
          | err == "__version__" -> do
              putStrLn versionString
              exitSuccess
          | otherwise -> do
              hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ err)
              hPutStrLn stderr usageString
              exitWith (ExitFailure 2)
    Right opts
      -- The Cabal query flag and --pure-jvm-backend need no repository chain or host tools.
      | isJust (optPrintCabal opts) -> runJobCli (runPrintCabalJob opts)
      | optPureJvmBackend opts -> do
          let inputs = optSources opts
              outJar = case optOut opts of
                Just out -> out
                Nothing -> defaultOutputJar inputs
          stdinResult <- readStdinInput inputs
          case stdinResult of
            Left why -> die why
            Right mStdin -> runJobCli (runPureJvmBackendJob opts mStdin "." outJar)
      | otherwise -> do
          rootResult <- findRepoRoot (optRepoRoot opts)
          case rootResult of
            Left why -> die why
            Right repo -> do
              specResult <- buildSpec repo opts
              case specResult of
                Left why -> die why
                Right spec -> runCompiler spec opts
