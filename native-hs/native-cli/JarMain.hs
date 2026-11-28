-- SPDX-License-Identifier: Apache-2.0
-- | Native source-to-JAR command entry: one source file in, one
-- installed JAR out, through the frozen 'SourceToJar' library.
--
-- Operator prototype evolving toward real compiler UX (still a
-- prototype -- installed alongside the Python driver, qualified
-- only on bound scope, not the default compiler): the canonical
-- invocation is positional with defaults (@Main.hs@, default
-- @Main.jar@, @-o@, @--help@\/@--version@), while install
-- discovery is automatic where the install records it. This CLI
-- reconciles with the existing JSTG prototype CLI
-- ('NativeDriverMain') instead of growing another driver
-- pipeline: schema trust comes from the shared 'DriverBinding'
-- implementation, the installed Python path is untouched, and
-- exit-code\/async behavior matches (0 admitted+published, 1
-- stage refusal, 2 caller usage\/input; async cancels
-- propagate). Whole-backend Goal29 stays open; Java codegen is
-- the intermediate writer.
--
-- What is automatic vs manual today:
--
-- * automatic: install home (@--home@ override; env\/exe-relative
--   discovery otherwise), schema (defaults to the discovered
--   installed validator schema, which satisfies byte-identity by
--   construction while the pinned-hash leg still recomputes),
--   supervisor and @sha256sum@ (default to the installed tool
--   records @libexec\/ghc-jvm\/supervisor-path.txt@ and
--   @sha256sum-path.txt@, written by the native install target;
--   flags override), source spelling resolved against the working
--   directory, output default (@takeBaseName SRC.jar@). Boot-Java
--   validation is default-off and all-or-nothing (explicit triple
--   only; the supervised-Java opt-in is unchanged). On every CLI
--   production route (pruned, automatic single and pair), absent
--   flags no longer skip: the installed boot index carries boot
--   config through the bound native gate in 'SourceToJar'
--   (same-bytes schema\/index\/document binding, validated or
--   refused, never silent, never Java-substituted; each
--   boot-document use rechecks the fresh receipt).
--   The candidate automatic Java profile lives UNWIRED in
--   'SourceToJar' until a genuinely qualified installed profile is
--   bound. Tool bindings
--   stay explicit: a missing\/unreadable\/relative record refuses
--   loudly (no PATH search, no guessing).
--
-- Install path: the binary installs next to the Java CLI through the
-- @install-demo-native@ PREFIX layout below (@bin\/@ plus the pinned
-- supervisor binary and tool records); the Python and Java commands
-- are untouched.
--
-- Actual remaining native-CLI support (NOT claimed as migrated):
--
-- * metadata pruning: @--prune@ runs the real pruning candidate
--   through the additive consumer (toolchain bound as below);
--   UNQUALIFIED — real-Java/Python parity + publication acceptance
--   are mandatory before any support claim, and the installed 334
--   binary stays bound until a new candidate passes. The legacy
--   library entry keeps its loud refusal for direct API callers;
-- * optional --timings emits monotonic phase observations; these are
--   not semantic receipts. Per-stage diagnostic caps remain 1MiB;
-- * validation is native 'FullValidation' where the reference uses
--   the installed Python @jstg2@ lane -- Python-validator parity
--   stays outstanding, so equivalence is NOT demonstrated here and
--   the installed Python path must not be retired on this CLI's
--   account.
--
-- Status: SOURCE ONLY, UNRUN. Strict pinned-GHC-9.14 @-Wall -Werror@
-- typecheck, argv-parse legs, and execution are owed to a Root
-- strict window; no GHC\/java\/build launch happened here. Pinned
-- GHC 9.14, base\/directory\/filepath plus the committed sibling
-- modules (imported read-only, never edited).
module Main where

import Data.List (isPrefixOf)
import DriverBinding (bindSchemaFile, installedSchemaOf, isAbsolutePath, readToolRecord)
import InstalledResources
  ( DiscoveredResources (..)
  , InstalledLayout (..)
  , JavaBinding (..)
  , discoverInstalledResources
  )
import PipelineDigestBatch (verifyResourceDigestsBatched)
import StagePolicyIO (stagePolicyEnv)
import ResourceDigestBatch (policyShaProvider)
import PipelineTiming (Phase (SchemaBinding), noTiming, stderrTiming, withPhase)
import PruneStage (PruneTools (..))
import SourceToJar
  ( AutoTools (..)
  , BootJavaValidation (..)
  , FrontendCheck (..)
  , JarFailure (..)
  , JarRequest (..)
  , renderFailure
  , runSourceToJarAutoAnnouncedTimedWithVerifier
  , runSourceToJarPairAnnouncedTimedWithVerifier
  , runSourceToJarPrunedAnnouncedTimedWithVerifier
  , validateBootJava
  )
import Control.Exception (IOException, try)
import SupervisedCapture (CaptureCaps (..))
import System.Directory (canonicalizePath, getCurrentDirectory)
import System.Environment (getArgs, getProgName)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>), takeBaseName)
import System.IO (hFlush, hPutStrLn, stderr, stdout)
import Text.Read (readMaybe)

-- | Installed-program version line for @--version@: the ACTUAL
-- invoked command name (parallel to the Java CLI's line), so the
-- normal alias never permanently prints @-native@. Target,
-- profile, and driver/backend direction stay fixed and truthful.
nativeVersion :: String -> String
nativeVersion prog =
  prog ++ " 0.1.0-prototype "
    ++ "(target jvm-unknown-java25, profile: pinned GHC 9.14 + Temurin 25; "
    ++ "driver: native Haskell, Java codegen intermediate)"

-- | Parsed operator invocation. Tool bindings stay explicit (see the
-- header); everything else resolves with install defaults.
data JarCliOpts = JarCliOpts
  { coHome :: !(Maybe FilePath)
  , coSchema :: !(Maybe FilePath)
  , coSupervisor :: !(Maybe FilePath)
  , coSha256sum :: !(Maybe FilePath)
  , coSource :: !FilePath
  , coJarOut :: !(Maybe FilePath)
  , coOpt :: !String
  , coTimeoutSecs :: !Double
  , coCpuSecs :: !Double
  , coMaxJstgBytes :: !Integer
  , coPrune :: !Bool
  , coTimings :: !Bool
  , coQuiet :: !Bool
  , coFrontendChecks :: ![FrontendCheck]
  , coNativePlanPair :: !Bool
  , coSaveMainJstg :: !(Maybe FilePath)
  , coBootJavaDeadlineMs :: !(Maybe Integer)
  , coBootJavaHeap :: !(Maybe String)
  , coBootJavaPath :: !(Maybe String)
  } deriving (Eq, Show)

-- | Fixed stage caps (1MiB each way), matching the prototype CLI
-- defaults; per-run tuning is not yet CLI support.
jarCaps :: CaptureCaps
jarCaps =
  CaptureCaps
    { capStdout = 1048576
    , drainStdout = 1048576
    , capStderr = 1048576
    , drainStderr = 1048576
    }

-- | Usage text: exact setup, command, defaults, and unverified
-- limits. Setup is the install target's PREFIX layout (@make
-- install-demo-native PREFIX=...@ builds this CLI with the pinned
-- GHC and writes the tool records it reads; @NATIVE_JAR_BIN=<abs>@
-- overrides the built binary for development); the command needs
-- only a source file once installed. Caller prerequisite: the
-- record-presence checks below verify EXISTENCE only — they do not
-- qualify or validate the resource copy; install through the
-- maintained Make target (or an equivalently qualified copy).
usage :: String -> String
usage prog =
  "usage: "
    ++ prog
    ++ " [SRC] [-o OUT] [-O0|-O1|-O2] [-v0] [--home H] [--schema S]"
    ++ " [-dcore-lint] [-dstg-lint] [-dcmm-lint]"
    ++ " [--supervisor SV] [--sha256sum E]"
    ++ " [--timeout S] [--cpu S] [--max-jstg-bytes N] [--prune]"
    ++ " [--native-plan-pair] [--timings] [--save-main-jstg DIR]"
    ++ " [--boot-java-deadline-ms N --boot-java-heap FLAG --boot-java-path PATH]"
    ++ " [--help] [--version]\n"
    ++ "  exactly one source file is required; OUT defaults to\n"
    ++ "  <Base>.jar beside the working directory; home, schema,\n"
    ++ "  supervisor, and sha256sum default to the installed layout\n"
    ++ "  and its tool records (flags override).\n"
    ++ "  Early demo: --prune enables experimental metadata pruning.\n"
    ++ "  --native-plan-pair is an experimental opt-in for two return-only methods; default off, incompatible with --prune.\n"
    ++ "  -v0 suppresses routine progress; diagnostics and explicit --timings remain.\n"
    ++ "  Lint options run pinned GHC checks; Cmm lint checks oracle-native Cmm, not JVM code.\n"
    ++ "  Per-stage diagnostic cap: 1 MiB; --timings writes phase observations to stderr.\n"
    ++ "  --save-main-jstg DIR is default-off diagnostics: DIR must be absolute and\n"
    ++ "  fresh (any preexisting object refuses); DIR/Main.jstg.json carries the\n"
    ++ "  exact validated Main document supplied to emission and DIR/receipt.json\n"
    ++ "  attests assembly only. Absent, behavior and streams are unchanged.\n"
    ++ "  --max-jstg-bytes N bounds fresh JSTG/schema/index reads (default\n"
    ++ "  1048576); qualified boot documents use the fixed 16 MiB owner cap,\n"
    ++ "  independent of this flag (12.4 MB corpus documents need it).\n"
    ++ "  --boot-java-* is default-off and all-or-nothing: with all three flags,\n"
    ++ "  installed boot documents validate through supervised Java before\n"
    ++ "  compilation (CURRENT INTERMEDIATE, UNRUN); absent, the bound native\n"
    ++ "  gate validates them instead (validated or refused, never silent).\n"
    ++ "  (A candidate automatic profile exists UNWIRED in the library and is\n"
    ++ "  NOT active: no constants are claimed as installed-profile facts.)"

-- | Parse argv: flags anywhere, exactly one positional source, bare
-- @-O0@\/@-O1@\/@-O2@, with the last exact level winning. The default
-- remains @-O1@; this selects frontend optimisation, not a JVM speed claim.
parseArgs :: [String] -> Either String JarCliOpts
parseArgs argv = go argv emptyOpts
  where
    emptyOpts :: JarCliOpts
    emptyOpts =
      JarCliOpts
        { coHome = Nothing
        , coSchema = Nothing
        , coSupervisor = Nothing
        , coSha256sum = Nothing
        , coSource = ""
        , coJarOut = Nothing
        , coOpt = "-O1"
        , coTimeoutSecs = 600
        , coCpuSecs = 60
        , coMaxJstgBytes = 1048576
        , coPrune = False
        , coTimings = False
        , coQuiet = False
        , coFrontendChecks = []
        , coNativePlanPair = False
        , coSaveMainJstg = Nothing
        , coBootJavaDeadlineMs = Nothing
        , coBootJavaHeap = Nothing
        , coBootJavaPath = Nothing
        }
    go :: [String] -> JarCliOpts -> Either String JarCliOpts
    go [] opts = finish opts
    go ("--home" : v : rest) opts = go rest (opts {coHome = Just v})
    go ("--schema" : v : rest) opts = go rest (opts {coSchema = Just v})
    go ("--supervisor" : v : rest) opts = go rest (opts {coSupervisor = Just v})
    go ("--sha256sum" : v : rest) opts = go rest (opts {coSha256sum = Just v})
    go ("-o" : v : rest) opts = go rest (opts {coJarOut = Just v})
    go ("-o" : []) _ = Left "missing value for -o"
    go ("-O0" : rest) opts = go rest (opts {coOpt = "-O0"})
    go ("-O1" : rest) opts = go rest (opts {coOpt = "-O1"})
    go ("-O2" : rest) opts = go rest (opts {coOpt = "-O2"})
    go ("-v0" : rest) opts = go rest (opts {coQuiet = True})
    go ("-dcore-lint" : rest) opts = go rest (opts {coFrontendChecks = coFrontendChecks opts ++ [CoreLint]})
    go ("-dstg-lint" : rest) opts = go rest (opts {coFrontendChecks = coFrontendChecks opts ++ [StgLint]})
    go ("-dcmm-lint" : rest) opts = go rest (opts {coFrontendChecks = coFrontendChecks opts ++ [CmmLint]})
    go ("--timeout" : v : rest) opts =
      case readMaybe v of
        Just n | n > 0 -> go rest (opts {coTimeoutSecs = n})
        _ -> Left ("--timeout needs positive seconds, got: " ++ v)
    go ("--cpu" : v : rest) opts =
      case readMaybe v of
        Just n | n > 0 -> go rest (opts {coCpuSecs = n})
        _ -> Left ("--cpu needs positive seconds, got: " ++ v)
    go ("--max-jstg-bytes" : v : rest) opts =
      case readMaybe v of
        Just n | n > 0 -> go rest (opts {coMaxJstgBytes = n})
        _ -> Left ("--max-jstg-bytes needs a positive integer, got: " ++ v)
    go ("--prune" : rest) opts = go rest (opts {coPrune = True})
    go ("--native-plan-pair" : rest) opts = go rest (opts {coNativePlanPair = True})
    go ("--timings" : rest) opts = go rest (opts {coTimings = True})
    go ("--save-main-jstg" : v : rest) opts = go rest (opts {coSaveMainJstg = Just v})
    go ("--save-main-jstg" : []) _ = Left "missing value for --save-main-jstg"
    go ("--boot-java-deadline-ms" : v : rest) opts =
      case readMaybe v of
        Just n | n > 0 -> go rest (opts {coBootJavaDeadlineMs = Just n})
        _ -> Left ("--boot-java-deadline-ms needs a positive integer, got: " ++ v)
    go ("--boot-java-deadline-ms" : []) _ = Left "missing value for --boot-java-deadline-ms"
    go ("--boot-java-heap" : v : rest) opts
      | null v = Left "--boot-java-heap needs a nonempty heap flag, got empty"
      | otherwise = go rest (opts {coBootJavaHeap = Just v})
    go ("--boot-java-heap" : []) _ = Left "missing value for --boot-java-heap"
    go ("--boot-java-path" : v : rest) opts
      | null v = Left "--boot-java-path needs a nonempty PATH, got empty"
      | otherwise = go rest (opts {coBootJavaPath = Just v})
    go ("--boot-java-path" : []) _ = Left "missing value for --boot-java-path"
    go (arg : rest) opts
      | "-" `isPrefixOf` arg = Left ("unknown or incomplete flag: " ++ arg)
      | null (coSource opts) = go rest (opts {coSource = arg})
      | otherwise = Left "at most one source file"
    finish :: JarCliOpts -> Either String JarCliOpts
    finish opts
      | null (coSource opts) = Left "missing source file"
      | coNativePlanPair opts && coPrune opts = Left "--native-plan-pair is incompatible with --prune"
      | coPrune opts && coSaveMainJstg opts /= Nothing = Left "--save-main-jstg applies to the automatic entry; refusing with --prune"
      | not (allOrNone [coBootJavaDeadlineMs opts /= Nothing, coBootJavaHeap opts /= Nothing, coBootJavaPath opts /= Nothing]) =
          Left "--boot-java-deadline-ms, --boot-java-heap and --boot-java-path must be given together"
      | otherwise = Right opts
    allOrNone :: [Bool] -> Bool
    allOrNone flags = and flags || not (or flags)

-- | Resolve the source spelling against the working directory (the
-- library keeps its absolute-only contract for 'jrSource'; the CLI
-- resolves once up front) and default the output beside it. Returns
-- the CALLER spelling alongside the canonical absolute source, the
-- absolute output, and the absolute driver cwd: the compile frontend
-- receives the caller spelling (so GHC records native-style relative
-- SrcSpans) while running with the driver cwd. Canonicalization
-- resolves symlinks (upstream @.run/@ layouts symlink the entry
-- source), so the sandbox grants cover the resolved target parent;
-- a resolution failure keeps the absolute spelling and later stages
-- refuse fail-closed.
resolvePaths :: JarCliOpts -> IO (FilePath, FilePath, FilePath, FilePath)
resolvePaths opts = do
  cwd <- getCurrentDirectory
  let display = coSource opts
      rawSrc
        | isAbsolutePath display = display
        | otherwise = cwd </> display
      out = case coJarOut opts of
        Just given
          | isAbsolutePath given -> given
          | otherwise -> cwd </> given
        Nothing -> cwd </> (takeBaseName display ++ ".jar")
  resolved <- try (canonicalizePath rawSrc) :: IO (Either IOException FilePath)
  let src = either (const rawSrc) id resolved
  return (display, src, out, cwd)

-- | Explicit all-or-nothing boot Java validation from CLI flags:
-- all three flags bind together (parser-gated) into a validated
-- config; absent flags parse to 'Nothing'. The explicit triple keeps
-- the supervised-Java opt-in byte for byte -- never silently bypassed,
-- since validation here is opt-in, not mandatory. On the automatic
-- entries, 'Nothing' no longer skips: 'SourceToJar' establishes the
-- native gate receipt instead (validated or refused). The candidate
-- automatic Java profile in 'SourceToJar' is NOT resolved on this path
-- until a genuinely qualified installed profile is bound.
bootJavaOf :: JarCliOpts -> Either String (Maybe BootJavaValidation)
bootJavaOf opts = case (coBootJavaDeadlineMs opts, coBootJavaHeap opts, coBootJavaPath opts) of
  (Nothing, Nothing, Nothing) -> Right Nothing
  (Just deadline, Just heap, Just path) ->
    case validateBootJava (BootJavaValidation deadline heap path) of
      Left why -> Left why
      Right () -> Right (Just (BootJavaValidation deadline heap path))
  _ -> Left "--boot-java-deadline-ms, --boot-java-heap and --boot-java-path must be given together"

-- | Explicit flag wins; otherwise the installed tool record binds (no
-- PATH search, no guessing).
resolveTool :: FilePath -> FilePath -> Maybe FilePath -> IO (Either String FilePath)
resolveTool home recordName given =
  case given of
    Just path -> return (Right path)
    Nothing -> readToolRecord home recordName

-- | Resolve the prune toolchain a real pruned call would use: the
-- install-bound java plus the compiler/RTS/Bouncy-Castle jars, in
-- the order the Pruner command line takes them. Search-path java
-- refuses: pruning must never run against an unbound toolchain.
pruneTools :: DiscoveredResources -> Either String PruneTools
pruneTools resources =
  case discoveredJava resources of
    SearchPathJava -> Left "java executable is not install-bound (search-path); refusing"
    AmbientJava java -> Right (PruneTools java jars)
    RecordedJava java -> Right (PruneTools java jars)
  where
    layout = discoveredLayout resources
    jars = [compilerJar layout, rtsJar layout, bcprovJar layout]

-- | Adapter window for the future real pruned call. The PruneStage
-- contract requires it to exceed the tool timeout; the +30s
-- supervisor margin is provisional and flagged for review at
-- qualification time.
pruneAdapterSecs :: JarCliOpts -> Double
pruneAdapterSecs opts = coTimeoutSecs opts + 30

-- | Make each existing stage line visible to pipe readers immediately.
-- Other stdout users keep their normal buffering and exact output bytes.
announceProgress :: String -> IO ()
announceProgress message = putStrLn message >> hFlush stdout

-- | Suppress only the routine announcement callback. Diagnostics, statuses
-- and explicitly requested timings use their existing independent paths.
withVerbosity :: JarCliOpts -> (String -> IO ()) -> String -> IO ()
withVerbosity opts announce
  | coQuiet opts = const (pure ())
  | otherwise = announce

-- | Run one source-to-JAR compilation: discover, bind schema, run the
-- frozen library, report the receipt.
runJar :: JarCliOpts -> IO ExitCode
runJar opts | coNativePlanPair opts && coPrune opts = do
  hPutStrLn stderr "--native-plan-pair is incompatible with --prune"
  return (ExitFailure 2)
runJar opts = do
  disco <- discoverInstalledResources (coHome opts)
  case disco of
    Left refusal -> do
      hPutStrLn stderr ("install undiscoverable: " ++ show refusal)
      return (ExitFailure 2)
    Right resources -> do
      let home = installHome (discoveredLayout resources)
      supFile <- resolveTool home "supervisor-path.txt" (coSupervisor opts)
      case supFile of
        Left why -> do
          hPutStrLn stderr why
          return (ExitFailure 2)
        Right sup -> do
          shaFile <- resolveTool home "sha256sum-path.txt" (coSha256sum opts)
          case shaFile of
            Left why -> do
              hPutStrLn stderr why
              return (ExitFailure 2)
            Right sha -> runWith sup sha resources
  where
    timing = if coTimings opts then stderrTiming else noTiming
    runWith sup sha resources = do
      penv <- Just <$> stagePolicyEnv resources
      let provider = policyShaProvider penv sup sha (coTimeoutSecs opts) (coCpuSecs opts)
          -- Both per-file schema/source/document digests and resource batches
          -- require the recorded stage environment. No per-file policy failure
          -- can fall back to the legacy unsandboxed provider. Runtime-root read
          -- grants still need separate Python-exclusion qualification.
          verifier = verifyResourceDigestsBatched noTiming sup sha (coTimeoutSecs opts) (coCpuSecs opts) penv
          installed = installedSchemaOf resources
          schemaPath = case coSchema opts of
            Just given -> given
            Nothing -> installed
      schema <- withPhase timing SchemaBinding $
        bindSchemaFile (coMaxJstgBytes opts) schemaPath provider installed
      case schema of
        Left why -> do
          hPutStrLn stderr why
          return (ExitFailure 2)
        Right val -> do
          (display, src, out, cwd) <- resolvePaths opts
          let req =
                JarRequest
                  { jrHome = coHome opts
                  , jrDigestProvider = Just provider
                  , jrSchema = val
                  , jrMaxJstgBytes = coMaxJstgBytes opts
                  , jrSupervisor = sup
                  , jrTimeoutSecs = coTimeoutSecs opts
                  , jrCpuSecs = coCpuSecs opts
                  , jrCaps = jarCaps
                  , jrSource = src
                  , jrSourceDisplay = display
                  , jrDriverCwd = cwd
                  , jrOutput = out
                  , jrOpt = coOpt opts
                  , jrFrontendChecks = coFrontendChecks opts
                  , jrPrune = coPrune opts
                  , jrSaveMainJstg = coSaveMainJstg opts
                  }
          -- Real pruning candidate (UNQUALIFIED: no parity/publication
          -- acceptance yet, so no support claim): the pruned announced
          -- entry keeps the exact Compiling/Linking phase lines. The
          -- legacy entry keeps its loud 'jrPrune' refusal for direct
          -- API callers; the installed 334 binary stays bound until a
          -- new candidate passes.
          --
          -- NEW QUALIFICATION CANDIDATE (UNQUALIFIED: the maintained
          -- 3-case public auto acceptance has not run yet, so no
          -- support claim): the non-prune public CLI routes to the
          -- automatic single-worker entry, which fires exactly the
          -- same two phase lines and returns the ordinary product
          -- unless exactly one worker selects a native plan. The
          -- legacy 'runSourceToJar' functions stay available in the
          -- library for API callers. The separate --native-plan-pair
          -- opt-in permits the frozen exact-two profile; the default
          -- remains single-worker auto, with no worker-name selector.
          -- On every CLI route (pruned, automatic single and pair)
          -- an absent boot config now establishes the bound native
          -- boot receipt (validated-or-refused, never silent, never
          -- Java-substituted); an explicit triple keeps the
          -- supervised Java opt-in.
          case bootJavaOf opts of
            Left why -> do
              hPutStrLn stderr ("source-to-jar refused: " ++ why)
              return (ExitFailure 2)
            Right bootJava ->
              if coPrune opts
                then case pruneTools resources of
                  Left why -> do
                    hPutStrLn stderr ("prune toolchain unbound: " ++ why)
                    return (ExitFailure 2)
                  Right tools -> do
                    outcome <-
                      runSourceToJarPrunedAnnouncedTimedWithVerifier bootJava timing verifier (withVerbosity opts announceProgress) tools (pruneAdapterSecs opts) req
                    report outcome
                else do
                  if coNativePlanPair opts
                    then do
                      outcome <- runSourceToJarPairAnnouncedTimedWithVerifier bootJava timing verifier (withVerbosity opts announceProgress) AutoTools req
                      report (fmap fst outcome)
                    else do
                      outcome <- runSourceToJarAutoAnnouncedTimedWithVerifier bootJava timing verifier (withVerbosity opts announceProgress) AutoTools req
                      report (fmap fst outcome)
    report outcome =
      case outcome of
        Left failure -> do
          hPutStrLn stderr ("source-to-jar refused: " ++ renderFailure failure)
          case failure of
            JarUsage _ -> return (ExitFailure 2)
            _ -> return (ExitFailure 1)
        -- The typed receipt stays internal: required stdout is
        -- exactly the two phase lines by default, or empty with -v0.
        Right _ -> return ExitSuccess

-- | Entry point: @--help@\/@--version@ win wherever they appear.
main :: IO ()
main = do
  argv <- getArgs
  prog <- getProgName
  if "--help" `elem` argv
    then do
      putStrLn (usage prog)
      exitWith ExitSuccess
    else if "--version" `elem` argv
      then do
        putStrLn (nativeVersion prog)
        exitWith ExitSuccess
      else case parseArgs argv of
        Left why -> do
          hPutStrLn stderr why
          hPutStrLn stderr (usage prog)
          exitWith (ExitFailure 2)
        Right opts -> runJar opts >>= exitWith
