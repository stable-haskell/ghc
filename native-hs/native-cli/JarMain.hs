-- SPDX-License-Identifier: Apache-2.0
-- | Native source-to-JAR command entry: one source file in, one
-- installed JAR out, through the frozen 'SourceToJar' library.
--
-- Operator prototype evolving toward real compiler UX (still a
-- prototype -- installed alongside the Python driver, qualified
-- only on bound scope, not the default compiler): the canonical
-- invocation is positional with defaults (@Main.hs@, default
-- @Main.jar@, @-o@, @--help@\/@--version@\/@--info@), while install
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
--
-- Unified native-CLI plan (Phase B4): the five unified-driver
-- backend spellings (@-fjvm@, @-fllvm@, @-fasm@, @-fclr@,
-- @-fwasmgc@) ride verbatim into the forwarded compiler flags and
-- resolve through the shared 'UnifiedCli.planUnifiedDriver' fold
-- once parsing succeeds -- the same fold the unified @ghc@
-- entrypoints serve, so every surface spells the same legs,
-- conflicts, and capability refusals. One spelling selects its leg
-- and the run proceeds with the validated job; two distinct
-- spellings, or '-fno-code' beside an explicitly selected leg,
-- refuse fail-closed with the canonical diagnostic (exit 2) before
-- any install discovery or compilation. Every other @-f@ flag stays
-- an ordinary compiler flag, and no '@--backend=@' spelling is
-- matched here: unknown flags still refuse at parse time.
-- See Note [Unified native-CLI plan] below.
-- See Note [Unified driver end-to-end] in 'UnifiedCli'.
module Main
  ( main
  , JarCliOpts (..)
  , bootJavaOf
  , compileOnlyAnnouncer
  , expandResponseFiles
  , jarCaps
  , parseArgs
  , usage
  , withVerbosity
  ) where

import Data.Char (isAlpha, isAlphaNum)
import Data.List (intercalate, isPrefixOf, isSuffixOf, nub, stripPrefix)
import DriverBinding (bindSchemaFile, installedSchemaOf, isAbsolutePath, readToolRecord)
import UnifiedBackend
  ( allBackends
  , backendTargetOf
  , btFlag
  , describeBackendTarget
  )
import GhcExtensions (ghcSupportedExtensionLines, isKnownExtensionToggle)
import UnifiedCli
  ( CompilerJob (cjArgv)
  , UnifiedDriverPlan (..)
  , hasDaemonToken
  , planUnifiedDriver
  , renderDriverPlan
  , renderServeMode
  )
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
  , runSourceToJarCompileOnlyAnnouncedTimedWithVerifier
  , runSourceToJarPairAnnouncedTimedWithVerifier
  , runSourceToJarPrunedAnnouncedTimedWithVerifier
  , validateBootJava
  )
import Control.Exception (IOException, try)
import SupervisedCapture (CaptureCaps (..))
import System.Directory (canonicalizePath, doesFileExist, getCurrentDirectory, getFileSize)
import System.Environment (getArgs, getProgName)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>), takeBaseName, takeDirectory)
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

-- | Installed-program facts for @--info@: the exact @--version@
-- line, the default unified-driver plan rendered in-process through
-- the shared 'UnifiedCli' fold (empty argv always plans: the JVM
-- default with no capability interaction), and the backend/package
-- spellings this CLI forwards into that fold. Pure and total: the
-- 'Left' rendering names the shared diagnostic if the empty-argv
-- contract ever changes, so the introspection can never throw.
-- See Note [Unified native-CLI info] below.
nativeInfo :: String -> String
nativeInfo prog =
  nativeVersion prog
    ++ "\ndefault plan: " ++ defaultPlanLine
    ++ "\nbackends:" ++ backendSpellings
    ++ "\npackages: -package " ++ blessedPackage
  where
    defaultPlanLine = case planUnifiedDriver [] of
      Left refusal -> "refused: " ++ refusal
      Right plan -> renderDriverPlan plan
    backendSpellings =
      " " ++ unwords (map (btFlag . describeBackendTarget) allBackends)

-- | Bare numeric version for @--numeric-version@: the dotted number
-- from the 'nativeVersion' line without the @-prototype@ qualifier
-- (GHC's numeric probe likewise strips every non-numeric suffix, so
-- tooling can compare versions mechanically). Pure and total.
-- See Note [Unified native-CLI opts] below.
nativeNumericVersion :: String
nativeNumericVersion = "0.1.0"

-- | The install's resource library directory for @--print-libdir@: the
-- discovered home's @libexec\/ghc-jvm@ directory, which plays the
-- GHC-libdir role here (schemas, compiler\/RTS jars, tool records --
-- the artifacts compilation binds). Pure and total in the argument;
-- the caller discovers the install first (undiscoverable installs
-- refuse before this is applied).
-- See Note [Unified native-CLI opts] below.
printLibdirOf :: DiscoveredResources -> FilePath
printLibdirOf resources =
  installHome (discoveredLayout resources) </> "libexec/ghc-jvm"

-- | Explicit @--home DIR@ scan for install-bound probes
-- (@--print-libdir@): the first @--home@ pair's value wins, exactly
-- like the compile path's explicit-home precedence; a dangling
-- @--home@ or any other shape contributes nothing and discovery
-- falls back to @GHC_JVM_HOME@\/exe-relative selection. Total: no
-- shape throws and no probe reads further than this scan.
-- See Note [Unified native-CLI opts] below.
explicitHomeOf :: [String] -> Maybe FilePath
explicitHomeOf ("--home" : v : _) = Just v
explicitHomeOf (_ : rest) = explicitHomeOf rest
explicitHomeOf [] = Nothing

-- | Pinned interface ABI identity for @--abi-hash@: the target,
-- prototype version, and interface-summary schema version this CLI's
-- @--show-iface@ summary bytes conform to. Pure and total: the probe
-- prints this one line with no install discovery, no compilation, and
-- no process delegation.
-- See Note [Unified native-CLI iface] below.
nativeAbiHash :: String
nativeAbiHash = "iface-abi: jvm-unknown-java25-0.1.0-v1"

-- | The @FILE@ word following the first @--show-iface@ token, when it
-- is a usable path shape: nonempty, not flag-led, and free of
-- NUL\/CR\/LF transport hazards. Anything else (a missing value, a
-- flag in value position, a blank, or a smuggled control) answers
-- 'Nothing' and the caller refuses fail-closed with exit 2. Total: no
-- shape throws.
-- See Note [Unified native-CLI iface] below.
showIfaceFileOf :: [String] -> Maybe FilePath
showIfaceFileOf argv = case dropWhile (/= "--show-iface") argv of
  (_ : file : _) | usableIfacePath file -> Just file
  _ -> Nothing
  where
    usableIfacePath file =
      not (null file)
        && not ("-" `isPrefixOf` file)
        && all (`notElem` "\0\r\n") file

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
  -- | GHC compile-only mode (@-c@): no link, no @Main@ entry
  -- requirement; the real frontend typechecks and emits
  -- object/interface files (see 'Note [Compile-only output
  -- placement]' in 'SourceToJar').
  , coCompileOnly :: !Bool
  -- | Whole-module lane (@--make@): without @-o@ this is compile-only
  -- (the adapter's multimod no-link rows); with @-o@ it links.
  , coMake :: !Bool
  -- | Extra source/module-name positionals beyond the first, in CLI
  -- order. Only admitted with @-c@/@--make@ (the link lane keeps its
  -- historical exactly-one-source shape).
  , coExtraSources :: ![FilePath]
  -- | Forwarded GHC flags in CLI order (the adapter's validated set:
  -- @-X@ toggles, @-W@ groups, pinned @-W\<name\>@ spellings and
  -- pinned @-Werror=\<name\>@\/@-Wno-error=\<name\>@ payloads,
  -- @-fwarn-@ controls, @-optc@ C warning controls, exact @-f@/@-d@
  -- spellings, @-cpp@,
  -- @-haddock@, @-no-hs-main@, @-no-link@, @-rtsopts@, the HIE
  -- cluster, @-i\<dir\>@ paths, @-package@/@-unit@/@-main-is@/
  -- @-this-unit-id@ pairs, @-with-rtsopts@, @-dppr-cols@ widths,
  -- @-v1@, and a @+RTS ... -RTS@ word bracket (see 'Note [RTS
  -- bracket forwarding]' below). The real frontend validates every
  -- combination loudly; placement flags never ride here.
  , coGhcArgs :: ![String]
  -- | @-i\<dir\>@ import paths (also present verbatim in
  -- 'coGhcArgs'); used to resolve module-name positionals exactly
  -- like GHC resolves them against @-i@ roots plus the driver cwd.
  , coIncludeDirs :: ![String]
  -- | Accepted testsuite/makefile placement spellings (the staged
  -- frontend keeps its own @-outputdir@; see 'Note [Compile-only
  -- output placement]' in 'SourceToJar').
  , coOutputDir :: !(Maybe FilePath)
  , coHidir :: !(Maybe FilePath)
  , coOdir :: !(Maybe FilePath)
  , coHiedir :: !(Maybe FilePath)
  -- | @-stubdir DIR@ \/ @-dumpdir DIR@: validated and recorded only.
  -- The JVM lane emits no C stubs and no on-disk dump files, so
  -- nothing consumes them; see 'Note [Unified native-CLI build paths]'.
  , coStubdir :: !(Maybe FilePath)
  , coDumpdir :: !(Maybe FilePath)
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
    ++ " [SRC] [-o OUT] [-O|-O0|-O1|-O2] [-v0|-v1|-v3] [-c] [--make] [--home H] [--schema S]"
    ++ " [-dcore-lint] [-dstg-lint] [-dcmm-lint]"
    ++ " [--supervisor SV] [--sha256sum E]"
    ++ " [--timeout S] [--cpu S] [--max-jstg-bytes N] [--prune]"
    ++ " [--native-plan-pair] [--timings] [--save-main-jstg DIR]"
    ++ " [--boot-java-deadline-ms N --boot-java-heap FLAG --boot-java-path PATH]"
    ++ " [GHC-FLAGS] [--help] [--version] [--numeric-version] [--info]\n"
    ++ " [--supported-extensions] [--supported-languages] [--print-libdir]\n"
    ++ " [--show-iface FILE] [--abi-hash]\n"
    ++ "  one source file is required (several with -c/--make, or several\n"
    ++ "  without -o for compile-only: with -o several sources link);\n"
    ++ "  OUT defaults to <Base>.jar beside the working directory; home,\n"
    ++ "  schema, supervisor, and sha256sum default to the installed\n"
    ++ "  layout and its tool records (flags override).\n"
    ++ "  -c compiles without linking (object/interface files, no Main\n"
    ++ "  required); --make without -o compiles without linking, with -o\n"
    ++ "  it links. GHC-FLAGS are the testsuite adapter's validated set\n"
    ++ "  (-X<Ext>, -W/-Wall/-Werror, pinned -W<name> spellings and\n"
    ++ "  pinned -Werror=<name>/-Wno-error=<name> payloads,\n"
    ++ "  -fwarn-/-fno-warn- controls, -optc -w/-W/-W<name>/-Wno-<name>\n"
    ++ "  C warning controls, exact -f/-d spellings, -cpp,\n"
    ++ "  -haddock, -no-hs-main, -package template-haskell, -rtsopts,\n"
    ++ "  -with-rtsopts, +RTS ... -RTS, -i<dir>, -B<dir> (joined only),\n"
    ++ "  --frontend NAME (dotted module name), -unit/-main-is values,\n"
    ++ "  -outputdir/-hidir/-odir/-hiedir, -hie-file), forwarded to the real GHC\n"
    ++ "  frontend, which validates every combination loudly. Genuinely\n"
    ++ "  unknown flags still refuse with exit 2.\n"
    ++ "  Early demo: --prune enables experimental metadata pruning.\n"
    ++ "  --native-plan-pair is an experimental opt-in for two return-only methods; default off, incompatible with --prune.\n"
    ++ "  -v0 suppresses routine progress; diagnostics and explicit --timings remain.\n"
    ++ "  -v3 forwards GHC -v3 and enables Java-alias/boot-reuse debug lines on stderr (otherwise silent).\n"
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
    ++ "  NOT active: no constants are claimed as installed-profile facts.)\n"
    ++ "  --info prints target, backend/package facts and the default\n"
    ++ "  unified-driver plan line, then exits 0 (after --help/--version).\n"
    ++ "  --numeric-version prints the bare 0.1.0 number and exits 0.\n"
    ++ "  --supported-extensions prints the shared curated extension\n"
    ++ "  names (one per line, same table as --help extensions) and\n"
    ++ "  exits 0; --supported-languages prints the four pinned\n"
    ++ "  editions and exits 0; --print-libdir prints the discovered\n"
    ++ "  install's libexec/ghc-jvm directory and exits 0 (undiscoverable\n"
    ++ "  installs refuse with exit 2, like compilation). Daemon tokens\n"
    ++ "  (--daemon/--lsp/--dap/--mcp/--seed/--health/--self-check) plan\n"
    ++ "  through the shared unified-driver fold and refuse with exit 2:\n"
    ++ "  this CLI links no serve lane. See Note [Unified native-CLI opts].\n"
    ++ "  --show-iface FILE prints the prototype interface summary (the\n"
    ++ "  given path plus its byte size, read fully in-process) and exits\n"
    ++ "  0; --abi-hash prints the pinned interface ABI identity line and\n"
    ++ "  exits 0. Neither discovers the install nor compiles; malformed\n"
    ++ "  shapes refuse with exit 2. See Note [Unified native-CLI iface].\n"
    ++ "  -stubdir DIR and -dumpdir DIR are validated (nonempty, no\n"
    ++ "  NUL/newline) and accepted; the JVM lane writes neither C stubs\n"
    ++ "  nor dump files. See Note [Unified native-CLI build paths].\n"
    ++ "  -static, -dynamic, -fPIC, -fno-PIC and bare -i (empty the import\n"
    ++ "  path) are forwarded to the frontend.\n"
    ++ "  See Note [Unified native-CLI build mode].\n"
    ++ "  -package-db PATH, -package-env FILE|-, -clear-package-db,\n"
    ++ "  -global-package-db, -user-package-db and -hide-all-packages are\n"
    ++ "  forwarded; contradictions refuse.\n"
    ++ "  See Note [Unified native-CLI package stack].\n"
    ++ "  -W<group> and -Wno-<group> (default, extra, all, everything, compat,\n"
    ++ "  unused-binds) and -Wwarn are forwarded; valid custom -Wx-<cat>\n"
    ++ "  names are forwarded. Unknown -W/-f flags refuse compactly\n"
    ++ "  (single line, no usage); -trust/-distrust PKG, -trust=<pkg>,\n"
    ++ "  -distrust-all-packages/-fpackage-trust are forwarded.\n"
    ++ "  See Note [Unified native-CLI warning groups].\n"
    ++ "  See Note [Unified native-CLI Safe Haskell trust].\n"
    ++ "  -O3 selects -O2 like GHC (the last level wins); -O4.. and -Odph refuse.\n"
    ++ "  See Note [Unified native-CLI optimisation levels].\n"
    ++ "  -X<Ext>/-XNo<Ext> take any GHC 9.14 extension; unknown names refuse.\n"
    ++ "  -fdiagnostics-color={always,auto,never}, -ferror-spans, -fno-error-spans.\n"
    ++ "  See Note [Unified native-CLI language extensions].\n"
    ++ "  -threaded, -dynamic-too, -rtsopts=<policy>, -hisuf/-osuf <ext>,\n"
    ++ "  -D<name>[=<v>], -U<name>, -I<dir> are forwarded.\n"
    ++ "  See Note [Unified native-CLI RTS and linking options].\n"
    ++ "  -package-name <n>, -j[N], -feager-blackholing, -fexcess-precision.\n"
    ++ "  See Note [Unified native-CLI package identity and parallelism].\n"
    ++ backendUsageSegment

-- | Parse argv: flags anywhere, one positional source (several with
-- @-c@\/@--make@), bare @-O@\/@-O0@\/@-O1@\/@-O2@, with the last exact
-- level winning (@-O@ is GHC's documented @-O1@ alias). The default
-- remains @-O1@; this selects frontend optimisation, not a JVM speed
-- claim. Testsuite GHC flags (@-X@, @-W@, @-f@, @-d@, ...) are
-- accepted by exact spelling or pinned grammar and forwarded verbatim
-- to the real frontend (see 'testsuiteForwardFlags'); genuinely
-- unknown flags still refuse, exactly like before.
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
        , coCompileOnly = False
        , coMake = False
        , coExtraSources = []
        , coGhcArgs = []
        , coIncludeDirs = []
        , coOutputDir = Nothing
        , coHidir = Nothing
        , coOdir = Nothing
        , coHiedir = Nothing
        , coStubdir = Nothing
        , coDumpdir = Nothing
        }
    go :: [String] -> JarCliOpts -> Either String JarCliOpts
    go [] opts = finish opts
    go ("--home" : v : rest) opts = go rest (opts {coHome = Just v})
    go ("--schema" : v : rest) opts = go rest (opts {coSchema = Just v})
    go ("--supervisor" : v : rest) opts = go rest (opts {coSupervisor = Just v})
    go ("--sha256sum" : v : rest) opts = go rest (opts {coSha256sum = Just v})
    -- Frontend plugin selection (@--frontend NAME@): exactly one
    -- dotted module-name word, forwarded verbatim with the other
    -- compiler flags; the real frontend resolves it loudly. Missing,
    -- flag-shaped, blank, NUL\/newline-smuggled, and non-module
    -- values refuse fail-closed at parse time (exit 2), so no daemon
    -- token can smuggle into the forwarded words in value position.
    -- The @--frontend=@ shape is not a probe and refuses as an
    -- unknown flag like every other misspelling.
    -- See Note [Unified native-CLI iface] below.
    go ("--frontend" : v : rest) opts
      | null v || "-" `isPrefixOf` v || any (`elem` "\0\r\n") v =
          Left "--frontend needs one nonempty module name, not a flag, blank, or NUL/newline input"
      | not (isModuleName v) =
          Left ("unsupported --frontend value " ++ show v ++ "; need a dotted module name like My.Frontend")
      | otherwise = go rest (opts {coGhcArgs = coGhcArgs opts ++ ["--frontend", v]})
    go ("--frontend" : []) _ = Left "missing value for --frontend"
    go ("-o" : v : rest) opts
      | null v || any (`elem` "\0\r\n") v = Left "need one nonempty -o output path (no NUL/newline smuggling)"
      | "-" `isPrefixOf` v = Left "need one nonempty -o output path, not a flag"
      | otherwise = go rest (opts {coJarOut = Just v})
    go ("-o" : []) _ = Left "missing value for -o"
    go ("-O" : rest) opts = go rest (opts {coOpt = "-O1"})
    go ("-O0" : rest) opts = go rest (opts {coOpt = "-O0"})
    go ("-O1" : rest) opts = go rest (opts {coOpt = "-O1"})
    go ("-O2" : rest) opts = go rest (opts {coOpt = "-O2"})
    -- GHC clamps every level above 2 to -O2; only -O3 is admitted.
    -- See Note [Unified native-CLI optimisation levels].
    go ("-O3" : rest) opts = go rest (opts {coOpt = "-O2"})
    go ("-v0" : rest) opts = go rest (opts {coQuiet = True})
    go ("-v1" : rest) opts = go rest (opts {coQuiet = False, coGhcArgs = coGhcArgs opts ++ ["-v1"]})
    -- Debug verbosity: forwarded to the real frontend like -v1, and
    -- arms the Java-alias/boot-reuse debug lines on stderr (silent
    -- otherwise). -v2 stays refused: no live row carries it.
    go ("-v3" : rest) opts = go rest (opts {coQuiet = False, coGhcArgs = coGhcArgs opts ++ ["-v3"]})
    go ("-c" : rest) opts = go rest (opts {coCompileOnly = True})
    -- Build modes are idempotent flags, not singletons (see Note
    -- [Unified native-CLI deterministic build flags]): repeats in
    -- any order parse to the same options as one occurrence, matching
    -- the pinned GHC 9.14 oracle.
    go ("--make" : rest) opts = go rest (opts {coMake = True})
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
    go ("-package" : v : rest) opts
      -- See Note [Unified native-CLI boot-package allowlist].
      | v `notElem` bootPackages = Left ("unsupported -package value " ++ show v ++ "; only " ++ intercalate ", " (map ("-package " ++) bootPackages) ++ " ride")
      | otherwise = go rest (opts {coGhcArgs = coGhcArgs opts ++ ["-package", v]})
    go ("-package" : []) _ = Left "missing value for -package"
    go (arg : rest) opts
      | Just v <- stripPrefix "-package=" arg =
          if v `elem` bootPackages
            then go rest (opts {coGhcArgs = coGhcArgs opts ++ ["-package", v]})
            else Left ("unsupported -package= value " ++ show v ++ "; only " ++ intercalate ", " (map ("-package=" ++) bootPackages) ++ " ride")
    go ("-unit" : v : rest) opts
      -- See Note [Unified native-CLI unit response files].
      | not (isUnitArgValue v) = Left ("unsupported -unit value " ++ show v ++ "; need a unit id like main or @<unit-file>")
      | otherwise = go rest (opts {coGhcArgs = coGhcArgs opts ++ ["-unit", v]})
    go ("-unit" : []) _ = Left "missing value for -unit"
    go (arg : rest) opts
      | Just v <- stripPrefix "-unit=" arg =
          if isUnitArgValue v
            then go rest (opts {coGhcArgs = coGhcArgs opts ++ ["-unit", v]})
            else Left ("unsupported -unit= value " ++ show v ++ "; need a unit id like main or @<unit-file>")
    go ("-this-unit-id" : v : rest) opts
      | null v || "-" `isPrefixOf` v || any (`elem` "\0\r\n \t") v =
          Left "-this-unit-id needs one nonempty value, not a flag, blank, or whitespace/NUL input"
      | not (isUnitValue v) = Left ("unsupported -this-unit-id value " ++ show v ++ "; need a unit id like main or unit-1.0")
      | otherwise = go rest (opts {coGhcArgs = coGhcArgs opts ++ ["-this-unit-id", v]})
    go ("-this-unit-id" : []) _ = Left "missing value for -this-unit-id"
    -- See Note [Unified native-CLI package identity and parallelism].
    go ("-package-name" : v : rest) opts
      | isPackageNameValue v = go rest (opts {coGhcArgs = coGhcArgs opts ++ ["-package-name", v]})
      | otherwise = Left ("-package-name needs one package name like base or my-pkg-1.0, got: " ++ show v)
    go ("-package-name" : []) _ = Left "missing value for -package-name"
    go ("-main-is" : v : rest) opts
      | not (isMainIsValue v) = Left ("unsupported -main-is value " ++ show v ++ "; need a dotted entry path like Main.main")
      | otherwise = go rest (opts {coGhcArgs = coGhcArgs opts ++ ["-main-is", v]})
    go ("-main-is" : []) _ = Left "missing value for -main-is"
    go ("-with-rtsopts" : v : rest) opts
      | null v || any (`elem` "\0\r\n") v = Left "-with-rtsopts needs one nonempty value (no NUL/newline smuggling)"
      | otherwise = go rest (opts {coGhcArgs = coGhcArgs opts ++ ["-with-rtsopts", v]})
    go ("-with-rtsopts" : []) _ = Left "missing value for -with-rtsopts"
    -- See Note [Unified native-CLI RTS and linking options].
    -- See Note [Unified native-CLI placement normalization].
    go ("-dynamic-too" : rest) opts
      | "-dynamic-too" `elem` coGhcArgs opts = go rest opts
      | otherwise = go rest (opts {coGhcArgs = coGhcArgs opts ++ ["-dynamic-too"]})
    go ("-hisuf" : v : rest) opts = suffixFlag "-hisuf" v rest opts
    go ("-hisuf" : []) _ = Left "missing value for -hisuf"
    go ("-osuf" : v : rest) opts = suffixFlag "-osuf" v rest opts
    go ("-osuf" : []) _ = Left "missing value for -osuf"
    -- Note [RTS bracket forwarding]: a @+RTS ... -RTS@ word bracket
    -- among the forwarded GHC flags (the upstream heap-cap rows carry
    -- it as extra compiler words, split into separate argv words by
    -- the driver). The pinned frontend is linked @-rtsopts@ exactly
    -- like the oracle @ghc@ binary, so its own RTS consumes such a
    -- bracket from its argv before @main@ runs; the bracket therefore
    -- rides verbatim in CLI order onto 'coGhcArgs' (see 'Note [RTS
    -- bracket forwarding]' in 'SourceToJar' for the receiving-end
    -- contract). Shapes mirror the receiving classifier: a @+RTS@
    -- opener runs to the next @-RTS@ (an unclosed opener runs to the
    -- end of argv, exactly like the consuming RTS), an empty bracket
    -- rides, a stray @-RTS@ rides (the oracle silently ignores it),
    -- and nesting stays inside the enclosing region. The single shape
    -- refused here is the transport hazard the supervised invocation
    -- cannot carry: a NUL\/CR\/LF smuggled inside a bracket word.
    -- General: no test-name matching, no new user flags -- only GHC's
    -- own @+RTS@\/@-RTS@ markers are recognized.
    go ("+RTS" : rest) opts =
      case break (== "-RTS") rest of
        (payload, closer) ->
          case filter (any (`elem` "\0\r\n")) payload of
            (bad : _) ->
              Left ("RTS bracket word carries NUL/CR/LF; refusing smuggled RTS bracket: " ++ show bad)
            [] ->
              go (drop 1 closer) (opts {coGhcArgs = coGhcArgs opts ++ (["+RTS"] ++ payload ++ take 1 closer)})
    go ("-RTS" : rest) opts = go rest (opts {coGhcArgs = coGhcArgs opts ++ ["-RTS"]})
    go ("-outputdir" : v : rest) opts = dirFlag "outputdir" (setOutputDir opts) v rest
    go ("-outputdir" : []) _ = Left "missing value for -outputdir"
    go ("-hidir" : v : rest) opts = dirFlag "hidir" (setHidir opts) v rest
    go ("-hidir" : []) _ = Left "missing value for -hidir"
    go ("-odir" : v : rest) opts = dirFlag "odir" (setOdir opts) v rest
    go ("-odir" : []) _ = Left "missing value for -odir"
    go ("-hiedir" : v : rest) opts = dirFlag "hiedir" (setHiedir opts) v rest
    go ("-hiedir" : []) _ = Left "missing value for -hiedir"
    -- See Note [Unified native-CLI build paths] below.
    go ("-stubdir" : v : rest) opts = dirFlag "stubdir" (\d -> opts {coStubdir = Just d}) v rest
    go ("-stubdir" : []) _ = Left "missing value for -stubdir"
    go ("-dumpdir" : v : rest) opts = dirFlag "dumpdir" (\d -> opts {coDumpdir = Just d}) v rest
    go ("-dumpdir" : []) _ = Left "missing value for -dumpdir"
    go ("-hie-file" : v : rest) opts
      | null v || any (`elem` "\0\r\n") v = Left "-hie-file needs one nonempty value (no NUL/newline smuggling)"
      | otherwise = go rest (opts {coGhcArgs = coGhcArgs opts ++ ["-hie-file", v]})
    go ("-hie-file" : []) _ = Left "missing value for -hie-file"
    go ("-optc" : v : rest) opts
      | isOptcWarningValue v = go rest (opts {coGhcArgs = coGhcArgs opts ++ ["-optc", v]})
      | otherwise = Left ("-optc needs one warning-shaped value like -Wno-implicit, got: " ++ v)
    go ("-optc" : []) _ = Left "missing value for -optc"
    -- See Note [Unified native-CLI C/CPP/linker passthrough].
    go ("-optP" : v : rest) opts = passValue "-optP" v rest opts
    go ("-optP" : []) _ = Left "missing value for -optP"
    go ("-optl" : v : rest) opts = passValue "-optl" v rest opts
    go ("-optl" : []) _ = Left "missing value for -optl"
    go ("-framework" : v : rest) opts = frameworkValue "-framework" v rest opts
    go ("-framework" : []) _ = Left "missing value for -framework"
    go ("-framework-path" : v : rest) opts = passDir "-framework-path" v rest opts
    go ("-framework-path" : []) _ = Left "missing value for -framework-path"
    -- See Note [Unified native-CLI package stack].
    go ("-package-db" : v : rest) opts = stackValue "-package-db" False v rest opts
    go ("-package-db" : []) _ = Left "missing value for -package-db"
    go ("-package-env" : v : rest) opts = stackValue "-package-env" True v rest opts
    go ("-package-env" : []) _ = Left "missing value for -package-env"
    -- See Note [Unified native-CLI Safe Haskell trust] below.
    go ("-trust" : v : rest) opts = trustValue "-trust" v rest opts
    go ("-trust" : []) _ = Left "missing value for -trust"
    go ("-distrust" : v : rest) opts = trustValue "-distrust" v rest opts
    go ("-distrust" : []) _ = Left "missing value for -distrust"
    go ("-ignore-dot-ghci" : _) _ =
      Left "unsupported GHCi flag -ignore-dot-ghci; no interpreter lane (use -fno-code lane flags)"
    go (arg : rest) opts
      -- Compiler library directory (@-B\<dir\>@, joined spelling
      -- only): forwarded verbatim with the other compiler flags; the
      -- real frontend resolves it loudly. Bare @-B@, the split
      -- @-B \<dir\>@ form, flag-led payloads, and NUL\/newline
      -- smuggling refuse fail-closed at parse time (exit 2), so no
      -- daemon token can smuggle into the forwarded words.
      -- See Note [Unified native-CLI iface] below.
      | "-B" `isPrefixOf` arg = bindLibDir arg rest opts
      | Just name <- attachedPlacementFlag arg =
          Left ("-" ++ name ++ " takes its value as the next word (split spelling), got: " ++ arg)
      | Just (flag, payload) <- joinedPassthrough arg = passValue flag payload rest opts
      | Just dir <- stripPrefix "-L" arg = passDir "-L" dir rest opts
      | Just lib <- stripPrefix "-l" arg, isLibName lib = go rest (opts {coGhcArgs = coGhcArgs opts ++ [arg]})
      | isTrustJoined arg =
          if null (trustJoinedPayload arg) || any (`elem` "\0\r\n") (trustJoinedPayload arg)
            then Left ("trust flag needs a nonempty package payload (no blank/NUL/CR/LF input), got: " ++ arg)
            else go rest (opts {coGhcArgs = coGhcArgs opts ++ [arg]})
      | arg `elem` testsuiteForwardFlags = go rest (opts {coGhcArgs = coGhcArgs opts ++ [arg]})
      | isNumericFFlag arg = go rest (opts {coGhcArgs = coGhcArgs opts ++ [arg]})
      | isLanguageToggle arg = go rest (opts {coGhcArgs = coGhcArgs opts ++ [arg]})
      | isWarningFlag arg = go rest (opts {coGhcArgs = coGhcArgs opts ++ [arg]})
      | isCustomWarningFlag arg = go rest (opts {coGhcArgs = coGhcArgs opts ++ [arg]})
      | isWarningErrorPayload arg = go rest (opts {coGhcArgs = coGhcArgs opts ++ [arg]})
      | isWarningControl arg = go rest (opts {coGhcArgs = coGhcArgs opts ++ [arg]})
      | isOptcWarning arg = go rest (opts {coGhcArgs = coGhcArgs opts ++ [arg]})
      -- Bare @-i@ empties the import path like GHC (Note [Unified
      -- native-CLI build mode]); it still rides in CLI order.
      | arg == "-i" = go rest (opts {coGhcArgs = coGhcArgs opts ++ [arg], coIncludeDirs = []})
      | isIncludeDir arg = go rest (opts {coGhcArgs = coGhcArgs opts ++ [arg], coIncludeDirs = coIncludeDirs opts ++ splitIncludeRoots (drop 2 arg)})
      | isWithRtsoptsEq arg = go rest (opts {coGhcArgs = coGhcArgs opts ++ [arg]})
      | isJobsFlag arg = go rest (opts {coGhcArgs = coGhcArgs opts ++ [arg]})
      | isRtsoptsPolicy arg || isCppDefine arg = go rest (opts {coGhcArgs = coGhcArgs opts ++ [arg]})
      | "-this-unit-id=" `isPrefixOf` arg =
          if isUnitValue (drop (length "-this-unit-id=") arg)
            then go rest (opts {coGhcArgs = coGhcArgs opts ++ [arg]})
            else Left "-this-unit-id= needs a nonempty unit-id payload (no blank/whitespace/NUL/newline input)"
      | "-dppr-cols" `isPrefixOf` arg =
          case dpprColsPayload arg of
            Just _ -> go rest (opts {coGhcArgs = coGhcArgs opts ++ [arg]})
            Nothing -> Left ("unsupported -dppr-cols spelling " ++ show arg ++ "; need -dppr-cols=<decimal> or -dppr-cols<decimal>")
      -- Unified backend spellings ride verbatim into 'coGhcArgs'
      -- with the other forwarded compiler flags; the shared
      -- 'planUnifiedDriver' fold resolves (or refuses) the selection
      -- once parsing succeeds (see 'main').
      -- See Note [Unified native-CLI plan] below.
      | isBackendFlag arg = go rest (opts {coGhcArgs = coGhcArgs opts ++ [arg]})
      | "-" `isPrefixOf` arg = Left ("unknown or incomplete flag: " ++ arg)
      | isTestsuiteSource arg = addSource arg rest opts
      | otherwise = Left ("unsupported source/input " ++ show arg ++ "; need a .hs file or module name")
    -- | One C-preprocessor\/linker passthrough value (@-optP V@,
    -- @-optl V@, or their joined @-optP-DX@ spellings): nonempty and free
    -- of NUL\/CR\/LF. Rides as the split pair in CLI order.
    passValue :: String -> String -> [String] -> JarCliOpts -> Either String JarCliOpts
    passValue flag v rest opts
      | null v || any (`elem` "\0\r\n") v =
          Left (flag ++ " needs one nonempty value (no NUL/newline smuggling)")
      | otherwise = go rest (opts {coGhcArgs = coGhcArgs opts ++ [flag, v]})
    -- | A library or framework search directory (@-L@, @-framework-path@).
    -- Joined @-L\<dir\>@ rides joined; the split flag rides as a pair.
    passDir :: String -> String -> [String] -> JarCliOpts -> Either String JarCliOpts
    passDir flag v rest opts
      | null v || any (`elem` "\0\r\n") v =
          Left (flag ++ " needs one nonempty directory (no NUL/newline smuggling)")
      | "-" `isPrefixOf` v = Left (flag ++ " needs a directory, not a flag, got: " ++ show v)
      | flag == "-L" = go rest (opts {coGhcArgs = coGhcArgs opts ++ [flag ++ v]})
      | otherwise = go rest (opts {coGhcArgs = coGhcArgs opts ++ [flag, v]})
    -- | A @-framework@ name: one library-name-shaped word.
    frameworkValue :: String -> String -> [String] -> JarCliOpts -> Either String JarCliOpts
    frameworkValue flag v rest opts
      | isLibName v = go rest (opts {coGhcArgs = coGhcArgs opts ++ [flag, v]})
      | otherwise = Left (flag ++ " needs one framework name, got: " ++ show v)
    -- | One @-hisuf@\/@-osuf@ pair: a nonempty alphanumeric suffix.
    suffixFlag flag v rest opts
      | isSuffixValue v = go rest (opts {coGhcArgs = coGhcArgs opts ++ [flag, v]})
      | otherwise = Left (flag ++ " needs one alphanumeric suffix like hi or o, got: " ++ show v)
    setOutputDir opts v = opts {coOutputDir = Just v}
    setHidir opts v = opts {coHidir = Just v}
    setOdir opts v = opts {coOdir = Just v}
    setHiedir opts v = opts {coHiedir = Just v}
    -- | Bind one joined @-B\<dir\>@ word: the payload must be a
    -- non-flag directory shape free of NUL\/CR\/LF transport
    -- hazards. Total: every @-B@-led word answers, admitted words
    -- riding verbatim into 'coGhcArgs' for the shared
    -- 'planUnifiedDriver' fold to resolve like every other forwarded
    -- compiler flag.
    -- See Note [Unified native-CLI iface] below.
    bindLibDir :: String -> [String] -> JarCliOpts -> Either String JarCliOpts
    bindLibDir arg rest opts = case drop 2 arg of
      [] -> Left "missing value for -B: need the joined -B<dir> spelling (no split -B <dir> form)"
      payload
        | "-" `isPrefixOf` payload -> Left ("-B<dir> needs a directory, not a flag, got: " ++ show arg)
        | any (`elem` "\0\r\n") payload -> Left "-B<dir> needs a directory (no NUL/newline smuggling)"
        | otherwise -> go rest (opts {coGhcArgs = coGhcArgs opts ++ [arg]})
    dirFlag :: String -> (String -> JarCliOpts) -> String -> [String] -> Either String JarCliOpts
    dirFlag name set v rest
      | null v || any (`elem` "\0\r\n") v = Left ("-" ++ name ++ " needs one nonempty directory (no NUL/newline smuggling)")
      | "-" `isPrefixOf` v = Left ("-" ++ name ++ " needs a directory, not a flag, got: " ++ show v)
      | otherwise = go rest (set (normalizeDir v))
    -- | One package-stack value word (@-package-db PATH@,
    -- @-package-env FILE@): nonempty, free of NUL\/CR\/LF, and not
    -- flag-led (only @-package-env -@, the "no environment" spelling,
    -- may be a bare dash). Rides verbatim in CLI order.
    stackValue :: String -> Bool -> String -> [String] -> JarCliOpts -> Either String JarCliOpts
    stackValue name dashOk v rest opts
      | null v || any (`elem` "\0\r\n") v =
          Left (name ++ " needs one nonempty value (no NUL/newline smuggling)")
      | "-" `isPrefixOf` v && not (dashOk && v == "-") =
          Left (name ++ " needs a path, not a flag, got: " ++ show v)
      | otherwise = go rest (opts {coGhcArgs = coGhcArgs opts ++ [name, v]})
    -- | One Safe Haskell trust value (@-trust PKG@, @-distrust PKG@):
    -- nonempty, not flag-led, free of NUL/CR/LF; package renaming
    -- suffixes ride in the single value word. Mirrors the adapter.
    trustValue :: String -> String -> [String] -> JarCliOpts -> Either String JarCliOpts
    trustValue name v rest opts
      | null v || "-" `isPrefixOf` v || any (`elem` "\0\r\n") v =
          Left (name ++ " needs one nonempty package value, not a flag, blank, or NUL/CR/LF input")
      | otherwise = go rest (opts {coGhcArgs = coGhcArgs opts ++ [name, v]})
    addSource arg rest opts
      | null (coSource opts) = go rest (opts {coSource = arg})
      -- Whole-source load on every lane: the entry plus testsuite
      -- extras (the adapter strips @--make@, so multimod tops arrive
      -- here without the token). With @-o@ the request links; without
      -- @-o@ several sources select compile-only (see 'isCompileOnly').
      -- The library compiles every extra on both lanes.
      | otherwise = go rest (opts {coExtraSources = coExtraSources opts ++ [arg]})
    finish :: JarCliOpts -> Either String JarCliOpts
    finish opts
      | null (coSource opts) = Left "missing source file"
      | "-user-package-db" `elem` coGhcArgs opts && "-no-user-package-db" `elem` coGhcArgs opts =
          Left "-user-package-db contradicts -no-user-package-db"
      | length (nub (envValues (coGhcArgs opts))) > 1 =
          Left "-package-env given with contradictory values"
      | coNativePlanPair opts && coPrune opts = Left "--native-plan-pair is incompatible with --prune"
      | coPrune opts && coSaveMainJstg opts /= Nothing = Left "--save-main-jstg applies to the automatic entry; refusing with --prune"
      | isCompileOnly opts && coNativePlanPair opts = Left "--native-plan-pair needs a link; refusing with compile-only (-c / --make without -o)"
      | isCompileOnly opts && bootJavaSet opts = Left "--boot-java-deadline-ms, --boot-java-heap and --boot-java-path need a link; refusing with compile-only (-c)"
      | isCompileOnly opts && coSaveMainJstg opts /= Nothing = Left "--save-main-jstg exports the linked Main document; refusing with compile-only (-c)"
      | isCompileOnly opts && coJarOut opts /= Nothing && not (null (coExtraSources opts)) =
          Left "-o names the single object file; refusing multiple sources with -o in compile-only mode"
      | not (allOrNone [coBootJavaDeadlineMs opts /= Nothing, coBootJavaHeap opts /= Nothing, coBootJavaPath opts /= Nothing]) =
          Left "--boot-java-deadline-ms, --boot-java-heap and --boot-java-path must be given together"
      | otherwise = Right opts
    -- | True on the compile-only lane: @-c@, @--make@ without @-o@
    -- (the adapter's multimod no-link profile), or several sources
    -- without @-o@ (the stripped multimod no-link profile: multimod
    -- tops arrive without the token, and only an explicit @-o@
    -- selects the link).
    isCompileOnly :: JarCliOpts -> Bool
    isCompileOnly opts =
      coCompileOnly opts || (coMake opts && coJarOut opts == Nothing)
        || (not (null (coExtraSources opts)) && coJarOut opts == Nothing)
    bootJavaSet :: JarCliOpts -> Bool
    bootJavaSet opts = coBootJavaDeadlineMs opts /= Nothing || coBootJavaHeap opts /= Nothing || coBootJavaPath opts /= Nothing
    -- | Values of every forwarded @-package-env@ pair, in CLI order.
    envValues :: [String] -> [String]
    envValues ("-package-env" : v : more) = v : envValues more
    envValues (_ : more) = envValues more
    envValues [] = []
    allOrNone :: [Bool] -> Bool
    allOrNone flags = and flags || not (or flags)

-- | The one boot support library the pinned frontend resolves: every
-- upstream @th@\/@quotes@ member carries @-package template-haskell@
-- via @extra_hc_opts@. Mirrors the adapter's @_BLESSED_PACKAGE@.
blessedPackage :: String
blessedPackage = "template-haskell"

-- Note [Unified native-CLI boot-package allowlist]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pinned frontend resolves the full GHC 9.14 boot library set
-- from the boot archive. Pixel job-1460 showed this CLI refusing
-- boot units beyond the original five with "unsupported -package
-- value", so the demand and supply sides disagreed; w263 live rows
-- (@GMapAssoc@, @stm050@, @FullGHCVersion@) showed the same refusal
-- for @stm@. Both the space form and GHC's @=@-joined
-- @-package=<unit>@ form ride, and the @=@ form is normalised to
-- the space form before forwarding. Admission is exact bare-unit
-- matching only: anything else (non-boot units such as
-- @bogus-pkg-xyz@, Backpack/renaming expressions such as
-- @containers (Data.Map as Map)@, empty or invalid values) still
-- fails closed, as do @-fhpc@ and the package-stack flags.
-- 'blessedPackage' stays the single unit advertised by @--info@.

-- | Boot units admitted by @-package@ \/ @-package=@.
bootPackages :: [String]
bootPackages =
  [ blessedPackage, "bytestring", "ghc-prim", "ghc", "ghc-bignum"
  , "stm", "containers", "array", "binary", "deepseq", "directory"
  , "exceptions", "filepath", "ghc-boot", "ghc-boot-th", "ghc-heap"
  , "ghc-internal", "mtl", "parsec", "pretty", "process", "text"
  , "time", "transformers", "unix", "base"
  ]

-- | Exact single-token GHC spellings forwarded verbatim to the real
-- frontend. Mirrors the adapter's validated tables
-- (@_LINT_FLAGS@ minus the three lint spellings owned by
-- 'coFrontendChecks', @_OUTPUT_NORMALIZATION_FLAGS@,
-- @_ORACLE_DUMP_FLAGS@, @_PRINT_TOGGLES@,
-- @_DIAGNOSTIC_TOGGLES@, @_INTERFACE_SPELLINGS@,
-- @_CODEGEN_TOGGLES@, @_OPTIMIZER_TOGGLES@, @_DUMP_CONTROL_FLAGS@,
-- @_UNBOUNDED_DUMP_FLAGS@, the HIE cluster, @_NO_HS_MAIN_FLAGS@,
-- @_PACKAGE_DB_SUPPRESSION_FLAGS@, @_RTS_LINK_FLAGS@,
-- @_RENDERING_FLAGS@, @_WARNING_ERROR_FLAGS@,
-- @_DEBUG_OUTPUT_FLAGS@, @_CHECK_OUTPUT_FLAGS@, @_NO_LINK_FLAGS@,
-- @_VERSION_MACRO_FLAGS@, @_HADDOCK_FLAGS@, @_SOURCE_PATH_FLAGS@,
-- @_CPP_FLAGS@, @_WARNING_GROUPS@). The pinned frontend validates
-- each loudly, exactly like the native oracle run. Neighboring
-- unlisted spellings (@-fhpc@, non-warning @-optc@ payloads,
-- @-hide-all-packages@, @-fexternal-interpreter@, ...) stay on the
-- refusal path: no generic @-f@\/@-d@\/@-opt@ escape. Safe C warning
-- controls ride via 'isOptcWarning' (glued\/@=@-joined) and the
-- @-optc@ value case instead.
testsuiteForwardFlags :: [String]
testsuiteForwardFlags =
  [ "-dlinear-core-lint", "-dlint", "-dtag-inference-checks"
  , "-dsuppress-uniques", "-dsuppress-idinfo", "-dno-typeable-binds"
  , "-dppr-debug", "-dsuppress-all", "-dsuppress-ticks"
  , "-dsuppress-unfoldings", "-dkeep-comments"
  , "-ddump-splices", "-ddump-deriv", "-ddump-tc"
  , "-fprint-explicit-foralls", "-fprint-explicit-kinds"
  , "-fprint-explicit-runtime-reps", "-fprint-expanded-synonyms"
  , "-fprint-typechecker-elaboration"
  , "-fprint-explicit-coercions", "-fprint-equality-relations"
  , "-fno-print-explicit-kinds"
  , "-fdefer-type-errors", "-fdiagnostics-show-caret"
  , "-fenable-th-splice-warnings", "-fno-max-valid-hole-fits"
  , "-fno-max-refinement-hole-fits", "-fno-show-error-context"
  , "-fdefer-typed-holes", "-funclutter-valid-hole-fits", "-w"
  , "-fdefer-out-of-scope-variables", "-fdefer-diagnostics"
  , "-fno-defer-typed-holes", "-fsort-by-subsumption-hole-fits"
  , "-fwrite-interface"
  , "-no-keep-hi-files"
  , "-fcheck-prim-bounds", "-funoptimized-core-for-interpreter"
  , "-fobject-code"
  , "-flate-dmd-anal", "-fno-call-arity"
  , "-fpolymorphic-specialisation", "-fspecialise-aggressively"
  , "-fexpose-all-unfoldings", "-fno-omit-interface-pragmas"
  , "-fno-ignore-interface-pragmas", "-fomit-interface-pragmas"
  , "-fno-full-laziness"
  , "-fspec-constr", "-fworker-wrapper-cbv", "-fno-worker-wrapper"
  , "-fno-dump-with-ways", "-fdump-with-ways", "-ddump-to-file"
  , "-ddump-simpl", "-ddump-types", "-ddump-rule-firings"
  , "-ddump-rules", "-ddump-parsed-ast", "-ddump-spec"
  , "-ddump-parsed", "-ddump-prep", "-ddump-stg-final", "-ddump-ds"
  , "-ddump-rn", "-ddump-rn-ast", "-ddump-tc-ast"
  , "-ddump-rule-rewrites", "-ddump-cmm-from-stg"
  , "-ddump-exitify", "-ddump-dmdanal"
  , "-fno-code", "-fwrite-ide-info", "-fvalidate-ide-info"
  , "-ddump-hie"
  , "-no-hs-main"
  , "-no-link"
  , "-no-user-package-db"
  -- See Note [Unified native-CLI build mode].
  , "-static", "-dynamic", "-fPIC", "-fno-PIC"
  -- See Note [Unified native-CLI package stack].
  , "-clear-package-db", "-global-package-db", "-user-package-db"
  , "-hide-all-packages"
  , "-rtsopts"
  -- See Note [Unified native-CLI RTS and linking options].
  , "-threaded", "-dynamic-too"
  -- See Note [Unified native-CLI package identity and parallelism].
  , "-feager-blackholing", "-fno-eager-blackholing"
  , "-fexcess-precision", "-fno-excess-precision"
  , "-fshow-warning-groups", "-fno-diagnostics-show-caret"
  , "-fdiagnostics-color=never", "-fprint-error-index-links=never"
  , "-fdiagnostics-as-json", "-ferror-spans"
  , "-fdiagnostics-color=always", "-fprint-error-index-links=always"
  , "-fdiagnostics-color=auto", "-fno-error-spans"
  , "-Werror=compat"
  , "-dno-debug-output", "-ddebug-output"
  , "-drule-check", "-dinline-check"
  , "-fno-version-macros"
  , "-haddock"
  , "-fhide-source-paths"
  , "-cpp"
  , "-W", "-Wall", "-Werror"
  , "-Wwarn"
  -- See Note [Unified native-CLI harmless -f toggles].
  , "-funbox-strict-fields", "-fno-unbox-strict-fields"
  , "-finfo-table-map", "-fno-info-table-map", "-fpackage-trust"
  -- See Note [Unified native-CLI Safe Haskell trust] below.
  , "-distrust-all-packages", "-trust-all-packages", "-package-trust"
  , "-fregs-graph", "-floopification", "-ffull-laziness"
  , "-fno-ignore-asserts", "-fno-break-points"
  , "-fwrite-if-simplified-core", "-forig-thunk-info"
  , "-fno-omit-yields", "-fno-safe-haskell", "-fdicts-strict"
  , "-fcatch-nonexhaustive-cases", "-ffloat-in", "-fliberate-case"
  , "-fstatic-argument-transformation", "-fkeep-auto-rules"
  , "-fforce-recomp", "-fpedantic-bottoms"
  , "-fno-local-float-out-top-level", "-fsolve-constant-dicts"
  , "-fno-max-relevant-binds"
  ]

-- | Numeric @-f\<name\>=\<N\>@ toggles the testsuite forwards
-- (@-freduction-depth@, @-frefinement-level-hole-fits@,
-- @-fmax-pmcheck-models@, @-fppr-cols@). Exactly the pinned prefix
-- followed by 1..9 ASCII digits; signs, blanks, empty payloads and
-- near-miss names answer 'False'.
-- See Note [Unified native-CLI harmless -f toggles].
isNumericFFlag :: String -> Bool
isNumericFFlag arg = any check numericFPrefixes
  where
    check prefix
      | prefix `isPrefixOf` arg =
          let digits = drop (length prefix) arg
           in not (null digits) && length digits <= 9 && all (`elem` ['0' .. '9']) digits
      | otherwise = False

numericFPrefixes :: [String]
numericFPrefixes =
  [ "-freduction-depth=", "-frefinement-level-hole-fits="
  , "-fmax-pmcheck-models=", "-fppr-cols=", "-fmax-relevant-binds=" ]

-- See Note [Unified backend handoff] in 'UnifiedCli'.
-- | Whether the token is a unified-driver backend spelling. The five
-- exact spellings ('-fjvm', '-fllvm', '-fasm', '-fclr', '-fwasmgc')
-- resolve through the shared registry ('backendTargetOf'); every
-- other @-f@ flag (notably @-fno-code@) stays an ordinary compiler
-- flag and answers 'False'. Total: no shape throws.
isBackendFlag :: String -> Bool
isBackendFlag arg = case backendTargetOf arg of
  Just _target -> True
  Nothing -> False

-- See Note [Unified backend handoff] in 'UnifiedCli'.
-- | Usage segment naming the five backend spellings from the shared
-- registry, so @--help@ and every refusal surface the same legs the
-- strict layer resolves. Leg lowering arrives with the backend
-- pipeline; this entry forwards the spelling to the real frontend
-- with the other compiler flags.
backendUsageSegment :: String
backendUsageSegment =
  "  Backend selection (unified single binary):"
    ++ backendSpellings
    ++ " One spelling selects its leg; two distinct spellings refuse.\n"
    ++ "  Leg lowering arrives with the backend pipeline; the spelling\n"
    ++ "  forwards to the real frontend with the other compiler flags."
  where
    backendSpellings =
      " " ++ unwords (map (btFlag . describeBackendTarget) allBackends)

-- | Whether the token is a GHC @-X@ language toggle the pinned
-- frontend validates. Mirrors the adapter's @_is_language_toggle@:
-- exactly @-X\<Name\>@\/@-XNo\<Name\>@ with a leading uppercase
-- letter (character-class scan, no newline smuggling). JVM-style
-- @-Xss@\/@-Xmx@ shapes and bare @-X@ stay on the refusal path.
isLanguageToggle :: String -> Bool
isLanguageToggle arg = case arg of
  ('-' : 'X' : c : rest) ->
    isUpperAscii c && all isToggleChar (c : rest) && isKnownExtensionToggle (c : rest)
  _ -> False
  where
    isUpperAscii c = 'A' <= c && c <= 'Z'
    isToggleChar c =
      ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z')
        || ('0' <= c && c <= '9') || c == '_' || c == '\''

-- | Pinned warning spellings evidenced by live upstream rows.
-- Mirrors the adapter's @_WARNING_NAMES@ (the intersection of GHC
-- 9.14 @warnFlagNames@ with spellings live in @simple_build@
-- lanes, plus @missing-methods@ from the live @-Werror=@ row);
-- the pinned frontend validates each loudly. This list is also the
-- payload vocabulary for 'isWarningErrorPayload'.
warningNames :: [String]
warningNames =
  [ "all-missed-specialisations", "cpp-undef"
  , "defaulted-exception-context", "deprecated-flags"
  , "deriving-typeable", "dodgy-exports", "dodgy-imports"
  , "duplicate-exports", "gadt-mono-local-binds", "implicit-lift"
  , "incomplete-export-warnings", "incomplete-patterns"
  , "incomplete-record-selectors", "incomplete-record-updates"
  , "incomplete-uni-patterns", "invalid-haddock"
  , "missing-home-modules", "missing-methods", "missing-signatures"
  , "missed-specialisations"
  , "name-shadowing"
  , "overlapping-patterns", "overflowed-literals"
  , "partial-type-signatures", "prepositive-qualified-module"
  , "redundant-bang-patterns", "redundant-constraints"
  , "redundant-record-wildcards", "redundant-strictness-flags"
  , "safe", "simplifiable-class-constraints", "tabs"
  , "term-variable-capture", "type-defaults"
  , "unicode-bidirectional-format-characters"
  , "unrecognised-warning-flags", "unsupported-llvm-version"
  , "unused-foralls", "unused-imports", "unused-matches"
  , "unused-packages", "unused-record-wildcards", "unused-top-binds"
  , "unused-type-patterns"
  -- See Note [Unified native-CLI warning groups].
  , "unused-do-bind", "unused-local-binds", "unused-pattern-binds"
  -- See Note [Unified native-CLI harmless -f toggles].
  , "extended-warnings", "deprecations", "warnings-deprecations"
  , "typed-holes", "unsafe", "inferred-safe-imports", "inaccessible-code"
  , "deferred-out-of-scope-variables", "deferred-type-errors"
  , "useless-specialisations", "unsupported-calling-conventions"
  , "x-partial"
  , "missing-fields", "missing-export-lists", "missing-deriving-strategies"
  , "orphans", "star-is-type", "compat-unqualified-imports"
  , "identities", "monomorphism-restriction", "noncanonical-monad-instances"
  , "noncanonical-monoid-instances", "semigroup", "missing-import-lists"
  ]

-- | GHC's documented warning groups, spelled as @-W\<group\>@ or
-- @-Wno-\<group\>@. A closed set: custom @-Wx-...@ names and
-- other near-misses stay refused.
-- See Note [Unified native-CLI warning groups].
warningGroups :: [String]
warningGroups =
  [ "default", "extra", "all", "everything", "compat", "unused-binds" ]

-- | Whether the token is a pinned GHC warning spelling. Exactly
-- @-W\<name\>@\/@-Wno-\<name\>@ with @name@ in 'warningNames'.
-- Mirrors the adapter's @_is_warning_flag@.
isWarningFlag :: String -> Bool
isWarningFlag arg =
  any (`isPrefixOf` arg) ["-Wno-", "-W"]
    && (let name = drop (if "-Wno-" `isPrefixOf` arg then 5 else 2) arg
        in name `elem` warningNames || name `elem` warningGroups)

-- | Whether the token is a valid custom warning category spelling
-- (@-W\<cat\>@\/@-Wno-\<cat\>@ with @cat = x-\<chars\>@, letters,
-- digits, apostrophes and dashes). Mirrors the adapter's
-- @_is_custom_warning_flag@; the pinned frontend validates loudly.
-- See Note [Unified native-CLI Safe Haskell trust] below.
isCustomWarningFlag :: String -> Bool
isCustomWarningFlag arg = any check ["-Wno-", "-W"]
  where
    check prefix
      | prefix `isPrefixOf` arg = isCustomWarningCategory (drop (length prefix) arg)
      | otherwise = False

-- | GHC @validWarningCategory@ custom shape (minus @deprecations@,
-- which stays on the pinned refusal path like the adapter).
isCustomWarningCategory :: String -> Bool
isCustomWarningCategory v = case stripPrefix "x-" v of
  Just rest -> not (null rest) && all isCategoryChar rest
  Nothing -> False
  where
    isCategoryChar c =
      ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z')
        || ('0' <= c && c <= '9') || c == '\'' || c == '-'

-- | Whether the token is a joined Safe Haskell trust spelling
-- (@-trust=\<pkg\>@\/@-distrust=\<pkg\>@).
-- See Note [Unified native-CLI Safe Haskell trust] below.
isTrustJoined :: String -> Bool
isTrustJoined arg =
  "-trust=" `isPrefixOf` arg || "-distrust=" `isPrefixOf` arg

-- | Payload of a joined trust spelling (empty when not joined).
trustJoinedPayload :: String -> String
trustJoinedPayload arg = case dropWhile (/= '=') arg of
  ('=' : rest) -> rest
  _ -> ""

-- | Whether a parse refusal is an unknown @-W@\/@-f@ flag: these
-- answer with the compact single-line diagnostic only (no usage
-- banner), matching GHC-style flag refusal under the testsuite
-- adapter. Every other refusal keeps the usage beside it.
-- See Note [Unified native-CLI Safe Haskell trust] below.
isCompactFlagRefusal :: String -> Bool
isCompactFlagRefusal why =
  any (`isPrefixOf` why)
    [ "unknown or incomplete flag: -W"
    , "unknown or incomplete flag: -f"
    ]

-- | Whether the token is a pinned GHC warning-error payload.
-- Exactly @-Werror=\<name\>@\/@-Wno-error=\<name\>@ with @name@ in
-- 'warningNames' (the same pinned vocabulary 'isWarningFlag'
-- forwards). Mirrors the adapter's @_is_warning_error_payload@:
-- NUL\/newline smuggling, empty payloads, unpinned group names and
-- bogus names refuse (no exact member, no ride); @-Wwarn=@ stays
-- refused.
isWarningErrorPayload :: String -> Bool
isWarningErrorPayload arg =
  any check ["-Wno-error=", "-Werror="]
  where
    check prefix
      | prefix `isPrefixOf` arg = drop (length prefix) arg `elem` warningNames
      | otherwise = False

-- | Whether the token is a GHC warning control the frontend
-- validates. Exactly @-fwarn-\<name\>@\/@-fno-warn-\<name\>@ with a
-- lowercase-led hyphenated name. Mirrors the adapter's
-- @_is_warning_control@.
isWarningControl :: String -> Bool
isWarningControl arg =
  any check ["-fwarn-", "-fno-warn-"]
  where
    check prefix
      | prefix `isPrefixOf` arg = case drop (length prefix) arg of
          (c : rest) -> ('a' <= c && c <= 'z') && all isControlChar rest
          [] -> False
      | otherwise = False
    isControlChar c = ('a' <= c && c <= 'z') || ('0' <= c && c <= '9') || c == '-'

-- | Whether the token is a joined GHC @-i\<dir\>@ import-path
-- spelling. Exactly @-i@ plus a nonempty non-dash-led directory
-- word (character-class scan, so @-ignore-dot-ghci@ and its siblings
-- cannot ride along here). Mirrors the adapter's @_is_include_dir@.
isIncludeDir :: String -> Bool
isIncludeDir arg = case arg of
  ('-' : 'i' : c : rest) ->
    c /= '-' && all isPathChar (c : rest)
  _ -> False
  where
    isPathChar c = c /= '\0' && c /= '\r' && c /= '\n' && c /= ' ' && c /= '\t'

-- Note [Colon-separated -i search roots]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC treats an @-i\<dirs\>@ payload as a search path: several roots
-- may ride in one word separated by the platform separator (@:@ on
-- POSIX). The old parser kept the payload whole, so @-isrc:obj@
-- searched a single literal @src:obj/@ directory and a module living
-- in @src/@ was refused with @cannot resolve module@ even though the
-- real frontend resolves it (live P0: Pixel link-lane compiles with
-- @-main-is@\/@-outputdir@ layout). 'splitIncludeRoots' recovers
-- GHC's reading: split on @:@, drop empty components (the driver cwd
-- stays the final fallback in 'resolveSource', never a positional
-- root), keep CLI order. Single-root payloads are byte-identical to
-- before, and the raw word still rides verbatim into 'coGhcArgs' for
-- the real frontend.
splitIncludeRoots :: String -> [FilePath]
splitIncludeRoots payload = case break (== ':') payload of
  (root, []) -> [root | not (null root)]
  (root, _ : rest) -> [root | not (null root)] ++ splitIncludeRoots rest

-- | Whether the token is the @=@-joined RTS default-options
-- spelling. Mirrors the adapter's @-with-rtsopts=@ lane: exact
-- prefix only, nonempty payload, no NUL/newline smuggling.
isWithRtsoptsEq :: String -> Bool
isWithRtsoptsEq arg =
  "-with-rtsopts=" `isPrefixOf` arg
    && let payload = drop (length "-with-rtsopts=") arg
       in not (null payload) && all (`notElem` "\0\r\n") payload

-- | Whether the value is a package name: a 'isUnitValue' id without
-- the @\@@ unit-group prefix. See Note [Unified native-CLI package
-- identity and parallelism].
isPackageNameValue :: String -> Bool
isPackageNameValue v = isUnitValue v && take 1 v /= "@"

-- Note [W228 total folds]
-- ~~~~~~~~~~~~~~~~~~~~~~
-- This module accumulates with total explicit strict recursion only
-- (complete @[]@ \/ @(:)@ patterns with a @seq@-forced accumulator):
-- the old lazy @foldl@ in 'isJobsFlag' traversed the same digits in
-- the same order with the same verdict, but built a thunk chain
-- (INV-QUAL-004 bans lazy @foldl@), and the interim qualified
-- @Data.List.foldl'@ walk is likewise replaced by the explicit walk
-- below (INV-QUAL-004 eliminates every @foldl'@). Path joins use
-- total 'intercalate' instead of partial @foldr1@ (which throws
-- @Prelude.foldr1: empty list@ on @[]@). Every other list walk here
-- is already total ('map', 'filter', 'break', 'stripPrefix',
-- 'isPrefixOf', 'drop', 'reverse', 'length', 'elem'); there are no
-- @head@, @tail@, @init@, @last@, @fromJust@, @(!!)@ or @read@ call
-- sites in this module -- only prose mentioning those names.
--
-- | Whether the token is @-j@ or @-j\<N\>@ with N in 1..1024
-- (decimal digits only, no sign, no leading zero). See Note [Unified
-- native-CLI package identity and parallelism].
isJobsFlag :: String -> Bool
isJobsFlag arg = case stripPrefix "-j" arg of
  Just "" -> True
  Just ds@(d : _) -> all (`elem` ['0' .. '9']) ds && d /= '0' && length ds <= 4 && parseDecimal ds <= (1024 :: Int)
  Nothing -> False
  where
    -- Total explicit strict digit walk (INV-QUAL-004): the same order
    -- and verdict as the old qualified @Data.List.foldl'@ walk.
    parseDecimal :: String -> Int
    parseDecimal = goDigits 0
    goDigits :: Int -> String -> Int
    goDigits acc [] = acc
    goDigits acc (c : cs) =
      let acc' = acc * 10 + fromEnum c - fromEnum '0'
      in acc' `seq` goDigits acc' cs

-- | Whether the token is a @-rtsopts=\<policy\>@ spelling with a
-- policy GHC documents (@all@, @some@, @none@, @ignore@, @ignoreAll@).
isRtsoptsPolicy :: String -> Bool
isRtsoptsPolicy arg = case stripPrefix "-rtsopts=" arg of
  Just v -> v `elem` ["all", "some", "none", "ignore", "ignoreAll"]
  Nothing -> False

-- | Normalize a placement directory spelling: collapse repeated
-- slashes, drop @.@ segments and trailing slashes. The root stays
-- @/@ and an all-@.@ spelling stays @.@. Pure and idempotent; @..@
-- segments are left for the filesystem to resolve.
-- See Note [Unified native-CLI placement normalization].
normalizeDir :: FilePath -> FilePath
normalizeDir v = case (isAbs, segs) of
  (True, []) -> "/"
  (False, []) -> "."
  (True, _) -> '/' : joined
  (False, _) -> joined
  where
    isAbs = "/" `isPrefixOf` v
    segs = filter (\x -> not (null x) && x /= ".") (splitSlash v)
    -- Total join: 'intercalate' agrees with the old 'foldr1' splice on
    -- every non-empty segment list (the only shape the callers above
    -- force) and answers @""@ on @[]@ instead of throwing
    -- @Prelude.foldr1: empty list@. See Note [W228 total folds].
    joined = intercalate "/" segs
    splitSlash str = case break (== '/') str of
      (a, []) -> [a]
      (a, _ : r) -> a : splitSlash r

-- | The flag name when the token is an attached (@=@-joined) spelling
-- of a split-only placement flag (@-odir=D@, @-hisuf=x@, ...).
attachedPlacementFlag :: String -> Maybe String
attachedPlacementFlag arg = case break (== '=') arg of
  ('-' : name, '=' : _) | name `elem` placementFlags -> Just name
  _ -> Nothing
  where
    placementFlags = ["outputdir", "hidir", "odir", "hiedir", "stubdir", "dumpdir", "hisuf", "osuf"]

-- | The @(flag, payload)@ of a joined @-optP\<payload\>@ \/
-- @-optl\<payload\>@ spelling. The payload must be flag-led, so the
-- distinct GHC flags @-optlo@\/@-optlc@ never match.
-- See Note [Unified native-CLI C/CPP/linker passthrough].
joinedPassthrough :: String -> Maybe (String, String)
joinedPassthrough arg = case (stripPrefix "-optP" arg, stripPrefix "-optl" arg) of
  (Just p@('-' : _), _) -> Just ("-optP", p)
  (_, Just p@('-' : _)) -> Just ("-optl", p)
  _ -> Nothing

-- | A library\/framework name for @-l\<name\>@ and @-framework@:
-- nonempty, alphanumeric or one of @_+.-@, not leading with @-@.
isLibName :: String -> Bool
isLibName name = case name of
  (c : _) -> c /= '-' && all (\x -> (isAlphaNum x && x < '\x80') || x `elem` "_+.-") name
  [] -> False

-- | Maximum nesting of @\@file@ response files.
maxResponseDepth :: Int
maxResponseDepth = 5

-- | Maximum bytes of one response file.
maxResponseBytes :: Integer
maxResponseBytes = 1024 * 1024

-- | Maximum words after response-file expansion.
maxExpandedWords :: Int
maxExpandedWords = 100000

-- | Expand @\@file@ response-file words in argv (GHC's @\@file@
-- convention) before any parsing. Nested files expand recursively;
-- depth, size, word-count and cycles refuse. Words are split on
-- whitespace with @'@/@"@ quoting and backslash escapes. The
-- @\@<unitfile>@ word of a @-unit \@<file>@ pair (or the payload of
-- @-unit=\@<file>@) is NOT expanded: it is a GHC unit file the real
-- frontend reads itself, so it rides verbatim after existence and
-- cycle checks only.
-- See Note [Unified native-CLI response files].
-- See Note [Unified native-CLI unit response files].
expandResponseFiles :: [String] -> IO (Either String [String])
expandResponseFiles = goArgs [] 0 Nothing
  where
    -- The previous emitted word threads the walk (including across a
    -- response-file boundary, via the last expanded word): only
    -- exactly @-unit@ preserves the following @\@word@.
    goArgs :: [FilePath] -> Int -> Maybe String -> [String] -> IO (Either String [String])
    goArgs _ _ _ [] = pure (Right [])
    goArgs stack depth prev (a : as)
      | prev == Just "-unit"
      , Just name <- stripPrefix "@" a = do
          r <- checkUnitFile stack name
          case r of
            Left why -> pure (Left why)
            Right () -> fmap (fmap (a :)) (goArgs stack depth (Just a) as)
      | Just name <- stripPrefix "-unit=@" a = do
          r <- checkUnitFile stack name
          case r of
            Left why -> pure (Left why)
            Right () -> fmap (fmap (a :)) (goArgs stack depth (Just a) as)
      | Just name <- stripPrefix "@" a = do
          r <- expandOne stack depth name
          case r of
            Left why -> pure (Left why)
            Right ws -> fmap (fmap (ws ++)) (goArgs stack depth (prevAfter prev ws) as)
      | otherwise = fmap (fmap (a :)) (goArgs stack depth (Just a) as)
    prevAfter :: Maybe String -> [String] -> Maybe String
    prevAfter prev ws = case lastWord ws of
      Just w -> Just w
      Nothing -> prev
    lastWord :: [String] -> Maybe String
    lastWord [] = Nothing
    lastWord [w] = Just w
    lastWord (_ : ws) = lastWord ws
    -- | Fail-closed checks for a preserved unit file (never its
    -- contents): nonempty name, no NUL\/CR\/LF, file exists, and its
    -- canonical path is not already on the response-file stack.
    -- See Note [Unified native-CLI unit response files].
    checkUnitFile :: [FilePath] -> String -> IO (Either String ())
    checkUnitFile stack name
      | null name = pure (Left "response file '@' needs a file name")
      | any (`elem` "\0\r\n") name =
          pure (Left ("unit file name carries NUL/CR/LF: @" ++ name))
      | otherwise = do
          ok <- doesFileExist name
          if not ok
            then pure (Left ("unit file not found: " ++ name))
            else do
              canon <- canonicalizePath name
              if canon `elem` stack
                then pure (Left ("unit file cycle: " ++ intercalate " -> " (reverse (canon : stack))))
                else pure (Right ())
    expandOne stack depth name
      | null name = pure (Left "response file '@' needs a file name")
      | depth >= maxResponseDepth =
          pure (Left ("response file nesting deeper than " ++ show maxResponseDepth ++ " at @" ++ name))
      | any (`elem` "\0\r\n") name = pure (Left "response file name carries NUL/CR/LF")
      | otherwise = do
          ok <- doesFileExist name
          if not ok
            then pure (Left ("response file not found: " ++ name))
            else do
              canon <- canonicalizePath name
              if canon `elem` stack
                then pure (Left ("response file cycle: " ++ intercalate " -> " (reverse (canon : stack))))
                else do
                  size <- getFileSize name
                  if size > maxResponseBytes
                    then pure (Left ("response file too large (> " ++ show maxResponseBytes ++ " bytes): " ++ name))
                    else do
                      raw <- try (readFile name) :: IO (Either IOException String)
                      case raw of
                        Left e -> pure (Left ("cannot read response file " ++ name ++ ": " ++ show e))
                        Right body
                          | '\0' `elem` body -> pure (Left ("response file carries NUL: " ++ name))
                          | otherwise -> case splitResponseWords body of
                              Left why -> pure (Left (why ++ " in response file " ++ name))
                              Right ws
                                | length ws > maxExpandedWords ->
                                    pure (Left ("response file has too many words: " ++ name))
                                | otherwise -> goArgs (canon : stack) (depth + 1) Nothing ws

-- | Split response-file text into words: whitespace separates,
-- single\/double quotes group, backslash escapes the next character.
splitResponseWords :: String -> Either String [String]
splitResponseWords = start
  where
    start [] = Right []
    start (c : cs)
      | isSpace' c = start cs
      | otherwise = word [] (c : cs)
    word acc [] = Right [reverse acc]
    word _ ['\\'] = Left "dangling backslash"
    word acc ('\\' : c : cs) = word (c : acc) cs
    word acc (c : cs)
      | c == '"' || c == '\'' = quoted c acc cs
      | isSpace' c = fmap (reverse acc :) (start cs)
      | otherwise = word (c : acc) cs
    quoted _ _ [] = Left "unterminated quote"
    quoted d acc (c : cs)
      | c == d = word acc cs
      | c == '\\', (e : es) <- cs = quoted d (e : acc) es
      | otherwise = quoted d (c : acc) cs
    isSpace' c = c `elem` " \t\r\n"

-- | Whether the value is a plausible @-hisuf@\/@-osuf@ suffix:
-- nonempty, alphanumeric or underscore only (no dots, dashes, paths,
-- NUL\/CR\/LF).
isSuffixValue :: String -> Bool
isSuffixValue v = not (null v) && all (\c -> isAlphaNum c && c < '\x80' || c == '_') v

-- | Whether the token is a C-preprocessor forwarding spelling:
-- @-D\<name\>[=\<value\>]@, @-U\<name\>@ (identifier names) or
-- @-I\<dir\>@ (nonempty, not flag-led, no whitespace\/NUL\/CR\/LF).
isCppDefine :: String -> Bool
isCppDefine arg = case arg of
  ('-' : 'D' : rest) ->
    let (name, val) = break (== '=') rest
    in isCppName name && all (`notElem` "\0\r\n") val
  ('-' : 'U' : name) -> isCppName name
  ('-' : 'I' : dir@(c : _)) ->
    c /= '-' && all (`notElem` "\0\r\n \t") dir
  _ -> False
  where
    isCppName n = case n of
      (c : cs) -> (isAlpha c && c < '\x80' || c == '_')
        && all (\x -> isAlphaNum x && x < '\x80' || x == '_') cs
      [] -> False

-- | Whether the value is a safe C-compiler warning control. Mirrors
-- the adapter's @_is_optc_warning_value@: exactly @-w@, @-W@, or
-- @-W\<name\>@\/@-Wno-\<name\>@ with a lowercase-led hyphenated name
-- (no @=@ payloads, no NUL/newline smuggling). The pinned frontend
-- validates each loudly.
isOptcWarningValue :: String -> Bool
isOptcWarningValue value
  | value == "-w" || value == "-W" = True
  | "-Wno-" `isPrefixOf` value = isWarningName (drop (length "-Wno-") value)
  | "-W" `isPrefixOf` value = isWarningName (drop (length "-W") value)
  | otherwise = False
  where
    isWarningName (c : rest) = ('a' <= c && c <= 'z') && all isWarningChar rest
    isWarningName [] = False
    isWarningChar c = ('a' <= c && c <= 'z') || ('0' <= c && c <= '9') || c == '-'

-- | Whether the token is a glued or @=@-joined safe @-optc@ warning
-- spelling (@-optc\<value\>@ / @-optc=\<value\>@ with
-- 'isOptcWarningValue'). Mirrors the adapter's @_is_optc_warning@.
-- The bare @-optc@ shape takes a separate value instead (see the
-- parser case above), so it refuses here and never eats a following
-- source positional.
isOptcWarning :: String -> Bool
isOptcWarning arg
  | "-optc=" `isPrefixOf` arg = isOptcWarningValue (drop (length "-optc=") arg)
  | "-optc" `isPrefixOf` arg =
      let rest = drop (length "-optc") arg
      in not (null rest) && isOptcWarningValue rest
  | otherwise = False

-- | The payload of a pretty-printing width value spelling, if valid.
-- Mirrors the adapter's @_DPPR_COLS_INT_RE@ decimal grammar
-- (@[+-]?[0-9]+@: the joined and @=@-joined spellings; bare
-- @-dppr-cols@ carries no payload and refuses). Exotic
-- @reads@-legal spellings (hex/octal) stay refused, fail-closed.
dpprColsPayload :: String -> Maybe String
dpprColsPayload arg =
  let stripped = drop (length "-dppr-cols") arg
      payload = case stripped of
        ('=' : rest) -> rest
        other -> other
  in if isDpprColsInt payload then Just payload else Nothing
  where
    isDpprColsInt payload =
      let digits = case payload of
            ('+' : rest) -> rest
            ('-' : rest) -> rest
            other -> other
      in not (null digits) && all isDigitAscii digits
    isDigitAscii c = '0' <= c && c <= '9'

-- | Whether the token is a @--make@ target word: a bare identifier
-- or dotted path. Mirrors the adapter's @_TARGET_NAME@ grammar.
isModuleName :: String -> Bool
isModuleName arg = case splitDots arg of
  [] -> False
  (first : rest) -> isBareIdent first && all isDottedIdent rest
  where
    splitDots [] = [""]
    splitDots ('.' : cs) = "" : splitDots cs
    splitDots (c : cs) = case splitDots cs of
      (part : parts) -> (c : part) : parts
      [] -> [[c]]
    isBareIdent (c : cs) = isAlphaAscii c && all isIdentChar cs
    isBareIdent [] = False
    isDottedIdent (c : cs) = ('A' <= c && c <= 'Z') && all isIdentChar cs
    isDottedIdent [] = False
    isAlphaAscii c = ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z')
    isIdentChar c = isAlphaAscii c || ('0' <= c && c <= '9') || c == '_'

-- | Whether the token is an adapter-admissible source positional: a
-- @.hs@ file (no NUL/newline smuggling) or a @--make@ module-name
-- target word. Mirrors the adapter's source acceptance.
isTestsuiteSource :: String -> Bool
isTestsuiteSource arg = isHsSource arg || isModuleName arg
  where
    isHsSource name =
      ".hs" `isSuffixOf` name && all (`notElem` "\0\r\n") name

-- | Whether the @-unit@ value is admitted here: a plain unit id
-- ('isUnitValue') or an @\@<file>@ unit-file reference
-- ('isUnitFileValue'). See Note [Unified native-CLI unit response files].
isUnitArgValue :: String -> Bool
isUnitArgValue v = isUnitValue v || isUnitFileValue v

-- | Whether the value is an @\@<file>@ unit-file reference: @\@ followed
-- by a nonempty path, not dash-led (so @\@-i@ smuggling refuses), free
-- of whitespace and NUL\/CR\/LF. Path components (e.g.
-- @\@t25139\/u1@) are the frontend's to resolve; existence is checked
-- fail-closed in 'expandResponseFiles'.
-- See Note [Unified native-CLI unit response files].
isUnitFileValue :: String -> Bool
isUnitFileValue value = case stripPrefix "@" value of
  Just path@(c : _) -> c /= '-' && all (`notElem` "\0\r\n \t") path
  _ -> False

-- | Whether the value is a plain unit id or a single-@-prefixed
-- unit-group reference. Mirrors the adapter's @_UNIT_ID_RE@
-- (@?[A-Za-z0-9_][A-Za-z0-9_.+-]*@, no whitespace/NUL smuggling).
isUnitValue :: String -> Bool
isUnitValue value =
  let stripped = case value of
        ('@' : rest) -> rest
        other -> other
  in case stripped of
    (c : _) -> not (any (`elem` "\0\r\n \t") value)
      && isUnitFirst c && all isUnitChar stripped
    [] -> False
  where
    isUnitFirst c =
      ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z')
        || ('0' <= c && c <= '9') || c == '_'
    isUnitChar c =
      isUnitFirst c || c `elem` "+-."

-- | Whether the value is a dotted entry path (@Main.main@ style).
-- Mirrors the adapter's @_MAIN_IS_RE@.
isMainIsValue :: String -> Bool
isMainIsValue value = case splitDots value of
  [] -> False
  parts -> not (null parts) && all isEntryPart parts
  where
    splitDots [] = [""]
    splitDots ('.' : cs) = "" : splitDots cs
    splitDots (c : cs) = case splitDots cs of
      (part : parts) -> (c : part) : parts
      [] -> [[c]]
    isEntryPart (c : cs) = isAlphaAscii c && all isEntryChar cs
    isEntryPart [] = False
    isAlphaAscii c = ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z')
    isEntryChar c = isAlphaAscii c || ('0' <= c && c <= '9') || c == '_' || c == '\''

-- | Resolved CLI paths: the caller spelling plus canonical absolute
-- source, the absolute output, the driver cwd, the extra sources as
-- (caller spelling, canonical absolute) pairs, whether @-o@ was
-- explicit, and the absolutized placement directories.
data ResolvedPaths = ResolvedPaths
  { rpDisplay :: !FilePath
  , rpSource :: !FilePath
  , rpOutput :: !FilePath
  , rpCwd :: !FilePath
  , rpExtras :: ![(FilePath, FilePath)]
  , rpExplicitOut :: !Bool
  , rpOutputDir :: !(Maybe FilePath)
  , rpHidir :: !(Maybe FilePath)
  , rpOdir :: !(Maybe FilePath)
  , rpHiedir :: !(Maybe FilePath)
  } deriving (Eq, Show)

-- | Resolve the source spelling against the working directory (the
-- library keeps its absolute-only contract for 'jrSource'; the CLI
-- resolves once up front) and default the output beside it. Module
-- names resolve exactly like GHC resolves them: dots map to
-- directory separators plus @.hs@, searched under each @-i\<dir\>@
-- root (colon-separated payloads split per Note [Colon-separated -i
-- search roots], then the driver cwd). Module-name extras additionally
-- fall back to the entry source's own directory, mirroring GHC's
-- --make finder rule for sibling helpers; explicit @-i@ roots and the
-- driver cwd always win over that implicit fallback, so every input
-- that resolves today resolves to the same file. A resolution failure
-- refuses fail-closed (exit 2): the input names no compilable file.
-- A file that exists but cannot canonicalize keeps the absolute
-- spelling and later stages refuse fail-closed.
resolvePaths :: JarCliOpts -> IO (Either String ResolvedPaths)
resolvePaths opts = do
  cwd <- getCurrentDirectory
  let incRoots = map (absolutizeDir cwd) (coIncludeDirs opts)
  entry <- resolveSource cwd incRoots [] (coSource opts)
  case entry of
    Left why -> return (Left why)
    Right (display, src) -> do
      extras <- mapM (resolveSource cwd incRoots [takeDirectory src]) (coExtraSources opts)
      case sequence extras of
        Left why -> return (Left why)
        Right pairs -> do
          let out = case coJarOut opts of
                Just given
                  | isAbsolutePath given -> given
                  | otherwise -> cwd </> given
                Nothing -> cwd </> (takeBaseName display ++ ".jar")
          return (Right ResolvedPaths
            { rpDisplay = display
            , rpSource = src
            , rpOutput = out
            , rpCwd = cwd
            , rpExtras = pairs
            , rpExplicitOut = coJarOut opts /= Nothing
            , rpOutputDir = fmap (absolutizeDir cwd) (coOutputDir opts)
            , rpHidir = fmap (absolutizeDir cwd) (coHidir opts)
            , rpOdir = fmap (absolutizeDir cwd) (coOdir opts)
            , rpHiedir = fmap (absolutizeDir cwd) (coHiedir opts)
            })

-- | Absolute directory spells stay absolute; relative ones resolve
-- against the driver cwd, exactly like @-o@.
absolutizeDir :: FilePath -> FilePath -> FilePath
absolutizeDir cwd dir
  | isAbsolutePath dir = dir
  | otherwise = cwd </> dir

-- | Resolve one CLI source positional to its (caller spelling,
-- canonical absolute) pair. @.hs@ spellings resolve against the
-- driver cwd; module names search @<dots-to-slashes>.hs@ under every
-- @-i@ root, then the driver cwd, then the caller-supplied fallback
-- roots (GHC's own search order; the entry source's directory rides
-- as the fallback for extras, never for the entry itself). The
-- candidate list is deduplicated, so the refusal still names every
-- distinct root searched exactly once.
resolveSource :: FilePath -> [FilePath] -> [FilePath] -> FilePath -> IO (Either String (FilePath, FilePath))
resolveSource cwd incRoots fallbackRoots raw
  | ".hs" `isSuffixOf` raw = do
      let absolute
            | isAbsolutePath raw = raw
            | otherwise = cwd </> raw
      resolved <- try (canonicalizePath absolute) :: IO (Either IOException FilePath)
      return (Right (raw, either (const absolute) id resolved))
  | isModuleName raw = do
      let rel = map dotToSlash raw ++ ".hs"
          candidates = nub [root </> rel | root <- incRoots ++ [cwd] ++ fallbackRoots]
      found <- firstExisting candidates
      case found of
        Nothing -> return (Left ("cannot resolve module " ++ show raw ++ "; searched " ++ show candidates))
        Just path -> do
          resolved <- try (canonicalizePath path) :: IO (Either IOException FilePath)
          return (Right (raw, either (const path) id resolved))
  | otherwise = return (Left ("unsupported source/input " ++ show raw ++ "; need a .hs file or module name"))
  where
    dotToSlash '.' = '/'
    dotToSlash c = c
    firstExisting [] = return Nothing
    firstExisting (path : rest) = do
      exists <- doesFileExist path
      if exists then return (Just path) else firstExisting rest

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

-- | Compile-only announcements stay silent like @ghc -c@: upstream
-- @simple_build@ merges compiler stdout into @comp.stderr@ for golden
-- comparison, so routine @Compiling@ lines may only appear under
-- explicit verbosity (@-v1@/@-v3@, never @-v0@). The link lane keeps
-- its exact two phase lines by default.
compileOnlyAnnouncer :: JarCliOpts -> (String -> IO ()) -> String -> IO ()
compileOnlyAnnouncer opts announce
  | coQuiet opts = const (pure ())
  | any (`elem` coGhcArgs opts) ["-v1", "-v3"] = announce
  | otherwise = const (pure ())

-- | Run one source-to-JAR compilation: discover, bind schema, run the
-- frozen library, report the receipt. The validated unified-driver
-- job carries the selection and the exact forwarded words; 'cjArgv'
-- feeds the real frontend, so only planned words compile.
-- See Note [Unified native-CLI plan] below.
runJar :: JarCliOpts -> CompilerJob -> IO ExitCode
runJar opts _job | coNativePlanPair opts && coPrune opts = do
  hPutStrLn stderr "--native-plan-pair is incompatible with --prune"
  return (ExitFailure 2)
runJar opts job = do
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
          resolved <- resolvePaths opts
          case resolved of
            Left why -> do
              hPutStrLn stderr ("source-to-jar refused: " ++ why)
              return (ExitFailure 2)
            Right paths -> do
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
                      , jrSource = rpSource paths
                      , jrSourceDisplay = rpDisplay paths
                      , jrDriverCwd = rpCwd paths
                      , jrOutput = rpOutput paths
                      , jrOpt = coOpt opts
                      , jrFrontendChecks = coFrontendChecks opts
                      , jrPrune = coPrune opts
                      , jrSaveMainJstg = coSaveMainJstg opts
                      , jrCompileOnly = coCompileOnly opts || (coMake opts && coJarOut opts == Nothing)
                      , jrExtraSources = rpExtras paths
                      , jrFrontendArgs = cjArgv job
                      , jrOutputDir = rpOutputDir paths
                      , jrHidir = rpHidir paths
                      , jrOdir = rpOdir paths
                      , jrHiedir = rpHiedir paths
                      , jrOutputExplicit = rpExplicitOut paths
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
              --
              -- Compile-only lane (@-c@, or @--make@ without @-o@): the
              -- real GHC frontend typechecks and emits object/interface
              -- files with no @Main@ entry requirement and no JAR link
              -- (silent like @ghc -c@; one @Compiling@ line per source
              -- only under @-v1@/@-v3@, no @Linking@ line). Type errors
              -- exit 1 with the real GHC diagnostic, never CLI usage text.
              case bootJavaOf opts of
                Left why -> do
                  hPutStrLn stderr ("source-to-jar refused: " ++ why)
                  return (ExitFailure 2)
                Right bootJava ->
                  if jrCompileOnly req
                    then do
                      outcome <- runSourceToJarCompileOnlyAnnouncedTimedWithVerifier (Just verifier) timing (compileOnlyAnnouncer opts announceProgress) req
                      report outcome
                    else if coPrune opts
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
        -- exactly the phase lines by default (Compiling/Linking on
        -- the link lane; the compile-only lane is silent like ghc -c
        -- and announces one Compiling per source only under -v1/-v3),
        -- or empty with -v0.
        Right _ -> return ExitSuccess

-- Note [Unified native-CLI plan]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B4 wires this entrypoint to the shared unified-driver plan
-- fold instead of matching backend spellings ad hoc. After
-- 'parseArgs' accepts argv, 'main' plans the forwarded compiler
-- words ('coGhcArgs') through 'UnifiedCli.planUnifiedDriver' -- the
-- same fold the unified @ghc@ entrypoints serve -- and forwards the
-- validated payload without re-matching flag spellings:
--
-- * 'Left' refusal: a backend conflict (the 'selectBackend' oracle
--   naming both spellings), a capability violation
--   ('UnifiedBackend.validateBackendSelection': '-fno-code' beside an
--   explicitly selected emission leg names the no-code flag and the
--   leg), or a mixed daemon/compiler shape. The diagnostic renders
--   to stderr beside the CLI usage and the process exits 2, before
--   any install discovery or compilation.
-- * 'Right (PlanServeDaemon mode)': unreachable through this CLI --
--   every daemon-only token ('--lsp', '--daemon', '--seed', ...) is
--   refused by 'parseArgs' as an unknown flag before planning, so no
--   argv reaching the fold classifies daemon-shaped. The branch stays
--   total and fail-closed (exit 2 with the rendered mode and usage)
--   rather than serving a surface this binary does not link.
-- * 'Right (PlanCompileJob job)': the validated job is forwarded into
--   'runJar'. 'cjArgv' feeds the real frontend ('jrFrontendArgs');
--   it is byte-identical to 'coGhcArgs' by the plan agreement (the
--   fold carries the routed argv untouched -- see Note [Unified
--   driver end-to-end] in 'UnifiedCli'), so the frontend observes
--   the validated words. The validated backend rides inside the job;
--   conflicts and capability violations already refused above, so no
--   leg is re-resolved downstream.
--
-- No '@--backend=@' spelling is matched anywhere here: the shared
-- backend registry owns the only backend spellings, so such flags
-- refuse at parse time with exit 2 exactly like any unknown flag.
-- The fold performs no process delegation and reads no files, so this
-- wiring adds no interpreter or spawn dependency (INV-COMP-006);
-- selection, validation, and rendering stay pure and total in the
-- shared modules.
--
-- Note [Unified native-CLI deterministic build flags]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B19 pins deterministic build-mode and value-flag parsing so
-- repeated and reordered spellings plan identically and every misuse
-- refuses fail-closed (exit 2) before install discovery:
--
-- * Build modes are idempotent flags, not singletons: @-c@ and
--   @--make@ each set their lane bit, so repeats in any order
--   (@--make --make@, @-c -c@, @-c --make@) parse to the same
--   'JarCliOpts' as one occurrence. This matches the pinned GHC 9.14
--   oracle, which exits 0 on every repeated mode spelling with
--   @-fno-code@; mode order never changes the diagnostic.
-- * Single-value flags keep last-wins: repeated @-o@, @-outputdir@,
--   @-hidir@, @-odir@, @-hiedir@, @-stubdir@ and @-dumpdir@ record the
--   normalized last value ('normalizeDir'); @-hisuf@\/@-osuf@ ride
--   verbatim in CLI order. @-package-db@ stacks verbatim;
--   @-package-env@ admits the @-@ no-environment spelling and 'finish'
--   refuses two distinct values (as it refuses @-user-package-db@
--   beside @-no-user-package-db@).
-- * @-Werror@ rides as an exact token; @-Werror=\<name\>@ and
--   @-Wno-error=\<name\>@ ride only for @name@ in 'warningNames' --
--   empty payloads, group names and bogus names refuse as unknown
--   flags, like @-Wwarn=@.
-- * @--frontend@ takes exactly one dotted module-name word
--   ('isModuleName'): a flag in value position, a missing value, the
--   @--frontend=@ shape and non-module values refuse, so no daemon
--   token can smuggle into the forwarded words in value position.
--   Repeated backend spellings stay idempotent through the shared
--   fold ('selectBackend'); two distinct legs, or @-fno-code@ beside
--   a selected leg, refuse with the canonical diagnostics before any
--   install discovery. @--backend=@ shapes are unknown flags.
-- * Compile-only collisions refuse in 'finish': several sources with
--   @-o@, and a missing source file, answer exit 2 with no install
--   discovery. Probes keep precedence (see Note [Unified native-CLI
--   opts]): identical argv re-runs render byte-identical bytes.
--   No subprocess is spawned (INV-COMP-006).
--
-- Note [Unified native-CLI info]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B4+ introspection: @--info@ reports installed-program facts
-- through the shared plan fold without install discovery,
-- compilation, or any new refusal path:
--
-- * Precedence: @--help@ wins first, then @--version@, then @--info@
--   (each checked by exact-token membership, so @--info=@ shapes are
--   NOT info requests -- they fall through to 'parseArgs' and refuse
--   as unknown flags with exit 2 like any other misspelling).
-- * Content: the exact 'nativeVersion' line, the default plan line
--   ('renderDriverPlan' over 'planUnifiedDriver []' -- the JVM
--   default with no capability interaction, so the fold is exercised
--   live in this CLI), the five registry backend spellings
--   ('allBackends' via 'describeBackendTarget'\/'btFlag', the same
--   source as the @--help@ segment), and the blessed
--   @-package template-haskell@ this CLI forwards (other packages
--   still refuse at parse time).
-- * Agreement: every line is derived from the shared registry or the
--   shared fold -- no ad-hoc spelling or diagnostic is matched here,
--   so @--info@, @--help@, and the compile path can never disagree
--   about legs, defaults, or package policy. Exit 0 on stdout; the
--   'Left' rendering exists only for totality and names the shared
--   diagnostic if the empty-argv plan contract ever changes.
-- * The surface adds no process delegation and reads no files
--   (INV-COMP-006): selection, validation, and rendering stay pure
--   and total in the shared modules.
--
-- Note [Unified native-CLI opts]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B4++ serves the remaining GHC-probe spellings in-process
-- without touching 'native-hs/driver/', 'native-hs/ghcd/', or the
-- Makefile, and forwards daemon-shaped argv through the shared
-- 'planUnifiedDriver' fold instead of refusing it in the compiler
-- parser. Precedence is positional-exact and total: @--help@, then
-- @--version@, then @--numeric-version@, then @--info@, then
-- @--supported-extensions@, then @--supported-languages@, then
-- @--print-libdir@ (each checked by exact-token membership, so
-- @--FLAG=@ shapes are NOT probes -- they fall through to
-- 'parseArgs' and refuse as unknown flags with exit 2 like any
-- other misspelling), then the daemon gate, then the compile path.
--
-- * @--numeric-version@ prints the bare 'nativeNumericVersion'
--   number on stdout and exits 0 with empty stderr: no install
--   discovery, no compilation, no spawn.
-- * @--supported-extensions@ and @--supported-languages@ print the
--   same list the pinned GHC 9.14 oracle prints for both probes
--   ('ghcSupportedExtensionLines': every extension and its @No@
--   counter, plus the editions), one entry per line, byte-identical
--   to the oracle, and exit 0. See Note [Unified native-CLI extension
--   probes] in "GhcExtensions".
-- * @--print-libdir@ discovers the install through the shared
--   'discoverInstalledResources' (explicit @--home@ wins via
--   'explicitHomeOf', else @GHC_JVM_HOME@\/exe-relative, exactly
--   like compilation) and prints 'printLibdirOf' -- the home's
--   @libexec\/ghc-jvm@ directory, which plays the GHC-libdir role
--   here (schemas, compiler\/RTS jars, tool records). Success exits
--   0 on stdout; an undiscoverable install refuses with the
--   compile path's exact discovery diagnostic and exit 2 (no
--   usage, mirroring 'runJar'). No record is validated beyond what
--   discovery itself binds, and no probe spawns anything.
-- * Daemon gate: argv carrying any 'hasDaemonToken' member plans
--   the RAW argv through 'planUnifiedDriver' -- the same fold the
--   compile path serves. Daemon shapes answer 'PlanServeDaemon'
--   and refuse with the capability diagnostic (rendered mode plus
--   the no-serve-lane note this CLI shares with its dead compile
--   branch below); mixed shapes answer 'Left' with the shared
--   daemon usage. Both exit 2 with the CLI usage beside them. A
--   compile plan is unreachable here ('hasDaemonToken' holds, so
--   the fold only answers daemon or refusal) and fails closed
--   with exit 2. The fold performs no process delegation and
--   reads no files, so this wiring adds no interpreter or spawn
--   dependency (INV-COMP-006); classification stays pure in the
--   shared modules while serving stays absent by construction.
--
-- Every probe wins over conflicts, capability violations, and
-- missing sources without install discovery (except
-- @--print-libdir@, whose discovery IS the probe); repeated and
-- reordered invocations print byte-identical bytes. The Phase-B5
-- probes extend this precedence tail (see Note [Unified native-CLI
-- iface]): @--show-iface@ after @--print-libdir@, then
-- @--abi-hash@, then the daemon gate.

-- Note [Unified native-CLI build paths]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B6 admits the GHC placement spellings @-stubdir DIR@ and
-- @-dumpdir DIR@ beside @-outputdir@\/@-hidir@\/@-odir@\/@-hiedir@.
-- They share 'dirFlag': the split spelling only, one nonempty value
-- free of NUL\/CR\/LF, a missing value refuses at parse time with
-- exit 2. The JVM lane produces no foreign-export C stubs and no
-- on-disk dump files, so the values are recorded ('coStubdir',
-- 'coDumpdir') and never reach the frontend or the filesystem; this
-- keeps makefile-style command lines compiling without widening the
-- forwarded word set. Probes keep their precedence (see Note
-- [Unified native-CLI iface]): @--help@\/@--info@\/@--show-iface@
-- answer before parsing. @-package-db@ and @-hide-all-packages@
-- stay refused: the frontend owns the package stack (see
-- 'testsuiteForwardFlags'). No subprocess is spawned (INV-COMP-006).
--
-- Note [Unified native-CLI build mode]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B7 admits the valueless link\/code-model spellings
-- @-static@, @-dynamic@, @-fPIC@ and @-fno-PIC@ that cabal and
-- Hadrian put on every line, plus bare @-i@. The first four are exact
-- tokens forwarded verbatim in CLI order (the pinned frontend
-- validates them like the oracle; the JVM lane has no native objects
-- so they select nothing here). Bare @-i@ follows GHC: it empties
-- the import path, so 'coIncludeDirs' resets while later @-i\<dir\>@
-- tokens re-add roots. @-i-x@ and other dash-led payloads stay
-- refused. The package stack flags (@-package-db@,
-- @-hide-all-packages@, a foreign @-package-env@) deliberately stay
-- refused: the CLI owns the stack via @-no-user-package-db
-- -package-env -@. Probes keep precedence; no subprocess is spawned
-- (INV-COMP-006).
--
-- Note [Unified native-CLI package stack]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B8 admits the package-db stack flags cabal, Hadrian and the
-- testsuite put on the line: the valueless @-clear-package-db@,
-- @-global-package-db@, @-user-package-db@ (plus the existing
-- @-no-user-package-db@) and @-hide-all-packages@, and the split
-- value forms @-package-db PATH@ and @-package-env FILE@. All ride
-- verbatim in CLI order through 'UnifiedCli.planUnifiedDriver'; the
-- pinned frontend owns resolution, so stack order is preserved.
-- Fail closed (exit 2): a missing, empty, NUL\/CR\/LF-carrying or
-- flag-led value (only @-package-env -@ may be a bare dash);
-- @=@-joined spellings (unknown flags); @-user-package-db@ together
-- with @-no-user-package-db@; and two distinct @-package-env@
-- values. This supersedes the B7 refusal of these spellings. Probes
-- keep precedence; no subprocess is spawned (INV-COMP-006).
--
-- Note [Unified native-CLI warning groups]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B9 widens the pinned warning vocabulary. @-W\<group\>@ and
-- @-Wno-\<group\>@ are admitted for GHC's documented groups in
-- 'warningGroups' (default, extra, all, everything, compat,
-- unused-binds), bare @-Wwarn@ is an exact forwarded token, and
-- 'warningNames' gains further real GHC warning names (for example
-- @unused-do-bind@, @missing-fields@, @orphans@). Everything rides
-- verbatim in CLI order; the pinned frontend validates each loudly.
-- The vocabulary stays closed: custom @-Wx-...@ spellings,
-- @-Wwarn=@, @-Werror=\<group\>@ beyond the pinned payloads, and
-- unlisted names refuse with exit 2 (no generic @-W@ escape).
-- @-O@\/@-O0@\/@-O1@\/@-O2@ and @-X\<Ext\>@ are unchanged. Probes
-- keep precedence; no subprocess is spawned (INV-COMP-006).
--
-- Note [Unified native-CLI Safe Haskell trust]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- w267 (pixel Check01..10 / ExportWarnings rows): the adapter already
-- forwards Safe Haskell trust flags and valid custom warning
-- categories, but this CLI refused them here with
-- ``unknown or incomplete flag`` plus the full usage banner on
-- stderr. Now @-trust PKG@\/@-distrust PKG@ (and the @=@-joined
-- spellings, nonempty payload, never flag-led) and the exact toggles
-- @-distrust-all-packages@, @-trust-all-packages@,
-- @-package-trust@ (@-fpackage-trust@ already rode) forward verbatim
-- in CLI order; the pinned frontend validates each loudly. Valid
-- custom categories @-Wx-<cat>@\/@-Wno-x-<cat>@
-- ('isCustomWarningFlag', the adapter's grammar) likewise forward,
-- superseding the closed-vocabulary refusal of custom names in
-- Note [Unified native-CLI warning groups]; invalid category shapes
-- stay refused. Unknown @-W@\/@-f@ refusals print the single-line
-- diagnostic only ('isCompactFlagRefusal', exit 2, no usage banner),
-- matching GHC-style compact flag refusal; @--help@ and every other
-- refusal keep the full usage. Probes keep precedence; no subprocess
-- is spawned (INV-COMP-006).
--
-- Note [Unified native-CLI language extensions]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B11 validates @-X\<Ext\>@ against the full GHC 9.14
-- vocabulary ('GhcExtensions', taken from the pinned oracle's
-- @--supported-extensions@) instead of accepting any capitalised
-- identifier. @-XNo\<Ext\>@ is admitted for every extension but the
-- language editions and safe-haskell modes. @-XNoSuchExt@, @-XNo@,
-- @-X@ and JVM-style @-Xss1m@ refuse with exit 2 at parse time.
-- Diagnostics flags @-fdiagnostics-color=@{always,auto,never},
-- @-ferror-spans@ and @-fno-error-spans@ are forwarded; any other
-- @-fdiagnostics-color=\<v\>@ refuses. Probes keep precedence;
-- @-fhpc@, @-keep-tmp-files@, @-i-x@ and custom @-Wx-...@ stay
-- refused; no subprocess is spawned (INV-COMP-006).
--
-- Note [Unified native-CLI RTS and linking options]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B12 admits the RTS\/linking family: @-threaded@,
-- @-dynamic-too@, @-rtsopts=\<policy\>@ (all, some, none, ignore,
-- ignoreAll), the split @-hisuf \<ext\>@\/@-osuf \<ext\>@ pairs
-- (alphanumeric suffix only) and the CPP spellings @-D\<name\>[=\<v\>]@,
-- @-U\<name\>@ and @-I\<dir\>@. They ride verbatim in CLI order onto
-- the forwarded compiler flags, like the existing @-rtsopts@,
-- @-with-rtsopts@ and @-fno-warn-\<name\>@\/@-Wno-\<name\>@ controls, which
-- stay governed by the closed warning-name set. Unknown policies
-- (@-rtsopts=bogus@), dotted or empty suffixes, non-identifier @-D@\/@-U@
-- names, bare @-D@\/@-U@\/@-I@ and flag-led @-I@ payloads refuse with
-- exit 2. Probes keep precedence; @-fhpc@, @-keep-tmp-files@, @-i-x@,
-- @-Wx-...@ and @-XNoSuchExt@ stay refused; no subprocess is spawned
-- (INV-COMP-006).
--
-- Note [Unified native-CLI C/CPP/linker passthrough]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B17 admits the C-preprocessor and linker passthrough words a
-- GHC command line carries: @-optP V@, @-optl V@ (split, or joined
-- with a flag-led payload such as @-optl-lfoo@; @-optlo@\/@-optlc@ stay
-- distinct and unadmitted), @-l\<lib\>@, @-L\<dir\>@, @-framework NAME@
-- and @-framework-path DIR@. Values must be nonempty and free of
-- NUL\/CR\/LF; directories and names must not be flag-led (a missing
-- value that swallowed the next flag refuses). The words ride in CLI
-- order into 'coGhcArgs'; no subprocess is spawned (INV-COMP-006).
--
-- Note [Unified native-CLI response files]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B17 expands @\@file@ words before any probe or parse, like GHC.
-- Words split on whitespace with quotes and backslash escapes; files
-- resolve against the working directory and may nest up to
-- 'maxResponseDepth'. A bare @\@@, missing file, cycle (by canonical
-- path), over-deep nesting, oversize file ('maxResponseBytes'), NUL,
-- unterminated quote or over 'maxExpandedWords' refuse (exit 2) before
-- install discovery. Expansion precedes probes, so an unreadable
-- response file refuses even beside @--help@.
--
-- Note [Unified native-CLI unit response files]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @-unit \@<file>@ is NOT a top-level response file: @\@<file>@ is a
-- GHC unit file the real frontend reads itself, and its words
-- (@-i\<dir\>@, @-working-dir@, ...) belong to that home unit, not
-- this CLI's argv. Expanding it here destroyed the pair (live
-- @multipleHomeUnits_*@: @unsupported -unit value "-i"@), so
-- 'expandResponseFiles' emits the pair verbatim -- the previous-word
-- walk preserves it at top level, inside nested response files, and
-- across an expansion boundary, and @-unit=\@<file>@ rides verbatim
-- too -- after fail-closed checks only: empty or NUL\/CR\/LF name,
-- missing file, and canonical cycle against the response stack all
-- refuse (exit 2). 'parseArgs' admits plain unit ids and
-- @\@<path>@ unit files ('isUnitArgValue'; @-unit=@\<v\>@ normalizes
-- to the split pair) onto 'coGhcArgs', while a bare @-unit -i@ still
-- refuses there. Ordinary @\@responsefile@ expansion is unchanged.
--
-- Note [Unified native-CLI placement normalization]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B16 tightens the placement flags of Note [Unified native-CLI
-- build paths]. @-outputdir@, @-hidir@, @-odir@, @-hiedir@,
-- @-stubdir@ and @-dumpdir@ record a normalized directory
-- ('normalizeDir': no repeated or trailing slashes, no @.@ segments),
-- so equivalent spellings plan identically; a flag-led value
-- (@-odir -c@) is a missing value and refuses (exit 2), as do the
-- @=@-joined spellings (@-odir=D@, @-hisuf=x@), which GHC does not
-- have. @-dynamic-too@ is idempotent: repeats forward once. Suffix
-- values keep the Note [Unified native-CLI RTS and linking options]
-- shape. Probes keep precedence; no subprocess is spawned
-- (INV-COMP-006).
--
-- Note [Unified native-CLI harmless -f toggles]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B15 (Pixel job-1460 RCA) admits the remaining harmless
-- testsuite spellings: exact optimiser/diagnostic @-f@ toggles in
-- 'testsuiteForwardFlags' (@-funbox-strict-fields@, @-ffloat-in@,
-- @-fforce-recomp@, ...), numeric @-freduction-depth=N@,
-- @-frefinement-level-hole-fits=N@, @-fmax-pmcheck-models=N@ and
-- @-fppr-cols=N@ ('isNumericFFlag', 1..9 digits), and the real GHC
-- warnings @extended-warnings@, @deprecations@, @typed-holes@, @unsafe@,
-- @x-partial@ and friends in 'warningNames'. All ride verbatim in CLI
-- order; the pinned frontend validates them loudly. Typos
-- (@-fflul-laziness@), signed, empty or non-decimal numeric payloads
-- refuse with exit 2. @-fhpc@, @-keep-tmp-files@, @-i-x@, @-Wx-custom@,
-- @-XNoSuchExt@ and @-package stm@\/@containers@ stay refused; no
-- subprocess is spawned (INV-COMP-006).
--
-- Note [Unified native-CLI package identity and parallelism]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B13 adds the split @-package-name \<name\>@ (an unit-id-shaped
-- name without the @\@@ group prefix), @-j@ and @-j\<N\>@ (N in 1..1024,
-- decimal digits only), @-feager-blackholing@ and @-fexcess-precision@
-- (plus their @-fno-@ forms). @-this-unit-id@, @-haddock@,
-- @-fwrite-interface@ and @-fno-code@ were admitted earlier and stay.
-- All ride verbatim in CLI order onto the forwarded compiler flags;
-- @-package-name@ with a missing, flag-led, blank, @\@@-led or
-- NUL\/whitespace value, and @-j0@, @-jx@, @-j-1@ or @-j99999@ refuse
-- with exit 2. Probes keep precedence; @-fhpc@, @-keep-tmp-files@,
-- @-i-x@, @-Wx-...@ and @-XNoSuchExt@ stay refused; no subprocess is
-- spawned (INV-COMP-006).
--
-- Note [Unified native-CLI optimisation levels]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B10 completes the optimisation-level vocabulary. @-O@ (the
-- @-O1@ alias), @-O0@, @-O1@ and @-O2@ were exact tokens already,
-- as were @-X\<Ext\>@\/@-XNo\<Ext\>@ toggles. B10 adds @-O3@, which
-- GHC documents as identical to @-O2@, so it selects @-O2@ and the
-- last exact level wins. Everything else (@-O4@, @-Odph@, @-O-1@,
-- @-O2x@, @-Ofast@) refuses with exit 2: no generic @-O\<n\>@
-- escape. Probes keep precedence; @-fhpc@, @-keep-tmp-files@, @-i-x@
-- and custom @-Wx-...@ stay refused; no subprocess is spawned
-- (INV-COMP-006).
--
-- Note [Unified native-CLI iface]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B5 serves the interface\/ABI surface in-process without
-- touching 'native-hs/driver/', 'native-hs/ghcd/',
-- 'native-hs/codegen/', or the Makefile, and forwards two GHC
-- library\/frontend spellings through the shared
-- 'planUnifiedDriver' fold. Precedence extends the opts-Note tail
-- (see Note [Unified native-CLI opts]) by exact-token membership:
-- @--help@, @--version@, @--numeric-version@, @--info@,
-- @--supported-extensions@, @--supported-languages@,
-- @--print-libdir@, then @--show-iface@, then @--abi-hash@, then the
-- daemon gate, then the compile path. @--FLAG=@ shapes are NOT
-- probes -- they fall through to 'parseArgs' and refuse as unknown
-- flags with exit 2 like any other misspelling.
--
-- * @--show-iface FILE@ reads the interface file fully in-process
--   ('System.Directory.getFileSize' metadata read -- the only IO on
--   any leg) and prints the prototype two-line summary (@iface:
--   FILE@, @size: N bytes@) on stdout with empty stderr and exit 0.
--   The value is the word after the FIRST @--show-iface@ token when
--   it is a usable path shape ('showIfaceFileOf': nonempty, not
--   flag-led, no NUL\/CR\/LF); a missing value, a flag in value
--   position, a blank, or a smuggled control refuses with the value
--   diagnostic beside the CLI usage (exit 2). An unusable path never
--   reaches the filesystem. A well-shaped but unreadable file
--   (missing path, directory error, permission failure) refuses with
--   the read diagnostic and no usage (exit 2), exactly like the
--   install-undiscoverable refusal. The summary is a prototype shape
--   pinned by the @--abi-hash@ identity below -- NOT GHC
--   @--show-iface@ bytes -- and the real frontend owns validation.
-- * @--abi-hash@ prints the pinned 'nativeAbiHash' identity line
--   (target, prototype version, interface-summary schema version) on
--   stdout with empty stderr and exit 0. It wins over conflicts,
--   capability violations, missing sources, and daemon tokens without
--   install discovery; repeated and reordered invocations print
--   byte-identical bytes.
-- * @-B\<dir\>@ (joined spelling only) names the compiler library
--   directory and rides verbatim into 'coGhcArgs' ('bindLibDir'); the
--   shared fold then resolves (or refuses) the selection exactly like
--   every other forwarded compiler flag, so backend conflicts and
--   capability violations still refuse before any install discovery.
--   Bare @-B@, the split @-B \<dir\>@ form, flag-led payloads, and
--   NUL\/newline smuggling refuse at parse time with exit 2, so no
--   daemon token can smuggle into the forwarded words.
-- * @--frontend NAME@ takes exactly one dotted module-name word
--   ('isModuleName', the same grammar @--make@ targets use) and rides
--   as a verbatim pair into 'coGhcArgs'; the real frontend resolves
--   it loudly. Missing, flag-shaped, blank, NUL\/newline-smuggled,
--   and non-module values refuse at parse time with exit 2, so no
--   daemon token can smuggle into the forwarded words in value
--   position. @--frontend=@ shapes are not pairs and refuse as
--   unknown flags.
--
-- Agreement: the probes add no process delegation and no Python
-- interpreter dependency (INV-COMP-006) -- comment-excluded code
-- references no 'System.Process' entry and no Python; the only file
-- read is the named interface file itself. @-B@\/@--frontend@ add no
-- new planning: conflicts, capability violations, and mixed
-- daemon\/compiler shapes keep the shared fold's canonical
-- diagnostics. Every refusal on every new leg exits exactly 2.

-- | Serve @--print-libdir@: discover the install (explicit @--home@
-- wins, else @GHC_JVM_HOME@\/exe-relative) and print its resource
-- library directory; undiscoverable installs refuse exactly like the
-- compile path's discovery failure. See Note [Unified native-CLI
-- opts] above.
runPrintLibdir :: [String] -> IO ()
runPrintLibdir argv = do
  disco <- discoverInstalledResources (explicitHomeOf argv)
  case disco of
    Left refusal -> do
      hPutStrLn stderr ("install undiscoverable: " ++ show refusal)
      exitWith (ExitFailure 2)
    Right resources -> do
      putStrLn (printLibdirOf resources)
      exitWith ExitSuccess

-- | Serve @--show-iface FILE@: read the interface file fully
-- in-process and print the prototype two-line summary (the given path
-- plus its byte size), then exit 0 with empty stderr. A missing,
-- flag-shaped, blank, or NUL\/newline-smuggled value refuses with the
-- usage diagnostic beside the CLI usage (exit 2); an unreadable file
-- (missing path, directory error, or permission failure) refuses with
-- the read diagnostic and no usage (exit 2), exactly like the
-- install-undiscoverable refusal. No install discovery, no
-- compilation, and no process delegation on any leg: the only
-- IO is the 'getFileSize' metadata read.
-- See Note [Unified native-CLI iface] below.
runShowIface :: String -> [String] -> IO ()
runShowIface prog argv = case showIfaceFileOf argv of
  Nothing -> do
    hPutStrLn stderr "--show-iface needs one interface file value, not a flag, blank, or NUL/newline input"
    hPutStrLn stderr (usage prog)
    exitWith (ExitFailure 2)
  Just file -> do
    sizeOrFailure <- try (getFileSize file) :: IO (Either IOException Integer)
    case sizeOrFailure of
      Left _ -> do
        hPutStrLn stderr ("--show-iface refused: cannot read interface file " ++ show file)
        exitWith (ExitFailure 2)
      Right size -> do
        putStrLn ("iface: " ++ file)
        putStrLn ("size: " ++ show size ++ " bytes")
        exitWith ExitSuccess

-- | Entry point: @--help@\/@--version@\/@--numeric-version@\/
-- @--info@\/@--supported-extensions@\/@--supported-languages@\/
-- @--print-libdir@\/@--show-iface@\/@--abi-hash@ win wherever they
-- appear, in that precedence order; daemon-shaped argv then plans
-- through the shared unified-driver fold and refuses (no serve lane
-- linked here).
main :: IO ()
main = do
  rawArgv <- getArgs
  prog <- getProgName
  expanded <- expandResponseFiles rawArgv
  case expanded of
    Left why -> do
      hPutStrLn stderr why
      hPutStrLn stderr (usage prog)
      exitWith (ExitFailure 2)
    Right argv -> mainWith prog argv

-- | The CLI proper over response-file-expanded argv.
mainWith :: String -> [String] -> IO ()
mainWith prog argv =
  if "--help" `elem` argv
    then do
      putStrLn (usage prog)
      exitWith ExitSuccess
    else if "--version" `elem` argv
      then do
        putStrLn (nativeVersion prog)
        exitWith ExitSuccess
      -- Numeric probe (Phase B4++): after @--help@/@--version@, the
      -- exact @--numeric-version@ token wins and prints the bare
      -- number with no install discovery or compilation.
      -- See Note [Unified native-CLI opts] below.
      else if "--numeric-version" `elem` argv
      then do
        putStrLn nativeNumericVersion
        exitWith ExitSuccess
      -- Introspection surface (Phase B4+): after @--help@/@--version@,
      -- @--info@ wins wherever it appears and reports through the
      -- shared plan fold without install discovery or compilation.
      -- See Note [Unified native-CLI info] below.
      else if "--info" `elem` argv
        then do
          putStrLn (nativeInfo prog)
          exitWith ExitSuccess
      -- Extension/language probes (Phase B4++): exact tokens win and
      -- render from the shared\/pinned tables with no install
      -- discovery, compilation, or process delegation.
      -- See Note [Unified native-CLI opts] below.
      else if "--supported-extensions" `elem` argv
        then do
          putStr (unlines ghcSupportedExtensionLines)
          exitWith ExitSuccess
        else if "--supported-languages" `elem` argv
        then do
          putStr (unlines ghcSupportedExtensionLines)
          exitWith ExitSuccess
      -- Install probe (Phase B4++): the exact @--print-libdir@ token
      -- wins and prints the discovered install's resource library
      -- directory; undiscoverable installs refuse exactly like the
      -- compile path's discovery failure (exit 2, no usage).
      -- See Note [Unified native-CLI opts] below.
      else if "--print-libdir" `elem` argv
        then runPrintLibdir argv
      -- Interface probe (Phase B5): the exact @--show-iface@ token
      -- wins and serves the FILE summary fully in-process with no
      -- install discovery, compilation, or process delegation.
      -- See Note [Unified native-CLI iface] below.
      else if "--show-iface" `elem` argv
        then runShowIface prog argv
      -- ABI probe (Phase B5): the exact @--abi-hash@ token wins and
      -- prints the pinned identity line with no install discovery,
      -- compilation, or process delegation.
      -- See Note [Unified native-CLI iface] below.
      else if "--abi-hash" `elem` argv
        then do
          putStrLn nativeAbiHash
          exitWith ExitSuccess
      -- Daemon gate (Phase B4++): argv carrying any daemon-only token
      -- plans through the shared 'planUnifiedDriver' fold -- the same
      -- fold the compile path serves -- instead of dying in the
      -- compiler parser with an unknown-flag diagnostic. Daemon
      -- shapes answer the capability refusal (this CLI links no
      -- serve lane) and mixed shapes answer the shared usage; both
      -- exit 2 with the CLI usage beside them. A compile plan here
      -- is unreachable ('hasDaemonToken' holds, so the fold only
      -- answers daemon or refusal) and fails closed.
      -- See Note [Unified native-CLI opts] below.
      else if hasDaemonToken argv
        then case planUnifiedDriver argv of
          Left refusal -> do
            hPutStrLn stderr refusal
            hPutStrLn stderr (usage prog)
            exitWith (ExitFailure 2)
          Right (PlanServeDaemon mode) -> do
            hPutStrLn stderr ("source-to-jar refuses daemon mode "
              ++ renderServeMode mode
              ++ " (no serve lane in this CLI)")
            hPutStrLn stderr (usage prog)
            exitWith (ExitFailure 2)
          Right (PlanCompileJob _job) -> do
            hPutStrLn stderr (usage prog)
            exitWith (ExitFailure 2)
        else case parseArgs argv of
        Left why -> do
          hPutStrLn stderr why
          -- Unknown -W/-f flags answer compactly (GHC-style single
          -- line, no usage banner); all other refusals keep usage.
          -- See Note [Unified native-CLI Safe Haskell trust] below.
          if isCompactFlagRefusal why then pure () else hPutStrLn stderr (usage prog)
          exitWith (ExitFailure 2)
        -- Unified native-CLI plan (Phase B4): the forwarded
        -- compiler words plan through the shared
        -- 'planUnifiedDriver' fold -- the same fold the unified @ghc@
        -- entrypoints serve, so conflicts and capability violations
        -- refuse here with the canonical diagnostics (exit 2) before
        -- any install discovery or compilation, and the validated
        -- compile job is forwarded without ad-hoc flag parsing. A
        -- daemon plan is unreachable through this CLI's parser and
        -- refuses fail-closed (see below).
        -- See Note [Unified native-CLI plan] below.
        Right opts -> case planUnifiedDriver (coGhcArgs opts) of
          Left refusal -> do
            hPutStrLn stderr refusal
            hPutStrLn stderr (usage prog)
            exitWith (ExitFailure 2)
          Right (PlanServeDaemon mode) -> do
            hPutStrLn stderr ("source-to-jar refuses daemon mode "
              ++ renderServeMode mode
              ++ " (no serve lane in this CLI)")
            hPutStrLn stderr (usage prog)
            exitWith (ExitFailure 2)
          Right (PlanCompileJob job) -> runJar opts job >>= exitWith
