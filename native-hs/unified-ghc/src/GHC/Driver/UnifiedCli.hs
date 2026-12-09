-- SPDX-License-Identifier: Apache-2.0
-- | Unified single-binary @ghc@ driver dispatch.
--
-- Goal 0037 Phase A folds the standalone @ghcd@ entrypoint into one
-- Hadrian-free @ghc@ binary: normal compiler invocations are forwarded
-- to the underlying GHC driver while @--daemon@, @serve@, @--lsp@,
-- @--dap@, @--mcp@, @--version@, @--health@ and @--self-check@ are
-- served in-process (no @ghcd@ subprocess, zero Python).
--
-- The daemon argv contract is reused structurally, never copied: exact
-- daemon shapes classify through
-- 'GHC.Driver.Daemon.classifyDaemonArgs' and the identity strings
-- ('ghcdVersion', 'ghcdHealth', 'mcpProtocolVersion') render
-- byte-identical bytes whichever binary spells them. The frozen
-- @native-hs\/ghcd@ tree is compiled in unmodified.
--
-- Goal 0037 Phase D1 wires the closed Phase-C2 flag surface and the
-- Phase-C3 package-db resolver into the driver: 'serveShowFlags'
-- expands @@response-files and renders the Phase-C2 summary
-- in-process, while 'serveResolvePkgs' resolves package visibility
-- over @.conf@ units under the strict epoch binding. Both libraries
-- compile straight into this executable (Hadrian-free, zero Python).
-- Goal 0037 Phase E1 wires the Phase-D2 in-process frontend and the
-- Phase-D3 CAS linker into the driver: 'serveCompileInproc' runs
-- 'GHC.Driver.InProcFrontend.runInProcFrontend' in-process, while
-- 'serveLinkCas' verifies closed-world link order through
-- 'GHC.Driver.UnifiedCasLinker.linkAndVerify' under the strict
-- INV-COMP-008 epoch binding. Both link as Cabal libraries
-- (Hadrian-free, zero Python).
-- Goal 0037 Phase F wires the 'GHC.Driver.UnifiedDaemon' resident
-- epoch binding and upstream-GHC compatibility probes into the
-- driver: '--health FINGERPRINT' and '--stop-stale FINGERPRINT'
-- enforce the deterministic compiler\/RTS\/CAS epoch fingerprint,
-- the supervisor answers 'epoch'\/'handshake', the framed and MCP
-- surfaces auto-reject mismatched-epoch clients, and '--info',
-- '--print-libdir', '--show-iface FILE' forward verbatim to the
-- underlying GHC driver for byte-exact output contracts.
-- See Note [Unified GHC dispatch].
-- See Note [D1 flags and package-db wiring].
-- See Note [E1 in-process compile and CAS link wiring].
-- See Note [F daemon epoch and GHC compatibility wiring].
-- See Note [Phase G driver probes].
-- Goal 0037 Phase H wires the end-to-end backend compile shape
-- (@--backend=\<leg\> -c FILE.hs -o OUT@) in-process through the
-- frontend, target routing, and CAS linker; see
-- Note [Phase H end-to-end backend compile].
module GHC.Driver.UnifiedCli
  ( UnifiedMode (..)
  , DriverProbe (..)
  , classifyUnifiedArgs
  , unifiedUsage
  , runUnified
  , PkgResolveRequest (..)
  , parseResolveArgs
  , splitEpochTriple
  , serveShowFlags
  , serveResolvePkgs
  , serveCompileInproc
  , serveLinkCas
  , parseCompileArgs
  , parseLinkArgs
  , splitCasEpochQuad
  , LinkRequest (..)
  , BackendCompileRequest (..)
  , parseBackendCompileArgs
  , serveBackendCompile
  ) where

import Control.Exception (IOException, evaluate, try)
import Control.Monad (replicateM)
import Data.Char (digitToInt, isDigit, isSpace, toLower)
import Data.Either (isLeft)
import Data.List (intercalate, isPrefixOf, isSuffixOf, sort)
import qualified Data.List as List (foldl')
import GHC.Driver.Backend.Registry
  ( BackendLeg (..)
  , backendLegName
  , renderBackendTriple
  )
import GHC.Driver.Backend.TargetRouting
  ( RoutedLowering (..)
  , renderRoutedLowering
  , routeBackendCompile
  , routeNcgAsmTarget
  , routingFrontendTarget
  )
import GHC.Driver.InProcFrontend
  ( FrontendConfig (..)
  , FrontendError
  , FrontendSource (..)
  , MstgModule (..)
  , StgArg (..)
  , StgBind (..)
  , StgExpr (..)
  , StgModule (..)
  , StgRhs (..)
  , coreToStg
  , defaultFrontendConfig
  , defaultTcConfig
  , lintCoreModule
  , lintStgModule
  , parseFrontend
  , renderFrontendError
  , renderMstgModule
  , runInProcFrontend
  , typecheckDesugar
  )
import GHC.Driver.UnifiedCasLinker
  ( CasEpoch
  , CasError (..)
  , CasObject (..)
  , CasStore
  , HomeUnit (..)
  , deriveCasKey
  , emptyCasStore
  , epochFingerprint
  , linkAndVerify
  , mkCasEpoch
  , renderCasError
  , renderCasKey
  , casPut
  , casGet
  , sha256Hex
  )
import qualified GHC.Driver.UnifiedCasLinker as CasLinker
import GHC.Driver.UnifiedDaemon
  ( CompatProbe (..)
  , DaemonExt (..)
  , activeDaemonEpoch
  , activeDaemonEpochFingerprint
  , checkPresenter
  , checkRequestEpoch
  , classifyDaemonExt
  , daemonEpochFingerprint
  , epochErrorCode
  , handleSupervisorEpoch
  , isWellFormedFingerprint
  , renderCompatArgv
  , renderDaemonEpochError
  )
import GHC.Driver.UnifiedFlags
  ( FlagError (..)
  , defaultVerbosity
  , emptyUnifiedFlags
  , helpText
  , parseUnifiedFlags
  , parseVerbosity
  , renderFlagError
  , renderUnifiedSummary
  , renderVerbosityBanner
  , supportedExtensions
  , supportedLanguages
  , supportedOptions
  )
import GHC.Driver.UnifiedPkgDb
  ( EpochError (..)
  , PkgEpoch
  , mkPkgEpoch
  , parseConf
  , renderEpochError
  , renderPkgDbError
  , resolveAndValidate
  , unitId
  )
import System.Directory (findExecutable, listDirectory)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO (Handle, IOMode (ReadMode, WriteMode), hFileSize, hFlush, hGetChar,
                  hPutStr, hPutStrLn, hSetBinaryMode, stdin, stdout, stderr,
                  withFile)
import System.IO.Error (isEOFError)
import System.Process (rawSystem)

import GHC.Driver.Daemon
  ( DaemonMode (..)
  , classifyDaemonArgs
  , daemonUsage
  , ghcdHealth
  , ghcdVersion
  , mcpProtocolVersion
  )

-- Note [Unified GHC dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- One argv spells exactly one mode. Exact daemon shapes (@--lsp@,
-- @--dap@, @--mcp [--seed FILE]...@, @--version@, @--health@,
-- @--self-check@) classify through the frozen
-- 'GHC.Driver.Daemon.classifyDaemonArgs' and are served in-process by
-- this module. The Phase-A fold adds two shapes the legacy @ghcd@
-- binary keeps refusing: @--daemon@ and @serve@ start the resident
-- supervisor loop ('serveSupervisor'); the divergence is intentional
-- (Goal 0037 folds @ghcd@ / serve INTO @ghc@) and is pinned by the
-- @test_goal0037_w254_fold_ghcd_triad.py@ parity legs.
--
-- Anything else is either a Phase-F extension shape (an epoch-bound
-- @--health FINGERPRINT@ or @--stop-stale FINGERPRINT@, or an
-- upstream-GHC @--info@\/@--print-libdir@\/@--show-iface@ probe,
-- classified by 'GHC.Driver.UnifiedDaemon.classifyDaemonExt'; see
-- Note [F daemon epoch and GHC compatibility wiring]), a near-miss
-- daemon invocation (it mentions a daemon token but does not
-- classify: combined modes, a dangling @--seed@, a flag in seed
-- position) or a normal compiler invocation.
-- Near misses are refused fail-closed with 'daemonUsage' on stderr so
-- a typo can never silently become a compile; every other argv is
-- forwarded verbatim to the underlying GHC driver, whose exit code is
-- propagated unchanged. An empty argv is refused with 'unifiedUsage':
-- it names neither a resident surface nor a compilation.

-- | What one argv spells: a resident daemon mode shared with @ghcd@,
-- the Phase-A resident supervisor, a Phase-E in-process frontend or
-- CAS link request, a Phase-F epoch query or upstream-GHC probe, or
-- a normal compiler invocation forwarded to the underlying GHC
-- driver.
-- See Note [Unified GHC dispatch].
-- See Note [F daemon epoch and GHC compatibility wiring].
data UnifiedMode
  = UnifiedDaemon DaemonMode
  | UnifiedServe
  | UnifiedCompileInproc [String]
  | UnifiedLinkCas [String]
  | UnifiedBackendCompile [String]
  | UnifiedDaemonExt DaemonExt
  | UnifiedGhcCompat CompatProbe
  | UnifiedDriverProbe DriverProbe
  | UnifiedCompile [String]
  deriving (Eq, Show)

-- | Upstream driver probes served in-process (Phase G): help text,
-- the option inventory, supported languages\/extensions, the
-- forwarded global package-db path, and bare verbosity.
-- See Note [Phase G driver probes].
data DriverProbe
  = ProbeHelp
  | ProbeShowOptions
  | ProbeSupportedExtensions
  | ProbeSupportedLanguages
  | ProbePrintGlobalPackageDb
  | ProbeVerbosity !Int
  deriving (Eq, Show)

-- | Usage line for the unified binary: resident surfaces plus the
-- compiler passthrough.
-- See Note [Unified GHC dispatch].
-- See Note [D1 flags and package-db wiring].
unifiedUsage :: String
unifiedUsage = "usage: unified-ghc (--daemon | serve | --lsp | --dap | --mcp [--seed FILE]... | --version | --health [FINGERPRINT] | --stop-stale FINGERPRINT | --self-check | --help | --show-options | --supported-extensions | --supported-languages | --print-global-package-db | -v[N] | --info | --print-libdir | --show-iface FILE | --show-flags [FLAG]... | --resolve-pkgs PRESENTER [--db DIR]... [-- PKGFLAG]... | --compile-inproc [--target TARGET] FILE | --link-cas PRESENTER [--put UID=CONTENT]... [--unit ID[:DEP1,DEP2]]... | --backend=LEG [--target TRIPLE] -c FILE.hs -o OUT | <ghc-args>...)"

-- | Banner for the resident supervisor, printed once to stderr: it is
-- machine-readable on stdout-safe stderr and never pollutes the line
-- protocol on stdout.
unifiedServeBanner :: String
unifiedServeBanner = "unified-ghc serve: ready (daemon lsp dap mcp)"

-- Note [Phase G driver probes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase G classifies the remaining upstream driver probes before
-- the compile passthrough, after the frozen daemon shapes:
-- @--help@, @--show-options@, @--supported-extensions@,
-- @--supported-languages@, @--print-global-package-db@ and a bare
-- @-v@\/@-vN@\/@-v=N@ token. Help, the option inventory and the
-- supported lists render in-process from
-- 'GHC.Driver.UnifiedFlags' (no subprocess, so they answer with no
-- driver installed); @--print-global-package-db@ names an
-- installation path this binary does not embed, so it forwards
-- verbatim like the Phase-F @--print-libdir@ probe. A bare
-- verbosity token reproduces upstream's banner + @no input files@
-- refusal on stderr with exit 1 and zero stdout bytes (@-v0@ omits
-- the banner). Arity and spelling failures fail closed
-- in-process: surplus operands refuse with a @takes no operands@
-- diagnostic, @=@-attached bare probes refuse as unrecognised
-- flags, and malformed @-v@ tokens refuse as malformed integer
-- arguments -- the exact @ghc-9.14@ shapes via 'renderFlagError'.
-- @-v@ combined with sources stays a forwarded compile; only the
-- exact single-token shape (and a leading malformed @-v@ token)
-- is claimed here.
--
-- See Note [Phase G driver probes].

-- | Classify raw argv. 'Right' names the in-process mode to serve or
-- the compiler argv to forward; 'Left' carries the usage line for a
-- fail-closed refusal.
-- See Note [Unified GHC dispatch].
classifyUnifiedArgs :: [String] -> Either String UnifiedMode
classifyUnifiedArgs [] = Left unifiedUsage
classifyUnifiedArgs ["--daemon"] = Right UnifiedServe
classifyUnifiedArgs ["serve"] = Right UnifiedServe
classifyUnifiedArgs ("--compile-inproc" : rest) = Right (UnifiedCompileInproc rest)
classifyUnifiedArgs ("--link-cas" : rest) = Right (UnifiedLinkCas rest)
classifyUnifiedArgs args
  | hasBackendToken args = Right (UnifiedBackendCompile args)
classifyUnifiedArgs args =
  case classifyDaemonArgs args of
    Right daemonMode -> Right (UnifiedDaemon daemonMode)
    Left _usage ->
      case classifyDriverProbe args of
        Just probeResult -> probeResult
        Nothing ->
          case classifyDaemonExt args of
            Nothing ->
              if any isDaemonToken args
                then Left daemonUsage
                else Right (UnifiedCompile args)
            Just extResult ->
              case extResult of
                Left diagnostic -> Left diagnostic
                Right ext -> Right (toUnifiedExt ext)

-- | Classify a Phase-G driver probe argv. 'Nothing' is not a probe
-- shape (callers fall through to the Phase-F extensions and the
-- compile passthrough); 'Just (Left diagnostic)' is a probe shape
-- with malformed operands, refused fail-closed in-process.
-- See Note [Phase G driver probes].
classifyDriverProbe :: [String] -> Maybe (Either String UnifiedMode)
classifyDriverProbe args =
  case args of
    ["--help"] -> probe ProbeHelp
    ["--show-options"] -> probe ProbeShowOptions
    ["--supported-extensions"] -> probe ProbeSupportedExtensions
    ["--supported-languages"] -> probe ProbeSupportedLanguages
    ["--print-global-package-db"] -> probe ProbePrintGlobalPackageDb
    [arg]
      | Just level <- verbosityOf arg -> probe (ProbeVerbosity level)
      | "-v" `isPrefixOf` arg ->
          Just (Left (renderFlagError "unified-ghc" (MalformedIntArgument arg)))
      | Just _flag <- bareProbeEquals arg ->
          Just (Left (renderFlagError "unified-ghc" (UnrecognisedFlag arg)))
    (arg : _extra : _more)
      | isBareProbe arg ->
          Just (Left ("unified-ghc: " ++ arg ++ " takes no operands"))
      | Just _flag <- bareProbeEquals arg ->
          Just (Left (renderFlagError "unified-ghc" (UnrecognisedFlag arg)))
      | "-v" `isPrefixOf` arg && not (verbosityToken arg) ->
          Just (Left (renderFlagError "unified-ghc" (MalformedIntArgument arg)))
    _other -> Nothing
  where
    probe p = Just (Right (UnifiedDriverProbe p))
    verbosityOf arg
      | arg == "-v" = Just defaultVerbosity
      | otherwise = parseVerbosity arg
    verbosityToken arg =
      case verbosityOf arg of
        Just _level -> True
        Nothing -> False
    isBareProbe arg = arg `elem` bareProbes
    bareProbeEquals arg =
      case filter (`isPrefixOf` arg) (map (++ "=") bareProbes) of
        (prefix : _rest) -> Just prefix
        [] -> Nothing
    bareProbes =
      [ "--help"
      , "--show-options"
      , "--supported-extensions"
      , "--supported-languages"
      , "--print-global-package-db"
      , "--print-libdir"
      ]

-- | Map a well-shaped Phase-F extension to its serving mode:
-- compatibility probes forward to the underlying driver, epoch
-- queries are served in-process.
-- See Note [F daemon epoch and GHC compatibility wiring].
toUnifiedExt :: DaemonExt -> UnifiedMode
toUnifiedExt ext =
  case ext of
    ExtCompat probe -> UnifiedGhcCompat probe
    _other -> UnifiedDaemonExt ext

-- | Tokens that mark an argv as daemon-shaped: when such an argv does
-- not classify, it is a typo to refuse, never a compile to forward.
-- See Note [Unified GHC dispatch].
isDaemonToken :: String -> Bool
isDaemonToken token =
  token == "--lsp"
    || token == "--dap"
    || token == "--mcp"
    || token == "--daemon"
    || token == "serve"
    || token == "--seed"

-- | Serve one argv: classify, then dispatch in-process or forward to
-- the underlying driver. Refusals print usage to stderr, emit zero
-- stdout bytes, and exit nonzero.
runUnified :: [String] -> IO ExitCode
runUnified args =
  case classifyUnifiedArgs args of
    Left usage -> do
      hPutStrLn stderr usage
      return (ExitFailure 1)
    Right mode -> serveUnified mode

-- | Dispatch a classified mode.
serveUnified :: UnifiedMode -> IO ExitCode
serveUnified mode =
  case mode of
    UnifiedDaemon daemonMode -> serveDaemon daemonMode
    UnifiedServe -> serveSupervisor
    UnifiedCompileInproc compileArgs -> serveCompileInproc compileArgs
    UnifiedLinkCas linkArgs -> serveLinkCas linkArgs
    UnifiedBackendCompile backendArgs -> serveBackendCompile backendArgs
    UnifiedDaemonExt ext -> serveDaemonExt ext
    UnifiedGhcCompat probe -> serveGhcCompat probe
    UnifiedDriverProbe probe -> serveDriverProbe probe
    UnifiedCompile compilerArgs -> forwardToGhc compilerArgs

-- | Serve a Phase-G driver probe: help, options and supported
-- lists render in-process from the linked-in flag surface; the
-- global package-db path forwards verbatim (installation-owned);
-- a bare verbosity token reproduces upstream's stderr banner plus
-- @no input files@ refusal with zero stdout bytes.
-- See Note [Phase G driver probes].
serveDriverProbe :: DriverProbe -> IO ExitCode
serveDriverProbe probe =
  case probe of
    ProbeHelp -> printText helpText
    ProbeShowOptions -> printText (unlines supportedOptions)
    ProbeSupportedExtensions -> printText (unlines supportedExtensions)
    ProbeSupportedLanguages -> printText (unlines supportedLanguages)
    ProbePrintGlobalPackageDb -> forwardToGhc ["--print-global-package-db"]
    ProbeVerbosity level -> serveVerbosityAlone level
  where
    printText text = do
      putStr text
      return ExitSuccess

-- | Serve a bare @-v@ token with no input files, exactly as
-- upstream: banner (levels >= 1) then the @no input files@
-- diagnostic, both on stderr, exit 1.
-- See Note [Phase G driver probes].
serveVerbosityAlone :: Int -> IO ExitCode
serveVerbosityAlone level = do
  let banner = renderVerbosityBanner level
  if null banner
    then return ()
    else hPutStrLn stderr banner
  hPutStrLn stderr "unified-ghc: no input files"
  hPutStrLn stderr "Usage: For basic information, try the `--help' option."
  return (ExitFailure 1)

-- Phase F: daemon epoch queries and upstream-GHC compatibility probes.
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Note [F daemon epoch and GHC compatibility wiring]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase F serves two more shape families in-process, classified by
-- 'GHC.Driver.UnifiedDaemon.classifyDaemonExt' after the frozen
-- daemon shapes (which keep their exact meanings) and before the
-- near-miss daemon refusal, so no new shape can silently become a
-- forwarded compile:
--
-- * @--health FINGERPRINT@ checks the presenter against the active
--   compiler\/RTS\/CAS epoch ('checkPresenter') and prints the shared
--   'ghcdHealth' line only on a match; @--stop-stale FINGERPRINT@
--   reports @epoch: fresh@ on a match. Both fail closed with a
--   'renderDaemonEpochError' diagnostic on stderr, zero stdout
--   bytes, and exit 1 on a malformed or stale presenter.
-- * @--info@, @--print-libdir@, and @--show-iface FILE@ forward
--   verbatim to the underlying GHC driver ('forwardToGhc'), so their
--   output contracts match standard GHC byte-for-byte by
--   construction; a missing driver fails closed the same way a
--   forwarded compile does.
--
-- The resident protocol enforces the same binding: the supervisor
-- answers @epoch@ (the active fingerprint) and @handshake
-- FINGERPRINT@ (@ok@, else a fixed rejection line, loop continues),
-- while the framed LSP\/DAP loops and the MCP loop reject any
-- request body carrying a malformed or stale @epoch@ field with a
-- JSON-RPC @epochErrorCode@ error (notifications without an id stay
-- silent). Bodies without an @epoch@ field behave exactly as before.
-- No environment variable carries the binding: the active epoch is
-- embedded at compile time and clients present over CLI operands,
-- supervisor commands, or JSON-RPC fields.

-- | Serve an epoch-bound daemon query: check the presenter and print
-- exactly one stdout line on a match, else refuse fail-closed.
-- See Note [F daemon epoch and GHC compatibility wiring].
serveDaemonExt :: DaemonExt -> IO ExitCode
serveDaemonExt ext =
  case ext of
    ExtHealthEpoch presenter -> serveHealthEpoch presenter
    ExtStopStale presenter -> serveStopStale presenter
    ExtCompat probe -> serveGhcCompat probe

-- | Serve @--health FINGERPRINT@: print the shared health line only
-- when the presenter matches the active epoch.
-- See Note [F daemon epoch and GHC compatibility wiring].
serveHealthEpoch :: String -> IO ExitCode
serveHealthEpoch presenter =
  case checkPresenter activeDaemonEpoch presenter of
    Left err -> do
      hPutStrLn stderr (renderDaemonEpochError err)
      return (ExitFailure 1)
    Right () -> do
      putStrLn ghcdHealth
      return ExitSuccess

-- | Serve @--stop-stale FINGERPRINT@: report freshness against the
-- active epoch. A match prints one @epoch: fresh@ line and exits 0;
-- anything else fails closed with the epoch diagnostic.
-- See Note [F daemon epoch and GHC compatibility wiring].
serveStopStale :: String -> IO ExitCode
serveStopStale presenter =
  case checkPresenter activeDaemonEpoch presenter of
    Left err -> do
      hPutStrLn stderr (renderDaemonEpochError err)
      return (ExitFailure 1)
    Right () -> do
      putStrLn ("unified-ghc epoch: fresh (" ++ activeDaemonEpochFingerprint ++ ")")
      return ExitSuccess

-- | Serve an upstream-GHC compatibility probe by forwarding the
-- exact probe argv to the underlying GHC driver.
-- See Note [F daemon epoch and GHC compatibility wiring].
serveGhcCompat :: CompatProbe -> IO ExitCode
serveGhcCompat probe = forwardToGhc (renderCompatArgv probe)

-- | Dispatch a shared daemon mode. Probes print and exit; resident
-- surfaces loop on stdio until EOF or their quit token.
serveDaemon :: DaemonMode -> IO ExitCode
serveDaemon daemonMode =
  case daemonMode of
    DaemonVersion -> do
      putStrLn ghcdVersion
      return ExitSuccess
    DaemonHealth -> do
      putStrLn ghcdHealth
      return ExitSuccess
    DaemonSelfCheck -> runSelfCheck
    DaemonLsp -> serveFramed LspSurface
    DaemonDap -> serveFramed DapSurface
    DaemonMcp seeds -> serveMcp seeds

-- | Forward a normal compiler invocation to the underlying GHC driver.
-- The driver is @UNIFIED_GHC_REAL_GHC@ when set and non-empty,
-- otherwise the first @ghc@ on @PATH@; its exit code propagates
-- unchanged. A missing or un-runnable driver fails closed with a
-- stderr diagnostic.
forwardToGhc :: [String] -> IO ExitCode
forwardToGhc compilerArgs = do
  wanted <- lookupEnv "UNIFIED_GHC_REAL_GHC"
  driver <- case wanted of
    Just path
      | not (null path) -> return (Just path)
    _unset -> findExecutable "ghc"
  case driver of
    Nothing -> do
      hPutStrLn stderr "unified-ghc: no Haskell driver found (set UNIFIED_GHC_REAL_GHC or put ghc on PATH)"
      return (ExitFailure 1)
    Just realGhc -> do
      outcome <- try (rawSystem realGhc compilerArgs) :: IO (Either IOException ExitCode)
      case outcome of
        Right code -> return code
        Left _err -> do
          hPutStrLn stderr ("unified-ghc: failed to run Haskell driver " ++ show realGhc)
          return (ExitFailure 1)

-- D1 flags and package-db wiring: `--show-flags` / `--resolve-pkgs`.
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Note [D1 flags and package-db wiring]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase D1 serves two shapes in-process from the linked-in Phase-C2
-- ('GHC.Driver.UnifiedFlags') and Phase-C3 ('GHC.Driver.UnifiedPkgDb')
-- libraries, dispatched by the executable entry point before
-- 'runUnified' so the Phase-A contract above stays byte-identical:
--
-- * @--show-flags [FLAG]...@ expands @\@response-files@ and parses the
--   closed Phase-C2 surface ('parseUnifiedFlags'), rendering the
--   stable @key=value@ summary ('renderUnifiedSummary') on stdout.
--   Flag failures reuse the exact GHC diagnostics
--   ('renderFlagError' with the @unified-ghc@ program name) on
--   stderr with zero stdout bytes and exit 1.
-- * @--resolve-pkgs PRESENTER [--db DIR]... [-- PKGFLAG]...@
--   resolves package visibility ('resolveAndValidate') over every
--   @.conf@ unit found directly under the @--db@ directories
--   (directory entries sorted by file name so concurrent resolutions
--   agree byte-for-byte) and prints one resolved unit id per line on
--   stdout. Package flags after the single @--@ separator pass through
--   to 'resolveAndValidate' (@-package@, @-package-id@,
--   @-hide-all-packages@); anything else fails closed with a
--   @unified-ghc:@ diagnostic on stderr, zero stdout bytes, exit 1.
--
-- The expected epoch triple comes from @UNIFIED_GHC_PKG_EPOCH@ as
-- @compiler:rts:schema@ ('splitEpochTriple' plus 'mkPkgEpoch'); a
-- missing or malformed binding, a presenting fingerprint that is not
-- well-formed hex, and a stale epoch all fail closed before any unit
-- is read. Missing @--db@ directories and unreadable @.conf@ files
-- likewise fail closed. Everything runs in linked-in Haskell: no
-- subprocess calls, Hadrian-free, zero Python.
--
-- | One @--resolve-pkgs@ request: the presenting epoch fingerprint,
-- @--db@ directories of @.conf@ units, and the package flags from the
-- part after @--@.
-- See Note [D1 flags and package-db wiring].
data PkgResolveRequest = PkgResolveRequest
  { prqPresenter :: !String
  , prqDbDirs :: ![FilePath]
  , prqPkgFlags :: ![String]
  } deriving (Eq, Show)

-- | Name of the environment variable carrying the expected epoch
-- triple (@compiler:rts:schema@).
-- See Note [D1 flags and package-db wiring].
pkgEpochEnv :: String
pkgEpochEnv = "UNIFIED_GHC_PKG_EPOCH"

-- | Split an expected-epoch binding @compiler:rts:schema@ into its
-- triple. Anything else is 'Nothing' (callers fail closed with
-- 'EpochBadExpected').
-- See Note [D1 flags and package-db wiring].
splitEpochTriple :: String -> Maybe (String, String, String)
splitEpochTriple raw =
  case break (== ':') raw of
    (compiler, ':' : rest1) ->
      case break (== ':') rest1 of
        (rts, ':' : schema)
          | not (null schema) && ':' `notElem` schema -> Just (compiler, rts, schema)
        _other -> Nothing
    _other -> Nothing

-- | Parse @--resolve-pkgs@ operands: a presenting epoch fingerprint,
-- then any number of @--db DIR@ pairs, then an optional @--@ separator
-- followed by package flags. Anything else fails closed with the
-- stderr diagnostic to print.
-- See Note [D1 flags and package-db wiring].
parseResolveArgs :: [String] -> Either String PkgResolveRequest
parseResolveArgs [] =
  Left "unified-ghc: --resolve-pkgs wants a presenting epoch fingerprint (64 hex characters)"
parseResolveArgs (presenter : rest) = go [] [] False rest
  where
    go :: [FilePath] -> [String] -> Bool -> [String] -> Either String PkgResolveRequest
    go dbs flags seenDash toks =
      case toks of
        [] -> Right (PkgResolveRequest presenter (reverse dbs) (reverse flags))
        "--" : more
          | not seenDash -> go dbs flags True more
          | otherwise -> Left "unified-ghc: --resolve-pkgs takes at most one -- separator"
        "--db" : more
          | seenDash -> go dbs ("--db" : flags) True more
          | otherwise ->
              case more of
                dir : more' -> go (dir : dbs) flags seenDash more'
                [] -> Left "unified-ghc: --resolve-pkgs --db wants a directory"
        tok : more
          | seenDash -> go dbs (tok : flags) True more
          | "-" `isPrefixOf` tok ->
              Left ("unified-ghc: --resolve-pkgs: unexpected flag " ++ show tok ++ " (package flags go after --)")
          | otherwise ->
              Left ("unified-ghc: --resolve-pkgs: unexpected argument " ++ show tok ++ " (wants --db DIR or --)")

-- | Serve @--show-flags ...@: expand @\@files@, parse the closed
-- Phase-C2 surface, and render the stable @key=value@ summary on
-- stdout. Flag failures print the exact GHC diagnostic on stderr with
-- zero stdout bytes and exit 1.
-- See Note [D1 flags and package-db wiring].
serveShowFlags :: [String] -> IO ExitCode
serveShowFlags flagArgs = do
  parsed <- parseUnifiedFlags flagArgs
  case parsed of
    Left err -> do
      hPutStrLn stderr (renderFlagError "unified-ghc" err)
      return (ExitFailure 1)
    Right flags -> do
      putStr (renderUnifiedSummary flags)
      return ExitSuccess

-- | Serve @--resolve-pkgs ...@: read every @.conf@ unit under the
-- @--db@ directories, parse package flags, and resolve visibility
-- under the 'UNIFIED_GHC_PKG_EPOCH' expected-epoch binding. Resolved
-- unit ids print one per line on stdout; every failure prints a
-- diagnostic on stderr with zero stdout bytes and exits 1.
-- See Note [D1 flags and package-db wiring].
serveResolvePkgs :: [String] -> IO ExitCode
serveResolvePkgs resolveArgs =
  case parseResolveArgs resolveArgs of
    Left diagnostic -> refuse diagnostic
    Right request -> do
      epochOutcome <- loadPkgEpoch
      case epochOutcome of
        Left diagnostic -> refuse diagnostic
        Right epoch -> do
          dbOutcome <- readPkgDbDirs (prqDbDirs request)
          case dbOutcome of
            Left diagnostic -> refuse diagnostic
            Right confTexts ->
              case mapM parseConf confTexts of
                Left dbErr -> refuseDb dbErr
                Right units ->
                  case resolveAndValidate epoch (prqPresenter request) (prqPkgFlags request) units of
                    Left dbErr -> refuseDb dbErr
                    Right visible -> do
                      putStr (unlines (map unitId visible))
                      return ExitSuccess
  where
    refuse :: String -> IO ExitCode
    refuse diagnostic = do
      hPutStrLn stderr diagnostic
      return (ExitFailure 1)
    refuseDb dbErr = refuse ("unified-ghc: " ++ renderPkgDbError dbErr)

-- | Load the expected epoch triple from 'UNIFIED_GHC_PKG_EPOCH'
-- (@compiler:rts:schema@). A missing or malformed binding fails
-- closed with the stderr diagnostic to print.
-- See Note [D1 flags and package-db wiring].
loadPkgEpoch :: IO (Either String PkgEpoch)
loadPkgEpoch = do
  wanted <- lookupEnv pkgEpochEnv
  case wanted of
    Just raw
      | not (null raw) ->
          case splitEpochTriple raw of
            Just (compiler, rts, schema) ->
              case mkPkgEpoch compiler rts schema of
                Left epochErr -> return (Left ("unified-ghc: " ++ renderEpochError epochErr))
                Right epoch -> return (Right epoch)
            Nothing ->
              return (Left ("unified-ghc: " ++ renderEpochError (EpochBadExpected (pkgEpochEnv ++ " must be compiler:rts:schema"))))
    _missing ->
      return (Left ("unified-ghc: " ++ pkgEpochEnv ++ " is not set (wants compiler:rts:schema)"))

-- | Read every @.conf@ unit file directly under the given directories,
-- entries sorted by file name for deterministic resolution. Missing
-- directories and unreadable files fail closed with the stderr
-- diagnostic to print.
-- See Note [D1 flags and package-db wiring].
readPkgDbDirs :: [FilePath] -> IO (Either String [String])
readPkgDbDirs dirs = go dirs
  where
    go :: [FilePath] -> IO (Either String [String])
    go [] = return (Right [])
    go (dir : rest) = do
      entriesOutcome <- try (listDirectory dir) :: IO (Either IOException [FilePath])
      case entriesOutcome of
        Left _err ->
          return (Left ("unified-ghc: cannot read package-db directory " ++ show dir))
        Right entries -> do
          textsOutcome <- readConfs dir (sort (filter (".conf" `isSuffixOf`) entries))
          case textsOutcome of
            Left diagnostic -> return (Left diagnostic)
            Right texts -> do
              restOutcome <- go rest
              case restOutcome of
                Left diagnostic -> return (Left diagnostic)
                Right restTexts -> return (Right (texts ++ restTexts))
    readConfs :: FilePath -> [FilePath] -> IO (Either String [String])
    readConfs _dir [] = return (Right [])
    readConfs dir (entry : more) = do
      let path = dir ++ "/" ++ entry
      contentOutcome <- try (readFile path) :: IO (Either IOException String)
      case contentOutcome of
        Left _err ->
          return (Left ("unified-ghc: cannot read package-db file " ++ show path))
        Right content -> do
          forced <- try (evaluate (length content)) :: IO (Either IOException Int)
          case forced of
            Left _err ->
              return (Left ("unified-ghc: cannot read package-db file " ++ show path))
            Right _length -> do
              moreOutcome <- readConfs dir more
              case moreOutcome of
                Left diagnostic -> return (Left diagnostic)
                Right moreTexts -> return (Right (content : moreTexts))

-- In-process compilation and CAS linking: `--compile-inproc` / `--link-cas`.
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Note [E1 in-process compile and CAS link wiring]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase E1 serves two more shapes in-process from the linked-in
-- Phase-D2 ('GHC.Driver.InProcFrontend') and Phase-D3
-- ('GHC.Driver.UnifiedCasLinker') libraries, dispatched by
-- 'classifyUnifiedArgs' before the Phase-A fallback so no new shape
-- can silently become a forwarded compile:
--
-- * @--compile-inproc [--target TARGET] FILE@ reads one Haskell
--   module source file and runs the full in-process pipeline
--   ('runInProcFrontend' over 'defaultFrontendConfig' retargeted at
--   @TARGET@, defaulting to @jvm25@), rendering canonical MSTG 3.0
--   ('renderMstgModule') on stdout. A missing or unreadable file, a
--   surplus operand, an unknown target, and every pipeline refusal
--   fail closed on stderr with zero stdout bytes and exit 1.
-- * @--link-cas PRESENTER [--put UID=CONTENT]... [--unit ID[:DEP1,DEP2]]...@
--   inserts every @--put@ object into an atomic in-process CAS
--   ('casPut' from 'emptyCasStore'), derives each unit's artifact key
--   ('deriveCasKey'), and verifies closed-world link order
--   ('linkAndVerify') under the expected epoch, printing one linked
--   unit id per line on stdout. The expected epoch quadruple comes
--   from @UNIFIED_GHC_CAS_EPOCH@ as @compiler:rts:codegen:schema@
--   ('splitCasEpochQuad' plus 'mkCasEpoch'); a missing or malformed
--   binding, a malformed presenting fingerprint, a stale epoch, a
--   duplicate @--put@, a unit without put content, and every
--   closed-world violation fail closed before any order is printed.
--
-- Everything runs in linked-in Haskell: no subprocess calls,
-- Hadrian-free, zero Python.

-- | One @--link-cas@ request: the presenting epoch fingerprint, the
-- @--put@ objects (unit identity to exact bytes), and the @--unit@
-- link specs (unit identity to dependency identities).
-- See Note [E1 in-process compile and CAS link wiring].
data LinkRequest = LinkRequest
  { lrqPresenter :: !String
  , lrqPuts :: ![(String, String)]
  , lrqUnits :: ![(String, [String])]
  } deriving (Eq, Show)

-- | Name of the environment variable carrying the expected CAS epoch
-- quadruple (@compiler:rts:codegen:schema@).
-- See Note [E1 in-process compile and CAS link wiring].
casEpochEnv :: String
casEpochEnv = "UNIFIED_GHC_CAS_EPOCH"

-- | Default @--compile-inproc@ target profile (the in-process
-- frontend default, shared so the two can never drift).
-- See Note [E1 in-process compile and CAS link wiring].
defaultCompileTarget :: String
defaultCompileTarget = fcTarget defaultFrontendConfig

-- | Split an expected-epoch binding @compiler:rts:codegen:schema@
-- into its quadruple. Anything else is 'Nothing' (callers fail
-- closed with 'EpochBadExpected').
-- See Note [E1 in-process compile and CAS link wiring].
splitCasEpochQuad :: String -> Maybe (String, String, String, String)
splitCasEpochQuad raw =
  case break (== ':') raw of
    (compiler, ':' : rest1) ->
      case break (== ':') rest1 of
        (rts, ':' : rest2) ->
          case break (== ':') rest2 of
            (codegen, ':' : schema)
              | not (null schema) && ':' `notElem` schema ->
                  Just (compiler, rts, codegen, schema)
            _other -> Nothing
        _other -> Nothing
    _other -> Nothing

-- | Parse @--compile-inproc@ operands: an optional @--target@
-- profile followed by exactly one source file. Anything else fails
-- closed with the stderr diagnostic to print.
-- See Note [E1 in-process compile and CAS link wiring].
parseCompileArgs :: [String] -> Either String (String, FilePath)
parseCompileArgs [] =
  Left "unified-ghc: --compile-inproc wants a source file ([--target TARGET] FILE)"
parseCompileArgs ["--target"] =
  Left "unified-ghc: --compile-inproc --target wants a target profile"
parseCompileArgs ["--target", _target] =
  Left "unified-ghc: --compile-inproc wants a source file ([--target TARGET] FILE)"
parseCompileArgs ("--target" : target : file : []) =
  checkCompileFile target file
parseCompileArgs ("--target" : _target : _file : _extra : _more) =
  Left "unified-ghc: --compile-inproc takes at most one source file"
parseCompileArgs [file] = checkCompileFile defaultCompileTarget file
parseCompileArgs (_first : _second : _more) =
  Left "unified-ghc: --compile-inproc takes at most one source file"

-- | Check one parsed @--compile-inproc@ target/file pair: empty
-- profiles, empty files, and flag-shaped operands fail closed.
-- See Note [E1 in-process compile and CAS link wiring].
checkCompileFile :: String -> FilePath -> Either String (String, FilePath)
checkCompileFile target file
  | null target =
      Left "unified-ghc: --compile-inproc --target wants a non-empty target profile"
  | "-" `isPrefixOf` target =
      Left ("unified-ghc: --compile-inproc: unexpected flag " ++ show target ++ " (wants [--target TARGET] FILE)")
  | null file =
      Left "unified-ghc: --compile-inproc wants a non-empty source file"
  | "-" `isPrefixOf` file =
      Left ("unified-ghc: --compile-inproc: unexpected flag " ++ show file ++ " (wants [--target TARGET] FILE)")
  | otherwise = Right (target, file)

-- | Split one @UID=CONTENT@ put spec on the first @=@; empty sides
-- fail closed (callers print the shape diagnostic).
-- See Note [E1 in-process compile and CAS link wiring].
splitPutSpec :: String -> Maybe (String, String)
splitPutSpec spec =
  case break (== '=') spec of
    (uid, '=' : content)
      | not (null uid) && not (null content) -> Just (uid, content)
    _other -> Nothing

-- | Split one comma-separated dependency list; the empty list is
-- @[""]@ so a trailing colon fails closed in 'splitUnitSpec'.
-- The strict left fold keeps memory bounded on long dep lists.
-- See Note [E1 in-process compile and CAS link wiring].
splitComma :: String -> [String]
splitComma text = reverse (map reverse (List.foldl' step [""] text))
  where
    step :: [String] -> Char -> [String]
    step [] char = [[char]]
    step (cur : rest) char
      | char == ',' = "" : cur : rest
      | otherwise = (char : cur) : rest

-- | Split one @ID[:DEP1,DEP2]@ unit spec; empty identities and empty
-- dependency names fail closed (callers print the shape diagnostic).
-- See Note [E1 in-process compile and CAS link wiring].
splitUnitSpec :: String -> Maybe (String, [String])
splitUnitSpec spec =
  case break (== ':') spec of
    (uid, rest)
      | null uid -> Nothing
      | null rest -> Just (uid, [])
      | otherwise ->
          let deps = splitComma (drop 1 rest)
          in if null deps || any null deps then Nothing else Just (uid, deps)

-- | Parse @--link-cas@ operands: a presenting epoch fingerprint,
-- then any number of @--put UID=CONTENT@ and @--unit
-- ID[:DEP1,DEP2]@ pairs. Anything else fails closed with the stderr
-- diagnostic to print.
-- See Note [E1 in-process compile and CAS link wiring].
parseLinkArgs :: [String] -> Either String LinkRequest
parseLinkArgs [] =
  Left "unified-ghc: --link-cas wants a presenting epoch fingerprint (64 hex characters)"
parseLinkArgs (presenter : rest) = go rest [] []
  where
    go :: [String] -> [(String, String)] -> [(String, [String])] -> Either String LinkRequest
    go [] puts units = Right (LinkRequest presenter (reverse puts) (reverse units))
    go ("--put" : spec : more) puts units =
      case splitPutSpec spec of
        Nothing ->
          Left ("unified-ghc: --link-cas: malformed --put " ++ show spec ++ " (wants UID=CONTENT)")
        Just (uid, content)
          | uid `elem` map fst puts ->
              Left ("unified-ghc: --link-cas: duplicate --put for unit " ++ show uid)
          | otherwise -> go more ((uid, content) : puts) units
    go ("--put" : []) _puts _units =
      Left "unified-ghc: --link-cas --put wants UID=CONTENT"
    go ("--unit" : spec : more) puts units =
      case splitUnitSpec spec of
        Nothing ->
          Left ("unified-ghc: --link-cas: malformed --unit " ++ show spec ++ " (wants ID[:DEP1,DEP2])")
        Just parsed -> go more puts (parsed : units)
    go ("--unit" : []) _puts _units =
      Left "unified-ghc: --link-cas --unit wants ID[:DEP1,DEP2]"
    go (tok : _more) _puts _units =
      Left ("unified-ghc: --link-cas: unexpected argument " ++ show tok ++ " (wants --put UID=CONTENT or --unit ID[:DEP1,DEP2])")

-- | Serve @--compile-inproc ...@: read one module source file, run
-- the in-process frontend pipeline, and render canonical MSTG 3.0
-- on stdout. Every failure prints a diagnostic on stderr with zero
-- stdout bytes and exits 1.
-- See Note [E1 in-process compile and CAS link wiring].
serveCompileInproc :: [String] -> IO ExitCode
serveCompileInproc compileArgs =
  case parseCompileArgs compileArgs of
    Left diagnostic -> do
      hPutStrLn stderr diagnostic
      return (ExitFailure 1)
    Right (target, file) -> do
      contentOutcome <- try (readFile file) :: IO (Either IOException String)
      case contentOutcome of
        Left _err -> do
          hPutStrLn stderr ("unified-ghc: cannot read source file " ++ show file)
          return (ExitFailure 1)
        Right content -> do
          forced <- try (evaluate (length content)) :: IO (Either IOException Int)
          case forced of
            Left _err -> do
              hPutStrLn stderr ("unified-ghc: cannot read source file " ++ show file)
              return (ExitFailure 1)
            Right _length ->
              let cfg = defaultFrontendConfig { fcTarget = target }
              in case runInProcFrontend cfg (FrontendSource content) of
                Left ferr -> do
                  hPutStrLn stderr ("unified-ghc: " ++ renderFrontendError ferr)
                  return (ExitFailure 1)
                Right mstg -> do
                  putStr (renderMstgModule mstg)
                  return ExitSuccess

-- | Insert @--put@ objects into an atomic in-process CAS under an
-- epoch. Bad unit ids and empty contents fail closed with the store
-- unchanged.
-- See Note [E1 in-process compile and CAS link wiring].
buildCasStore :: CasEpoch -> [(String, String)] -> Either CasError CasStore
buildCasStore epoch puts = go emptyCasStore puts
  where
    go :: CasStore -> [(String, String)] -> Either CasError CasStore
    go store [] = Right store
    go store ((uid, content) : more) =
      case casPut store epoch (CasObject uid content) of
        Left err -> Left err
        Right (storeNext, _key) -> go storeNext more

-- | Derive one home unit per @--unit@ spec from its @--put@
-- content. Units without put content fail closed with no partial
-- unit list.
-- See Note [E1 in-process compile and CAS link wiring].
buildHomeUnits :: CasEpoch -> [(String, String)] -> [(String, [String])] -> Either CasError [HomeUnit]
buildHomeUnits epoch puts specs = go specs
  where
    go :: [(String, [String])] -> Either CasError [HomeUnit]
    go [] = Right []
    go ((uid, deps) : more) =
      case lookup uid puts of
        Nothing -> Left (CasMissingObject uid "(no --put content for unit)")
        Just content ->
          let unit = HomeUnit uid deps (renderCasKey (deriveCasKey epoch uid content))
          in case go more of
            Left err -> Left err
            Right rest -> Right (unit : rest)

-- | Load the expected CAS epoch quadruple from
-- 'UNIFIED_GHC_CAS_EPOCH' (@compiler:rts:codegen:schema@). A missing
-- or malformed binding fails closed with the stderr diagnostic to
-- print.
-- See Note [E1 in-process compile and CAS link wiring].
loadCasEpoch :: IO (Either String CasEpoch)
loadCasEpoch = do
  wanted <- lookupEnv casEpochEnv
  case wanted of
    Just raw
      | not (null raw) ->
          case splitCasEpochQuad raw of
            Just (compiler, rts, codegen, schema) ->
              case mkCasEpoch compiler rts codegen schema of
                Left epochErr -> return (Left ("unified-ghc: " ++ CasLinker.renderEpochError epochErr))
                Right epoch -> return (Right epoch)
            Nothing ->
              return (Left ("unified-ghc: " ++ CasLinker.renderEpochError (CasLinker.EpochBadExpected (casEpochEnv ++ " must be compiler:rts:codegen:schema"))))
    _missing ->
      return (Left ("unified-ghc: " ++ casEpochEnv ++ " is not set (wants compiler:rts:codegen:schema)"))

-- | Serve @--link-cas ...@: insert @--put@ objects, derive unit
-- keys, and verify closed-world link order under the
-- 'UNIFIED_GHC_CAS_EPOCH' expected-epoch binding. Linked unit ids
-- print one per line on stdout; every failure prints a diagnostic
-- on stderr with zero stdout bytes and exits 1.
-- See Note [E1 in-process compile and CAS link wiring].
serveLinkCas :: [String] -> IO ExitCode
serveLinkCas linkArgs =
  case parseLinkArgs linkArgs of
    Left diagnostic -> refuse diagnostic
    Right request -> do
      epochOutcome <- loadCasEpoch
      case epochOutcome of
        Left diagnostic -> refuse diagnostic
        Right epoch ->
          case buildCasStore epoch (lrqPuts request) of
            Left casErr -> refuseCas casErr
            Right store ->
              case buildHomeUnits epoch (lrqPuts request) (lrqUnits request) of
                Left casErr -> refuseCas casErr
                Right units ->
                  case linkAndVerify epoch (lrqPresenter request) store units of
                    Left casErr -> refuseCas casErr
                    Right ordered -> do
                      putStr (unlines (map homeId ordered))
                      return ExitSuccess
  where
    refuse :: String -> IO ExitCode
    refuse diagnostic = do
      hPutStrLn stderr diagnostic
      return (ExitFailure 1)
    refuseCas :: CasError -> IO ExitCode
    refuseCas casErr = refuse ("unified-ghc: " ++ renderCasError casErr)

-- End-to-end backend compilation: `--backend=<leg> -c FILE.hs -o OUT`.
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Note [Phase H end-to-end backend compile]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase H claims exactly the argv shapes carrying a @--backend@
-- token (@--backend=\<leg\>@ or @--backend \<leg\>@, in any operand
-- position) and serves them in-process as one compile:
--
-- * 'GHC.Driver.Backend.TargetRouting.routeBackendCompile' agrees
--   the backend spelling with the leg's canonical compile triple
--   (or an explicit @--target@ triple) fail-closed: unknown legs,
--   malformed triples, and architectures the leg cannot lower are
--   refused before any source is read.
-- * The managed legs (@jvm@, @clr@, @llvm@, @wasmgc@) lower through
--   'runInProcFrontend' at the profile named by
--   'GHC.Driver.Backend.TargetRouting.routingFrontendTarget'; the
--   native @ncg@ leg lowers through the same frontend stages
--   (parse, desugar, both lint hooks, STG) and is additionally
--   routed at the assembly emitter by
--   'GHC.Driver.Backend.TargetRouting.routeNcgAsmTarget'.
-- * The object bytes -- the routed-lowering render followed by the
--   MSTG 3.0 render (managed) or STG render (@ncg@) -- are stored
--   in the in-process CAS under a deterministic epoch derived from
--   the leg and triple (INV-COMP-008: rotating either rotates every
--   key), read back with 'casGet', and verified closed-world with
--   'linkAndVerify' before the @-o@ file is written with case and
--   epoch receipts. Success is silent on stdout and stderr.
--
-- Every malformed shape (empty or duplicated @--backend@, missing
-- @-c@, missing or duplicated @-o@, a missing, surplus, or
-- non-@.hs@ source, unknown flags) and every pipeline or IO refusal
-- fails closed: a diagnostic on stderr, zero stdout bytes, no output
-- file, exit 1. Argv without a @--backend@ token is untouched, so
-- the forwarded compiler passthrough (and with it the stage-2
-- bootstrap fold, whose compiler invocations never carry the token)
-- keeps its exact Phase-A meaning. Everything runs in linked-in
-- Haskell: no subprocess, Hadrian-free, zero Python.
--
-- See Note [Phase H end-to-end backend compile].
-- See Note [Target Routing].

-- | One end-to-end backend-compile request: the backend spelling,
-- the optional explicit target triple, the one @.hs@ source, and
-- the output object path.
-- See Note [Phase H end-to-end backend compile].
data BackendCompileRequest = BackendCompileRequest
  { bcrBackend :: !String
  , bcrTriple :: !(Maybe String)
  , bcrSource :: !FilePath
  , bcrOutput :: !FilePath
  } deriving (Eq, Show)

-- | Scratch state while scanning backend-compile operands.
-- See Note [Phase H end-to-end backend compile].
data BackendTokens = BackendTokens
  { btBackend :: !(Maybe String)
  , btTriple :: !(Maybe String)
  , btCompile :: !Bool
  , btSources :: ![FilePath]
  , btOutput :: !(Maybe FilePath)
  }

-- | True for a token carrying a backend selection (@--backend@ or
-- @--backend=\<leg\>@). Only such argv is claimed by Phase H; every
-- other argv keeps its earlier classification.
-- See Note [Phase H end-to-end backend compile].
hasBackendToken :: [String] -> Bool
hasBackendToken tokens = any isBackendToken tokens

-- | True for one backend-selection token.
-- See Note [Phase H end-to-end backend compile].
isBackendToken :: String -> Bool
isBackendToken token =
  token == "--backend" || "--backend=" `isPrefixOf` token

-- | True for a flag-shaped operand (starts with @-@): such a token
-- is never a leg, triple, source, or output value.
-- See Note [Phase H end-to-end backend compile].
isFlagToken :: String -> Bool
isFlagToken token = "-" `isPrefixOf` token

-- | Parse backend-compile operands in any order:
-- @--backend=[=]LEG [--target[=]TRIPLE] -c FILE.hs -o OUT@ (with
-- @-oOUT@ attached accepted). Anything else fails closed with the
-- stderr diagnostic to print.
-- See Note [Phase H end-to-end backend compile].
parseBackendCompileArgs :: [String] -> Either String BackendCompileRequest
parseBackendCompileArgs tokens =
  case scanBackendTokens emptyBackendTokens tokens of
    Left diagnostic -> Left diagnostic
    Right state -> finishBackendTokens state

-- | The empty operand scan.
-- See Note [Phase H end-to-end backend compile].
emptyBackendTokens :: BackendTokens
emptyBackendTokens = BackendTokens Nothing Nothing False [] Nothing

-- | Scan operands left to right, refusing duplicates, missing
-- values, surplus sources, and unknown flags as they are seen.
-- See Note [Phase H end-to-end backend compile].
scanBackendTokens :: BackendTokens -> [String] -> Either String BackendTokens
scanBackendTokens state [] = Right state
scanBackendTokens state (tok : rest)
  | "--backend=" `isPrefixOf` tok =
      setBackendValue state (drop (length "--backend=") tok) rest
  | tok == "--backend" =
      case rest of
        [] -> Left backendLegMissing
        (value : more)
          | isFlagToken value -> Left backendLegMissing
          | otherwise -> setBackendValue state value more
  | "--target=" `isPrefixOf` tok =
      setTargetValue state (drop (length "--target=") tok) rest
  | tok == "--target" =
      case rest of
        [] -> Left backendTripleMissing
        (value : more)
          | isFlagToken value -> Left backendTripleMissing
          | otherwise -> setTargetValue state value more
  | tok == "-c" =
      case btCompile state of
        True -> Left "unified-ghc: --backend compile takes at most one -c"
        False -> scanBackendTokens state { btCompile = True } rest
  | tok == "-o" =
      case rest of
        [] -> Left backendOutputMissing
        (value : more)
          | isFlagToken value || null value -> Left backendOutputMissing
          | otherwise -> setOutputValue state value more
  | "-outputdir" `isPrefixOf` tok =
      Left ("unified-ghc: --backend compile: unexpected flag " ++ show tok)
  | "-o" `isPrefixOf` tok && length tok > 2 =
      setOutputValue state (drop 2 tok) rest
  | isFlagToken tok =
      Left ("unified-ghc: --backend compile: unexpected flag " ++ show tok)
  | otherwise =
      case btSources state of
        [] -> scanBackendTokens state { btSources = [tok] } rest
        _already ->
          Left "unified-ghc: --backend compile takes at most one source file"

-- | Diagnostic for a @--backend@ with no leg value.
-- See Note [Phase H end-to-end backend compile].
backendLegMissing :: String
backendLegMissing =
  "unified-ghc: --backend compile wants --backend=<leg> (want ncg|llvm|jvm|clr|wasmgc)"

-- | Diagnostic for a @--target@ with no triple value.
-- See Note [Phase H end-to-end backend compile].
backendTripleMissing :: String
backendTripleMissing =
  "unified-ghc: --backend compile --target wants a target triple"

-- | Diagnostic for an @-o@ with no output value.
-- See Note [Phase H end-to-end backend compile].
backendOutputMissing :: String
backendOutputMissing =
  "unified-ghc: --backend compile wants -o OUT"

-- | Record one backend leg value; duplicates and empty values fail
-- closed.
-- See Note [Phase H end-to-end backend compile].
setBackendValue :: BackendTokens -> String -> [String] -> Either String BackendTokens
setBackendValue state value rest
  | null value = Left backendLegMissing
  | otherwise =
      case btBackend state of
        Just _seen ->
          Left "unified-ghc: --backend compile takes at most one --backend"
        Nothing -> scanBackendTokens state { btBackend = Just value } rest

-- | Record one explicit target triple value; duplicates and empty
-- values fail closed.
-- See Note [Phase H end-to-end backend compile].
setTargetValue :: BackendTokens -> String -> [String] -> Either String BackendTokens
setTargetValue state value rest
  | null value = Left backendTripleMissing
  | otherwise =
      case btTriple state of
        Just _seen ->
          Left "unified-ghc: --backend compile takes at most one --target"
        Nothing -> scanBackendTokens state { btTriple = Just value } rest

-- | Record the output path; duplicates fail closed.
-- See Note [Phase H end-to-end backend compile].
setOutputValue :: BackendTokens -> FilePath -> [String] -> Either String BackendTokens
setOutputValue state value rest =
  case btOutput state of
    Just _seen ->
      Left "unified-ghc: --backend compile takes at most one -o"
    Nothing -> scanBackendTokens state { btOutput = Just value } rest

-- | Close a completed operand scan into a request: a backend, one
-- @.hs@ source, @-c@, and @-o@ are all required.
-- See Note [Phase H end-to-end backend compile].
finishBackendTokens :: BackendTokens -> Either String BackendCompileRequest
finishBackendTokens state =
  case btBackend state of
    Nothing -> Left backendLegMissing
    Just leg ->
      case btSources state of
        [] ->
          Left "unified-ghc: --backend compile wants a source file (-c FILE.hs -o OUT)"
        (source : [])
          | null source || not (".hs" `isSuffixOf` source) ->
              Left
                ("unified-ghc: --backend compile wants a .hs source file, got "
                  ++ show source)
          | not (btCompile state) ->
              Left
                "unified-ghc: --backend compile wants -c (compile-only mode)"
          | otherwise ->
              case btOutput state of
                Nothing -> Left backendOutputMissing
                Just out
                  | null out -> Left backendOutputMissing
                  | otherwise ->
                      Right
                        (BackendCompileRequest leg (btTriple state) source out)
        (_first : _second : _more) ->
          Left "unified-ghc: --backend compile takes at most one source file"

-- | Serve one end-to-end backend compile: parse the operands, agree
-- the routing, read the one source, lower it in-process, store the
-- object bytes in the CAS under a leg-and-triple epoch (verified by
-- read-back and closed-world link check), and write the @-o@ file.
-- Every failure prints a diagnostic on stderr with zero stdout
-- bytes, writes no output file, and exits 1; success is silent.
-- See Note [Phase H end-to-end backend compile].
serveBackendCompile :: [String] -> IO ExitCode
serveBackendCompile backendArgs =
  case parseBackendCompileArgs backendArgs of
    Left diagnostic -> refuseBackend diagnostic
    Right request ->
      case routeBackendCompile (bcrBackend request) (bcrTriple request) of
        Left err -> refuseBackend ("unified-ghc: " ++ err)
        Right routed -> do
          contentOutcome <- try (readFile (bcrSource request)) :: IO (Either IOException String)
          case contentOutcome of
            Left _err -> refuseBackend ("unified-ghc: cannot read source file " ++ show (bcrSource request))
            Right sourceText -> do
              forced <- try (evaluate (length sourceText)) :: IO (Either IOException Int)
              case forced of
                Left _err -> refuseBackend ("unified-ghc: cannot read source file " ++ show (bcrSource request))
                Right _length -> serveBackendPayload request routed sourceText
  where
    refuseBackend :: String -> IO ExitCode
    refuseBackend diagnostic = do
      hPutStrLn stderr diagnostic
      return (ExitFailure 1)

-- | Lower one source under an agreed routing, store the object
-- bytes in the CAS, verify the store read-back and the closed-world
-- link order, then write the output file.
-- See Note [Phase H end-to-end backend compile].
serveBackendPayload :: BackendCompileRequest -> RoutedLowering -> String -> IO ExitCode
serveBackendPayload request routed sourceText =
  case compileBackendPayload routed sourceText of
    Left diagnostic -> refusePayload diagnostic
    Right (uid, content) ->
      let legName = backendLegName (routedLeg routed)
          tripleText = renderBackendTriple (routedTriple routed)
      in case mkCasEpoch
              (sha256Hex ("unified-ghc-compile compiler " ++ legName))
              (sha256Hex ("unified-ghc-compile rts " ++ legName ++ " " ++ tripleText))
              (sha256Hex ("unified-ghc-compile codegen " ++ legName))
              "cas-schema-1" of
          Left epochErr ->
            refusePayload ("unified-ghc: " ++ CasLinker.renderEpochError epochErr)
          Right epoch ->
            case casPut emptyCasStore epoch (CasObject uid content) of
              Left casErr -> refusePayloadCas casErr
              Right (store, key) ->
                case casGet store key of
                  Left casErr -> refusePayloadCas casErr
                  Right stored
                    | stored /= content ->
                        refusePayload "unified-ghc: cas round-trip mismatch; refusing"
                    | otherwise ->
                        case linkAndVerify epoch (epochFingerprint epoch) store [HomeUnit uid [] (renderCasKey key)] of
                          Left casErr -> refusePayloadCas casErr
                          Right _ordered ->
                            let finalBytes = content ++ "cas-key: " ++ renderCasKey key ++ "\ncas-epoch: " ++ epochFingerprint epoch ++ "\n"
                            in writeBackendObject (bcrOutput request) finalBytes
  where
    refusePayload :: String -> IO ExitCode
    refusePayload diagnostic = do
      hPutStrLn stderr diagnostic
      return (ExitFailure 1)
    refusePayloadCas :: CasError -> IO ExitCode
    refusePayloadCas casErr =
      refusePayload ("unified-ghc: " ++ renderCasError casErr)

-- | Lower one source text under an agreed routing to its CAS unit
-- identity (the module name) and exact object bytes: the
-- routed-lowering render followed by the managed MSTG 3.0 render
-- or, for the native leg, the routed assembly flavor line followed
-- by the STG render.
-- See Note [Phase H end-to-end backend compile].
compileBackendPayload :: RoutedLowering -> String -> Either String (String, String)
compileBackendPayload routed sourceText
  | routedLeg routed == NcgLeg =
      case routeNcgAsmTarget (routedLeg routed) (renderBackendTriple (routedTriple routed)) of
        Left err -> Left err
        Right flavor ->
          case runNcgFrontend sourceText of
            Left ferr -> Left (renderFrontendError ferr)
            Right stg ->
              Right
                ( smModuleName stg
                , renderRoutedLowering routed
                    ++ "ncg-flavor: " ++ flavor ++ "\n"
                    ++ renderStgModuleText stg
                )
  | otherwise =
      case routingFrontendTarget (routedLeg routed) of
        Left err -> Left err
        Right target ->
          case runInProcFrontend (defaultFrontendConfig { fcTarget = target }) (FrontendSource sourceText) of
            Left ferr -> Left (renderFrontendError ferr)
            Right mstg ->
              Right
                ( mmModuleName mstg
                , renderRoutedLowering routed ++ renderMstgModule mstg
                )

-- | Run the native-leg frontend stages: parse, desugar, both lint
-- hooks, and STG lowering, exactly the pipeline
-- 'runInProcFrontend' runs before its MSTG step.
-- See Note [Phase H end-to-end backend compile].
runNcgFrontend :: String -> Either FrontendError StgModule
runNcgFrontend sourceText =
  case parseFrontend (FrontendSource sourceText) of
    Left err -> Left err
    Right hs ->
      case typecheckDesugar defaultTcConfig hs of
        Left err -> Left err
        Right core ->
          case lintCoreModule core of
            Left err -> Left err
            Right () ->
              case coreToStg core of
                Left err -> Left err
                Right stg ->
                  case lintStgModule stg of
                    Left err -> Left err
                    Right () -> Right stg

-- | Render one STG module as deterministic compile-object bytes:
-- header lines then bindings in source order, one per line.
-- See Note [Phase H end-to-end backend compile].
renderStgModuleText :: StgModule -> String
renderStgModuleText stg =
  unlines
    ( [ "stg-module: " ++ smModuleName stg
      , "stg-binds: " ++ show (length (smBinds stg))
      ]
        ++ map renderStgBindText (smBinds stg)
    )

-- | Render one STG binding with its arity stamp.
-- See Note [Phase H end-to-end backend compile].
renderStgBindText :: StgBind -> String
renderStgBindText bind =
  "bind " ++ sbName bind ++ "/" ++ show (length (sbArgs bind))
    ++ " = " ++ renderStgRhsText (sbRhs bind)

-- | Render one STG right-hand side.
-- See Note [Phase H end-to-end backend compile].
renderStgRhsText :: StgRhs -> String
renderStgRhsText rhs =
  case rhs of
    StgRhsCon name args -> name ++ "(" ++ renderStgArgsText args ++ ")"
    StgRhsThunk body -> renderStgExprText body

-- | Render one STG expression in canonical prefix form.
-- See Note [Phase H end-to-end backend compile].
renderStgExprText :: StgExpr -> String
renderStgExprText expr =
  case expr of
    StgVar name -> name
    StgLit n -> show n
    StgApp headName args -> headName ++ "(" ++ renderStgArgsText args ++ ")"
    StgLam params body -> "\\" ++ unwords params ++ " -> " ++ renderStgExprText body
    StgLet name rhs inner ->
      "let " ++ name ++ " = " ++ renderStgRhsText rhs ++ " in " ++ renderStgExprText inner

-- | Render STG arguments as a comma-separated list.
-- See Note [Phase H end-to-end backend compile].
renderStgArgsText :: [StgArg] -> String
renderStgArgsText args = intercalate ", " (map renderStgArgText args)

-- | Render one STG argument.
-- See Note [Phase H end-to-end backend compile].
renderStgArgText :: StgArg -> String
renderStgArgText arg =
  case arg of
    StgArgVar name -> name
    StgArgLit n -> show n

-- | Write the verified object bytes to the @-o@ path (the handle is
-- flushed inside the guarded action, so a short write fails closed
-- instead of leaving a silent truncation).
-- See Note [Phase H end-to-end backend compile].
writeBackendObject :: FilePath -> String -> IO ExitCode
writeBackendObject out bytes = do
  outcome <- try (withFile out WriteMode (\handle -> hPutStr handle bytes >> hFlush handle)) :: IO (Either IOException ())
  case outcome of
    Left _err -> do
      hPutStrLn stderr ("unified-ghc: cannot write output file " ++ show out)
      return (ExitFailure 1)
    Right () -> return ExitSuccess

-- Resident supervisor: `--daemon` / `serve`.
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A newline-delimited text loop on stdio (binary mode, so framing is
-- byte-exact): @version@ and @health@ print the shared identity
-- strings, @ping@ answers @pong@, @quit@ and EOF exit 0. Unknown
-- commands answer a fixed @error: unknown command@ line (the command
-- itself is never echoed: argv-adjacent bytes may carry control
-- characters) and the loop continues. An over-long command line fails
-- closed before anything is served.

-- | Longest accepted supervisor command line, in bytes.
maxSupervisorLine :: Int
maxSupervisorLine = 65536

-- | Start the resident supervisor loop.
serveSupervisor :: IO ExitCode
serveSupervisor = do
  hSetBinaryMode stdin True
  hSetBinaryMode stdout True
  hPutStrLn stderr unifiedServeBanner
  supervisorLoop

-- | One supervisor iteration: EOF (or a closed stdin) is a clean
-- shutdown; anything else dispatches exactly one command line.
supervisorLoop :: IO ExitCode
supervisorLoop = do
  outcome <- try (readBoundedLine stdin maxSupervisorLine) :: IO (Either IOException (Maybe String))
  case outcome of
    Left err
      | isEOFError err -> return ExitSuccess
      | otherwise -> do
          hPutStrLn stderr "unified-ghc serve: stdio error; refusing"
          return (ExitFailure 1)
    Right Nothing -> do
      hPutStrLn stderr "unified-ghc serve: over-long command line; refusing"
      return (ExitFailure 1)
    Right (Just line) ->
      case handleSupervisorEpoch (words line) of
        Just reply -> do
          putStrLn reply
          supervisorLoop
        Nothing ->
          case words line of
            ["version"] -> do
              putStrLn ghcdVersion
              supervisorLoop
            ["health"] -> do
              putStrLn ghcdHealth
              supervisorLoop
            ["ping"] -> do
              putStrLn "pong"
              supervisorLoop
            ["quit"] -> return ExitSuccess
            _other -> do
              putStrLn "error: unknown command"
              supervisorLoop

-- Bounded line reader.
-- ~~~~~~~~~~~~~~~~~~~~
-- 'readBoundedLine' reads one @\\n@-terminated line of at most @limit@
-- bytes ('Nothing' past the bound, before any surface reacts). A
-- trailing @\\r@ is kept for the caller to strip: header parsing needs
-- it, the line protocols ignore it via 'words'. EOF with a partial
-- line in hand answers that line (so @printf version@ still serves);
-- EOF with nothing buffered rethrows for the caller to treat as a
-- clean shutdown.

-- | Read one bounded line; see the note above.
readBoundedLine :: Handle -> Int -> IO (Maybe String)
readBoundedLine handle limit = go limit []
  where
    go remaining acc = do
      charOutcome <- try (hGetChar handle) :: IO (Either IOException Char)
      case charOutcome of
        Left err
          | isEOFError err ->
              if null acc
                then ioError err
                else return (Just (reverse acc))
          | otherwise -> ioError err
        Right char
          | char == '\n' -> return (Just (reverse acc))
          | remaining <= 0 -> return Nothing
          | otherwise -> go (remaining - 1) (char : acc)

-- Content-Length-framed surfaces: `--lsp` / `--dap`.
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Both resident language surfaces speak @Content-Length@ framing over
-- stdio in binary mode (byte-exact: every handle is a byte, so header
-- and body counts agree even for non-ASCII payloads). Phase A answers
-- a minimal envelope: @initialize@ yields capabilities, @shutdown@
-- arms the @exit@ token (@exit@ before @shutdown@ exits 1), and any
-- other request with an id gets a JSON-RPC @Method not found@ error.
-- Notifications (no id) are absorbed silently. Truncated bodies,
-- missing or duplicate @Content-Length@ headers, over-long header
-- lines, and header-count floods fail closed before any reply.

-- | Which framed surface is being served.
data FramedSurface
  = LspSurface
  | DapSurface

-- | Most accepted frame headers per message.
maxFrameHeaders :: Int
maxFrameHeaders = 64

-- | Longest accepted frame header line, in bytes.
maxHeaderLine :: Int
maxHeaderLine = 8192

-- | Largest accepted frame body, in bytes.
maxFrameBytes :: Int
maxFrameBytes = 67108864

-- | What serving one framed message decides: an optional reply plus
-- either loop state (whether @shutdown@ was seen) or a stop code.
data FramedNext
  = FramedContinue Bool
  | FramedStop ExitCode

-- | Serve the framed loop until EOF, a quit token, or a malformed
-- frame. Clean EOF exits 0; transport errors and malformed frames
-- exit nonzero with a stderr diagnostic.
serveFramed :: FramedSurface -> IO ExitCode
serveFramed surface = do
  hSetBinaryMode stdin True
  hSetBinaryMode stdout True
  framedLoop surface False

-- | One framed iteration.
framedLoop :: FramedSurface -> Bool -> IO ExitCode
framedLoop surface seenShutdown = do
  got <- try readFramedMessage :: IO (Either IOException (Maybe String))
  case got of
    Left err
      | isEOFError err -> return ExitSuccess
      | otherwise -> do
          hPutStrLn stderr "unified-ghc: stdio error on resident surface; refusing"
          return (ExitFailure 1)
    Right Nothing -> do
      hPutStrLn stderr "unified-ghc: malformed frame on resident surface; refusing"
      return (ExitFailure 1)
    Right (Just body) -> do
      let (reply, next) = handleFramed surface seenShutdown body
      case reply of
        Just text -> do
          hPutStr stdout (renderFrame text)
          hFlush stdout
        Nothing -> return ()
      case next of
        FramedContinue seenNext -> framedLoop surface seenNext
        FramedStop code -> return code

-- | Read one framed message. 'Nothing' is malformed framing;
-- immediate EOF rethrows for a clean shutdown.
readFramedMessage :: IO (Maybe String)
readFramedMessage = do
  headers <- readHeaders maxFrameHeaders
  case headers of
    Nothing -> return Nothing
    Just fields ->
      case lookupContentLength fields of
        Nothing -> return Nothing
        Just count -> do
          bodyOutcome <- try (replicateM count (hGetChar stdin)) :: IO (Either IOException String)
          case bodyOutcome of
            Left _err -> return Nothing
            Right body -> return (Just body)

-- | Read frame headers up to the blank terminator. Immediate EOF
-- rethrows (clean shutdown); EOF mid-headers, over-long lines, and
-- header-count floods answer 'Nothing'.
readHeaders :: Int -> IO (Maybe [String])
readHeaders budget = go budget []
  where
    go remaining acc = do
      outcome <- try (readBoundedLine stdin maxHeaderLine) :: IO (Either IOException (Maybe String))
      case outcome of
        Left err
          | isEOFError err ->
              if null acc
                then ioError err
                else return Nothing
          | otherwise -> ioError err
        Right Nothing -> return Nothing
        Right (Just raw) ->
          let line = stripTrailingCR raw
          in if null line
               then return (Just (reverse acc))
               else if remaining <= 0
                 then return Nothing
                 else go (remaining - 1) (line : acc)

-- | Drop one trailing carriage return (for @\\r\\n@ headers).
stripTrailingCR :: String -> String
stripTrailingCR text =
  case reverse text of
    '\r' : cs -> reverse cs
    _other -> text

-- | Exactly one @Content-Length@ header with a well-formed byte count.
lookupContentLength :: [String] -> Maybe Int
lookupContentLength fields =
  case [value | field <- fields, Just value <- [stripPrefixCI "content-length:" field]] of
    [raw] -> parseContentLength raw
    _other -> Nothing

-- | ASCII case-insensitive prefix strip.
stripPrefixCI :: String -> String -> Maybe String
stripPrefixCI prefix text = go prefix text
  where
    go [] rest = Just rest
    go (wanted : wanteds) (got : gots)
      | toLower wanted == toLower got = go wanteds gots
      | otherwise = Nothing
    go _wanted [] = Nothing

-- | Strict decimal byte count: all digits, at most 9 of them, and
-- within @1..maxFrameBytes@. Anything else is 'Nothing'.
parseContentLength :: String -> Maybe Int
parseContentLength raw =
  let token = trimSpaces raw
  in if null token || length token > 9 || any (not . isDigit) token
       then Nothing
       else
         let value = List.foldl' accumulate 0 token
         in if value < 1 || value > maxFrameBytes
              then Nothing
              else Just value
  where
    accumulate count char = count * 10 + digitToInt char

-- | Strip ASCII whitespace on both ends.
trimSpaces :: String -> String
trimSpaces text = dropWhile isSpace (reverse (dropWhile isSpace (reverse text)))

-- | Wrap a reply body in its @Content-Length@ frame.
renderFrame :: String -> String
renderFrame body = "Content-Length: " ++ show (length body) ++ "\r\n\r\n" ++ body

-- | Dispatch one framed body on either surface. A body carrying a
-- malformed or stale @epoch@ field is rejected with a JSON-RPC
-- 'epochErrorCode' error (or absorbed silently when it carries no
-- id); bodies without an @epoch@ field dispatch exactly as before.
-- See Note [F daemon epoch and GHC compatibility wiring].
handleFramed :: FramedSurface -> Bool -> String -> (Maybe String, FramedNext)
handleFramed surface seenShutdown body =
  case checkRequestEpoch activeDaemonEpoch body of
    Left msg -> rejectStaleEpoch surface seenShutdown body msg
    Right () -> dispatchFramed surface seenShutdown body

-- | Reject a framed body whose @epoch@ field failed: an id-carrying
-- request gets the fixed error envelope, a notification stays
-- silent. Either way the loop continues on the same state.
-- See Note [F daemon epoch and GHC compatibility wiring].
rejectStaleEpoch :: FramedSurface -> Bool -> String -> String -> (Maybe String, FramedNext)
rejectStaleEpoch surface seenShutdown body msg =
  case extractId body of
    Just raw -> (Just (reject raw), FramedContinue seenShutdown)
    Nothing -> (Nothing, FramedContinue seenShutdown)
  where
    reject raw =
      case surface of
        LspSurface -> lspError raw epochErrorCode msg
        DapSurface -> dapError raw epochErrorCode msg

-- | Dispatch one epoch-clean framed body on either surface.
-- See Note [F daemon epoch and GHC compatibility wiring].
dispatchFramed :: FramedSurface -> Bool -> String -> (Maybe String, FramedNext)
dispatchFramed surface seenShutdown body =
  case extractMethod body of
    Nothing -> (Nothing, FramedContinue seenShutdown)
    Just method ->
      case surface of
        LspSurface -> handleLsp seenShutdown method body
        DapSurface -> handleDap seenShutdown method body

-- | Minimal LSP dispatch: @initialize@, @initialized@,
-- @shutdown@\/@exit@, else JSON-RPC @Method not found@.
handleLsp :: Bool -> String -> String -> (Maybe String, FramedNext)
handleLsp seenShutdown method body =
  case method of
    "initialize" ->
      case extractId body of
        Just raw -> (Just (lspResult raw "{\"capabilities\":{}}"), FramedContinue seenShutdown)
        Nothing -> (Nothing, FramedContinue seenShutdown)
    "initialized" -> (Nothing, FramedContinue seenShutdown)
    "shutdown" ->
      case extractId body of
        Just raw -> (Just (lspResult raw "null"), FramedContinue True)
        Nothing -> (Nothing, FramedContinue True)
    "exit" ->
      if seenShutdown
        then (Nothing, FramedStop ExitSuccess)
        else (Nothing, FramedStop (ExitFailure 1))
    _other ->
      case extractId body of
        Just raw -> (Just (lspError raw (-32601) "Method not found"), FramedContinue seenShutdown)
        Nothing -> (Nothing, FramedContinue seenShutdown)

-- | Minimal DAP dispatch: @initialize@, @disconnect@, else JSON-RPC
-- @Method not found@. (Phase-A minimal envelope: Content-Length
-- framing with JSON-RPC bodies; the full DAP @seq@\/@type@ envelope
-- is deferred to Phase B.)
handleDap :: Bool -> String -> String -> (Maybe String, FramedNext)
handleDap seenShutdown method body =
  case method of
    "initialize" ->
      case extractId body of
        Just raw -> (Just (dapResult raw "{\"supportsConfigurationDoneRequest\":true}"), FramedContinue seenShutdown)
        Nothing -> (Nothing, FramedContinue seenShutdown)
    "disconnect" ->
      case extractId body of
        Just raw -> (Just (dapResult raw "null"), FramedStop ExitSuccess)
        Nothing -> (Nothing, FramedStop ExitSuccess)
    _other ->
      case extractId body of
        Just raw -> (Just (dapError raw (-32601) "Method not found"), FramedContinue seenShutdown)
        Nothing -> (Nothing, FramedContinue seenShutdown)

-- | One JSON-RPC result envelope.
lspResult :: String -> String -> String
lspResult rawId payload = "{\"jsonrpc\":\"2.0\",\"id\":" ++ rawId ++ ",\"result\":" ++ payload ++ "}"

-- | One JSON-RPC error envelope.
lspError :: String -> Int -> String -> String
lspError rawId code message = "{\"jsonrpc\":\"2.0\",\"id\":" ++ rawId ++ ",\"error\":{\"code\":" ++ show code ++ ",\"message\":\"" ++ message ++ "\"}}"

-- | DAP shares the Phase-A JSON-RPC envelope; see 'handleDap'.
dapResult :: String -> String -> String
dapResult = lspResult

-- | DAP shares the Phase-A JSON-RPC envelope; see 'handleDap'.
dapError :: String -> Int -> String -> String
dapError = lspError

-- Minimal JSON field readers.
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The resident loops need two fields out of request envelopes: the
-- @method@ string and the raw @id@ (a number, a quoted string, or a
-- literal, re-emitted byte-exact so quoting and escaping survive the
-- round trip). These readers scan bytes-as-chars, so multi-byte
-- payloads pass through opaquely: no @\"@ or @\\@ byte ever appears
-- inside a UTF-8 continuation sequence, and binary-mode handles keep
-- every byte intact end to end.

-- | The @method@ string value of an envelope, if present.
extractMethod :: String -> Maybe String
extractMethod body = findStringField body "method"

-- | The raw @id@ token of an envelope (quotes included for string
-- ids), if present.
extractId :: String -> Maybe String
extractId body = findRawField body "id"

-- | The string value of a named field.
findStringField :: String -> String -> Maybe String
findStringField body key = do
  after <- findKey body ("\"" ++ key ++ "\"")
  value <- skipColon after
  readQuotedValue value

-- | The raw token of a named field: a quoted slice verbatim, a
-- decimal run, or a @null@\/@true@\/@false@ literal.
findRawField :: String -> String -> Maybe String
findRawField body key = do
  after <- findKey body ("\"" ++ key ++ "\"")
  value <- skipColon after
  takeRawValue value

-- | The text just past the first quoted occurrence of a key.
findKey :: String -> String -> Maybe String
findKey hay needle = go hay
  where
    go [] = Nothing
    go rest@(_ : cs)
      | needle `isPrefixOf` rest = Just (drop (length needle) rest)
      | otherwise = go cs

-- | Skip whitespace, one colon, and whitespace.
skipColon :: String -> Maybe String
skipColon text =
  case dropWhile isSpace text of
    ':' : rest -> Just (dropWhile isSpace rest)
    _other -> Nothing

-- | Read one quoted string value, honouring backslash escapes.
readQuotedValue :: String -> Maybe String
readQuotedValue text =
  case text of
    '"' : cs -> scan cs []
    _other -> Nothing
  where
    scan [] _acc = Nothing
    scan ('\\' : c : cs) acc = scan cs (c : acc)
    scan ('\\' : []) _acc = Nothing
    scan ('"' : _cs) acc = Just (reverse acc)
    scan (c : cs) acc = scan cs (c : acc)

-- | Read one raw value token; see 'findRawField'.
takeRawValue :: String -> Maybe String
takeRawValue text =
  case text of
    '"' : _cs -> takeQuotedRaw text
    c : _cs
      | isDigit c -> Just (takeWhile isDigit text)
      | c == '-' ->
          case _cs of
            d : _ds
              | isDigit d -> Just ('-' : takeWhile isDigit _cs)
            _other -> Nothing
      | otherwise -> matchLiteral text
    [] -> Nothing

-- | Read one quoted slice verbatim, quotes included.
takeQuotedRaw :: String -> Maybe String
takeQuotedRaw text =
  case text of
    '"' : cs -> scan cs ['"']
    _other -> Nothing
  where
    scan [] _acc = Nothing
    scan ('\\' : c : cs) acc = scan cs (c : '\\' : acc)
    scan ('\\' : []) _acc = Nothing
    scan ('"' : _cs) acc = Just (reverse ('"' : acc))
    scan (c : cs) acc = scan cs (c : acc)

-- | Match one JSON literal with a clean boundary.
matchLiteral :: String -> Maybe String
matchLiteral text = go ["null", "true", "false"]
  where
    go [] = Nothing
    go (lit : rest)
      | lit `isPrefixOf` text && boundary (drop (length lit) text) = Just lit
      | otherwise = go rest
    boundary [] = True
    boundary (c : _cs) = c == ',' || c == '}' || c == ']' || isSpace c

-- Newline-delimited surface: `--mcp`.
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- One JSON-RPC envelope per line, one reply line per request:
-- @initialize@ answers the protocol version shared with @ghcd@,
-- @tools\/list@ answers the Phase-A tool set, @ping@ answers @{}@,
-- and unknown methods answer @Method not found@. Notifications (no
-- id) are absorbed; unparseable lines answer @Parse error@ without
-- dropping the loop. @--seed@ files must all be readable before
-- anything is served (their indexing is deferred to Phase B); a
-- missing seed fails closed with a quoted diagnostic.

-- | Longest accepted MCP line, in bytes.
maxMcpLine :: Int
maxMcpLine = 1048576

-- | Serve @--mcp@: check seeds, then loop on lines until EOF.
serveMcp :: [FilePath] -> IO ExitCode
serveMcp seeds = do
  hSetBinaryMode stdin True
  hSetBinaryMode stdout True
  missing <- firstUnreadableSeed seeds
  case missing of
    Just bad -> do
      hPutStrLn stderr ("unified-ghc: cannot read --seed file " ++ show bad)
      return (ExitFailure 1)
    Nothing -> mcpLoop

-- | The first unreadable seed file, if any.
firstUnreadableSeed :: [FilePath] -> IO (Maybe FilePath)
firstUnreadableSeed seeds =
  case seeds of
    [] -> return Nothing
    seed : rest -> do
      outcome <- try (withFile seed ReadMode hFileSize) :: IO (Either IOException Integer)
      case outcome of
        Left _err -> return (Just seed)
        Right _size -> firstUnreadableSeed rest

-- | One MCP iteration: EOF is a clean shutdown; over-long lines fail
-- closed; every other line gets at most one reply line.
mcpLoop :: IO ExitCode
mcpLoop = do
  outcome <- try (readBoundedLine stdin maxMcpLine) :: IO (Either IOException (Maybe String))
  case outcome of
    Left err
      | isEOFError err -> return ExitSuccess
      | otherwise -> do
          hPutStrLn stderr "unified-ghc: stdio error on --mcp surface; refusing"
          return (ExitFailure 1)
    Right Nothing -> do
      hPutStrLn stderr "unified-ghc: over-long line on --mcp surface; refusing"
      return (ExitFailure 1)
    Right (Just line) -> do
      case handleMcpLine line of
        Just reply -> do
          hPutStrLn stdout reply
          hFlush stdout
        Nothing -> return ()
      mcpLoop

-- | Dispatch one MCP line to at most one reply line. A line
-- carrying a malformed or stale @epoch@ field is rejected with a
-- JSON-RPC 'epochErrorCode' error (or absorbed silently when it
-- carries no id); lines without an @epoch@ field dispatch exactly
-- as before.
-- See Note [F daemon epoch and GHC compatibility wiring].
handleMcpLine :: String -> Maybe String
handleMcpLine line =
  case checkRequestEpoch activeDaemonEpoch line of
    Left msg ->
      case extractId line of
        Just raw -> Just (mcpError raw epochErrorCode msg)
        Nothing -> Nothing
    Right () ->
      case (extractMethod line, extractId line) of
        (Just method, Just raw) -> Just (dispatchMcp method raw)
        (Just _method, Nothing) -> Nothing
        (Nothing, Just raw) -> Just (mcpError raw (-32700) "Parse error")
        (Nothing, Nothing) -> Just (mcpError "null" (-32700) "Parse error")

-- | Dispatch one MCP request with an id to its reply.
dispatchMcp :: String -> String -> String
dispatchMcp method raw =
  case method of
    "initialize" -> mcpResult raw ("{\"protocolVersion\":\"" ++ mcpProtocolVersion ++ "\",\"capabilities\":{},\"serverInfo\":{\"name\":\"unified-ghc\",\"version\":\"0.1.0.0\"}}")
    "tools/list" -> mcpResult raw "{\"tools\":[]}"
    "ping" -> mcpResult raw "{}"
    _other -> mcpError raw (-32601) "Method not found"

-- | One MCP result envelope.
mcpResult :: String -> String -> String
mcpResult rawId payload = "{\"jsonrpc\":\"2.0\",\"id\":" ++ rawId ++ ",\"result\":" ++ payload ++ "}"

-- | One MCP error envelope.
mcpError :: String -> Int -> String -> String
mcpError rawId code message = "{\"jsonrpc\":\"2.0\",\"id\":" ++ rawId ++ ",\"error\":{\"code\":" ++ show code ++ ",\"message\":\"" ++ message ++ "\"}}"

-- Deterministic offline self-check: `--self-check`.
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every leg below is a pure equality over the dispatch tables above:
-- argv classification, frame bounds, field readers, envelope
-- rendering, and the shared identity strings. Any failure names
-- itself on stderr and exits nonzero.

-- | Run the offline self-check corpus.
runSelfCheck :: IO ExitCode
runSelfCheck = do
  let failures = [name | (name, ok) <- selfChecks, not ok]
  if null failures
    then do
      putStrLn ("unified-ghc self-check: ok (" ++ show (length selfChecks) ++ " checks)")
      return ExitSuccess
    else do
      mapM_ (hPutStrLn stderr . ("unified-ghc self-check FAILED: " ++)) failures
      return (ExitFailure 1)

-- | One deterministic mismatched peer for a fingerprint: flip the
-- first hex digit (so a 64-hex input stays 64-hex and mismatches).
-- The empty case answers a fixed short peer (still rejected, as
-- malformed), keeping the helper total.
-- See Note [F daemon epoch and GHC compatibility wiring].
stalePeer :: String -> String
stalePeer fp =
  case fp of
    [] -> replicate 63 '0'
    c : cs -> (if c == '0' then '1' else '0') : cs

-- | The self-check corpus: name each invariant once.
selfChecks :: [(String, Bool)]
selfChecks =
  [ check "classify --version" (classifyUnifiedArgs ["--version"] == Right (UnifiedDaemon DaemonVersion))
  , check "classify --health" (classifyUnifiedArgs ["--health"] == Right (UnifiedDaemon DaemonHealth))
  , check "classify --self-check" (classifyUnifiedArgs ["--self-check"] == Right (UnifiedDaemon DaemonSelfCheck))
  , check "classify --lsp" (classifyUnifiedArgs ["--lsp"] == Right (UnifiedDaemon DaemonLsp))
  , check "classify --dap" (classifyUnifiedArgs ["--dap"] == Right (UnifiedDaemon DaemonDap))
  , check "classify --mcp" (classifyUnifiedArgs ["--mcp"] == Right (UnifiedDaemon (DaemonMcp [])))
  , check "classify --mcp --seed" (classifyUnifiedArgs ["--mcp", "--seed", "a.ws"] == Right (UnifiedDaemon (DaemonMcp ["a.ws"])))
  , check "classify --daemon" (classifyUnifiedArgs ["--daemon"] == Right UnifiedServe)
  , check "classify serve" (classifyUnifiedArgs ["serve"] == Right UnifiedServe)
  , check "refuse empty argv" (isLeft (classifyUnifiedArgs []))
  , check "refuse --lsp --dap" (isLeft (classifyUnifiedArgs ["--lsp", "--dap"]))
  , check "refuse dangling --seed" (isLeft (classifyUnifiedArgs ["--mcp", "--seed"]))
  , check "refuse flag in seed position" (isLeft (classifyUnifiedArgs ["--mcp", "--seed", "--dap"]))
  , check "refuse serve with operands" (isLeft (classifyUnifiedArgs ["serve", "extra"]))
  , check "passthrough --make" (classifyUnifiedArgs ["--make", "Foo.hs"] == Right (UnifiedCompile ["--make", "Foo.hs"]))
  , check "passthrough --numeric-version" (classifyUnifiedArgs ["--numeric-version"] == Right (UnifiedCompile ["--numeric-version"]))
  , check "content-length 42" (parseContentLength "42" == Just 42)
  , check "content-length bounds" (parseContentLength "" == Nothing && parseContentLength "4x" == Nothing && parseContentLength "0" == Nothing && parseContentLength "99999999999" == Nothing && parseContentLength " 17 " == Just 17)
  , check "extract method" (extractMethod "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\"}" == Just "initialize")
  , check "extract numeric id" (extractId "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"ping\"}" == Just "7")
  , check "extract string id" (extractId "{\"id\":\"a-1\",\"method\":\"ping\"}" == Just "\"a-1\"")
  , check "render frame" (renderFrame "hi" == "Content-Length: 2\r\n\r\nhi")
  , check "mcp ping" (handleMcpLine "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"ping\"}" == Just "{\"jsonrpc\":\"2.0\",\"id\":3,\"result\":{}}")
  , check "mcp unknown method" (handleMcpLine "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"nope\"}" == Just "{\"jsonrpc\":\"2.0\",\"id\":4,\"error\":{\"code\":-32601,\"message\":\"Method not found\"}}")
  , check "mcp parse error" (handleMcpLine "{{{" == Just "{\"jsonrpc\":\"2.0\",\"id\":null,\"error\":{\"code\":-32700,\"message\":\"Parse error\"}}")
  , check "mcp notification silent" (handleMcpLine "{\"jsonrpc\":\"2.0\",\"method\":\"ping\"}" == Nothing)
  , check "identity strings" (not (null ghcdVersion) && not (null ghcdHealth) && mcpProtocolVersion == "2025-06-18")
  , check "show-flags empty summary" (renderUnifiedSummary emptyUnifiedFlags == "make=no\nshow-iface=-\ninfo=no\nprint-libdir=no\nsupported-extensions=no\nnumeric-version=no\nbasedir=-\noutput=-\noutputdir=-\nodir=-\nhidir=-\nopt=none\n")
  , check "resolve-pkgs refuses empty argv" (parseResolveArgs [] == Left "unified-ghc: --resolve-pkgs wants a presenting epoch fingerprint (64 hex characters)")
  , check "resolve-pkgs parses db and flags" (parseResolveArgs ["fp", "--db", "d", "--", "-package", "base"] == Right (PkgResolveRequest "fp" ["d"] ["-package", "base"]))
  , check "resolve-pkgs refuses stray flag" (parseResolveArgs ["fp", "-package"] /= Right (PkgResolveRequest "fp" [] ["-package"]))
  , check "epoch triple splits" (splitEpochTriple "a:b:c" == Just ("a", "b", "c"))
  , check "epoch triple rejects" (splitEpochTriple "a:b" == Nothing && splitEpochTriple "a:b:c:d" == Nothing && splitEpochTriple "a::" == Nothing)
  , check "classify --compile-inproc" (classifyUnifiedArgs ["--compile-inproc", "M.hs"] == Right (UnifiedCompileInproc ["M.hs"]))
  , check "classify --link-cas" (classifyUnifiedArgs ["--link-cas", "fp"] == Right (UnifiedLinkCas ["fp"]))
  , check "compile-inproc parses file" (parseCompileArgs ["Main.hs"] == Right (defaultCompileTarget, "Main.hs"))
  , check "compile-inproc parses target" (parseCompileArgs ["--target", "clr10", "M.hs"] == Right ("clr10", "M.hs"))
  , check "compile-inproc refuses empty" (isLeft (parseCompileArgs []))
  , check "compile-inproc refuses extra file" (isLeft (parseCompileArgs ["A.hs", "B.hs"]))
  , check "compile-inproc refuses flag file" (isLeft (parseCompileArgs ["--target", "jvm25", "--oops"]))
  , check "link-cas parses puts and units" (parseLinkArgs ["fp", "--put", "A=a-bytes", "--unit", "A"] == Right (LinkRequest "fp" [("A", "a-bytes")] [("A", [])]))
  , check "link-cas refuses empty" (isLeft (parseLinkArgs []))
  , check "link-cas refuses stray token" (isLeft (parseLinkArgs ["fp", "--bogus"]))
  , check "link-cas refuses duplicate put" (isLeft (parseLinkArgs ["fp", "--put", "A=x", "--put", "A=y"]))
  , check "cas quad splits" (splitCasEpochQuad "a:b:c:d" == Just ("a", "b", "c", "d"))
  , check "cas quad rejects" (splitCasEpochQuad "a:b:c" == Nothing && splitCasEpochQuad "a:b:c:d:e" == Nothing && splitCasEpochQuad "a:b:c:" == Nothing)
  , check "inproc pipeline renders mstg" (case runInProcFrontend defaultFrontendConfig (FrontendSource "module Main where\nmain = 42\n") of
      Right mstg -> "mstg-version: 3.0\n" `isPrefixOf` renderMstgModule mstg
      Left _err -> False)
  , check "cas link orders deps" (case mkCasEpoch (replicate 64 'a') (replicate 64 'b') (replicate 64 'c') "cas-schema/1" of
      Left _err -> False
      Right epoch ->
        case buildCasStore epoch [("B", "b-bytes"), ("A", "a-bytes")] of
          Left _err -> False
          Right store ->
            case buildHomeUnits epoch [("B", "b-bytes"), ("A", "a-bytes")] [("A", ["B"]), ("B", [])] of
              Left _err -> False
              Right units ->
                case linkAndVerify epoch (epochFingerprint epoch) store units of
                  Left _err -> False
                  Right ordered -> map homeId ordered == ["B", "A"])
  , check "classify --health FP" (classifyUnifiedArgs ["--health", activeDaemonEpochFingerprint] == Right (UnifiedDaemonExt (ExtHealthEpoch activeDaemonEpochFingerprint)))
  , check "classify --stop-stale FP" (classifyUnifiedArgs ["--stop-stale", activeDaemonEpochFingerprint] == Right (UnifiedDaemonExt (ExtStopStale activeDaemonEpochFingerprint)))
  , check "refuse bare --stop-stale" (isLeft (classifyUnifiedArgs ["--stop-stale"]))
  , check "refuse --stop-stale arity" (isLeft (classifyUnifiedArgs ["--stop-stale", "a", "b"])
      && isLeft (classifyUnifiedArgs ["--health", "a", "b"]))
  , check "classify --info" (classifyUnifiedArgs ["--info"] == Right (UnifiedGhcCompat CompatInfo))
  , check "classify --print-libdir" (classifyUnifiedArgs ["--print-libdir"] == Right (UnifiedGhcCompat CompatPrintLibdir))
  , check "classify --show-iface" (classifyUnifiedArgs ["--show-iface", "Foo.hi"] == Right (UnifiedGhcCompat (CompatShowIface "Foo.hi")))
  , check "refuse bare --show-iface" (isLeft (classifyUnifiedArgs ["--show-iface"])
      && isLeft (classifyUnifiedArgs ["--info", "extra"])
      && isLeft (classifyUnifiedArgs ["--print-libdir", "extra"]))
  , check "compat argv renders" (renderCompatArgv CompatInfo == ["--info"]
      && renderCompatArgv CompatPrintLibdir == ["--print-libdir"]
      && renderCompatArgv (CompatShowIface "Foo.hi") == ["--show-iface", "Foo.hi"])
  , check "classify --help" (classifyUnifiedArgs ["--help"] == Right (UnifiedDriverProbe ProbeHelp))
  , check "classify --show-options" (classifyUnifiedArgs ["--show-options"] == Right (UnifiedDriverProbe ProbeShowOptions))
  , check "classify --supported-extensions" (classifyUnifiedArgs ["--supported-extensions"] == Right (UnifiedDriverProbe ProbeSupportedExtensions))
  , check "classify --supported-languages" (classifyUnifiedArgs ["--supported-languages"] == Right (UnifiedDriverProbe ProbeSupportedLanguages))
  , check "classify --print-global-package-db" (classifyUnifiedArgs ["--print-global-package-db"] == Right (UnifiedDriverProbe ProbePrintGlobalPackageDb))
  , check "classify -v bare" (classifyUnifiedArgs ["-v"] == Right (UnifiedDriverProbe (ProbeVerbosity 3))
      && classifyUnifiedArgs ["-v0"] == Right (UnifiedDriverProbe (ProbeVerbosity 0))
      && classifyUnifiedArgs ["-v=2"] == Right (UnifiedDriverProbe (ProbeVerbosity 2))
      && classifyUnifiedArgs ["-v999"] == Right (UnifiedDriverProbe (ProbeVerbosity 5)))
  , check "refuse probe surplus" (isLeft (classifyUnifiedArgs ["--help", "extra"])
      && isLeft (classifyUnifiedArgs ["--supported-languages", "extra"])
      && isLeft (classifyUnifiedArgs ["--print-global-package-db", "extra"]))
  , check "refuse probe equals" (isLeft (classifyUnifiedArgs ["--help=foo"])
      && isLeft (classifyUnifiedArgs ["--show-options=foo"]))
  , check "refuse malformed -v" (isLeft (classifyUnifiedArgs ["-vX"])
      && isLeft (classifyUnifiedArgs ["-v2x", "Main.hs"])
      && isLeft (classifyUnifiedArgs ["-v="]))
  , check "verbosity banner" (renderVerbosityBanner 0 == ""
      && renderVerbosityBanner 3 == "Glasgow Haskell Compiler (Stable Haskell Edition), Version 9.14, stage 2 booted by GHC version 9.14")
  , check "driver probe lists" (take 1 supportedExtensions == ["Haskell98"]
      && "GHC2024" `elem` supportedExtensions
      && supportedLanguages == supportedExtensions
      && "-v" `elem` supportedOptions
      && "--help" `elem` supportedOptions
      && length supportedOptions > 1000)
  , check "help text covers probes" ("--print-global-package-db" `elem` words helpText
      && "--show-options" `elem` words helpText)
  , check "classify -v with source forwards" (classifyUnifiedArgs ["-v2", "Main.hs"] == Right (UnifiedCompile ["-v2", "Main.hs"]))
  , check "epoch fingerprint well-formed" (isWellFormedFingerprint activeDaemonEpochFingerprint
      && length activeDaemonEpochFingerprint == 64)
  , check "epoch fingerprint deterministic" (daemonEpochFingerprint activeDaemonEpoch == activeDaemonEpochFingerprint
      && checkPresenter activeDaemonEpoch activeDaemonEpochFingerprint == Right ())
  , check "epoch rejects stale" (isLeft (checkPresenter activeDaemonEpoch (stalePeer activeDaemonEpochFingerprint)))
  , check "epoch rejects malformed" (isLeft (checkPresenter activeDaemonEpoch "not-hex")
      && isLeft (checkPresenter activeDaemonEpoch (replicate 63 'a'))
      && not (isWellFormedFingerprint "ABC"))
  , check "request epoch absent proceeds" (checkRequestEpoch activeDaemonEpoch "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\"}" == Right ())
  , check "request epoch match proceeds" (checkRequestEpoch activeDaemonEpoch ("{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"epoch\":\"" ++ activeDaemonEpochFingerprint ++ "\"}") == Right ())
  , check "request epoch stale rejects" (isLeft (checkRequestEpoch activeDaemonEpoch ("{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"epoch\":\"" ++ stalePeer activeDaemonEpochFingerprint ++ "\"}"))
      && isLeft (checkRequestEpoch activeDaemonEpoch "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"epoch\":\"nope\"}"))
  , check "supervisor epoch prints fingerprint" (handleSupervisorEpoch ["epoch"] == Just activeDaemonEpochFingerprint)
  , check "supervisor handshake ok" (handleSupervisorEpoch ["handshake", activeDaemonEpochFingerprint] == Just "ok")
  , check "supervisor handshake stale" (handleSupervisorEpoch ["handshake", stalePeer activeDaemonEpochFingerprint] == Just "error: stale epoch; refusing"
      && handleSupervisorEpoch ["handshake"] == Just "error: malformed epoch handshake (wants handshake FINGERPRINT)")
  , check "mcp stale epoch rejects" (handleMcpLine ("{\"jsonrpc\":\"2.0\",\"id\":9,\"method\":\"ping\",\"epoch\":\"" ++ stalePeer activeDaemonEpochFingerprint ++ "\"}") == Just ("{\"jsonrpc\":\"2.0\",\"id\":9,\"error\":{\"code\":-32000,\"message\":\"stale epoch; refusing\"}}"))
  , check "mcp epoch notification silent" (handleMcpLine ("{\"jsonrpc\":\"2.0\",\"method\":\"ping\",\"epoch\":\"" ++ stalePeer activeDaemonEpochFingerprint ++ "\"}") == Nothing)
  , check "classify backend compile" (classifyUnifiedArgs ["--backend=jvm", "-c", "Foo.hs", "-o", "Foo.o"] == Right (UnifiedBackendCompile ["--backend=jvm", "-c", "Foo.hs", "-o", "Foo.o"]))
  , check "classify backend compile reordered" (classifyUnifiedArgs ["-c", "Foo.hs", "--backend=clr", "-oFoo.o"] == Right (UnifiedBackendCompile ["-c", "Foo.hs", "--backend=clr", "-oFoo.o"]))
  , check "parse backend compile" (parseBackendCompileArgs ["--backend=jvm", "-c", "Foo.hs", "-o", "Foo.o"] == Right (BackendCompileRequest "jvm" Nothing "Foo.hs" "Foo.o"))
  , check "parse backend compile triple" (parseBackendCompileArgs ["--target=x86_64-unknown-linux", "--backend", "ncg", "-c", "Foo.hs", "-o", "Foo.o"] == Right (BackendCompileRequest "ncg" (Just "x86_64-unknown-linux") "Foo.hs" "Foo.o"))
  , check "refuse backend compile shapes" (isLeft (parseBackendCompileArgs ["--backend=jvm", "Foo.hs", "-o", "Foo.o"]) && isLeft (parseBackendCompileArgs ["--backend=jvm", "-c", "Foo.hs"]) && isLeft (parseBackendCompileArgs ["--backend=", "-c", "Foo.hs", "-o", "Foo.o"]) && isLeft (parseBackendCompileArgs ["--backend=jvm", "--backend=clr", "-c", "Foo.hs", "-o", "Foo.o"]) && isLeft (parseBackendCompileArgs ["--backend=jvm", "-c", "Foo.txt", "-o", "Foo.o"]) && isLeft (parseBackendCompileArgs ["--backend=jvm", "-c", "Foo.hs", "-o", "Foo.o", "--frobnicate"]))
  , check "route backend compile refusals" (isLeft (routeBackendCompile "bogus" Nothing) && isLeft (routeBackendCompile "llvm" (Just "riscv64-unknown-linux")) && isLeft (routeBackendCompile "ncg" (Just "riscv64-unknown-linux")) && isLeft (routingFrontendTarget NcgLeg))
  ]
  where
    check name ok = (name, ok)
