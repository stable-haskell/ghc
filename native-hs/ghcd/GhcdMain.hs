-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- | Unified single-binary CLI entrypoint for @ghcd@.
--
-- One executable exposes all three resident surfaces plus machine-readable
-- identity and a deterministic offline self-check:
--
-- > ghcd --lsp         Content-Length-framed LSP 3.17 loop ('LspServer.handleJson')
-- > ghcd --dap         Content-Length-framed DAP loop ('GhcdDapEngine')
-- > ghcd --mcp [--seed FILE]...  newline-delimited MCP loop ('GhcdMcpJsonRpc')
-- > ghc  --daemon      line-command daemon loop (version/health/ping/info,
-- >                         warm-cache compile FILE...: compiled/cached lines)
-- > ghc  --<mode> --target=B  resident mode qualified by one trailing
--                           --target/--backend (B in ncg/llvm/jvm/clr/wasmgc)
-- > ghc  --version     print the version line and exit 0
-- > ghc  --numeric-version  print the pinned frontend version and exit 0
-- > ghc  --print-libdir  print the linked frontend libdir and exit 0
-- > ghc  --info        print build/backend/platform info and exit 0
-- > ghc  [--ghc-libdir DIR] --jstg-out DIR RAW...
-- >                         direct pinned frontend hook
-- >                         ('GhcJvm.Frontend.Driver.runFrontend'); RAW is
-- >                         preserved verbatim after the door flag
-- > ghc  [--ghc-libdir DIR] --discover-sources PATH RAW...
-- >                         same pinned hook, source-discovery door
-- > ghc  --backend B...  in-process backend routing (canonical order)
-- > ghc  --target=T [-o OUT | --out-dir DIR] [--entry E] INPUT...  real in-process
-- >                         multi-target compile (StgMultiTargetPipeline): INPUT is
-- >                         .bmstg/.mstg/.jstg or '-' stdin; single target writes the
-- >                         artifact to stdout (or -o), 'all' writes DIR/entry<suffix>
-- > ghc  --dump-bmstg - INPUT...  canonical .bmstg of the link/pruned module to stdout
-- > ghc  --emit-bmstg - INPUT...  alias of @--dump-bmstg -@ (stdout .bmstg)
-- > ghc  --dump-mstg - INPUT...  canonical text .mstg of the same module to stdout
-- > ghc  --emit-mstg - INPUT...  alias of @--dump-mstg -@ (stdout text .mstg)
-- > ghc  -ddump-mstg INPUT...    same dump-to-stdout text .mstg door
-- > ghc  -ddump-stg-final INPUT...  dump-only door: the pinned frontend's
-- >                         Final STG goes to stderr (or a dump file with
-- >                         -ddump-to-file); stdout stays empty, no artifact
-- > ghc  --target=T [-ddump-mstg] [-ddump-stg-final] INPUT...  stderr dumps on
-- >                         the compile doors (like -ddump-hi; -ddump-stg-final
-- >                         rides the real frontend flags; see
-- >                         Note [W280 -ddump-stg-final / -ddump-mstg parity])
-- > ghc  --from-mstg - --to-target=T  stdin .bmstg/.mstg stage (UnifiedMstgPhasePipe) to one artifact
-- > ghc  --from-bmstg - --to-target=T  strict stdin .bmstg stage (BMSTG magic required)
-- >                         production JVM form may add --boot-jar PATH (full
-- >                         runnable app, as on the direct --target=jvm door)
-- > ghc  --make [--target=T]... [-c] [-j[N]] [-dynamic-too]
-- >                         [-haddock-opts OPT]... [-ddump-hi] [-ddump-mstg]
-- >                         [-ddump-stg-final] [-iDIR]...
-- >                         [-o OUT | --out-dir DIR | -odir DIR]
-- >                         [-hidir DIR] [--entry E] INPUT.hs...  (-j[N] bounds
-- >                         concurrent module reads, -hidir writes one
-- >                         GHCD-HI 1 interface file per compiled module,
-- >                         -dynamic-too also writes a .dyn companion)
-- > ghc  --run [-ignore-dot-ghci] [-iDIR]... [-O0|-O1|-O2] INPUT.hs... [-- ARG...]
-- >                         compile through the installed production boot-jar
-- >                         app door into a private temp jar, then run it as a
-- >                         guest @java -jar@ subprocess (see Note [Goal 0037
-- >                         --run production door])
-- > ghc  --show-iface FILE  print a GHCD-HI/.mstg interface normalized, exit 0
-- > ghc  --abi-hash FILE    print the FNV-1a64 content digest of one file
-- >                         source-graph compile (Note [W272 --make source-graph dispatch]):
-- >                         transitive local imports discovered in dependency order;
-- >                         link mode routes like --target=, '-c' writes per-root
-- >                         per-target files instead of stdout
-- > ghc  --list-backends  print the backend registry and exit 0
-- > ghcd --health      print the health line and exit 0
-- > ghcd --self-check   deterministic offline smoke test, exit 0 or 1
--
-- Any other argument shape is refused fail-closed: usage goes to stderr
-- and the process exits nonzero without starting any surface.
-- See Note [Unified CLI dispatch].
--
-- Compatibility shim (INV-COMP-007, w264): the canonical in-process
-- entry is the unified @\<triple\>-ghc@ binary
-- (@UnifiedMstgDriverMain@ -> @UnifiedGhcdDaemon.runLiveProtocolMode@ /
-- @daemonDispatch@), which serves @--daemon@, @--lsp@, @--dap@ and
-- @--mcp@ from the same handler modules in one process. This standalone
-- binary remains only so existing @ghcd@ callers keep working; it is
-- classified by the same shared 'GHC.Driver.Daemon' contract and must
-- not grow modes the unified binary does not also serve.
-- See Note [W264 Unified Ghcd Fold] in 'UnifiedMstgDriverMain'.
module Main (main) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as B8
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Control.Monad (forM_, unless, when)
import Control.Concurrent (forkIO, getNumCapabilities, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, SomeException, bracketOnError, finally, throwIO, try)
import Data.Char (isAlphaNum, isDigit, isLower, isSpace, isUpper, ord)
import Data.Bits (xor)
import Data.List (intercalate, isInfixOf, isPrefixOf, isSuffixOf, nub, partition, sort, stripPrefix)

import Data.Word (Word64, Word8)
import Numeric (showHex)
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, removeFile, renameFile)
import System.Environment (getArgs, getExecutablePath, lookupEnv, setEnv)
import PixelDaemon (servePixel)
import PixelEpoch (capturePixelEpoch, checkPixelEpoch)
import GHC.ResponseFile (expandResponse)
import GHC.Clock (getMonotonicTimeNSec)
import System.FilePath ((</>), dropExtension, normalise, splitSearchPath, takeBaseName, takeDirectory, takeFileName)
import qualified System.Info as SI
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering, NoBuffering), hFlush,
                  hGetLine, hPutStrLn, hSetBinaryMode, hSetBuffering,
                  isEOF, stdin, stdout, stderr, hPutStr, hClose, openBinaryTempFile)

import GHC.Version (cProjectVersion)
import GHC.Utils.Encoding (utf8DecodeByteString)
import qualified GHC.Driver.CheckedCompanion as Companion
import Data.IORef (newIORef, readIORef, writeIORef)
#if __GLASGOW_HASKELL__ >= 914
import GHC.Driver.MstgCapture (BmstgStagingOverride, CaptureMode (..), bmstgAbsentNamespace, captureWith, captureWithStaging)
import GHC.Driver.NativeSession (backpackCliExtensionFlag, nativeBackpackCompile, nativeBackpackTypecheck, nativeSession, noCodeSession)
import Control.Exception (bracket, fromException)
import qualified Data.Char as Char
import System.Directory (getCurrentDirectory, getTemporaryDirectory, removePathForcibly, renameDirectory)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (isAbsolute, splitDirectories)
import System.Posix.Files (FileStatus, deviceID, fileID, getFileStatus, getSymbolicLinkStatus, isRegularFile, isSymbolicLink)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Temp (mkdtemp)
import qualified System.Process as Process
import qualified GhcJvm.Frontend.Driver as FrontendDriver
import qualified GHC as Ghc
import GHC.Driver.Session (compilerInfo, flagsForCompletion, globalPackageDatabasePath,
                           supportedLanguagesAndExtensions, targetPlatform)
import GHC.Platform (platformArchOS)
#else
import UnifiedMstgPhasePipe (HsUnit (..), lowerHsSources)
#endif
import GHC.Driver.Daemon
  ( DaemonEpochInputs (..)
  , DaemonMode (..)
  , accumulateTargetSpellings
  , backendNames
  , canonicalBackend
  , classifyDaemonArgs
  , daemonEpochFingerprint
  , daemonUsage
  , dynamicTooSuffix
  , dumpFlagArgRefusal
  , dumpStgFinalPresent
  , ghcdHealth
  , ghcdVersion
  , haddockOptOf
  , irPipeStrictBmstg
  , isDumpHiFlag
  , isDumpMstgFlag
  , isDumpStgFinalFlag
  , isDynamicTooFlag
  , isHaddockOptsFlag
  , isParallelFlag
  , isStagePipeFlag
  , maxParallelJobs
  , mcpProtocolVersion
  , normaliseIrPipeArgs
  , parallelJobsOf
  , scheduleWaves
  , showIfaceOf
  , validHaddockOpt
  , validDaemonEpochFingerprint
  )
import GHC.Driver.InstalledLayout (configureInstalledLayoutRoot)
import GreenCst (chunkModule, renderGreenCst)
import LspServer (CodeAction (..), InlayHint (..), RenameRefusal (..),
                      FolderDelta (..), WatchedDelta (..),
                      emptyWorkspace, handleJson,
                      isExitRequest, newServer, newServerAt,
                      declStartOf,
                      workspaceAddFile,
                      workspaceApplyCodeAction, workspaceApplyDeclEdit,
                      workspaceApplySignatureAction,
                      workspaceApplyWatchedDelta, workspaceCallIncoming,
                      workspaceCallOutgoing, workspaceCallPrepare,
                      workspaceCodeActions, workspaceCompletionAt,
                      workspaceDefinitionAt,
                      workspaceDiagnostics, workspaceDiagnosticsFor,
                      workspaceDocumentSymbols, workspaceHoverAt,
                      workspaceInlayHints,
                      workspacePullDiagnostic,
                      workspacePullDiagnosticReport,
                      pullDiagnosticJson,
                      workspaceCodeActionEdits,
                      importLineOf,
                      workspacePlanEdit, workspacePlanWatchedDelta,
                      workspacePrepareRename, workspacePrepareRenameIn,
                      workspaceReferencesAt, workspaceRefreshDiagnostics,
                      workspaceRename, workspaceSignatureActions,
                      workspaceSignatureHelpAt,
                      workspaceSymbol,
                      workspaceTokensDelta, workspaceTokensFull,
                      FoldingRange (..), SelectionRange (..),
                      LinkedEdit (..),
                      workspaceFoldingRanges, workspaceSelectionRanges,
                      workspaceLinkedEditingRanges,
                      workspaceApplyIncrementalEdit,
                      workspaceInvalidate, sortDiagItems,
                      workspaceDiagDelta, coalesceDiagBatches,
                      workspaceDiagnosticReport,
                      workspaceDirtyFiles,
                      slice17SymbolCap,
                      workspaceDefinitionRangesAt,
                      workspaceReferencesToggled,
                      workspaceSymbolSearch,
                      workspaceResolveQualified,
                      workspaceEpoch,
                      workspaceDefinitionRangesGen,
                      workspaceReferencesGen,
                      workspaceSymbolSearchGen,
                      singleDefinitionRanges,
                      singleReferencesToggled,
                      singleSymbolSearch,
                      isValidModuleId,
                      workspacePrepareRenameGen,
                      workspaceRenameGen,
                      workspaceRenameEditJson,
                      workspaceHighlightsAt,
                      workspaceHighlightsGen,
                      workspaceCodeLens18,
                      workspaceCodeLensGen,
                      singleHighlightsAt,
                      singleCodeLens18,
                      singlePrepareGen,
                      singleRenameGen,
                      workspaceFormatting,
                      workspaceFormattingGen,
                      singleFormatting,
                      singleFormattingGen,
                      parseFolderUri,
                      parseWatchedUri,
                      watchedChangeKind,
                      workspaceApplyFolders,
                      workspaceFoldersOf,
                      workspaceApplyWatchedOverlay)
import GhcdSlice9 (BootIface (..), detectCycle, resolveClosure)
import SidecarShard (checkIndexEpoch, checkIndexEpochForDaemon,
                     decodeShardSummary, emptyIndex,
                     emptyShard, encodeShardSummary, indexEpochFingerprint,
                     indexEpochFingerprintForDaemon,
                     validateShard)
import GhcdDapEngine (DapFrame (..), DapRequest (..),
                      DapResponse (RespError, RespOk),
                      FrameKind (..), HotSwapDiff (..), Logpoint (..),
                      MaskState (..), Session, ThreadId,
                      addThread, bindModuleBreakpoints, demoHomeModules,
                      dispatch,
                      emptySession, encodeFrame, epochHistoryDepth,
                      epochHistoryJson, evalLogpointAt,
                      hotSwapDiff, hoverBindingOf, hoverRefusal,
                      livePausedFiber, ModelFiber (..),
                      parkLiveThread, resolveFrameSpan, restartRefusal,
                      sessExcFilters, sessLogpoints, sessPaused,
                      sessWatchpoints, validExceptionFilters,
                      validHoverIdent, validWatchAccess)
import DaemonWarmCache (WarmCache, checkWarmCacheEpochQ, newWarmCache,
                        planWarmRecompile, planWarmRecompileForEpochQ,
                        planWarmRecompileForEpochQG,
                        validQuerySeal, warmCacheGeneration, warmCacheQuery)
import IncrementalChecker (Decl (..), Hash256 (..), HSig (..), SigStatus (..),
                               abiFingerprint, buildModGraph, contentFingerprint,
                               multiDirtyModules)
import GhcdDapJson (Json)
import qualified GhcdDapJson as DapJson
import GhcdMcpEpoch (WorkspaceFile (..), baseEpoch, lookupEpoch,
                     newStore, epFiles)
import qualified GhcdMcpEpoch as Ep
import GhcdMcpHs (hswDecls, loadHsWorkspace, renderHsLoadError)
import GhcdMcpJson (JVal (JNumber, JObject, JString),
                    jArr, jBool, jNull, jNum, jObj, jStr)
import qualified GhcdMcpJson as McpJson
import GhcdMcpJsonRpc (RpcEnv (..), dispatchOne, idOrNull, isValidId)
import GhcdMcpTypes (NameSpaceTag (NsValue), Span (..), symIdOf)
import MstgDriverPipeline (knownPassNames, parseOptMstg)
import MstgOptGeneral (fuseCountedIterate, lambdaLift)
import MstgLibraryTargets (compileLibraryTargets)
import MstgAst (MstgBind (..), MstgDataCon (..), MstgExternal (..),
                MstgIdent, MstgItem (..), MstgModule, MstgTyCon (..), TargetProfile,
                binderIdent, miModule, miName, miUnit, mstgDataCons,
                mstgExternals, mstgItems, mstgName, mstgTyCons, mstgUnit)
import PkgCasHash (sha256, toHexLower)
import PkgCasWriter (discoverJvmArtifacts)
import JvmEmitVerify (verifyClassesAgainst, verifyProductionAbiClasses)
import JvmProductionLower (ArchiveTimer (..), CheckedCBinding, archiveTimingEvent, lowerProductionArchive, lowerProductionArchiveWith, lowerProductionArchiveWithCheckedCs, lowerProductionArchiveWithTimed, lowerProductionArchiveWithTimedCheckedCs, parseCheckedCBinding, productionHostClass, lowerProductionModule, prodClasses, productionJar)
import JvmProductionBootIndex (readProductionBootIndex)
import JvmProductionExecutable (packageProductionExecutableSnapshot,
                               packageProductionExecutableSnapshotForUnit,
                               packageProductionExecutableSnapshotWithPrimBounds)
import ExecutableJarAssembler (ExecutableJarSpec (..))
import JvmProductionJarInputs (ProductionJarSnapshot (..), loadPinnedProductionJarSnapshot)
import qualified LinkMetadata as LM
import JvmRtsAbi (RtsAbi (..), assertNoBridgeRt, defaultRtsAbi, parseRtsAbi)
import MstgCodec (freezeBinary, freezeText, stringToUtf8, utf8ToString)
import StgMultiTargetPipeline
  ( MultiTarget (..)
  , PipelineOpts (..)
  , TargetArtifact (..)
  , compileModulesToBootClasses
  , compileModulesWithJvm
  , compileModulesToTargets
  , pipelineOptTier
  , runMstgOptTier
  , decodeBootInputBytes
  , decodeJstgInputBytes
  , packBootJar
  , dumpBmstgStdout
  , parsePipeTarget
  , parseTargets
  , targetProfile
  , validateTargetRequest
  , targetSuffix
  , verifyArtifactMagic
  )
import UnifiedMstgPhasePipe
  ( InputLang (..)
  , StagePipeOpts (..)
  , decodeBmstgStreamChecked
  , maxBmstgInputBytes
  , parseStagePipeArgs
  , readBmstgStdinChecked
  , resolveInputLang
  , writeBmstgStdoutBytes
  , writeBytesStdout
  )
import GhcdMcpTools (McpRenamePlan (..), SccImpact (..),
                             extraCallTools, mcpAbiDirty,
                             mcpCallHierarchy, mcpCallIncoming,
                             mcpCallOutgoing,
                             mcpCallPrepare, mcpCrossRefs, mcpDocumentSymbols,
                             mcpEvalShadow, mcpHotSwapDiff,
                             mcpMultiDirty, mcpPrepareRename,
                             mcpRenamePlan, mcpRenameSymbol, mcpSccImpact,
                             mcpHoleCandidates,
                             renderHoleCandidates,
                             mcpSlice17Cap,
                             mcpSymbolReferencesAt,
                             mcpSymbolSearch, mcpTokensFull, mcpTypeAt,
                             mcpWatchpoint, mcpWorkspaceSymbol,
                             parseWorkspaceFile, renderSccImpact, toolNames)

-- Note [B3 GHCD LSP MCP Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch-131 replaces the two remaining quadratic scans in this
-- entrypoint with output-identical @O(N log N)@ forms: the
-- unknown-file probe is a 'Map.member' probe instead of an
-- @elem@-over-'Map.keys' scan, and the self-check site comparison
-- deduplicates with 'dedupSortedMain' (one linear pass over sorted
-- output) instead of @nub@'s pairwise scan. See Note [B3 GHCD LSP
-- MCP Perf] in 'GhcdDapEngine'.
--
-- | Adjacent-duplicate removal over a sorted list: @O(n)@, total.
-- See Note [B3 GHCD LSP MCP Perf].
dedupSortedMain :: Eq a => [a] -> [a]
dedupSortedMain [] = []
dedupSortedMain [x] = [x]
dedupSortedMain (x : y : rest)
  | x == y = dedupSortedMain (y : rest)
  | otherwise = x : dedupSortedMain (y : rest)

-- Note [Unified CLI dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The accepted argv shapes are exactly one mode flag (@--lsp@, @--dap@,
-- or @--mcp@, the latter additionally accepting any number of
-- @--seed FILE@ pairs) or exactly one probe flag (@--version@,
-- @--health@, or @--self-check@). Anything else (unknown flags, extra
-- positionals, combined modes like @--lsp --dap@, a bare @--seed@
-- without @--mcp@) is refused fail-closed with a usage line on stderr
-- and a nonzero exit.
--
-- A resident mode (@--daemon@, @--lsp@, @--dap@, @--mcp@) may carry
-- exactly one trailing @--target=B@ / @--backend=B@ (or pair form)
-- qualifier, B canonicalising to @ncg@, @llvm@, @jvm@, @clr@ or
-- @wasmgc@: the qualifier is validated in-process before any surface
-- starts (unknown/empty refuses with no stdout), the framed surfaces
-- serve byte-identical protocols, and the line daemon reports it from
-- its @info@ command. A target-first argv, a second qualifier, or a
-- qualifier on a probe stays refused. See Note [Unified target qualifier].
--
-- Framing per surface:
--
-- * @--lsp@ speaks Content-Length-framed LSP 3.17: one framed body in,
--   one or more framed bodies out (a result plus, for edits, a
--   @publishDiagnostics@ notification). A header block without a valid
--   @Content-Length@, a declaration above 'maxFrameBytes' (64 MiB),
--   or a body shorter than declared, is a framing violation: the loop
--   emits one @-32700@ error frame and terminates (fail-closed: the
--   stream cannot be resynchronised, so it never guesses, and no
--   header can drive an unbounded 'B.hGet' past the @-M@ heap bound).
--   A well-framed body that is not JSON is @-32700@ and the
--   loop continues, since framing stays intact. The @exit@
--   notification ends the loop; every response is flushed before the
--   next read, so pipelined requests are answered in order.
-- * @--dap@ speaks Content-Length-framed DAP with the same policy: a
--   framing violation emits one @{"success":false}@ envelope and the
--   loop terminates; well-framed parse failures and unknown commands
--   are answered in-band and the loop continues. The loop threads a
--   live session (See Note [DAP live session] in GhcdDapEngine), so one
--   pipe drives pause -> inspect -> continue.
-- * @--mcp@ speaks newline-delimited JSON-RPC 2.0 (see
--   @GhcdMcpJsonRpc@ Note [JSON-RPC framing]): the standard MCP
--   methods @initialize@, @notifications\/initialized@, @tools\/list@
--   and @tools\/call@, plus the native @ghcd.*@ dialect passed
--   straight to the real dispatcher, and the legacy @ghcd.status@
--   and @ping@ probes. @tools\/call@ takes @{"name", "arguments"}@:
--   an unknown tool name, a non-object @arguments@, or missing
--   @name@\/@arguments@ is @-32602@, an unknown @file@ argument is
--   @-32602@, and a tool-level failure (unknown epoch or symbol)
--   keeps its dispatcher code (@-32000@\/@-32602@). The envelope
--   itself is validated before any method runs (see 'answerMcp'):
--   a foreign @jsonrpc@ version is @-32600@ (never a silent
--   dispatch), a non-object @params@ is @-32602@, a missing or
--   non-string @method@ is @-32600@, and a non-scalar @id@ is
--   @-32600@ with a null id. Every reply line is flushed, so
--   multi-request batches are answered in order.
--
-- Every loop is total over abrupt pipe closes: a throw on read or
-- write ends the loop quietly instead of crashing the process.

-- | Single-binary entrypoint: argv classification and every identity
-- string is the shared 'GHC.Driver.Daemon' contract (one classifier
-- for @ghcd@ and the unified @ghc@ dispatch), so daemon protocol
-- parity holds by construction; this wrapper only serves the
-- classified mode. The framing contract per surface is unchanged.
-- See Note [Unified daemon dispatch] in 'GHC.Driver.Daemon' and
-- See Note [Unified CLI dispatch].
main :: IO ()
main = do
  -- Cabal passes its entire native --make argv as a response file.
  -- Expand before mode selection using GHC's quoting rules, except
  -- on the explicit --run door, where only the compiler portion
  -- (before the first --) is expanded and the guest argv after --
  -- stays literal (see 'expandModeArgs').
  rawArgs <- getArgs
  args <- expandModeArgs rawArgs
  -- See Note [Installed layout detection]: bind the production
  -- asset defaults when this executable sits in a real installed
  -- prefix, refuse fail-closed on a malformed one, and otherwise
  -- (development build, no adjacent libexec/ghc-jvm root) proceed
  -- untouched. The validated root threads to the two production
  -- app doors, the only places an installed-only ABI/boot-jar
  -- default is taken (See Note [Installed boot-companion default]).
  -- Save the explicitly selected closure before installed-layout defaults
  -- bind the distribution's smaller boot.jar. See Note [Pixel daemon snapshot].
  server <- lookupEnv "GHC_JVM_PIXEL_SERVER"
  selectedBoot <- lookupEnv "GHC_JVM_PRODUCTION_BOOT_JAR"
  mroot <- configureInstalledLayoutRoot >>= eitherOrRefuse
  case splitTrailingTarget args of
    _ | args == ["--daemon"], server == Just "1" ->
          servePixelCompiler mroot selectedBoot
    Just (modeArgs, flag, bs)
      | not (isRunDoor args) && isResidentModeArgs modeArgs ->
          serveQualified flag bs modeArgs
    _other -> dispatchMain mroot args
  where
    dispatchMain mroot got = case got of
#if __GLASGOW_HASKELL__ >= 914
      _ | Just act <- runDispatch mroot got -> act
        | Just hook <- frontendHookDispatch got -> hook
        | Just query <- compilerQuery got -> query
        | Just act <- noCodeDispatch got -> act
        | Just act <- backpackDispatch got -> act
        | nativeRequest got -> do
            libdir <- libdirCandidates >>= pickLibdir >>= canonPath
            r <- try (nativeSession libdir got) :: IO (Either IOError ())
            case r of
              Left err -> hPutStrLn stderr (show err) >> exitFailure
              Right () -> pure ()
#endif
      _ | isStagePipeArgs got -> stagePipeMain got
        | isMakeArgs got -> makeMain mroot got
        | isTargetCompileArgs got -> targetCompileMain mroot got
      ["--info"] -> mapM_ putStrLn infoLines
      ["--numeric-version"] -> putStrLn ghcNumericVersion
      ["--print-libdir"] -> printLibdirMain
      ["--help"] -> mapM_ putStrLn unifiedUsageLines
      ["-h"] -> mapM_ putStrLn unifiedUsageLines
      ["--daemon"] -> serveDaemon
      ["--list-backends"] -> mapM_ (putStrLn . backendLine) backendRegistry
      ["--list-targets"] -> mapM_ (putStrLn . backendLine) backendRegistry
      ("--backend" : bs) -> backendRoute "--backend" bs
      ("--target" : bs) -> backendRoute "--target" bs
      ("--abi-hash" : rest) -> abiHashMain rest
      ["--show-iface", fp] -> showIfaceMain fp
      [a] | Just fp <- showIfaceOf a -> showIfaceMain fp
      [a] | Just (flag, b) <- backendEq a -> backendRoute flag [b]
      _other -> daemonDispatch got
    daemonDispatch got = case classifyDaemonArgs got of
      Right DaemonVersion -> putStrLn ghcdVersion
      Right DaemonHealth -> putStrLn ghcdHealth
      Right DaemonSelfCheck -> selfCheck
      Right DaemonLsp -> serveLsp
      Right DaemonDap -> serveDap
      Right (DaemonMcp seeds) -> serveMcp seeds
      Left _usage -> refuseMode got

-- Note [Unified exe:ghc surface]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @exe:ghc@ shares this main with @exe:ghcd@ (Goal 0037, w268): the
-- shapes above (@--daemon@, @--info@, @--help@, backend routing) are
-- served in-process before the shared daemon classifier runs, so
-- @--lsp@/@--dap@/@--mcp@/@--version@/@--health@/@--self-check@ keep
-- byte-identical meanings on both binaries. Backend routing is
-- all-or-nothing: a missing, empty, unknown, or canonically duplicate
-- operand refuses with no stdout bytes. See Note [Unified CLI dispatch].

-- | Response-file expansion for mode selection. Non-@--run@ argv
-- keeps the Cabal whole-argv expansion. On the @--run@ door,
-- expand only the compiler portion (before the first @--@);
-- the guest argv after it is appended byte-for-byte. A @--@ that
-- arrives from an expanded compiler response file becomes the
-- separator only when the raw argv carries no explicit @--@ of its
-- own: with both present the boundary is ambiguous (response-file
-- tokens after its @--@ would silently become guest argv and the
-- explicit separator vanish), so expansion refuses early with no
-- stdout instead of guessing which boundary starts the guest argv.
-- Pinned @GHC.Internal.ResponseFile.expandResponse@ is
-- @concat . mapM expand@ per token and single-level (file
-- contents are unescaped, never re-scanned for @\@file@ tokens),
-- so expanding compiler tokens one at a time is exactly the
-- whole-argv splice, a response-file-supplied boundary's own
-- tail stays literal guest argv -- and expanding stops there:
-- every following raw token (never yet expanded) is preserved
-- verbatim, even a @\@file@ one, instead of being spliced in as
-- compiler tokens before the boundary is recognised. The door
-- is likewise recognised from the first expanded token, so
-- @--run@ supplied entirely by a leading response file gets the
-- same boundary; any other leading door keeps the whole-argv
-- expansion of the remaining arguments.
-- See Note [Goal 0037 --run production door].
expandModeArgs :: [String] -> IO [String]
expandModeArgs [] = pure []
expandModeArgs (tok : more) = do
  front <- expandResponse [tok]
  case front of
    [] -> expandModeArgs more
    "--run" : _args -> expandRunArgs front more
    _other -> (front ++) <$> expandResponse more

-- Expand one compiler argument at a time. The rest of the input
-- stays opaque as soon as a separator is seen, even if the next
-- literal argument would name a readable response file.
expandRunArgs :: [String] -> [String] -> IO [String]
expandRunArgs front more
  | "--" `elem` front =
      if "--" `elem` more
        then refuseAmbiguousRunBoundary
        else pure (front ++ more)
  | otherwise = case more of
      [] -> pure front
      "--" : _args -> pure (front ++ more)
      tok : rest -> do
        expanded <- expandResponse [tok]
        (front ++) <$> expandRunArgs expanded rest

-- | Early refusal, no stdout: both a response-file @--@ and a
-- raw @--@ claim to start the guest argv.
refuseAmbiguousRunBoundary :: IO a
refuseAmbiguousRunBoundary = do
  hPutStrLn stderr
    ("--run: ambiguous '--' boundary: response-file expansion "
     ++ "introduced a '--' token before the explicit '--' "
     ++ "separator; refusing to guess which boundary starts "
     ++ "the guest argv (drop the '--' from the response "
     ++ "file or from the command line)")
  exitFailure

-- | Whether argv names the explicit @--run@ door (first token).
-- Guards the trailing-target peel and the dispatch order so no
-- alternative mode can steal a @--run@ argv.
isRunDoor :: [String] -> Bool
isRunDoor ("--run" : _rest) = True
isRunDoor _other = False

unifiedUsageLines :: [String]
unifiedUsageLines =
  [ daemonUsage
  , "usage: ghc (--daemon[ --target=B] | --lsp[ --target=B] | --dap[ --target=B] | --mcp [--seed FILE]... [--target=B] | --version | --numeric-version | --print-libdir | --info | --help | --backend BACKEND... | --target=B | --list-backends | --list-targets | --target=T [-j[N]] [-dynamic-too] [-haddock-opts OPT]... [-ddump-hi] [-ddump-mstg] [-ddump-stg-final] [-O0|-O1|-O2|--opt-mstg] [-o OUT|--out-dir DIR|-odir DIR] [-hidir DIR] [--entry E] [--boot-archive] [--boot-jar PATH] INPUT... | --make [--target=T]... [-c] [--boot-jar PATH] [-j[N]] [-dynamic-too] [-haddock-opts OPT]... [-ddump-hi] [-ddump-mstg] [-ddump-stg-final] [-iDIR]... [-o OUT|--out-dir DIR|-odir DIR] [-hidir DIR] [--entry E] [-O0|-O1|-O2|--opt-mstg] INPUT.hs... | --run [-ignore-dot-ghci] [-iDIR]... INPUT.hs... [-- ARG...] | --show-iface FILE | --abi-hash FILE | --dump-bmstg - [-O0|-O1|-O2|--opt-mstg] INPUT... | --emit-bmstg - [-O0|-O1|-O2|--opt-mstg] INPUT... | --dump-mstg - INPUT... | --emit-mstg - INPUT... | -ddump-mstg INPUT... | -ddump-stg-final INPUT... | --from-mstg - [-O0|-O1|-O2|--opt-mstg] --to-target=T | --from-bmstg - [-O0|-O1|-O2|--opt-mstg] [--boot-jar PATH] --to-target=T | --from-bmstg=FILE [-O0|-O1|-O2|--opt-mstg] [--boot-jar PATH] --to-target=T | [--ghc-libdir DIR] --jstg-out DIR RAW... | [--ghc-libdir DIR] --discover-sources PATH RAW...)"
  ]

#if __GLASGOW_HASKELL__ >= 914
-- Note [Direct pinned frontend hook dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Match only the leading capture option, optionally preceded by the
-- recipe's explicit oracle libdir. A later occurrence can be an argument
-- to another GHC flag. The shared driver validates the remaining options
-- and captures the same post-STG bindings as the standalone oracle.
frontendHookDispatch :: [String] -> Maybe (IO ())
frontendHookDispatch args = case args of
  "--ghc-libdir" : dir : rest -> capture (canonPath dir) rest
  _ -> capture (libdirCandidates >>= pickLibdir >>= canonPath) args
  where
    capture resolve raw@(flag : _)
      | flag == "--jstg-out" || flag == "--discover-sources" = Just $ do
          libdir <- resolve
          FrontendDriver.runFrontend (Just libdir) raw
    capture _ _ = Nothing

-- Keep bare --make and -c on their existing default target. A native
-- backend selection, unit build, or dependency request identifies the
-- native GHC pipeline unless an explicit unified target was supplied.
nativeRequest :: [String] -> Bool
nativeRequest args = not (any target flags) && any native flags
  where
    flags = takeWhile (/= "--") args
    target a = a `elem` ["--backend", "--target"] ||
      any (\prefix -> prefix `isPrefixOf` a) ["--backend=", "--target=", "--to-target="]
    native a = a `elem` ["-fasm", "-fllvm", "-M", "-this-unit-id", "-fno-code", "-package-env=-"]
            || "-this-unit-id=" `isPrefixOf` a

-- Note [Typecheck-only JVM invocations]
-- The production adapter has already chosen the JVM target, so this
-- case cannot use nativeRequest. Validate the normal make inputs and
-- boot archive before calling the pinned frontend with noBackend.
-- Do not take over native Cabal queries or native -fno-code sessions.
noCodeDispatch :: [String] -> Maybe (IO ())
noCodeDispatch = noCodeDispatchWith Nothing

noCodeDispatchWith :: Maybe PixelBoot -> [String] -> Maybe (IO ())
noCodeDispatchWith resident args = case args of
  "--make" : "--target=jvm" : "--rts-abi=production" : "--boot-jar" : boot : rest
    | "-fno-code" `elem` rest -> Just $ do
        -- See Note [Typecheck-only option operands].
        let raw = "--make" : joinIncludeDirs rest
        (opts, roots) <- eitherOrRefuse (parseMakeOptsFor True raw)
        let cfg = mkCfg opts
        -- Upstream accepts (and ignores) a named -o under
        -- @--make -c -fno-code@; only the stdout spelling refuses.
        when (not (mkCompileOnly opts) || mkEntrySet opts || ccOut cfg == Just "-"
              || ccBootJar cfg /= Nothing || ccBootArchive cfg
              || ccMainIs cfg /= Nothing || ccOutDir cfg /= Nothing || ccStem cfg /= Nothing
              || not (null (mkTargetsRev opts)) || ccDumpMstg cfg
              || null roots || any (not . isHsInput) roots)
          (refuseBackend "-fno-code needs -c and Haskell inputs without a link output")
        -- See Note [Working-dir paths resolved once, never chdir]:
        -- the pinned no-code session offsets paths itself, so guard
        -- the actuals before it (or the boot index) is reached.
        _ <- guardWorkingDirPaths (workingDirOfFlags (ccFrontendFlags cfg))
               roots (mkDirsRev opts) >>= eitherOrRefuse
        _ <- validatePkgCfg (pkgCfgOfCfg cfg) >>= eitherOrRefuse
        case resident of
          Nothing -> do
            _ <- loadBootJarIndex (Just boot)
            pure ()
          Just (path, _) -> requirePixelBoot path (Just boot)
        libdir <- libdirCandidates >>= pickLibdir >>= canonPath
        r <- try (noCodeSession libdir raw) :: IO (Either IOError ())
        case r of
          Left err -> hPutStrLn stderr (show err) >> exitFailure
          Right () -> pure ()
  _ -> Nothing

  where
    -- Note [Typecheck-only option operands]
    -- The driver's -i DIR is GHC's -iDIR (bare -i clears imports).
    -- Validate and run the very same argv. In particular, removing
    -- -fno-code before parsing can change which operand -hidir sees.
    joinIncludeDirs ("-i" : dir : more)
      | not (null dir || "-" `isPrefixOf` dir) = ("-i" ++ dir) : joinIncludeDirs more
    joinIncludeDirs (a : more) = a : joinIncludeDirs more
    joinIncludeDirs [] = []

-- Note [Backpack typecheck-only dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Mirrors 'noCodeDispatch': engages only on the exact production
-- prefix + bare recipe + @-fno-code@, re-validates the boot
-- archive with 'loadBootJarIndex', then delegates to
-- 'nativeBackpackTypecheck' (pinned @doBackpack@, backend forced
-- off). No bare @--backpack@ door; routed before 'nativeRequest'
-- (the @--target=jvm@ prefix already excludes it, so a malformed
-- shape fails closed downstream, never falls back native).
-- 'validateBackpackRest' admits only the approved spellings the
-- Python production door admits (Backpack-narrowed
-- 'backpackFrontendFlag': @-X@ tokens only from the reviewed
-- positive selection in 'backpackCliExtensionFlag', @-cpp@
-- refused, other 'frontendFlag' toggles unchanged; exact @-O@ levels,
-- @-fwrite-interface@, @-hide-all-packages@, bounded @-package@
-- operands, the one @-outputdir <stem>.out@ pair); every other
-- token -- tool/program flags (@-fplugin@, @-pgmF@, @-F@, @-optP@),
-- mode/bypass flags (@-ghci-script@, @-package-env@, @-package-db@,
-- @-i@, @-unit@, @--make@, @-c@, @-o@...), and positionals -- refuses
-- here, before any pinned session parses the argv.
backpackDispatch :: [String] -> Maybe (IO ())
backpackDispatch args = case args of
  "--backpack" : "--target=jvm" : "--rts-abi=production" : "--boot-jar" : boot : recipe : rest
    | ".bkp" `isSuffixOf` recipe && '/' `notElem` recipe
      && "-fno-code" `elem` rest -> Just $ do
        case validateBackpackRest recipe rest of
          Left why -> hPutStrLn stderr why >> exitFailure
          Right () -> do
            let raw = "--backpack" : recipe : rest
            _ <- loadBootJarIndex (Just boot)
            libdir <- libdirCandidates >>= pickLibdir >>= canonPath
            r <- try (nativeBackpackTypecheck libdir raw) :: IO (Either SomeException ())
            case r of
              Left e -> case fromException e :: Maybe ExitCode of
                Just _code -> exitFailure
                Nothing -> hPutStrLn stderr (show e) >> exitFailure
              Right () -> pure ()
    | ".bkp" `isSuffixOf` recipe && '/' `notElem` recipe
      && "-fno-code" `notElem` rest -> Just $ do
        -- Note [Backpack concrete dispatch]: no -fno-code means the
        -- pinned graph compiles concrete units for real. Capture
        -- their STG (NativeSession), lower through the production
        -- JVM jar emitter, verify magic, and publish: one runnable
        -- packaged jar at the bare -o name for a run shape, else
        -- one jar per captured unit under <stem>.out/<unit>.jar,
        -- each built over its dependency closure. Indefinite units
        -- contribute interfaces only (upstream TcSession). See
        -- Note [Backpack concrete publication grouping].
        case validateBackpackCompileRest recipe rest of
          Left why -> hPutStrLn stderr why >> exitFailure
          Right mOut -> do
            let raw = "--backpack" : recipe : rest
            -- A -o run shape needs the runnable packaging snapshot
            -- (one validated read supplies index and packaging
            -- cache); a compile shape needs the index only.
            (ms, mSnap) <- case mOut of
                    Just _out -> do
                      snap <- loadPinnedProductionJarSnapshot boot >>= eitherOrRefuse
                      pure (pjsManifests snap, Just snap)
                    Nothing -> do
                      mMs <- loadBootJarIndex (Just boot)
                      case mMs of
                        Just ms' -> pure (ms', Nothing)
                        Nothing -> refuseBackend "backpackDispatch: --boot-jar index missing" >> exitFailure
            libdir <- libdirCandidates >>= pickLibdir >>= canonPath
            r <- try (nativeBackpackCompile libdir raw) :: IO (Either SomeException (Either String [((String, String), MstgModule)]))
            case r of
              Left e -> case fromException e :: Maybe ExitCode of
                Just _code -> exitFailure
                Nothing -> hPutStrLn stderr (show e) >> exitFailure
              Right (Left why) -> hPutStrLn stderr why >> exitFailure
              Right (Right captured) -> publishBackpackCompile ms recipe mOut mSnap rest captured
  _ -> Nothing

-- Note [Backpack concrete publication grouping]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Cross-unit references resolve only when the provider module's
-- metadata rides the same 'compileJvmArchiveWith' call: the boot
-- manifests never mask a miss for a sibling Backpack unit. A
-- per-unit jar is therefore built over the unit's transitive
-- dependency closure ('backpackClosureModules'), edges taken from
-- the captured modules' external, tycon and datacon identities
-- matched on exact @(unit, module)@. An external naming a captured
-- unit but a module that unit did not capture is a missing
-- transitive unit and refuses before any jar is built or written.
-- The -o run shape compiles every captured module together (the
-- whole pinned graph) and then goes through the ordinary runnable
-- packaging over the dispatch snapshot: a missing or misshapen
-- synthetic root refuses there, again before any write, so the
-- published file is a launchable jar with a real entry record,
-- never the raw user archive. Every output path is validated
-- before the first write, and publication rolls back every file
-- it wrote if a later write fails, so a failed run leaves no
-- partial success behind.
--
-- Both publish shapes run the bare-unit-name and missing-deps
-- checks before any compile or write, and the @-o@ entry module
-- is derived from the captured main unit ('backpackEntryModule'):
-- the main-unit module declaring the synthetic @:Main@ root when
-- exactly one does, else the sole main-unit module, else the
-- unique @Main@ among several -- never a guessed fallback name,
-- so a misshapen main unit refuses here naming the actual cause
-- instead of surfacing later as a root-less archive. Publication
-- is staged ('writeAllOrRollback'): every jar is written to a
-- temp file in its destination directory and renamed into place
-- only after all staging succeeds, so a failed run preserves
-- prior good artifacts byte-for-byte and leaves no partial set.
-- Publication only ever writes its own planned outputs: it never
-- deletes unowned files (jars included) in <stem>.out, which may
-- hold artifacts this run does not own. A genuinely
-- indefinite-only run captures no modules and publishes no jars
-- at all on the per-unit shape; on the -o shape the missing main
-- root refuses in 'backpackEntryModule' before any write, so no
-- empty executable is ever produced.
publishBackpackCompile :: [LM.Manifest] -> String -> Maybe String
                       -> Maybe ProductionJarSnapshot -> [String]
                       -> [((String, String), MstgModule)] -> IO ()
publishBackpackCompile ms recipe mOut mSnap flags captured = do
  let stem = take (length recipe - 4) recipe
      units = nub [u | ((u, _), _) <- captured]
  case filter (not . backpackBareName) units of
    (bad : _) -> refuseBackend ("backpackDispatch: captured unit id is not a bare name: " ++ bad) >> exitFailure
    [] -> pure ()
  case backpackMissingDeps captured of
    (bad : _) -> refuseBackend ("backpackDispatch: missing transitive Backpack module: " ++ bad) >> exitFailure
    [] -> pure ()
  case mOut of
    Just out -> case mSnap of
      Nothing -> refuseBackend "backpackDispatch: -o shape without a packaging snapshot (fail closed)" >> exitFailure
      Just snap0 -> do
        entryMod <- case backpackEntryModule captured of
          Left why -> refuseBackend ("backpackDispatch: " ++ why) >> exitFailure
          Right n -> pure n
        let snap = snap0 {pjsSpec = (pjsSpec snap0)
                          {ejsEntryModuleName = entryMod}}
            modules = map snd captured
        appJar <- compileJvmArchiveWith ms modules >>= eitherOrRefuse
        packaged <- eitherOrRefuse (packageProductionExecutableSnapshotWithPrimBounds
                                      (primBoundsVerdict flags) snap modules appJar)
        eitherOrRefuse (verifyArtifact TargetJvmJar packaged)
        writeAllOrRollback [(out, packaged)]
    Nothing -> do
      built <- mapM (\u -> do
                       jar <- compileJvmArchiveWith ms (backpackClosureModules captured u) >>= eitherOrRefuse
                       eitherOrRefuse (verifyArtifact TargetJvmJar jar)
                       pure (u, jar)) units
      createDirectoryIfMissing True (stem ++ ".out")
      writeAllOrRollback [(stem ++ ".out" </> (u ++ ".jar"), jar) | (u, jar) <- built]

-- | A captured unit id or shaped @-o@ name usable as one bare path
-- component: never empty, dotted, flag-led or separator-bearing.
backpackBareName :: String -> Bool
backpackBareName name = not (null name) && '/' `notElem` name
                        && '\\' `notElem` name && not ("-" `isPrefixOf` name)
                        && name /= "." && name /= ".."

-- | Identities a captured module references outside itself:
-- external binders plus tycon/datacon descriptors.
backpackRefIdents :: MstgModule -> [MstgIdent]
backpackRefIdents mm =
  [ident | MstgExternal ident _ _ _ _ _ <- mstgExternals mm]
  ++ [i | MstgTyCon ident cons <- mstgTyCons mm, i <- ident : map fst cons]
  ++ [i | MstgDataCon ident parent _ _ _ <- mstgDataCons mm
        , i <- [ident, parent]]

-- | Missing transitive modules: an external naming a captured
-- unit whose module that unit never captured. Externals naming no
-- captured unit belong to external packages and are settled by the
-- boot manifests during lowering, not here.
backpackMissingDeps :: [((String, String), MstgModule)] -> [String]
backpackMissingDeps captured =
  nub [u ++ "/" ++ m
       | (src, mm) <- captured
       , ident <- backpackRefIdents mm
       , Just u <- [miUnit ident]
       , Just m <- [miModule ident]
       , u `elem` [cu | ((cu, _), _) <- captured]
       , not ((u, m) `elem` map fst captured)
       , (u, m) /= fst (src, mm)]

-- | The @-o@ entry module, derived only from captured main-unit
-- modules: the unique main-unit module declaring the synthetic
-- @:Main@ root binder, else the sole main-unit module, else the
-- unique @Main@ among several. Zero main-unit modules, several
-- root declarations, or several modules with no @Main@ refuse
-- here naming the captured main modules -- never a guessed
-- fallback entry name. See Note [Backpack concrete publication
-- grouping].
backpackEntryModule :: [((String, String), MstgModule)] -> Either String String
backpackEntryModule captured =
  case rooted of
    [n] -> Right n
    _ : _ -> Left ("ambiguous Backpack entry: several main-unit modules "
                   ++ "declare the synthetic :Main root (" ++ unwords rooted
                   ++ "); refusing to guess the entry module")
    [] -> case mainNames of
            [n] -> Right n
            [] -> Left ("no modules captured for the main unit; "
                        ++ "refusing to guess the entry module")
            names | length (filter (== "Main") names) == 1 -> Right "Main"
                  | otherwise ->
                      Left ("main unit has no unique entry module (captured "
                            ++ "main modules: " ++ unwords names ++ "); "
                            ++ "refusing to guess the entry module")
  where
    mainCaptured = [(m, mm) | ((u, m), mm) <- captured, u == "main"]
    mainNames = [m | (m, _mm) <- mainCaptured]
    rooted = [m | (m, mm) <- mainCaptured, declaresSyntheticRoot mm]
    declaresSyntheticRoot mm =
      any (\b -> miUnit (binderIdent b) == Just "main"
                 && miModule (binderIdent b) == Just ":Main"
                 && miName (binderIdent b) == "main")
          [b | MBindGroup _rec binds <- mstgItems mm, MstgBind b _rhs <- binds]

-- | The captured modules one unit's jar must be built over: the
-- unit plus its transitive dependency closure, in captured order.
backpackClosureModules :: [((String, String), MstgModule)] -> String -> [MstgModule]
backpackClosureModules captured start =
  [mm | ((u, _), mm) <- captured, u `elem` closure]
  where
    closure = go [] [start]
    go seen [] = seen
    go seen (u : todo)
      | u `elem` seen = go seen todo
      | otherwise = go (u : seen) (todo ++ [v | (w, v) <- edges, w == u])
    edges = nub [(u1, u2)
                 | ((u1, _), mm) <- captured
                 , ident <- backpackRefIdents mm
                 , Just u2 <- [miUnit ident]
                 , Just m2 <- [miModule ident]
                 , (u2, m2) `elem` map fst captured]

-- | Publish planned files atomically: stage every file to a temp
-- file in its destination directory first, then rename all staged
-- files into place. A staging failure deletes the temps and
-- leaves every prior destination byte-for-byte intact (nothing
-- was truncated); a rename failure restores each destination's
-- staged prior bytes (or removes destinations that did not exist
-- before this call) and deletes remaining temps, then refuses --
-- so no partial success and no destroyed prior good artifact
-- survives a failed publication. Mirrors the temp+rename shape of
-- 'publishImplicitJar'.
writeAllOrRollback :: [(FilePath, B.ByteString)] -> IO ()
writeAllOrRollback planned = do
  stagedR <- try (stageBackpackWrites planned []) ::
               IO (Either SomeException [(FilePath, FilePath, Maybe B.ByteString)])
  staged <- case stagedR of
    Left e -> refuseBackend ("backpackDispatch: cannot publish artifacts "
                             ++ "(staging failed; prior artifacts preserved): "
                             ++ show e) >> exitFailure
    Right s -> pure s
  renamedR <- try (mapM_ (\(dest, tmp, _prior) -> renameFile tmp dest) staged) ::
                IO (Either SomeException ())
  case renamedR of
    Right () -> pure ()
    Left e -> do
      rollbackBackpackWrites staged
      refuseBackend ("backpackDispatch: cannot publish artifacts "
                     ++ "(rename failed; prior artifacts restored): "
                     ++ show e) >> exitFailure

-- | Stage planned writes in order to temp files beside their
-- destinations, remembering each destination's prior bytes so a
-- failed rename can restore them. On any staging failure, delete
-- the temps staged so far and rethrow; destinations are untouched.
stageBackpackWrites :: [(FilePath, B.ByteString)]
                    -> [(FilePath, FilePath, Maybe B.ByteString)]
                    -> IO [(FilePath, FilePath, Maybe B.ByteString)]
stageBackpackWrites [] acc = pure (reverse acc)
stageBackpackWrites ((path, bytes) : rest) acc = do
  r <- try (stageOneBackpackWrite path bytes) ::
         IO (Either SomeException (FilePath, Maybe B.ByteString))
  case r of
    Left e -> do
      mapM_ (\(_dest, tmp, _prior) -> ignoreIO (removeFile tmp)) acc
      throwIO e
    Right (tmp, prior) -> stageBackpackWrites rest ((path, tmp, prior) : acc)

stageOneBackpackWrite :: FilePath -> B.ByteString -> IO (FilePath, Maybe B.ByteString)
stageOneBackpackWrite path bytes = do
  isDir <- doesDirectoryExist path
  when isDir $ ioError (userError ("publish target is a directory: " ++ path))
  exists <- doesFileExist path
  prior <- if exists then Just <$> B.readFile path else pure Nothing
  (tmp, h) <- openBinaryTempFile (takeDirectory path) ".ghc-backpack"
  r <- try (B.hPut h bytes >> hClose h) :: IO (Either SomeException ())
  case r of
    Left e -> do
      _ <- try (hClose h) :: IO (Either IOException ())
      _ <- try (removeFile tmp) :: IO (Either IOException ())
      throwIO e
    Right () -> pure (tmp, prior)

rollbackBackpackWrites :: [(FilePath, FilePath, Maybe B.ByteString)] -> IO ()
rollbackBackpackWrites staged = mapM_ step staged
  where
    step (dest, tmp, prior) = do
      ignoreIO (removeFile tmp)
      case prior of
        Nothing -> ignoreIO (removeFile dest)
        Just bytes -> ignoreIO (restoreBackpackDest dest bytes)

restoreBackpackDest :: FilePath -> B.ByteString -> IO ()
restoreBackpackDest dest bytes = do
  (tmp, h) <- openBinaryTempFile (takeDirectory dest) ".ghc-backpack-restore"
  B.hPut h bytes
  hClose h
  renameFile tmp dest

ignoreIO :: IO () -> IO ()
ignoreIO act = do
  _ <- try act :: IO (Either SomeException ())
  pure ()

-- | Approved-token grammar for the concrete Backpack door (pure,
-- total): the typecheck grammar minus @-fno-code@ (refused), plus
-- at most one bare @-o <out>@ pair and no backend selector.
validateBackpackCompileRest :: String -> [String] -> Either String (Maybe String)
validateBackpackCompileRest recipe = go Nothing
  where
    stem = take (length recipe - 4) recipe
    refuse a = Left ("backpackDispatch: unsupported flag for the "
                     ++ "production --backpack compile door: " ++ a)
    go mOut [] = Right mOut
    go _ ("-fno-code" : _) = refuse "-fno-code"
    go (Just _) ("-o" : _) = refuse "-o"
    go Nothing ("-o" : v : rest)
      | backpackBareName v && v /= recipe && v /= stem ++ ".out"
        && not (".bkp" `isSuffixOf` v) = go (Just v) rest
      | otherwise = refuse "-o"
    go _ ["-o"] = refuse "-o"
    go mOut ("-fwrite-interface" : rest) = go mOut rest
    go mOut ("-outputdir" : v : rest)
      | v == stem ++ ".out" = go mOut rest
      | otherwise = refuse "-outputdir"
    go _ ["-outputdir"] = refuse "-outputdir"
    go mOut ("-package" : v : rest)
      | validPkgName v = go mOut rest
      | otherwise = refuse "-package"
    go _ ["-package"] = refuse "-package"
    go mOut ("-dinline-check" : v : rest)
      | validCheckOperand v = go mOut rest
    go mOut ("-drule-check" : v : rest)
      | validCheckOperand v = go mOut rest
    go _ ("-dinline-check" : _) = refuse "-dinline-check"
    go _ ("-drule-check" : _) = refuse "-drule-check"
    go mOut (a : rest)
      | a `elem` ["-fobject-code", "-fbyte-code", "-fasm", "-fllvm", "-fcmm-code", "-fcode"] = refuse a
      | a `elem` ["-O", "-O0", "-O1", "-O2", "-hide-all-packages"] = go mOut rest
      | Just v <- stripPrefix "-package=" a
      , validPkgName v = go mOut rest
      | a `elem` ["-v", "-v1", "-v2", "-v3"] = refuse a
      | Just _ <- stripPrefix "-rtsopts=" a = refuse a
      | backpackFrontendFlag a = go mOut rest
      | otherwise = refuse a

-- | Approved-token grammar for the Backpack door (pure, total).
-- Mirrors @unified_testsuite_argv._production_backpack_argv@.
validateBackpackRest :: String -> [String] -> Either String ()
validateBackpackRest recipe = go
  where
    stem = take (length recipe - 4) recipe
    refuse a = Left ("backpackDispatch: unsupported flag for the "
                     ++ "production --backpack door: " ++ a)
    go [] = Right ()
    go ("-fno-code" : rest) = go rest
    go ("-fwrite-interface" : rest) = go rest
    go ("-outputdir" : v : rest)
      | v == stem ++ ".out" = go rest
      | otherwise = refuse "-outputdir"
    go ["-outputdir"] = refuse "-outputdir"
    go ("-package" : v : rest)
      | validPkgName v = go rest
      | otherwise = refuse "-package"
    go ["-package"] = refuse "-package"
    -- See Note [diag218 SepArg check operands]: verbatim pair only.
    go ("-dinline-check" : v : rest)
      | validCheckOperand v = go rest
    go ("-drule-check" : v : rest)
      | validCheckOperand v = go rest
    go ("-dinline-check" : _) = refuse "-dinline-check"
    go ("-drule-check" : _) = refuse "-drule-check"
    go (a : rest)
      | a `elem` ["-O", "-O0", "-O1", "-O2", "-hide-all-packages"] = go rest
      | Just v <- stripPrefix "-package=" a
      , validPkgName v = go rest
      -- Verbosity levels above 0 ride the --make door only; the
      -- Backpack door keeps its previous grammar (mirrors the
      -- Python lane, which refuses them there).
      | a `elem` ["-v", "-v1", "-v2", "-v3"] = refuse a
      -- See Note [rtsopt150 malformed joined -rtsopts mode
      -- diagnostic]: joined -rtsopts modes keep refusing on the
      -- Backpack door (bare -rtsopts still rides via frontendFlag's
      -- exact list).
      | Just _ <- stripPrefix "-rtsopts=" a = refuse a
      | backpackFrontendFlag a = go rest
      | otherwise = refuse a

-- | Backpack-door narrowing of 'frontendFlag': @-X@ tokens are
-- admitted only by deny-by-default positive selection
-- ('backpackCliExtensionFlag' from NativeSession), and @-cpp@
-- (which would invoke the C preprocessor) refuses. All other
-- doors keep the broad 'frontendFlag' vocabulary unchanged;
-- 'nativeBackpackTypecheck' re-validates the effective parsed
-- session before 'doBackpack' as a backstop.
-- See Note [Backpack effective session gate] (NativeSession).
backpackFrontendFlag :: String -> Bool
backpackFrontendFlag a
  | "-X" `isPrefixOf` a = backpackCliExtensionFlag a
  | a == "-cpp" = False
  | "-D" `isPrefixOf` a || "-U" `isPrefixOf` a = False
  | otherwise = frontendFlag a

-- Note [Goal 0037 --run production door]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @ghc --run [-ignore-dot-ghci] [-iDIR]... [source options] INPUT.hs...
-- [-- ARG...]@ is a standalone CLI mode routed before 'nativeRequest':
-- it compiles through the exact verified production boot-jar app door
-- ('makeMain' with @--make --target=jvm --rts-abi=production --boot-jar
-- BOOT --entry main -o JAR@, capture in executable mode, no native
-- code/link) and then executes the packaged jar as a guest subprocess
-- (@$JAVA_HOME/bin/java -jar JAR ARG...@, argv form only, no shell),
-- inheriting stdio and the enclosing sandbox, propagating the guest
-- exit status. Guest code is never loaded or evaluated in the host
-- process: no native compilation, no BCO\/interpreter evaluation, no
-- @--interactive@\/@-e@ door is faked. The boot jar is the actual
-- installed sibling @ROOT/boot.jar@ of the validated installed layout
-- ('runBootJar'; a development build refuses). Java comes only from
-- the configured @JAVA_HOME@ naming an absolute JDK 25 home (release
-- @JAVA_VERSION@ major 25); @PATH@ is never consulted. The jar lives
-- in a private @mkdtemp@ directory under the temporary directory and
-- is removed by the 'bracket' on normal and exceptional unwind (a
-- host killed outright cannot run the cleanup; no stronger claim
-- is made). A temp-directory failure is a clean refusal with no
-- stdout bytes and no fallback: the directory is never relocated
-- into the working directory or anywhere else the caller's sandbox
-- did not already permit. The guest runs under
-- 'withCreateProcess' (cleanup on exceptions), inheriting stdio
-- and the current directory (never a guest-chosen @chdir@). No new
-- process group is created and nothing is detached: the guest
-- stays in the host's process group, so an outer harness timeout
-- owns host and guest alike; this door imposes no runtime limit
-- of its own. The guest environment is the minimal allowlist in
-- 'guestEnvAllowlist' ('allowlistedGuestEnv'), never a denylist.
-- Only the source options 'parseRunOpts' admits are forwarded
-- (include dirs, optimization level, the narrow 'runFrontendFlag'
-- allowlist, package selection, @-j@); output,
-- backend\/target and entry selection, interactive\/eval\/native
-- modes, dumps, tool options and any non-@.hs@\/@.lhs@ positional
-- refuse before capture with no stdout bytes. @-ignore-dot-ghci@ is
-- honoured by never reading a dot-ghci file on this door. Everything
-- after the first @--@ is program argv verbatim: the guest launch
-- inserts JarMain's literal @--RTS@ stop-consuming sentinel before
-- the guest argv ('runGuestJava'; in @RtsFlags.parse@ a @--RTS@
-- token passes every remaining token through unadded), so guest
-- @+RTS@\/@-RTS@\/@--RTS@\/@--@ tokens stay literal instead of being
-- consumed as an RTS bracket, including @\@file@ tokens,
-- compiler-looking switches and empty tokens: 'expandModeArgs'
-- expands response files only in the compiler portion before that
-- @--@, and only once the argv is known to be the @--run@ door
-- (raw first token, or first expanded token from a leading
-- response file), so a guest @\@missing@ can neither inject
-- tokens nor fail here.
-- @--info@ retains the host frontend capabilities. The JVM target
-- still has no interactive evaluator.
-- Pinned @ghc/Main.hs@ @main'@ defaults @DoRun@ verbosity to 0
-- before @parseDynamicFlags@, so an explicit @-v@ restates it while
-- @--make@ defaults to 1: the synthesised @--make@ argv above
-- therefore carries @-v0@ ahead of the forwarded user options.
-- In the @--make@ link lane that token lands in
-- 'ccFrontendFlags', after the lane's prepended @-v1@ and before
-- any explicit user @-v@, so @-v0@ silences the @Compiling@
-- progress herald exactly as pinned @--run@ does, an explicit
-- level still wins last, and ordinary user @--make@ (which
-- synthesises nothing) keeps its @-v1@ progress. Verbosity 0 is
-- errors and warnings only (pinned Note [Verbosity levels]), so
-- diagnostics are never filtered here.

runDispatch :: Maybe FilePath -> [String] -> Maybe (IO ())
runDispatch mroot got@("--run" : _) = Just (runMain mroot got)
runDispatch _mroot _got = Nothing

runMain :: Maybe FilePath -> [String] -> IO ()
runMain mroot raw = do
  (opts, inputs, progArgs) <- eitherOrRefuse (parseRunOpts raw)
  boot <- runBootJar mroot >>= eitherOrRefuse
  java <- runJavaTool >>= eitherOrRefuse
  rTmp <- try (getTemporaryDirectory >>= \root -> mkdtemp (root </> "ghc-run-"))
            :: IO (Either IOException FilePath)
  case rTmp of
    Left e -> refuseBackend ("--run: cannot create private temp directory: "
                ++ show e) >> exitFailure
    Right tmpdir -> bracket (pure tmpdir)
      (\dir -> (try (removePathForcibly dir) :: IO (Either IOException ())) >> pure ())
      $ \dir -> do
        let jar = dir </> "run.jar"
            synth = [ "--make", "--target=jvm", "--rts-abi=production"
                    , "--boot-jar", boot, "--entry", "main", "-o", jar
                    , "-v0" ]
                    ++ opts ++ inputs
        makeMain mroot synth
        r <- try (runGuestJava java jar progArgs) :: IO (Either IOException ExitCode)
        case r of
          Left e -> refuseBackend ("--run: cannot execute guest jar with "
                      ++ java ++ ": " ++ show e) >> exitFailure
          Right ExitSuccess -> pure ()
          Right code@(ExitFailure _n) -> exitWith code

runGuestJava :: FilePath -> FilePath -> [String] -> IO ExitCode
runGuestJava java jar progArgs = do
  environ <- allowlistedGuestEnv
  -- The literal @--RTS@ sentinel is JarMain's stop-consuming token
  -- (@RtsFlags.parse@ passes every token after it through verbatim),
  -- so guest @+RTS@\/@-RTS@\/@--RTS@\/@--@ argv stays literal, as
  -- pinned @doRun@'s @withArgs@ delivers it. No 'createGroup' and
  -- no detach: the guest stays in this host's process group for
  -- the outer harness timeout to own.
  let cp = (Process.proc java ("-jar" : jar : "--RTS" : progArgs))
             { Process.env = Just environ }
  Process.withCreateProcess cp $ \_ _ _ ph -> Process.waitForProcess ph

-- | The complete guest environment allowlist. Only these documented
-- names cross from the host: @PATH@ (guest subprocess lookup),
-- @HOME@, @LANG@\/@LC_ALL@\/@LC_CTYPE@ and @TZ@ (addressed user and
-- locale state), @TMPDIR@ (the JVM temp directory), and @JAVA_HOME@
-- (the JDK 25 home already validated by 'runJavaTool', the one JVM
-- asset pointer the guest needs). Everything else is dropped by
-- construction -- no denylist or substring filter: there is no
-- @GHC_JVM_APP_JAR@ for @JarMain.resolveAppJar@ to prefer over the
-- just-compiled jar, no @GHCRTS@ for @RtsFlags.applyEnv@ to apply,
-- no @JAVA_TOOL_OPTIONS@-family launcher injection, no installed
-- @GHC_JVM_*@ layout variables this host set at startup, and no
-- credential or arbitrary host variables. Guest @lookupEnv@ of any
-- other name returns @Nothing@; that is the documented trade of
-- this door (a pinned compiled program would inherit the shell
-- environment, but the @--run@ guest is a sandboxed subprocess).
allowlistedGuestEnv :: IO [(String, String)]
allowlistedGuestEnv = do
  environ <- getEnvironment
  pure [kv | kv@(name, _val) <- environ, name `elem` guestEnvAllowlist]

guestEnvAllowlist :: [String]
guestEnvAllowlist =
  [ "PATH", "HOME", "LANG", "LC_ALL", "LC_CTYPE", "TZ", "TMPDIR"
  , "JAVA_HOME" ]

runBootJar :: Maybe FilePath -> IO (Either String FilePath)
runBootJar Nothing = pure (Left ("--run needs an installed unified ghc "
  ++ "layout: no sibling boot.jar (the boot jar is discovered at the "
  ++ "installed ROOT/boot.jar beside libexec/ghc-jvm)"))
runBootJar (Just root) = do
  let boot = root </> "boot.jar"
  ok <- doesFileExist boot
  pure (if ok then Right boot
              else Left ("--run: installed sibling boot jar not found: " ++ boot))

runJavaTool :: IO (Either String FilePath)
runJavaTool = do
  mjh <- lookupEnv "JAVA_HOME"
  case mjh of
    Nothing -> pure (Left ("--run: JAVA_HOME is not set "
                ++ "(want the configured JDK 25 home)"))
    Just home
      | null home -> pure (Left ("--run: JAVA_HOME is empty "
                      ++ "(want the configured JDK 25 home)"))
      | not (isAbsolute home) -> pure (Left ("--run: JAVA_HOME must be an "
                      ++ "absolute JDK home: " ++ home))
      | otherwise -> do
          let java = home </> "bin" </> "java"
              release = home </> "release"
          je <- doesFileExist java
          if not je
            then pure (Left ("--run: JAVA_HOME java executable not found: " ++ java))
            else do
              r <- try (B.readFile release) :: IO (Either SomeException B.ByteString)
              case r of
                Left e -> pure (Left ("--run: cannot read JDK release file "
                                ++ release ++ ": " ++ show e))
                Right bs -> case utf8ToString bs of
                  Left e -> pure (Left ("--run: " ++ release ++ ": " ++ e))
                  Right txt -> case jdkVersionMajor txt of
                    Just "25" -> pure (Right java)
                    Just other -> pure (Left ("--run: JAVA_HOME must be JDK 25, "
                      ++ "found JAVA_VERSION major " ++ other ++ ": " ++ home))
                    Nothing -> pure (Left ("--run: JDK release file has no "
                      ++ "JAVA_VERSION: " ++ release))

jdkVersionMajor :: String -> Maybe String
jdkVersionMajor txt = case [v | line <- lines txt
                              , Just v <- [stripPrefix "JAVA_VERSION=" line]] of
  (v : _rest) -> case takeWhile isDigit (dropWhile (== '"') v) of
                   [] -> Nothing
                   ds -> Just ds
  [] -> Nothing

-- | Narrow frontend allowlist for the @--run@ door: language
-- extensions, warning controls, and the diagnostic-shaping flags
-- from 'frontendFlag' that neither dump, write output files, nor
-- select a mode. Deliberately NOT the broad 'frontendFlag': dump
-- flags (@-ddump*@), @-rtsopts@ in every spelling, @-haddock@ and
-- the ide-info writers refuse here (see 'parseRunOpts'), as do
-- output flags (@-o@, @-odir@, @-hidir@, @-outputdir@) and every
-- other unlisted switch via the @-@ guard before @.hs@ inputs.
runFrontendFlag :: String -> Bool
runFrontendFlag a = ("-X" `isPrefixOf` a && length a > 2)
                 || isWarningFlag a
                 || a `elem` [ "-fdicts-strict", "-fspec-constr", "-flate-dmd-anal"
                             , "-funbox-small-strict-fields"
                             , "-fprint-explicit-foralls", "-fno-print-explicit-foralls"
                             , "-fprint-explicit-coercions", "-fno-print-explicit-coercions"
                             , "-fignore-asserts", "-fno-ignore-asserts"
                             , "-fpolymorphic-specialisation", "-fno-polymorphic-specialisation"
                             , "-fforce-recomp", "-fno-force-recomp"
                             , "-fhide-source-paths", "-fno-hide-source-paths"
                             , "-fcheck-prim-bounds", "-fno-check-prim-bounds"
                             , "-fdiagnostics-show-caret", "-fprint-explicit-kinds"
                             , "-fprint-typechecker-elaboration", "-fdefer-type-errors"
                             , "-fno-max-valid-hole-fits", "-fno-show-error-context"
                             , "-dsuppress-unfoldings", "-dsuppress-all", "-dsuppress-uniques"
                             , "-dno-typeable-binds"
                             , "-dcore-lint", "-dstg-lint", "-dcmm-lint"
                             , "-fno-dump-with-ways", "-no-user-package-db"
                             , "-fno-warn-missed-specialisations"
                             , "-fshow-warning-groups"
                             , "-fdiagnostics-color=never"
                             , "-fno-diagnostics-show-caret"
                             , "-fprint-error-index-links=never"
                             , "-Werror=compat", "-dno-debug-output"
                             , "-v0", "-v", "-v1", "-v2", "-v3", "-w" ]

-- | Parser for the @--run@ door (pure, total). Returns the forwarded
-- source options (in argv order), the @.hs@\/@.lhs@ roots, and the
-- program argv after the first @--@. See Note [Goal 0037 --run
-- production door].
parseRunOpts :: [String] -> Either String ([String], [FilePath], [String])
parseRunOpts raw =
  let (pre, rest) = break (== "--") raw
      progArgs = case rest of
                   [] -> []
                   (_sep : ars) -> ars
  in case pre of
       ("--run" : tokens) -> do
         (opts, inputs) <- go [] [] tokens
         if null inputs
           then Left "--run: no input sources (want at least one .hs/.lhs root)"
           else Right (opts, inputs, progArgs)
       _other -> Left "--run: missing --run mode flag"
  where
    refuse a = Left ("--run: unsupported flag: " ++ a)
    go optsRev inputsRev [] = Right (reverse optsRev, reverse inputsRev)
    go optsRev inputsRev ("-ignore-dot-ghci" : rest) =
      go optsRev inputsRev rest
    go optsRev inputsRev ("-i" : rest) = case rest of
      (v : more)
        | not (null v) && not ("-" `isPrefixOf` v) ->
            go (("-i" ++ v) : optsRev) inputsRev more
      _other -> Left "missing argument to flag -i"
    go optsRev inputsRev ("-package-db" : rest) = pairOpt "-package-db" rest
      (\v more -> go (v : "-package-db" : optsRev) inputsRev more)
    go optsRev inputsRev ("--package-db" : rest) = pairOpt "-package-db" rest
      (\v more -> go (v : "--package-db" : optsRev) inputsRev more)
    go optsRev inputsRev ("-package" : rest) = pairOpt "-package" rest
      (\v more -> if validPkgName v
                    then go (v : "-package" : optsRev) inputsRev more
                    else Left ("invalid package name for flag -package: " ++ v))
    go optsRev inputsRev ("--package" : rest) = pairOpt "-package" rest
      (\v more -> if validPkgName v
                    then go (v : "--package" : optsRev) inputsRev more
                    else Left ("invalid package name for flag -package: " ++ v))
    go optsRev inputsRev (a : rest)
      | null a = Left "--run: empty operand"
      | "-ddump" `isPrefixOf` a || "--ddump" `isPrefixOf` a
        || "-rtsopts" `isPrefixOf` a || "--rtsopts" `isPrefixOf` a = refuse a
      | "-ignore" `isPrefixOf` a = refuse a
      | Just (kind, mv) <- pkgFlagOf a = case (kind, mv) of
          ("db", Just v) | not (null v) -> go (a : optsRev) inputsRev rest
          ("pkg", Just v) | validPkgName v -> go (a : optsRev) inputsRev rest
          ("hide", Nothing) -> go (a : optsRev) inputsRev rest
          ("hide", Just v) -> Left ("-hide-all-packages takes no argument: " ++ v)
          _other -> refuse a
      | Just pv <- parallelJobsOf a = case pv of
          Left why -> Left why
          Right _n -> go (a : optsRev) inputsRev rest
      | isOptFlagLike a = case optFlagLevel a of
          Left why -> Left why
          Right _lvl -> go (a : optsRev) inputsRev rest
      | "-i" `isPrefixOf` a = go (a : optsRev) inputsRev rest
      | runFrontendFlag a = go (a : optsRev) inputsRev rest
      | "-" `isPrefixOf` a = refuse a
      | isHsInput a = go optsRev (a : inputsRev) rest
      | otherwise = Left ("--run: roots must be .hs/.lhs sources: " ++ a)
    pairOpt flag rest k = case rest of
      (v : more)
        | not (null v) && not ("-" `isPrefixOf` v) -> k v more
      _other -> Left ("missing argument to flag " ++ flag)

-- Note [Cabal compiler queries]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Cabal probes the compiler with package environments disabled. Use
-- the linked GHC library's settings and target, including tool paths.
-- Keep the unified-driver metadata as additional key/value pairs so
-- the complete --info result still parses as GHC's [(String,String)].
compilerQuery :: [String] -> Maybe (IO ())
compilerQuery ("-package-env=-" : flag : rest)
  | all (`elem` ["-hide-all-packages", "-O", "-O0", "-O1", "-O2"]) rest = compilerQuery [flag]
compilerQuery [flag] = case flag of
  "--supported-languages" -> Just languages
  "--supported-extensions" -> Just languages
  "--show-options" -> Just (mapM_ putStrLn (flagsForCompletion False))
  "--print-global-package-db" -> Just (withFlags (putStrLn . globalPackageDatabasePath))
  "--print-libdir" -> Just printLibdirMain
  "--numeric-version" -> Just (putStrLn ghcNumericVersion)
  "-V" -> Just (putStrLn ("The Glorious Glasgow Haskell Compilation System, version " ++ ghcNumericVersion))
  "--info" -> Just $ withFlags $ \df ->
    print (compilerInfo df ++ [("Unified driver", intercalate " | " infoLines)])
  _ -> Nothing
  where
    -- See Note [Cabal compiler queries].
    languages = withFlags (mapM_ putStrLn . supportedLanguagesAndExtensions . platformArchOS . targetPlatform)
    withFlags action = do
      libdir <- libdirCandidates >>= pickLibdir >>= canonPath
      df <- Ghc.runGhc (Just libdir) Ghc.getSessionDynFlags
      action df
compilerQuery _ = Nothing
#endif

-- Note [Prim-bounds marker verdict]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Both spellings ride 'frontendFlag' (and, on the @--run@ door,
-- 'runFrontendFlag') verbatim and in argv order into
-- @ccFrontendFlags@, so the pinned frontend's own parse validates
-- them and applies them last-wins exactly as upstream. The
-- executable-packaging verdict is the same last-wins fold over
-- that recorded list -- never an @elem@ probe, which would arm
-- the marker after a later @-fno-check-prim-bounds@. Only the
-- boot-app executable doors (single-file and @--make@, the latter
-- being what @--run@ synthesizes) consume the verdict, baking
-- the existing @JarMain@ marker row through
-- 'JvmProductionExecutable' (See Note [In-JAR prim-bounds marker
-- row] there); library\/compile-only doors and the serialized
-- pipe door package nothing executable and stay marker-free, so
-- the typecheck-only @-fno-code@ lane never contradicts an
-- executable marker -- the flag there is GHC-validated frontend
-- state only, exactly like every other 'frontendFlag' toggle.
-- Per-source @OPTIONS_GHC@ pragmas are not folded (the retired
-- split lane read argv only, alike here); the argv verdict is
-- the contract. The fold is unconditional (its call sites are):
-- it has no >= 9.14 dependency, so < 9.14 builds keep it in scope.
primBoundsVerdict :: [String] -> Bool
primBoundsVerdict = foldl step False
  where
    step _ "-fcheck-prim-bounds" = True
    step _ "-fno-check-prim-bounds" = False
    step acc _other = acc

infoLines :: [String]
infoLines =
  [ ghcdVersion
  , "backends: " ++ intercalate " " backendNames
  , "modes: --daemon --lsp --dap --mcp --version --numeric-version --print-libdir --health --info --help --self-check --backend --target --list-backends --list-targets --dump-bmstg --emit-bmstg --dump-mstg --emit-mstg -ddump-mstg -ddump-stg-final --from-mstg --from-bmstg --to-target --ghc-libdir --jstg-out --discover-sources --make -c --boot-archive --boot-jar --rts-abi=bridge|production -main-is -j -dynamic-too -haddock-opts -ddump-hi -i -O0 -O1 -O2 --opt-mstg -odir -hidir -package-db -package -hide-all-packages -dcore-lint -dstg-lint -dcmm-lint -fno-dump-with-ways -no-user-package-db -rtsopts -fno-warn-missed-specialisations -fshow-warning-groups -fdiagnostics-color=never -fno-diagnostics-show-caret -fprint-error-index-links=never -Werror=compat -dno-debug-output --show-iface --abi-hash"
  , "os: " ++ SI.os
  , "arch: " ++ SI.arch
  , "build: cabal in-process (macOS/Linux)"
  ]

-- Note [W274 exe:ghc --numeric-version/--print-libdir probes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC-compatible identity probes, served in-process as exact
-- singletons like @--version@\/@--info@: @--numeric-version@ prints
-- the linked frontend's 'cProjectVersion' (byte-identical to the
-- pinned @ghc --numeric-version@). @--print-libdir@ prints the
-- pinned frontend library directory, discovered in-process with
-- no external process ('libdirCandidates'): the
-- @GHC_JVM_GHC_LIBDIR@ override, else the @ghc@ found on @PATH@
-- (its bindir's @../lib/ghc-<version>\/lib@, never invoked), else
-- exe-relative. The first candidate holding a @settings@ file
-- wins; with none (a cabal store layout) the exe-relative
-- candidate is printed. Any extra operand, @=@ form, or
-- single-dash spelling refuses fail-closed through the shared
-- daemon classifier, matching upstream @ghc@. See Note
-- [Unified exe:ghc surface].

-- | Numeric version of the linked pinned GHC frontend.
ghcNumericVersion :: String
ghcNumericVersion = cProjectVersion

canonPath :: FilePath -> IO FilePath
canonPath p = do
  r <- try (canonicalizePath p) :: IO (Either SomeException FilePath)
  pure (either (const p) id r)

libdirForBindir :: FilePath -> FilePath
libdirForBindir bindir =
  normalise (bindir </> ".." </> "lib" </> ("ghc-" ++ ghcNumericVersion) </> "lib")

-- | Libdir candidates in preference order. See Note above.
libdirCandidates :: IO [FilePath]
libdirCandidates = do
  envDir <- lookupEnv "GHC_JVM_GHC_LIBDIR"
  exe <- getExecutablePath >>= canonPath
  pathVar <- lookupEnv "PATH"
  pathGhc <- mapM pathCandidate (maybe [] splitSearchPath pathVar)
  pure ([d | Just d <- [envDir], not (null d)]
        ++ pathGhc ++ [libdirForBindir (takeDirectory exe)])
  where
    pathCandidate dir = do
      let exeP = dir </> "ghc"
      exists <- doesFileExist exeP
      if exists
        then do real <- canonPath exeP; pure (libdirForBindir (takeDirectory real))
        else pure (libdirForBindir dir)

pickLibdir :: [FilePath] -> IO FilePath
pickLibdir [] = pure (libdirForBindir ".")
pickLibdir cs = go cs
  where
    -- First candidate holding @settings@ wins; otherwise the last
    -- (exe-relative, always absolute) candidate: total, never refuses.
    -- The fallback reads the candidate head through 'reverse' pattern
    -- matching, never the partial Prelude @last@ (INV-QUAL-004): the
    -- non-emptiness precondition of @last cs@ lived only in the outer
    -- branch above, one edit away from an @errorEmptyList@ crash.
    go [] = case reverse cs of
      (fallback : _rest) -> pure fallback
      [] -> pure (libdirForBindir ".")
    go (c : rest) = do
      ok <- doesFileExist (c </> "settings")
      if ok then pure c else go rest

-- | @--print-libdir@: the pinned frontend's library directory.
printLibdirMain :: IO ()
printLibdirMain = libdirCandidates >>= pickLibdir >>= canonPath >>= putStrLn

-- | Host NCG triple for this build (macOS vs Linux), e.g.
-- @aarch64-apple-darwin@ or @aarch64-unknown-linux@.
ncgTriple :: String
ncgTriple = case SI.os of
  "darwin" -> SI.arch ++ "-apple-darwin"
  "linux" -> SI.arch ++ "-unknown-linux"
  _other -> SI.arch ++ "-unknown-" ++ SI.os

-- | Backend registry in canonical dispatch order: name, target, out-kind.
backendRegistry :: [(String, String, String)]
backendRegistry =
  [ ("ncg", ncgTriple, "native")
  , ("llvm", "llvm-bitcode", "bc")
  , ("jvm", "jvm-unknown-java25", "jar")
  , ("clr", "clr-unknown-clr10", "dll")
  , ("wasmgc", "wasm32-unknown-wasmgc", "wasm")
  ]

backendLine :: (String, String, String) -> String
backendLine (name, triple, kind) = name ++ "  " ++ triple ++ "  " ++ kind

-- Note [W275 unified target dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- One dispatch for every compile door of @exe:ghc@: 'resolveCompileTarget'
-- (@--target=@\/@--backend=@ compile, @--make@) and 'resolvePipeTarget'
-- (@--to-target=@ pipe stage) first canonicalise through
-- 'canonicalBackend' (the shared 'GHC.Driver.Daemon' vocabulary, so the
-- registry probe, the compile doors and the resident qualifier accept
-- exactly the same spellings), then hand the canonical alias to the
-- in-process pipeline ('parseTargets'\/'parsePipeTarget'). @ncg@ has no
-- pipeline spelling of its own: it resolves to 'hostNativeTargetName',
-- the host's native 'MultiTarget'. Spellings the daemon does not know
-- fall through to the pipeline table verbatim, so concrete target
-- names (@arm64-macho@, @x86_64-elf@, ...) keep working and unknown
-- names still refuse fail-closed. No external compiler is invoked.
-- See Note [W275 unified target dispatch] in 'GHC.Driver.Daemon' and
-- See Note [Unified multi-target / pipe dispatch].

-- | Pipeline spelling of the host native target for @ncg@: darwin
-- aarch64 Mach-O, linux aarch64\/x86_64 ELF. Any other host falls back
-- to @x86_64-elf@ (no x86_64 Mach-O 'MultiTarget' exists; the artifact
-- is a cross target, still structurally verified before emission).
hostNativeTargetName :: String
hostNativeTargetName = case (SI.os, SI.arch) of
  ("darwin", "aarch64") -> "arm64-macho"
  ("linux", "aarch64") -> "arm64-elf"
  _other -> "x86_64-elf"

-- | Resolve a compile-door target spelling to pipeline targets.
-- See Note [W275 unified target dispatch].
resolveCompileTarget :: String -> Either String [MultiTarget]
resolveCompileTarget "all" = parseTargets "all"
resolveCompileTarget name = case canonicalBackend name of
  Just "ncg" -> parseTargets hostNativeTargetName
  Just canon -> parseTargets canon
  Nothing -> parseTargets name

-- | Resolve the accumulated repeated @--target@ spellings of the
-- @--make@ door to pipeline targets (one invocation, many artifacts).
-- See Note [W279 repeated --target accumulation].
resolveMakeTargets :: [String] -> Either String [MultiTarget]
resolveMakeTargets spellings = do
  canons <- accumulateTargetSpellings spellings
  resolved <- concat <$> mapM resolveCompileTarget canons
  _validated <- validateTargetRequest resolved
  pure resolved
-- The accumulation above deduplicates canonical *spellings*
-- (@jvm25@ collapses onto @jvm@), but two distinct spellings can
-- still resolve onto one leg (@jvm@ and @jvm-jar@, @ncg@ and the host
-- native name, @llvm@ and @llvm-bc@): those duplicates used to flow
-- into the compile and refuse late (or worse, emit twice) with no
-- leg named. Validating the *resolved* legs through the pipeline
-- boundary refuses them here, naming the leg. Request order is
-- preserved for the caller (the pipeline canonicalizes emission
-- order itself); only the verdict is taken from the boundary.
-- See Note [W296 Strict Resolved Target Request].

-- | Resolve a @--to-target=@ spelling to exactly one pipeline target.
-- See Note [W275 unified target dispatch].
resolvePipeTarget :: String -> Either String MultiTarget
resolvePipeTarget name = case canonicalBackend name of
  Just "ncg" -> case parseTargets hostNativeTargetName of
    Right [t] -> Right t
    Right _targets -> Left "--to-target=ncg refused: host native spelling is not one target"
    Left err -> Left err
  Just canon -> parsePipeTarget canon
  Nothing -> parsePipeTarget name

-- | (flag, value) of a @--backend=B@ / @--target=B@ token, if that is
-- the shape. The flag is preserved so refusals name the spelling used.
backendEq :: String -> Maybe (String, String)
backendEq a
  | "--backend=" `isPrefixOf` a =
      Just ("--backend", drop (length "--backend=") a)
  | "--target=" `isPrefixOf` a =
      Just ("--target", drop (length "--target=") a)
  | otherwise = Nothing

-- Note [Unified target qualifier]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'splitTrailingTarget' peels exactly one trailing @--target=B@ /
-- @--backend=B@ (or pair) token; 'main' only honours it when the
-- remaining argv is a resident mode ('isResidentModeArgs'), so a
-- target-first argv and qualified probes keep their fail-closed
-- refusal, combined modes still refuse via the shared classifier,
-- and a second trailing qualifier lands in the mode argv and refuses
-- there. 'serveQualified' validates the operand in-process (no
-- external compiler is invoked) before any surface starts.
-- See Note [Unified CLI dispatch].

-- | Peel one trailing target/backend qualifier: (mode argv, flag,
-- operands). Total: 'Nothing' when argv does not end in that shape.
splitTrailingTarget :: [String] -> Maybe ([String], String, [String])
splitTrailingTarget args = case reverse args of
  (lastArg : revRest)
    | Just (flag, b) <- backendEq lastArg -> Just (reverse revRest, flag, [b])
  (b : flag : revMode)
    | flag == "--target" || flag == "--backend" ->
        Just (reverse revMode, flag, [b])
  _other -> Nothing

-- | Whether argv names a resident surface (the qualifier-bearers).
isResidentModeArgs :: [String] -> Bool
isResidentModeArgs ["--daemon"] = True
isResidentModeArgs ["--lsp"] = True
isResidentModeArgs ["--dap"] = True
isResidentModeArgs ("--mcp" : _seeds) = True
isResidentModeArgs _other = False

-- | Serve a resident mode under one validated trailing qualifier.
-- Framed surfaces serve byte-identical protocols (no preamble bytes);
-- the line daemon carries the canonical target for its @info@ reply.
-- See Note [Unified target qualifier].
serveQualified :: String -> [String] -> [String] -> IO ()
serveQualified flag bs modeArgs
  | any null bs = refuseBackend (flag ++ ": empty backend operand")
  | otherwise = case resolveBackends flag bs of
      Left msg -> refuseBackend msg
      Right [] -> refuseBackend (flag ++ ": missing backend operand")
      Right (canon : _rest) -> case modeArgs of
        ["--daemon"] -> serveDaemonWith (Just canon)
        _other -> case classifyDaemonArgs modeArgs of
          Right DaemonLsp -> serveLsp
          Right DaemonDap -> serveDap
          Right (DaemonMcp seeds) -> serveMcp seeds
          Right _probe -> refuseMode modeArgs
          Left _usage -> refuseMode modeArgs

-- | Fail-closed unknown-mode refusal: usage on stderr, no stdout.
refuseMode :: [String] -> IO ()
refuseMode got = do
  hPutStrLn stderr ("ghcd: refusing unknown mode " ++ show got)
  hPutStrLn stderr daemonUsage
  mapM_ (hPutStrLn stderr) (drop 1 unifiedUsageLines)
  exitFailure

-- | Resolve operands to canonical names or a refusal reason.
resolveBackends :: String -> [String] -> Either String [String]
resolveBackends flag = go [] []
  where
    go _seen acc [] = Right acc
    go seen acc (b : bs) = case canonicalBackend b of
      -- Operands are rendered with 'show': raw argv bytes (newlines,
      -- escapes) must never inject lines into the refusal stream.
      -- See Note [W293-g06 refusal echo hygiene].
      Nothing -> Left (flag ++ ": unknown backend: " ++ show b)
      Just c
        | c `elem` seen -> Left (flag ++ ": duplicate backend: " ++ show b)
        | otherwise -> go (c : seen) (c : acc) bs

-- | In-process backend routing: print selected registry rows in
-- canonical order, or refuse fail-closed with no stdout bytes.
backendRoute :: String -> [String] -> IO ()
backendRoute _flag ["all"] = mapM_ (putStrLn . backendLine) backendRegistry
backendRoute flag [] = refuseBackend (flag ++ ": missing backend operand")
backendRoute flag bs
  | any null bs = refuseBackend (flag ++ ": empty backend operand")
  | otherwise = case resolveBackends flag bs of
      Left msg -> refuseBackend msg
      Right names ->
        mapM_ (putStrLn . backendLine)
          [row | row@(name, _t, _k) <- backendRegistry, name `elem` names]

-- Note [Driver diagnostics carry no usage banner]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Upstream @ghc@ prints the multi-line usage banner only for
-- @--help@ and for genuinely unrecognised top-level modes (see
-- 'refuseMode'); every semantic, compilation, or driver-diagnostic
-- refusal on a recognised door is a single diagnostic with no
-- banner.  Pixel @should_fail@ goldens compare stderr byte-for-byte,
-- so appending 'unifiedUsageLines' after a @--make@ refusal could
-- never match.  Pre-formatted upstream diagnostics (the
-- @<no location info>: error: [GHC-…]@ block built by
-- 'duplicateModuleDiagnostic' and 'redirectedOutputDiagnostic')
-- are recognised by their prefix and printed verbatim; all other
-- refusals keep the one-line @ghc: refusing: …@ form.
refuseBackend :: String -> IO ()
refuseBackend msg
  | driverDiagnosticPrefix `isPrefixOf` msg = do
      hPutStr stderr msg
      hPutStrLn stderr ""
      exitFailure
  | otherwise = do
      hPutStrLn stderr ("ghc: refusing: " ++ msg)
      exitFailure

driverDiagnosticPrefix :: String
driverDiagnosticPrefix = "<no location info>: error: "

-- | Upstream GHC-29235, byte-shaped: the second file aligns under
-- the first.  The trailing newline is part of the diagnostic; the
-- verbatim branch of 'refuseBackend' adds the blank separator line.
duplicateModuleDiagnostic :: String -> FilePath -> FilePath -> String
duplicateModuleDiagnostic modName f1 f2 =
  driverDiagnosticPrefix ++ "[GHC-29235]\n"
  ++ prefix ++ f1 ++ "\n"
  ++ replicate (length prefix) ' ' ++ f2 ++ "\n"
  where
    prefix = "    module ‘main:" ++ modName
             ++ "’ is defined in multiple files: "

-- | Upstream GHC-95379 for a @-o@-redirected link with no @Main@.
redirectedOutputDiagnostic :: String
redirectedOutputDiagnostic =
  driverDiagnosticPrefix ++ "[GHC-95379]\n"
  ++ "    Output was redirected with -o, but no output will be generated.\n"
  ++ "    There is no module named ‘Main’.\n"

-- | Refuse a @-o@-redirected link whose captured graph has no
-- @Main@ module (and no explicit @-main-is@ naming another entry
-- module).  Compile-only (@-c@) callers never reach this check, so
-- @--make -c -o lib.jar Def.hs@ for a genuine non-@Main@ root stays
-- a clean library compile exactly as upstream.
--
-- An explicit @--entry@ naming a captured top-level binder is
-- valid on the by-name entry doors (the direct and @--make@
-- 'compileForAbi' lanes, where the entry is resolved by binder
-- name across modules), so @-o@ output is generated for it exactly
-- as before this check: @--entry main -o out.jar App.hs@ with
-- @main@ bound in a non-@Main@ module links.  The exemption is
-- binder-valid only: an explicit entry with no such binder (and
-- the implicit-entry no-@Main@ case) keeps the upstream
-- GHC-95379 refusal.  The production boot-app door is unaffected
-- beyond reaching its own packaging restrictions (@-main-is@ /
-- synthetic @:Main.main@), which this check does not touch.
checkRedirectedOutputMain :: CompileCfg -> [MstgModule] -> IO ()
checkRedirectedOutputMain cfg modules
  | ccOut cfg /= Nothing && ccMainIs cfg == Nothing
    && not (explicitEntryValid cfg modules)
    && not (any (\m -> mstgName m == "Main") modules) =
      refuseBackend redirectedOutputDiagnostic
  | otherwise = pure ()

-- | Whether the cfg carries an explicit @--entry@ whose binder is
-- actually captured in the graph.
explicitEntryValid :: CompileCfg -> [MstgModule] -> Bool
explicitEntryValid cfg modules =
  ccEntrySet cfg && ccEntry cfg `elem` topBinderNames modules

-- | Top-level binder names in a captured graph, as
-- 'pickMakeEntry' sees them.
topBinderNames :: [MstgModule] -> [String]
topBinderNames modules =
  [ miName (binderIdent b)
  | mm <- modules
  , MBindGroup _rec binds <- mstgItems mm
  , MstgBind b _rhs <- binds
  ]

-- | GHC-29235 refusal for two argv roots naming one canonical
-- file: the module name comes from the source header when readable
-- (the filename otherwise), exactly the roots upstream lists.
duplicateRootRefusal :: FilePath -> FilePath -> IO ()
duplicateRootRefusal p1 p2 = do
  r <- readModInfo p1
  let mname = case r of
        Right info -> modName info
        Left _e -> takeBaseName (dropExtension p1)
  refuseBackend (duplicateModuleDiagnostic mname p1 p2)

-- Note [Unified multi-target / pipe dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @--target=@ with input or output operands is a real compile, not the
-- bare registry probe: inputs decode through 'UnifiedMstgPhasePipe'
-- ('decodeBmstgStreamChecked' for every serialized form, 'decodeInputBytes'
-- for @.jstg@, 'captureSources' for @.hs@\/@.lhs@) and emit through
-- 'StgMultiTargetPipeline.compileModulesToTargets' in-process (no
-- @jvm\/compiler@ subprocess, INV-COMP-007). A bare @--target B@ with no
-- compile operand keeps the legacy registry-row probe, and @all@ there
-- prints every row. Stage flags (@--dump-bmstg@ \/ @--from-mstg@ \/
-- @--to-target@) parse via 'parseStagePipeArgs'; ambiguous stages
-- (dump + target, stdin + files) refuse fail-closed with no stdout.
-- See Note [Unified exe:ghc surface].

-- | Stage dispatch keys on the first argv token only: a stage flag
-- buried after another mode (e.g. @--backend jvm --dump-bmstg ...@)
-- must refuse via the daemon classifier, never silently swallow the
-- leading mode. Flags after the first stage token still parse freely
-- via 'parseStagePipeArgs'.
isStagePipeArgs :: [String] -> Bool
isStagePipeArgs args = case dropPkgTokens args of
    (a : _rest) -> isStagePipeFlag a
    [] -> False

-- | The @--target@ token must be the first non-package argv token
-- for compile dispatch (see 'isStagePipeArgs' and
-- Note [W274 -package-db/-package/-hide-all-packages]).
targetArgRest :: [String] -> Maybe (String, [String])
targetArgRest args = case dropPkgTokens args of
    ("--target" : t : rest) -> Just (t, rest)
    ("--backend" : t : rest) -> Just (t, rest)
    (a : rest)
      | "--target=" `isPrefixOf` a -> Just (drop (length "--target=") a, rest)
      | "--backend=" `isPrefixOf` a -> Just (drop (length "--backend=") a, rest)
    _other -> Nothing

inputSuffixes :: [String]
inputSuffixes = [".bmstg", ".mstg.sexpr", ".mstg", ".jstg.json", ".jstg", ".lhs", ".hs"]

isTargetCompileArgs :: [String] -> Bool
isTargetCompileArgs args = case targetArgRest args of
  Just (_t, rest) -> any isCompileOperand rest
  Nothing -> False
  where
    isCompileOperand a =
      a `elem` ["-", "-o", "--entry", "-main-is", "--boot-archive", "--boot-jar", "--out-dir", "--stem", "--opt-mstg",
                "-odir", "--odir", "-hidir", "--hidir",
                "-package-db", "--package-db", "-package", "--package",
                "-hide-all-packages", "--hide-all-packages", "-hide-package"]
        || isPkgFlagLike a || isOptFlagLike a || isParallelFlag a
        || isDumpHiFlag a || isDumpMstgFlag a || isDumpStgFinalFlag a
        || isDynamicTooFlag a || isHaddockOptsFlag a
        || "-ddump-mstg=" `isPrefixOf` a || "-ddump-stg-final=" `isPrefixOf` a
        || "--ddump-mstg=" `isPrefixOf` a || "--ddump-stg-final=" `isPrefixOf` a
        || "-dynamic-too=" `isPrefixOf` a
        || "--entry=" `isPrefixOf` a || "-main-is=" `isPrefixOf` a || "--boot-archive=" `isPrefixOf` a || "--boot-jar=" `isPrefixOf` a || "--out-dir=" `isPrefixOf` a
        || "--stem=" `isPrefixOf` a || "-odir=" `isPrefixOf` a
        || "--odir=" `isPrefixOf` a || "-hidir=" `isPrefixOf` a
        || "--hidir=" `isPrefixOf` a || "-hidir" `isPrefixOf` a
        || "-odir" `isPrefixOf` a || any (`isSuffixOf` a) inputSuffixes

-- Note [W271 -O / --opt-mstg parity]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC spells optimization @-O@ (= @-O1@), @-O0@, @-O1@, @-O2@; this CLI
-- additionally owns @--opt-mstg[=passes]@. Both compile doors
-- (@--target=@ and the @--dump-bmstg@\/@--from-mstg@ stages) share one
-- parser, 'optFlagLevel', and one rule: the last flag wins (GHC
-- semantics), mapped onto the pipeline's boolean @poOptMstg@ as
-- @level >= 1@ (@-O1@\/@-O2@\/bare @--opt-mstg@ run the default
-- 'MstgOpt' pipeline; @-O0@ and @--opt-mstg=none@ run zero passes).
-- @--opt-mstg=<passes>@ is validated against 'knownPassNames' via the
-- shared 'parseOptMstg'; a non-@none@ list collapses to the default
-- pipeline because 'PipelineOpts' is boolean (pass-subset fidelity
-- stays with 'MstgDriverPipeline'). Any other @-O...@ spelling or
-- pass name refuses fail-closed with no stdout bytes.
-- See Note [Unified multi-target / pipe dispatch].

-- | Optimization level (0, 1 or 2) of one owned opt token, or a
-- refusal reason for an opt-shaped token outside the admitted set.
optFlagLevel :: String -> Either String Int
optFlagLevel a = case lookup a table of
  Just lvl -> Right lvl
  Nothing
    | "--opt-mstg=" `isPrefixOf` a -> optPassesLevel a
    | otherwise -> Left ("unknown optimization flag: " ++ a
        ++ " (want -O0, -O1, -O2 or --opt-mstg)")
  where
    table = [("-O", 1), ("-O0", 0), ("-O1", 1), ("-O2", 2), ("--opt-mstg", 1)]
    optPassesLevel flag = case parseOptMstg flag of
      Left why -> Left why
      Right Nothing -> Right 1
      Right (Just passes) -> case filter (`notElem` knownPassNames) passes of
        (bad : _bad) -> Left ("unknown opt pass: " ++ bad
          ++ " (want: " ++ intercalateComma knownPassNames ++ ")")
        [] -> Right (if any (/= "none") passes then 1 else 0)
    intercalateComma [] = ""
    intercalateComma [x] = x
    intercalateComma (x : xs) = x ++ "," ++ intercalateComma xs

-- | Opt-shaped token: an @-O...@ spelling or @--opt-mstg@ form. The
-- lowercase @-o@ output flag is deliberately not opt-shaped.
isOptFlagLike :: String -> Bool
isOptFlagLike a = "-O" `isPrefixOf` a || "--opt-mstg" `isPrefixOf` a

-- Note [W274 -package-db/-package/-hide-all-packages]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC package-selection flags on every compile door (@--target=@,
-- @--make@\/@-c@, stage pipes): pair and @=@ forms of @-package-db DIR@
-- and @-package PKG@ (also the @--@ spellings this CLI accepts for
-- @-odir@\/@-hidir@), plus the boolean @-hide-all-packages@. Records
-- accumulate in argv order on 'CompileCfg' (@ccPkgDbs@, @ccPackages@,
-- @ccHideAll@); extraction stops at @--@. Missing or empty operands,
-- whitespace\/flag-like package names, and an argument to
-- @-hide-all-packages@ refuse fail-closed with no stdout. Package
-- databases must exist in-process ('validatePkgCfg', mirroring GHC's
-- "can't find a package database"); no @ghc-pkg@ or other external
-- process is invoked, so routing is safe under a poisoned @PATH@.
-- Package-name resolution against a database is deferred to the
-- pipeline: names are recorded here and @-hide-all-packages@ alone
-- does not change lowering of boot imports in this slice.
-- See Note [Unified multi-target / pipe dispatch].

data PkgCfg = PkgCfg
  { pkgDbs :: [FilePath]
  , pkgNames :: [String]
  , pkgHideAll :: Bool
  , pkgVisFlags :: [String]
  } deriving (Eq, Show)

emptyPkgCfg :: PkgCfg
emptyPkgCfg = PkgCfg [] [] False []

-- | (kind, @=@ value) of a package token: kind @db@\/@pkg@\/@hide@.
pkgFlagOf :: String -> Maybe (String, Maybe String)
pkgFlagOf a
  | Just v <- stripPrefix "-package-db=" a = Just ("db", Just v)
  | Just v <- stripPrefix "--package-db=" a = Just ("db", Just v)
  | Just v <- stripPrefix "-package=" a = Just ("pkg", Just v)
  | Just v <- stripPrefix "--package=" a = Just ("pkg", Just v)
  | Just v <- stripPrefix "-hide-all-packages=" a = Just ("hide", Just v)
  | Just v <- stripPrefix "--hide-all-packages=" a = Just ("hide", Just v)
  | a == "-package-db" || a == "--package-db" = Just ("db", Nothing)
  | a == "-package" || a == "--package" = Just ("pkg", Nothing)
  | a == "-hide-all-packages" || a == "--hide-all-packages" = Just ("hide", Nothing)
  | otherwise = Nothing

isPkgFlagLike :: String -> Bool
isPkgFlagLike a = case pkgFlagOf a of
  Just _pair -> True
  Nothing -> False

-- | A package name: nonempty, not flag-like, alphanumerics plus
-- @- . _ +@ (the @name[-version]@ shape), total.
validPkgName :: String -> Bool
validPkgName [] = False
validPkgName ('-' : _rest) = False
validPkgName s = all (\c -> isAlphaNum c || c == '-' || c == '.' || c == '_' || c == '+') s

invalidPkgName :: [String] -> Maybe String
invalidPkgName [] = Nothing
invalidPkgName (n : ns)
  | validPkgValue n = invalidPkgName ns
  | otherwise = Just n

flagLikeOperand :: String -> Bool
flagLikeOperand ('-' : _rest) = True
flagLikeOperand _other = False

checkPkgName :: String -> String -> Either String String
checkPkgName flag v
  | validPkgValue v = Right v
  | otherwise = Left ("invalid package name for flag " ++ flag ++ ": " ++ v)

-- Note [ren205 -package renaming on the production capture doors]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The production capture doors ('parseCompileOpts' direct app,
-- 'parseMakeOptsFor' @--make@, and the 'extractPkgFlags' prefix
-- strip feeding them) accept the adapter's exact @-package@
-- renaming grammar in addition to a bare unit: a boot-unit head
-- of 'trustBootPackages' (the adapter @_W266_BOOT_PACKAGES@
-- universe) followed by GHC's @[with] (Mod [as Alias], ...)@
-- suffix -- ASCII-space separated, exact lowercase @with@/@as@,
-- dotted uppercase-led module paths (primes included), balanced
-- parens, no trailing comma; NUL/CR/LF/TAB refuse.  The full
-- spelling is recorded verbatim as one @ccPackages@ entry and
-- re-emitted as one @-package@ argument to the pinned frontend,
-- whose @parseDynamicFlags@ owns semantic validation (unknown
-- modules and duplicate aliases fail there, loudly).  Bare values
-- keep the previous 'validPkgName' grammar on these doors.
-- 'validateBackpackRest', 'parseRunOpts' and 'validTrustPkgName'
-- deliberately keep calling 'validPkgName': Backpack, @--run@ and
-- @-trust@/@-distrust@ stay bare-only.  All parsers below are
-- total single-pass scans (each character is consumed once; the
-- @as@ lookahead rescans only the separating spaces).
validPkgValue :: String -> Bool
validPkgValue s
  | any (\c -> c == '\0' || c == '\r' || c == '\n' || c == '\t') s = False
  | null pkgTail = validPkgName s
  | otherwise = pkgHead `elem` trustBootPackages && validPkgSuffix pkgTail
  where (pkgHead, pkgTail) = span (\c -> c /= ' ' && c /= '(') s

validPkgSuffix :: String -> Bool
validPkgSuffix s = case parsePkgSuffix s of
  Just rest -> null rest
  Nothing -> False

dropPkgSpaces :: String -> String
dropPkgSpaces = dropWhile (== ' ')

isAsciiUpperC :: Char -> Bool
isAsciiUpperC c = c >= 'A' && c <= 'Z'

isPkgModChar :: Char -> Bool
isPkgModChar c = isAsciiUpperC c
  || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9')
  || c == '_' || c == '\''

parsePkgSuffix :: String -> Maybe String
parsePkgSuffix s0 =
  let s1 = dropPkgSpaces s0
      s2 = case stripPrefix "with" s1 of
             Just r -> dropPkgSpaces r
             Nothing -> s1
  in case s2 of
       ('(' : r) -> parsePkgItems r
       _other -> Nothing

parsePkgItems :: String -> Maybe String
parsePkgItems s = case dropPkgSpaces s of
  (')' : r) -> Just r
  s1 -> do r1 <- parsePkgItem s1
           parsePkgItemsTail r1

parsePkgItemsTail :: String -> Maybe String
parsePkgItemsTail s = case dropPkgSpaces s of
  (',' : r) -> do r1 <- parsePkgItem (dropPkgSpaces r)
                  parsePkgItemsTail r1
  (')' : r) -> Just r
  _other -> Nothing

parsePkgItem :: String -> Maybe String
parsePkgItem s = do
  r <- parsePkgModule s
  case pkgAsAlias r of
    Just r2 -> parsePkgModule r2
    Nothing -> pure r

pkgAsAlias :: String -> Maybe String
pkgAsAlias (' ' : rest) = case stripPrefix "as" (dropPkgSpaces rest) of
  Just r -> case r of
    (' ' : _) -> Just (dropPkgSpaces r)
    _other -> Nothing
  Nothing -> Nothing
pkgAsAlias _other = Nothing

parsePkgModule :: String -> Maybe String
parsePkgModule (c : r)
  | isAsciiUpperC c = Just (goPkgModDots (dropWhile isPkgModChar r))
  | otherwise = Nothing
  where
    goPkgModDots ('.' : c2 : r2)
      | isAsciiUpperC c2 = goPkgModDots (dropWhile isPkgModChar r2)
    goPkgModDots rest = rest
parsePkgModule [] = Nothing

-- Note [Safe Haskell trust flags on the compile doors]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pinned GHC @Session.hs@ defines exactly four Safe Haskell
-- trust spellings: @-trust@ \\/ @-distrust@ as @HasArg@ package
-- flags (@trustPackage@ \\/ @distrustPackage@ -- each also *exposes*
-- its package) and @-fpackage-trust@ \\/ @-distrust-all-packages@ as
-- @NoArg@ flags. The compile and @--make@ doors accept those exact
-- spellings here: the pair forms consume one bare boot-package
-- operand, the @=@ forms ride whole, and every accepted token is
-- appended to 'ccFrontendFlags' in argv order, so the pinned
-- session's @parseDynamicFlags@ applies the sequence verbatim (a
-- later @-trust@ re-trusts after @-distrust-all-packages@, repeats
-- are never deduplicated). Values must name a bare unit of
-- 'trustBootPackages' -- the adapter's @-package@ lane universe
-- (@_W266_BOOT_PACKAGES@ in @ghc_testsuite_compiler_adapter.py@,
-- mirrored here like the warning-name lists above): an untargeted
-- value would widen the package surface through the expose half of
-- @trustPackage@, so it refuses deterministically at the door.
-- Fake or polarity spellings naming no @flagSpec@ entry
-- (@-trust-all-packages@, @-package-trust@, @-fno-package-trust@)
-- likewise refuse as unknown flags.
-- The Backpack door keeps refusing trust tokens (no live Backpack
-- trust row; its grammar admits no package-trust surface).
trustBootPackages :: [String]
trustBootPackages =
  [ "jvm-boot", "template-haskell", "bytestring", "ghc-prim", "ghc"
  , "ghc-bignum", "stm", "containers", "array", "binary", "deepseq"
  , "directory", "exceptions", "filepath", "ghc-boot", "ghc-boot-th"
  , "ghc-compact", "ghc-heap", "ghc-internal", "mtl", "parsec", "pretty"
  , "process", "text", "time", "transformers", "unix", "base" ]

-- | One validated @-trust@ \\/ @-distrust@ operand: a bare boot
-- package name on this lane (grammar of 'validPkgName' plus the
-- 'trustBootPackages' universe; renaming suffixes and
-- version-qualified shapes refuse -- bare units only).
validTrustPkgName :: String -> Bool
validTrustPkgName v = validPkgName v && v `elem` trustBootPackages

-- Note [hide-package on the compile doors]
-- The pinned @Session.hs@ defines @-hide-package@ as an ordinary
-- @HasArg@ flag (@hidePackage@) hiding one exposed package in
-- argv order (upstream @package07e@/@package08e@ show @ghc@ then
-- hide it; @T22884@ hides @text@). Both compile doors accept the
-- exact space pair with a bare boot-unit operand (same gate as
-- @-trust@) and record it in 'ccFrontendFlags' in argv order.
-- Glued and @=@ spellings refuse as unknown flags, and
-- unknown/versioned operands refuse at the door.
--
-- Order on the show\/hide lane: @-package@ pairs ride the same
-- ordered 'ccFrontendFlags' lane ('addPackage' below, pair and
-- @=@ forms, both doors), interleaved with the hide pairs, so
-- pinned GHC consumes the user's exact sequence -- a later
-- @-package@ re-exposes after @-hide-package@, a later hide
-- hides after a show, and every alternating repeat keeps the
-- final pair's visibility for its unit. 'ccPackages' remains
-- only the validation and 'PkgCfg' record (explicit package
-- validation and pkg-config semantics unchanged); it is no
-- longer a separate emission lane in session reconstruction.
-- The 'extractPkgFlags' prefix lane likewise records show\/hide
-- pairs interleaved ('pkgVisFlags') for 'withPkgCfg' to prepend,
-- so the direct @--target@ door keeps the same order across
-- prefix extraction.
--
-- Trust order: @-trust@\/@-distrust@ also expose their unit
-- (pinned @trustPackage@\/@distrustPackage@), so they are
-- visibility-affecting pairs on the same lane. The direct door
-- extracts with 'extractPkgFlagsMode' @True@, recording trust
-- pairs (@-trust@\/@-distrust@ space and @=@ forms) and the
-- @-fpackage-trust@\/@-distrust-all-packages@ toggles into
-- 'pkgVisFlags' in argv order beside show\/hide; prepending
-- that lane then preserves trust-then-hide (hidden) and
-- hide-then-trust (visible) exactly. The stage door keeps
-- @extractPkgFlagsMode False@ (trust tokens pass through and
-- refuse as unknown pipe flags, as before), and the @--make@
-- door needs no extraction: its single scan already appends
-- show, hide and trust pairs to 'ccFrontendFlags' in order.
--
-- Serialized inputs: a hide pair is consumed only by a pinned
-- capture of Haskell sources. On serialized-only stage inputs
-- (stdin @--from-mstg@, strict @.bmstg@ files, any serialized
-- path in 'loadInputsWith') it would be silently dropped, so
-- it refuses there -- mirroring @-this-unit-id@ -- while real
-- @.hs@ pipe inputs keep the pair in argv order. Only the new
-- flag refuses: @-package@\/@-hide-all-packages@ keep their
-- pre-existing serialized behaviour unchanged.
validHidePkgName :: String -> Bool
validHidePkgName = validTrustPkgName

hideValueRefusal :: String -> String
hideValueRefusal v =
  "unsupported -hide-package value " ++ v
  ++ "; only bare boot packages on the -package lane ride"

-- Note [ignore-package on the regular compile lane]
-- The pinned @Session.hs@ defines @-ignore-package@ as an ordinary
-- @HasArg@ flag (@ignorePackage@) recorded on its own
-- @ignorePackageFlags@ lane, not as a 'HidePackage' pair: the unit
-- state applies it afterwards ('ignoreUnits', @GHC.Unit.State@),
-- marking the named unit ignored and its dependents unusable
-- (upstream @T4806@: @containers@ ignored directly;
-- @T4806a@: @deepseq@ ignored, so @containers@ is unusable through
-- it).  Admission is narrow -- the regular unified compile lane
-- only: the @--make@ parser ('parseMakeOptsFor') records the exact
-- space pair verbatim (real @-ignore-package@ spelling, never
-- reinterpreted as @-hide-package@, same bare boot-unit gate as
-- hide via 'validTrustPkgName' / 'trustValueRefusal', no separate
-- ignore helpers), and its finish gate keeps it off every shape
-- except compile-only @-c@ and the typecheck-only (@-fno-code@,
-- 'noCodeDispatch') parser.  The direct (@parseCompileOpts@),
-- stage/extract and MHU doors take no @-ignore-package@ and keep
-- refusing it as before.  Glued and @=@ spellings refuse as
-- unknown flags; the pinned frontend owns the ignored/unusable
-- diagnostics. See Note [hide-package on the compile doors].

-- | Record one validated @-package@ operand: the 'ccPackages'
-- validation\/pkg-config record plus the ordered frontend pair.
-- See Note [hide-package on the compile doors].
addPackage :: String -> CompileCfg -> CompileCfg
addPackage v c = c { ccPackages = ccPackages c ++ [v]
                   , ccFrontendFlags = ccFrontendFlags c ++ ["-package", v] }

-- | Flattened @-package@\/@-hide-package@\/@-trust@\/@-distrust@
-- tokens of one frontend lane, in order (total; a trailing flag
-- without operand drops). The trust forms ride the same lane:
-- each also exposes its unit, so their position relative to a
-- hide pair decides final visibility.
pkgVisPairsOf :: [String] -> [String]
pkgVisPairsOf [] = []
pkgVisPairsOf ("-package" : v : rest) = "-package" : v : pkgVisPairsOf rest
pkgVisPairsOf ("-hide-package" : v : rest) = "-hide-package" : v : pkgVisPairsOf rest
pkgVisPairsOf ("-trust" : v : rest) = "-trust" : v : pkgVisPairsOf rest
pkgVisPairsOf ("-distrust" : v : rest) = "-distrust" : v : pkgVisPairsOf rest
pkgVisPairsOf (a : rest)
  | Just _v <- stripPrefix "-trust=" a = a : pkgVisPairsOf rest
  | Just _v <- stripPrefix "-distrust=" a = a : pkgVisPairsOf rest
  | a == "-fpackage-trust" || a == "-distrust-all-packages" = a : pkgVisPairsOf rest
  | otherwise = pkgVisPairsOf rest

trustValueRefusal :: String -> String -> String
trustValueRefusal flag v =
  "unsupported " ++ flag ++ " value " ++ v
  ++ "; only bare boot packages on the -package lane ride"

mergePkgCfg :: PkgCfg -> PkgCfg -> PkgCfg
mergePkgCfg a b = PkgCfg (pkgDbs a ++ pkgDbs b) (pkgNames a ++ pkgNames b)
  (pkgHideAll a || pkgHideAll b) (pkgVisFlags a ++ pkgVisFlags b)

pkgCfgOfCfg :: CompileCfg -> PkgCfg
pkgCfgOfCfg cfg = PkgCfg (ccPkgDbs cfg) (ccPackages cfg) (ccHideAll cfg)
  (pkgVisPairsOf (ccFrontendFlags cfg))

withPkgCfg :: PkgCfg -> CompileCfg -> CompileCfg
withPkgCfg pref cfg = let merged = mergePkgCfg pref (pkgCfgOfCfg cfg)
                      in cfg { ccPkgDbs = pkgDbs merged
                             , ccPackages = pkgNames merged
                             , ccHideAll = pkgHideAll merged
                             , ccFrontendFlags = pkgVisFlags pref ++ ccFrontendFlags cfg }

-- | Every named package database must exist in-process.
validatePkgCfg :: PkgCfg -> IO (Either String ())
validatePkgCfg cfg = go (pkgDbs cfg)
  where
    go [] = pure (Right ())
    go (db : dbs) = do
      isDir <- doesDirectoryExist db
      isFile <- if isDir then pure False else doesFileExist db
      if isDir || isFile then go dbs
        else pure (Left ("-package-db: can't find a package database: " ++ db))

-- | Strip package flags (before any @--@) for the stage door and
-- the @--target@ prefix, returning the recorded selection. The
-- trust-free mode is the stage door's unchanged behaviour; the
-- direct @--target@ door passes @True@ so trust tokens ride the
-- same ordered 'pkgVisFlags' lane as show\/hide pairs (see Note
-- [hide-package on the compile doors]).
extractPkgFlags :: [String] -> Either String (PkgCfg, [String])
extractPkgFlags = extractPkgFlagsMode False

extractPkgFlagsMode :: Bool -> [String] -> Either String (PkgCfg, [String])
extractPkgFlagsMode withTrust = go emptyPkgCfg []
  where
    go acc out [] = Right (acc, reverse out)
    go acc out ("--" : rest) = Right (acc, reverse out ++ "--" : rest)
    -- See Note [hide-package on the compile doors]: the exact pair
    -- rides the ordered visibility lane beside -package (same gate);
    -- glued/= spellings pass through below and refuse downstream.
    go acc out ("-hide-package" : rest) = case rest of
      [] -> Left "missing argument to flag -hide-package"
      (v : more)
        | validHidePkgName v ->
            go (acc {pkgVisFlags = pkgVisFlags acc ++ ["-hide-package", v]}) out more
        | otherwise -> Left (hideValueRefusal v)
    go acc out (a : rest)
      -- Direct-door trust lane (mode True only): pair, = and
      -- toggle forms record into pkgVisFlags in argv order with
      -- the same boot-unit gate and refusal texts as the compile
      -- doors. Mode False passes every token through unchanged.
      | withTrust, Just v <- stripPrefix "-trust=" a
          = if validTrustPkgName v
              then go (acc {pkgVisFlags = pkgVisFlags acc ++ [a]}) out rest
              else Left (trustValueRefusal "-trust=" v)
      | withTrust, Just v <- stripPrefix "-distrust=" a
          = if validTrustPkgName v
              then go (acc {pkgVisFlags = pkgVisFlags acc ++ [a]}) out rest
              else Left (trustValueRefusal "-distrust=" v)
      | withTrust, (a == "-fpackage-trust" || a == "-distrust-all-packages")
          = go (acc {pkgVisFlags = pkgVisFlags acc ++ [a]}) out rest
      | withTrust, (a == "-trust" || a == "-distrust") = case rest of
          [] -> Left ("missing argument to flag " ++ a)
          (v : more)
            | validTrustPkgName v ->
                go (acc {pkgVisFlags = pkgVisFlags acc ++ [a, v]}) out more
            | otherwise -> Left (trustValueRefusal a v)
      | Just (kind, mv) <- pkgFlagOf a = case (kind, mv) of
          ("hide", Nothing) -> go (acc {pkgHideAll = True}) out rest
          ("hide", Just v) -> Left ("-hide-all-packages takes no argument: " ++ v)
          ("db", Nothing) -> case rest of
            [] -> Left "missing argument to flag -package-db"
            (v : more)
              | null v || flagLikeOperand v -> Left "missing argument to flag -package-db"
              | otherwise -> go (acc {pkgDbs = pkgDbs acc ++ [v]}) out more
          ("db", Just v)
            | null v -> Left "empty argument to flag -package-db"
            | otherwise -> go (acc {pkgDbs = pkgDbs acc ++ [v]}) out rest
          ("pkg", Nothing) -> case rest of
            [] -> Left "missing argument to flag -package"
            (v : more) -> case checkPkgName "-package" v of
              Left e -> Left e
              Right n -> go (acc {pkgNames = pkgNames acc ++ [n]
                                 , pkgVisFlags = pkgVisFlags acc ++ ["-package", n]}) out more
          ("pkg", Just v) -> case checkPkgName "-package" v of
            Left e -> Left e
            Right n -> go (acc {pkgNames = pkgNames acc ++ [n]
                               , pkgVisFlags = pkgVisFlags acc ++ ["-package", n]}) out rest
          _other -> go acc (a : out) rest
      | otherwise = go acc (a : out) rest

-- | Lenient leading-token skip for dispatch predicates only:
-- drops leading package tokens (pair operands included).
dropPkgTokens :: [String] -> [String]
dropPkgTokens [] = []
dropPkgTokens (a : rest)
  | a == "-hide-package" = case rest of
      (_v : more) -> dropPkgTokens more
      [] -> []
dropPkgTokens (a : rest) = case pkgFlagOf a of
  Just (_kind, Just _v) -> dropPkgTokens rest
  Just (_kind, Nothing)
    | a == "-package-db" || a == "--package-db" || a == "-package" || a == "--package" ->
        case rest of
          (_v : more) -> dropPkgTokens more
          [] -> []
    | otherwise -> dropPkgTokens rest
  Nothing -> a : rest

-- Note [W277 -j parallel scheduling / -ddump-hi]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Both compile doors (@--target=@ and @--make@\/@-c@) accept GHC's
-- @-j[N]@ (parsed once by 'parallelJobsOf' in 'GHC.Driver.Daemon';
-- bare @-j@ records the @0@ auto sentinel, 'resolveJobs' maps it to
-- the capability count capped at 'maxParallelJobs', no @-j@ at all
-- keeps the sequential default @1@, last flag wins) and the boolean
-- @-ddump-hi@. Scheduling is real but order-preserving: the @--make@
-- graph is validated into dependency waves by 'scheduleWaves' and
-- source loading is delegated to the pinned GHC session. Class
-- verification uses 'mapParJobs' without changing emission order. @-ddump-hi@ writes each module's
-- @GHCD-HI 1@ text to stderr (never stdout: that channel carries
-- artifact bytes on the @--target@ door) whether or not @-hidir@
-- also records the files. The stage-pipe doors stay single-stream
-- and keep refusing @-j@\/@-ddump-hi@ fail-closed.
-- See Note [W277 -j parallel scheduling / -ddump-hi] in
-- 'GHC.Driver.Daemon' and Note [W273 -hidir/-odir/--show-iface].

-- Note [W278 -dynamic-too/-haddock-opts parity]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Both compile doors (@--target=@ and @--make@\/@-c@) accept GHC's
-- boolean @-dynamic-too@ and repeatable @-haddock-opts OPT@ (pair
-- and @=@ forms, vocabulary in 'GHC.Driver.Daemon', last @-j@ /
-- boolean wins as usual). @-dynamic-too@ also writes a dynamic
-- companion artifact -- the primary bytes at
-- @\<primary\> ++ dynamicTooSuffix@ (@.dyn@) -- beside a file
-- primary (@-o FILE@, @--out-dir@\/@-odir@, or the @-c@ cwd\/dir
-- routing); the stdout channel carries exactly one artifact, so
-- @-dynamic-too@ with stdout output (including @-o -@) refuses
-- fail-closed with no bytes written, and @-dynamic-too=ARG@
-- refuses (the flag takes no argument, as in pinned @ghc@).
-- @-haddock-opts@ operands are recorded in argv order on
-- 'ccHaddockOpts' and validated (nonempty, control-free; flag-like
-- operands such as @--show-interface@ are the normal case);
-- haddock generation itself stays deferred, so operands never
-- change lowering or artifact bytes. @--show-iface@ keeps its
-- exactly-one-file shape (pair or @=@ form) on the query door.
-- See Note [W278 -dynamic-too / -haddock-opts / --show-iface parity]
-- in 'GHC.Driver.Daemon'.
--
-- Note [W280 -ddump-stg-final / -ddump-mstg parity]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @-ddump-mstg@ is this driver's own post-compile dump: on both
-- compile doors (@--target=@ and @--make@\/@-c@, vocabulary in
-- 'GHC.Driver.Daemon') each lowered module's canonical text
-- @.mstg@ goes to stderr after a successful compile.
-- @-ddump-stg-final@ is NOT ours: it is a real pinned-frontend flag.
-- Both compile doors forward the canonical single-dash spelling
-- (once, however often repeated) in 'ccFrontendFlags' through
-- 'captureSources' into the pinned session's
-- @parseDynamicFlags@, so upstream @doCodeGen@ emits
-- @putDumpFileMaybe ... "Final STG:" FormatSTG@ to stderr (or the
-- @.dump-stg-final@ file under @-ddump-to-file@) exactly once per
-- compiled module, honouring @-dsuppress-uniques@ and friends via
-- @initStgPprOpts@, before the capture hook lowers those same
-- bindings. No post-compile re-emission happens here, so the two
-- dumps never double-print and neither can corrupt the stdout
-- artifact channel or change artifact bytes. As a first token
-- @-ddump-stg-final@ is a dump-only standalone door: the token (and
-- any sibling 'frontendFlag' tokens, e.g. the @-O@ tier extracted
-- separately) is forwarded into the capture exactly as on the
-- compile doors and stdout stays empty -- no fake @.mstg@ body and
-- no JAR. Serialized inputs and @--to-target@ combinations refuse
-- fail-closed there (no pinned frontend ever sees them). @=@ forms
-- refuse fail-closed on every door ('dumpFlagArgRefusal' runs
-- before any bare-spelling match, and 'frontendFlag' membership is
-- exact, so @-ddump-stg-finalx@ never aliases either dump).
-- @--show-iface@ (pair and @=@ forms) round-trips the @-hidir@
-- files these compiles write. The stage pipes (@--dump-mstg@,
-- @--dump-bmstg@, @--emit-*@, @--from-mstg@\/@--from-bmstg@) keep
-- their stdout meanings unchanged. See Note [W280
-- -ddump-stg-final / -ddump-mstg compile-door parity] in
-- 'GHC.Driver.Daemon'.

-- Note [Keep-hi retention last-wins]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pinned GHC defaults @Opt_KeepHiFiles@ on; @-no-keep-hi-files@
-- (and the singular @-no-keep-hi-file@ alias) unset it and
-- @compileOne@ adds @ml_hi_file@ to the clean list.  Stock
-- probes pin where that clean rule bites: the
-- compilation manager flushes it in @--make@ mode, so an
-- explicit @--make -c@ honouring no-keep leaves no public
-- @.hi@/`.hi-boot`, while a bare-@-c@ single-shot compile (and
-- the direct door, which is likewise single-shot) keeps its
-- public interfaces even under @-no-keep-hi-files@.  Both
-- compile doors parse the four exact spellings into
-- 'ccKeepHiFiles' (last toggle wins, default kept) instead of
-- forwarding them to the pinned session: the frontend's own
-- interfaces live in the scratch capture and the private cache
-- key/scrubbing never see the toggles.  The make-door parser
-- records an explicit @--make@ token in 'ccExplicitMake';
-- 'keepPublicHi' is the single retention decision the two
-- public writers -- 'writeHiText' (@-hidir@ @.hi@) and
-- 'publishBootInterface' (@.hi-boot@) -- consult.  Where
-- no-keep is honoured the writers skip public emission
-- entirely: they never write a public file just to delete it,
-- so a pre-existing sentinel destination is retained
-- untouched.  Private capture, @-ddump-hi@ and the
-- distinct-output guard run exactly as before either way.
data CompileCfg = CompileCfg
  { ccEntry :: String
  , ccOut :: Maybe FilePath
  , ccOutDir :: Maybe FilePath
  , ccStem :: Maybe String
  , ccOptLevel :: Int
  , ccObjDir :: Maybe FilePath
  , ccHiDir :: Maybe FilePath
  , ccPkgDbs :: [FilePath]
  , ccPackages :: [String]
  , ccHideAll :: Bool
  , ccJobs :: Int
  , ccDumpHi :: Bool
  , ccDumpMstg :: Bool
  , ccDynamicToo :: Bool
  , ccHaddockOpts :: [String]
  , ccIncludeDirs :: [FilePath]
  , ccFrontendFlags :: [String]
  , ccBootArchive :: Bool
  , ccBootJar :: Maybe FilePath
  , ccEntrySet :: Bool
  , ccMainIs :: Maybe String
  , ccCheckMain :: Bool
  , ccThisUnitId :: Maybe String
  , ccTestsuiteImplicitOutput :: Bool
  , ccTestsuiteAutoLink :: Bool
  , ccKeepHiFiles :: Bool
  , ccExplicitMake :: Bool
  , ccWithRtsOpts :: Maybe String
  , ccRtsOptsPolicy :: Maybe String
    -- See Note [MHU frozen unit groups in capture] in
    -- GHC.Driver.MstgCapture: validated frozen unit token groups
    -- for the compile-only same-session MHU lane; empty elsewhere.
  , ccMhuUnits :: [[String]]
  } deriving (Eq, Show)

defaultCompileCfg :: CompileCfg
defaultCompileCfg = CompileCfg "entry" Nothing Nothing Nothing 0 Nothing Nothing [] [] False 1 False False False [] [] [] False Nothing False Nothing False Nothing False False True False Nothing Nothing []

-- | Public-interface retention. See Note [Keep-hi retention
-- last-wins]: no-keep is honoured only on the explicit
-- @--make@ door; bare-@-c@ single-shot and direct-door
-- compiles keep their public interfaces regardless.
keepPublicHi :: CompileCfg -> Bool
keepPublicHi cfg = ccKeepHiFiles cfg || not (ccExplicitMake cfg)

-- | First ill-formed @-haddock-opts@ operand, if any.
-- See Note [W278 -dynamic-too/-haddock-opts parity].
checkHaddockOpts :: [String] -> Maybe String
checkHaddockOpts [] = Nothing
checkHaddockOpts (o : os)
  | validHaddockOpt o = checkHaddockOpts os
  | otherwise = Just o

-- | @-dynamic-too=ARG@ refusal text, 'Nothing' for other tokens.
-- See Note [W278 -dynamic-too/-haddock-opts parity].
dynamicTooArgRefusal :: String -> Maybe String
dynamicTooArgRefusal a
  | "-dynamic-too=" `isPrefixOf` a || "--dynamic-too=" `isPrefixOf` a =
      Just ("-dynamic-too takes no argument: " ++ a)
  | otherwise = Nothing

-- | Compile-mode options plus inputs; @-@ and bare operands are inputs,
-- empty operands and unknown flags refuse fail-closed.
-- Only forward options owned by GHC's source frontend. In particular,
-- driver output paths and plugin options must not escape the scratch tree.
--
-- Note [Upstream runner flags (flags43)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The exact @DEFAULT_COMPILER_ALWAYS_FLAGS@ set the upstream testsuite
-- runner passes on every compile (@scripts/run_upstream_runtests.py@,
-- @TEST_HC_OPTS@ from upstream @test.mk@ minus @EXTRA_HC_OPTS@) is
-- accepted verbatim on both the direct and @--make@ doors. Every
-- accepted token is forwarded in 'ccFrontendFlags' into
-- @GHC.Driver.MstgCapture@'s @parseDynamicFlags@, so the pinned GHC
-- session really sets the corresponding @DynFlag@s: @-dcore-lint@ /
-- @-dstg-lint@ enable GHC's own Core\/STG lint passes over this
-- compilation (no local re-implementation is claimed), and
-- @-no-user-package-db@, @-rtsopts@, the @-f@ diagnostic\/warning
-- toggles, @-Werror=compat@ and @-dno-debug-output@ take their usual
-- DynFlag meanings. Exact spellings only: an argument form
-- (@-dcore-lint=x@), a different value (@-fdiagnostics-color=bogus@),
-- a plugin flag (@-fplugin@...) or any other token is not a frontend
-- flag here and refuses as an unknown compile\/make flag.
--
-- @-dcmm-lint@ also sets its DynFlag through the same parse, but
-- source capture replaces the StgToCmm phase (see
-- @GHC.Driver.MstgCapture@), so no Cmm exists for it to lint on this
-- door: the flag is accepted for runner compatibility and is not
-- claimed to lint anything here. Core\/STG linting above is the real,
-- in-session effect.
--
-- @-v0@ and the bare @-v@ \/ @-v1@ \/ @-v2@ \/ @-v3@ spellings
-- (exact spellings only; @-v4@, @-v5@, @-v00@, @-v=1@, ... refuse
-- as unknown flags) likewise forward through 'ccFrontendFlags'
-- into the pinned session's @parseDynamicFlags@, where GHC's
-- @-v@ flag (@OptIntSuffix setVerbosity@) sets the verbosity
-- level: 0 is errors and warnings only, 1 prints the compiling
-- herald per module, 2 is @-dshow-passes@, and bare @-v@ is 3
-- (upstream Note [Verbosity levels] in @GHC.Driver.Session@,
-- whose @setVerbosity@ defaults the bare form to 3).  Levels 4
-- and 5 mean @-v -ddump-most@ \/ @-ddump-all@, whose Cmm\/asm
-- dumps have no phase in source capture, so they stay refused
-- rather than being accepted vacuously.  @T20030_test6@
-- evidences @-v1@ (its golden is the twelve @Compiling@ lines).
-- Capture defaults to @-v0@ ahead of the forwarded flags
-- (@GHC.Driver.MstgCapture@), and the @--make@ link lane in
-- 'makeMain' prepends @-v1@ to 'ccFrontendFlags' ahead of the
-- forwarded flags, so the prepended level overrides capture's
-- quiet default while a forwarded level still restates or
-- overrides it last in argv order through the ordinary flag
-- path, rather than being dropped or special-cased.
--
-- @-w@ (exact spelling only; @-ww@, @-w\<payload\>@, ... refuse as
-- unknown flags) likewise forwards through 'ccFrontendFlags' into
-- the pinned session's @parseDynamicFlags@, where GHC itself
-- suppresses all warnings from that point in the forwarded flag
-- sequence: earlier warnings are suppressed, later @-W@\/
-- @-Werror@ spellings re-enable theirs (upstream
-- @WarningCategory4@\/@WarningCategory7@ goldens).  The flag order
-- is preserved verbatim and no diagnostic is ever filtered or
-- rewritten locally.
-- Warning spellings validated by ghc_testsuite_compiler_adapter
-- (@_WARNING_GROUPS@\/@_WARNING_NAMES@\/@_is_warning_*@ there) and by
-- this session's @parseDynamicFlags@: pinned groups\/names and exact
-- payloads, @x-@\/@deprecations@ custom categories, and the open
-- @-fwarn-@ grammar. Anything else (@-Wl,...@ tool injection,
-- @-Wfoo@, empty\/bogus payloads) is not a frontend flag here and
-- refuses as an unknown compile\/make flag, never silently dropped.
-- Both open grammars are ASCII-only, matching the adapter regexes:
-- a Unicode letter\/digit (e.g. @-fwarn-α@, @-Wx-café@) refuses here
-- rather than forwarding a spelling the frontend silently ignores.
supportedRtsoptsModes :: [String]
supportedRtsoptsModes = ["none", "some", "ignore", "ignoreAll"]

-- Note [Baked -with-rtsopts on the production link door]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pinned @Session.setRtsOpts@ is last-wins and stores the payload
-- verbatim: the linked production doors therefore record the last
-- @-with-rtsopts@ payload (pair or @=@ form) and the last explicit
-- @-rtsopts@ policy (bare means @all@) without forwarding the payload
-- to the frontend, and bake the pair through the production
-- executable packager's RTS-options argument. A payload
-- alone defaults the policy to @some@; a policy alone bakes an empty
-- payload. Neither present leaves packaging untouched. Payloads are
-- never interpreted here (the RTS parses them at startup): the only
-- checks are the wire grammar -- nonempty, at most 16384 bytes of
-- horizontal tab or printable ASCII, and not blank. Compile-only,
-- typecheck-only, Backpack and serialized doors never record a
-- payload (see the gates in 'parseMakeOptsFor' and 'makeMain').
validWithRtsOptsPayload :: String -> Bool
validWithRtsOptsPayload v =
  not (null v) && length v <= 16384
  && all (\c -> c == '\t' || (c >= ' ' && c <= '~')) v
  && not (null (words v))

-- | The baked row for a linked production jar, or 'Nothing' when
-- neither a payload nor an explicit policy was given.
-- See Note [Baked -with-rtsopts on the production link door].
bakedRtsOptions :: CompileCfg -> Maybe (String, String)
bakedRtsOptions cfg = case (ccRtsOptsPolicy cfg, ccWithRtsOpts cfg) of
  (Nothing, Nothing) -> Nothing
  (Just p, Nothing) -> Just (p, "")
  (Nothing, Just v) -> Just ("some", v)
  (Just p, Just v) -> Just (p, v)

#if __GLASGOW_HASKELL__ >= 914
validWarningName :: String -> Bool
validWarningName n = n `elem`
  [ "all-missed-specialisations", "compat-unqualified-imports", "cpp-undef"
  , "defaulted-exception-context", "deprecated-flags", "deriving-typeable"
  , "dodgy-exports", "dodgy-imports", "duplicate-exports"
  , "gadt-mono-local-binds", "implicit-lift", "incomplete-export-warnings"
  , "incomplete-patterns", "incomplete-record-selectors"
  , "incomplete-record-updates", "incomplete-uni-patterns", "invalid-haddock"
  , "missing-home-modules", "missing-methods", "missing-signatures"
  , "missed-specialisations", "name-shadowing", "overlapping-patterns"
  , "overflowed-literals", "partial-type-signatures"
  , "prepositive-qualified-module", "redundant-bang-patterns"
  , "redundant-constraints", "redundant-record-wildcards"
  , "redundant-strictness-flags", "safe", "simplifiable-class-constraints"
  , "tabs", "term-variable-capture", "type-defaults"
  , "unicode-bidirectional-format-characters"
  , "unrecognised-warning-flags", "unsupported-llvm-version"
  , "unused-foralls", "unused-imports", "unused-matches", "unused-packages"
  , "unused-record-wildcards", "unused-top-binds", "unused-type-patterns" ]

validWarningGroupName :: String -> Bool
validWarningGroupName n = n `elem`
  [ "all", "compat", "default", "everything", "extra"
  , "extended-warnings", "unused-binds", "warnings-deprecations" ]

validCustomWarningCategory :: String -> Bool
validCustomWarningCategory v
  | v == "deprecations" = True
  | Just cs <- stripPrefix "x-" v =
      not (null cs) && all (\c -> ('a' <= c && c <= 'z')
                              || ('A' <= c && c <= 'Z')
                              || ('0' <= c && c <= '9')
                              || c == '\'' || c == '-') cs
  | otherwise = False

validWarningControlName :: String -> Bool
validWarningControlName (c : cs) =
  ('a' <= c && c <= 'z')
    && all (\x -> ('a' <= x && x <= 'z') || ('0' <= x && x <= '9')
                  || x == '-') cs
validWarningControlName [] = False

isWarningFlag :: String -> Bool
isWarningFlag a
  | a `elem` [ "-W", "-Wall", "-Werror"
             , "-Wdefault", "-Wno-default", "-Weverything", "-Wno-everything"
             , "-Wcompat", "-Wno-compat", "-Wextra", "-Wno-extra"
             , "-Wextended-warnings", "-Wno-extended-warnings"
             , "-Wwarnings-deprecations", "-Wno-warnings-deprecations"
             , "-Wunused-binds", "-Wno-unused-binds", "-Wno-all" ] = True
  | Just p <- stripPrefix "-Wno-error=" a = errPayload p
  | Just p <- stripPrefix "-Werror=" a = errPayload p
  | Just p <- stripPrefix "-Wwarn=" a =
      validWarningGroupName p || validCustomWarningCategory p
  | Just n <- stripPrefix "-Wno-" a =
      validWarningName n || validCustomWarningCategory n
  | Just n <- stripPrefix "-W" a =
      validWarningName n || validCustomWarningCategory n
  | Just n <- stripPrefix "-fwarn-" a = validWarningControlName n
  | Just n <- stripPrefix "-fno-warn-" a = validWarningControlName n
  | otherwise = False
  where
    errPayload p = validWarningName p || validWarningGroupName p
                || validCustomWarningCategory p

-- Note [rtsopt150 malformed joined -rtsopts mode diagnostic]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- driver:T11789b pins GHC's own diagnostic for the misspelt joined
-- mode @-rtsopts=somw@. The valid joined modes are exactly
-- @all\/some\/none\/ignore\/ignoreAll@ (@GHC.Driver.Session@ flagSpec);
-- a letters-only payload outside that set names no real flag, so it
-- forwards through 'ccFrontendFlags' into the pinned session's
-- @parseDynamicFlags@ like every other frontend flag, where GHC's
-- own leftover handling renders the unrecognised-flag diagnostic
-- with its fuzzy suggestions (see 'GHC.Driver.MstgCapture'). It can
-- never compile, so admitting it here expands no valid semantics:
-- the supported valid modes ride only on the --make door (see
-- 'parseMakeOptsFor'), the valid-but-unsupported @all@ mode and
-- every unsafe payload (empty, or carrying digits, @=@ or
-- whitespace) refuse as unknown flags as before. The Backpack
-- door keeps
-- refusing joined spellings entirely ('validateBackpackRest').
validRtsoptsModes :: [String]
validRtsoptsModes = ["all", "some", "none", "ignore", "ignoreAll"]

malformedRtsoptsFlag :: String -> Bool
malformedRtsoptsFlag a = case stripPrefix "-rtsopts=" a of
  Just p -> not (null p) && p `notElem` validRtsoptsModes
         && all (\c -> ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z')) p
  Nothing -> False

-- The testsuite adapter accepts only the unsigned decimal argument
-- with an explicit equals sign. The pinned frontend also accepts glued
-- and signed values. Keep both production entry points on the same
-- grammar and let parseDynamicFlags apply the options in argv order.
refinementLevelFlag :: String -> Bool
refinementLevelFlag a = case stripPrefix "-frefinement-level-hole-fits=" a of
  Just p -> not (null p) && all (\c -> '0' <= c && c <= '9') p
  Nothing -> False

-- Note [TOP3 reduction-depth value flag]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pinned @Session.hs@ registers @-freduction-depth@ as
-- @intSuffix@ (@reductionDepth@, zero treated as infinite). Only
-- the canonical @=@ spelling with a 1..9 digit decimal payload
-- rides (the adapter @_REDUCTION_DEPTH_RE@ grammar); bare, signed,
-- non-decimal and overlong payloads refuse fail-closed here and
-- the pinned session's own @parseDynamicFlags@ applies the rest.
reductionDepthFlag :: String -> Bool
reductionDepthFlag a = case stripPrefix "-freduction-depth=" a of
  Just p -> not (null p) && length p <= 9
         && all (\c -> '0' <= c && c <= '9') p
  Nothing -> False

-- Note [flags8 pmcheck-models value flag]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pinned @Session.hs@ registers @-fmax-pmcheck-models@ as
-- @intSuffix@ (@maxPmCheckModels@; zero disables model
-- enumeration). Only the canonical @=@ spelling with a 1..9
-- digit decimal payload rides (the adapter
-- @_MAX_PMCHECK_MODELS_RE@ grammar); bare, signed, non-decimal
-- and overlong payloads refuse fail-closed here and the pinned
-- session's own @parseDynamicFlags@ applies the rest.
maxPmCheckModelsFlag :: String -> Bool
maxPmCheckModelsFlag a = case stripPrefix "-fmax-pmcheck-models=" a of
  Just p -> not (null p) && length p <= 9
         && all (\c -> '0' <= c && c <= '9') p
  Nothing -> False

-- Note [lflags205 numeric frontend operands]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pinned @Session.hs@ registers @-dppr-cols@ and
-- @-dunique-increment@ as @IntSuffix@ (@CmdLine@ @parseInt@\/
-- @reads@) and @-dinitial-unique@ as @Word64Suffix@
-- (@parseWord64@). This predicate starts with the testsuite adapter
-- dialect -- @-dppr-cols@ in @=@ or joined spelling, both
-- unique seeds @=@-only, decimal payloads -- and rides admitted
-- tokens verbatim, in argv order, into 'ccFrontendFlags', so the
-- pinned session's own last-wins @parseDynamicFlags@ applies them
-- (the seeds reach @initUniqSupply@ there). Sign follows the
-- downstream type: signed decimal for the two @Int@ operands,
-- unsigned decimal only for the @Word64@ seed (a sign there is not
-- a @Word64@ @reads@ spelling GHC can own). Payloads must also fit
-- the type: @reads@ wraps on overflow, so out-of-range and
-- very-long-digit payloads refuse here fail-closed instead of
-- riding to a wrapped @DynFlags@ value. Bounds compare the
-- zero-stripped magnitude (64-bit @Int@\/@Word64@ machine model),
-- so leading zeros never decide the verdict and no unbounded
-- numeric conversion is ever performed. Never on the @--run@ door
-- ('runFrontendFlag').
decimalMagnitudeInRange :: String -> String -> Bool
decimalMagnitudeInRange boundDigits digits =
  case dropWhile (== '0') digits of
    [] -> True
    magnitude -> length magnitude < length boundDigits
              || (length magnitude == length boundDigits
                  && magnitude <= boundDigits)

isDecimalDigit :: Char -> Bool
isDecimalDigit c = '0' <= c && c <= '9'

signedInt64Payload :: String -> Bool
signedInt64Payload payload =
  case payload of
    '-' : ds -> not (null ds) && all isDecimalDigit ds
             && decimalMagnitudeInRange "9223372036854775808" ds
    '+' : ds -> not (null ds) && all isDecimalDigit ds
             && decimalMagnitudeInRange "9223372036854775807" ds
    ds -> not (null ds) && all isDecimalDigit ds
       && decimalMagnitudeInRange "9223372036854775807" ds

word64Payload :: String -> Bool
word64Payload payload =
  not (null payload) && all isDecimalDigit payload
  && decimalMagnitudeInRange "18446744073709551615" payload

-- The pinned genSym masks the global counter to uNIQUE_BITS. Only
-- odd increments traverse every value before repeating. In particular,
-- zero and multiples of the modulus repeat on the very next request.
-- Check the decimal units digit after validating the signed operand.
fullPeriodIncrement :: String -> Bool
fullPeriodIncrement p = signedInt64Payload p && case reverse p of
  d : _rest -> d `elem` ("13579" :: String)
  [] -> False

numericOperandFlag :: String -> Bool
numericOperandFlag a
  | Just p <- stripPrefix "-dppr-cols=" a = signedInt64Payload p
  | Just p <- stripPrefix "-dppr-cols" a = signedInt64Payload p
  | Just p <- stripPrefix "-dppr-user-length=" a = signedInt64Payload p
  | Just p <- stripPrefix "-dppr-user-length" a = signedInt64Payload p
  | Just p <- stripPrefix "-dunique-increment=" a = fullPeriodIncrement p
  | Just p <- stripPrefix "-dinitial-unique=" a = word64Payload p
  | otherwise = False
#endif

frontendFlag :: String -> Bool
#if __GLASGOW_HASKELL__ >= 914
frontendFlag a = ("-X" `isPrefixOf` a && length a > 2)
              || malformedRtsoptsFlag a
              || a `elem` [ "-fdicts-strict", "-fspec-constr", "-flate-dmd-anal"
                          , "-funbox-small-strict-fields"
                          , "-haddock", "-ddump-parsed"
                          , "-ddump-types", "-ddump-json"
                          , "-ddump-deriv", "-ddump-dmdanal", "-ddump-ds"
                          , "-ddump-exitify", "-ddump-parsed-ast", "-ddump-prep"
                          , "-ddump-rn", "-ddump-rn-ast", "-ddump-rule-firings"
                          , "-ddump-rule-rewrites", "-ddump-cmm-from-stg", "-ddump-rules", "-ddump-spec"
                          , "-ddump-splices", "-ddump-tc", "-ddump-tc-ast"
                          , "-ddump-to-file", "-ddump-stg-final", "-ddump-simpl", "-dsuppress-all", "-dsuppress-uniques"
                          , "-dno-typeable-binds"
                          , "-fwrite-ide-info", "-fno-write-ide-info"
                          , "-fvalidate-ide-info", "-fno-validate-ide-info"
                          , "-fprint-explicit-foralls", "-fno-print-explicit-foralls"
                          , "-fprint-explicit-coercions", "-fno-print-explicit-coercions"
                          , "-fignore-asserts", "-fno-ignore-asserts"
                          , "-fpolymorphic-specialisation", "-fno-polymorphic-specialisation"
                          , "-fforce-recomp", "-fno-force-recomp"
                          , "-fhide-source-paths", "-fno-hide-source-paths"
                          , "-fcheck-prim-bounds", "-fno-check-prim-bounds"
                          , "-cpp", "-funoptimized-core-for-interpreter"
                          , "-dlint", "-dlinear-core-lint", "-dkeep-comments"
                          , "-dsuppress-ticks", "-dsuppress-idinfo"
                          , "-funbox-strict-fields", "-fspecialise-aggressively"
                          , "-fno-full-laziness", "-fexpose-all-unfoldings"
                          , "-fno-worker-wrapper", "-fpedantic-bottoms", "-floopification"
                          , "-dppr-debug", "-ddump-hie", "-fno-version-macros"
                          , "-fomit-interface-pragmas", "-fno-omit-interface-pragmas"
                          , "-fworker-wrapper-cbv", "-ddebug-output"
                          , "-fprint-error-index-links=always", "-ferror-spans"
                          , "-ffull-laziness"
                          , "-flocal-float-out-top-level", "-fno-local-float-out-top-level"
                          , "-fsolve-constant-dicts", "-fno-solve-constant-dicts"
                          , "-fno-dicts-strict"
                          , "-fkeep-auto-rules", "-fno-keep-auto-rules"
                          , "-fignore-interface-pragmas", "-fno-ignore-interface-pragmas"
                          , "-fno-print-explicit-kinds"
                          , "-fdiagnostics-color=always"
                          , "-fdiagnostics-as-json", "-fno-diagnostics-as-json"
                          , "-ffloat-in", "-fno-float-in"
                          , "-fliberate-case", "-fno-liberate-case"
                          , "-fstatic-argument-transformation"
                          , "-fno-static-argument-transformation"
                          , "-fno-safe-haskell", "-fcatch-nonexhaustive-cases"
                          , "-fno-catch-nonexhaustive-cases"
                          , "-no-haddock"
                          , "-ddump-full-laziness", "-ddump-float-in"
                          , "-ddump-liberate-case"
                          , "-ddump-static-argument-transformation"
                          , "-ddump-rn-trace", "-ddump-if-trace"
                          , "-ddump-tc-trace"
                          , "-fdiagnostics-show-caret", "-fprint-explicit-kinds"
                          , "-fprint-typechecker-elaboration", "-fdefer-type-errors"
                          , "-fno-max-valid-hole-fits", "-fno-show-error-context"
                          , "-dsuppress-unfoldings"
                          , "-funclutter-valid-hole-fits", "-fsort-by-subsumption-hole-fits"
                          , "-fno-max-refinement-hole-fits", "-fabstract-refinement-hole-fits"
                          , "-fdefer-typed-holes", "-fno-defer-typed-holes"
                          , "-fdefer-out-of-scope-variables", "-fdefer-diagnostics"
                          , "-fenable-th-splice-warnings", "-fprint-explicit-runtime-reps"
                          , "-fprint-expanded-synonyms", "-fprint-equality-relations"
                          , "-dcore-lint", "-dstg-lint", "-dcmm-lint"
                          , "-dtag-inference-checks"
                          , "-fno-dump-with-ways", "-no-user-package-db"
                          , "-rtsopts", "-fno-warn-missed-specialisations"
                          , "-fshow-warning-groups"
                          , "-fdiagnostics-color=never"
                          , "-fno-diagnostics-show-caret"
                          , "-fprint-error-index-links=never"
                          , "-Werror=compat", "-dno-debug-output"
                          , "-v0", "-v", "-v1", "-v2", "-v3", "-w" ]
              || refinementLevelFlag a
              || reductionDepthFlag a
              || maxPmCheckModelsFlag a
              || numericOperandFlag a
              || isWarningFlag a
              || cppDefineFlag a
#else
frontendFlag _ = False
#endif

-- | Glued CPP macro defines/undefs (@-DNAME@, @-DNAME=VAL@, @-UNAME@).
-- Rejects empty operands, invalid C macro identifiers, whitespace, and
-- control bytes; Backpack blocks these explicitly via 'backpackFrontendFlag'.
cppDefineFlag :: String -> Bool
cppDefineFlag ('-' : 'D' : rest) = case break (== '=') rest of
  (name, []) -> validMacroIdent name
  (name, _ : val) ->
    validMacroIdent name
      && not (null val)
      && all (\c -> c > ' ' && c /= '\127') val
cppDefineFlag ('-' : 'U' : rest) = validMacroIdent rest
cppDefineFlag _ = False

validMacroIdent :: String -> Bool
validMacroIdent (c : cs) =
  (isAsciiLetter c || c == '_')
    && all (\x -> isAsciiLetter x || isDigit x || x == '_') cs
  where
    isAsciiLetter x = ('A' <= x && x <= 'Z') || ('a' <= x && x <= 'z')
validMacroIdent [] = False

-- | Record the canonical @-ddump-stg-final@ frontend flag once:
-- repeated spellings (@-ddump-stg-final@ \/ @--ddump-stg-final@) must
-- not multiply the pinned frontend's per-module dump. Exact token
-- only -- never a prefix of @-ddump-mstg@ or any sibling dump.
-- See Note [W280 -ddump-stg-final / -ddump-mstg parity].
withStgFinalFrontendFlag :: CompileCfg -> CompileCfg
withStgFinalFrontendFlag cfg
  | "-ddump-stg-final" `elem` ccFrontendFlags cfg = cfg
  | otherwise = cfg {ccFrontendFlags = ccFrontendFlags cfg ++ ["-ddump-stg-final"]}

-- Note [Goal 0037 -main-is production entry]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC @-main-is M.f@ (pair or @=@ form, last wins exactly as GHC's
-- @setMainIs@) names the declaring module @M@ and entry function @f@
-- of the user action. Both compile doors record the raw operand on
-- 'ccMainIs' and 'captureSources' forwards it verbatim into the
-- pinned GHC session's DynFlags parse, so capture in executable
-- mode preserves @mainModuleNameIs@\/@mainFunIs@ and GHC's own
-- typechecker generates the canonical synthetic @:Main.main =
-- runMainIO M.f@ binding inside module @M@. No source adapter is
-- synthesized and no user module is renamed. @--entry main@ on the
-- boot-jar app doors still names that canonical synthetic root;
-- 'mainIsDeclaringModule' only reports the module GHC recorded so
-- packaging can require the manifest's declaring module to be the
-- real one (never a spoofed @Main@). Admitted on the production
-- boot-jar runnable-app doors (single-file and @--make@ link
-- mode) and on the production compile-only make door
-- (@--make -c@ with @--boot-jar@): there the checked operand
-- forwards into the pinned capture with its real
-- @mainModuleNameIs@\\/@mainFunIs@ semantics and no link step (or
-- packaging root) follows, exactly as upstream @-c -main-is@
-- behaves. The direct library door (@--boot-archive@), the
-- @-fno-code@ typecheck-only door ('noCodeDispatch' refuses
-- @ccMainIs@ there) and all other non-production modes refuse
-- @-main-is@ before capture. See Note [Goal 0037 --boot-jar production boot index]
-- and Note [GHC owns IO startup] in @GHC.Driver.MstgCapture@.

-- | Dot segments of a @-main-is@ operand.
mainIsSegs :: String -> [String]
mainIsSegs s = case break (== '.') s of
  (a, '.' : rest) -> a : mainIsSegs rest
  (a, _other) -> [a]

validMainIsModSeg :: String -> Bool
validMainIsModSeg (c : cs) = isUpper c && all (\x -> isAlphaNum x || x == '_') cs
validMainIsModSeg [] = False

validMainIsFunSeg :: String -> Bool
validMainIsFunSeg (c : cs) =
  (isLower c || c == '_') && all (\x -> isAlphaNum x || x == '_' || x == '\'') cs
validMainIsFunSeg [] = False

-- Note [diag218 SepArg check operands]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pinned @Session.hs@ registers @-dinline-check@ and
-- @-drule-check@ as @SepArg@ (@CmdLine@ @processOneArg@\/@arg_ok@):
-- only the exact bare token matches, consuming the next argv token
-- unconditionally as its operand (a trailing bare token is GHC's
-- missing-argument error, pinned by @driver:T9776@; glued payload
-- spellings are not this flag at all).  Both make-door parsers
-- claim the same proven-safe envelope as
-- @unified_testsuite_argv._check_pair_operand@: an ASCII
-- identifier-prefix word, never flag-led or source-shaped, and
-- record the verbatim pair in 'ccFrontendFlags' in argv order for
-- the pinned session's own @parseDynamicFlags@.
validCheckOperand :: String -> Bool
validCheckOperand (c : cs) =
  (('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || c == '_')
    && all (\x -> ('a' <= x && x <= 'z') || ('A' <= x && x <= 'Z')
               || ('0' <= x && x <= '9') || x == '_' || x == '\'') cs
validCheckOperand [] = False

-- | Shape GHC's @setMainIs@ accepts: module segments capitalised,
-- an optional trailing variable occurrence as the function; a
-- trailing capitalised segment (or a lone capitalised segment) is
-- a module whose entry function is the default @main@.
validMainIs :: String -> Bool
validMainIs arg = case reverse (mainIsSegs arg) of
  [] -> False
  end : parents -> all validMainIsModSeg parents
    && (validMainIsFunSeg end || validMainIsModSeg end)

-- | The module containing the binding. An unqualified function
-- names a binding in Main. The linker always enters :Main.main.
mainIsDeclaringModule :: Maybe String -> String
mainIsDeclaringModule Nothing = "Main"
mainIsDeclaringModule (Just arg) = case reverse (mainIsSegs arg) of
  end : parents | validMainIsFunSeg end -> case parents of
    [] -> "Main"
    _ : _ -> intercalate "." (reverse parents)
  _ -> arg

-- | Validate and record one @-main-is@ operand (last wins, as GHC).
setMainIsCfg :: String -> CompileCfg -> Either String CompileCfg
setMainIsCfg v cfg
  | validMainIs v = Right cfg {ccMainIs = Just v}
  | otherwise = Left ("invalid argument to flag -main-is: " ++ v)

-- Note [Goal 0037 -this-unit-id home unit identity]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pinned session must see the home unit before it creates module
-- identities. Pass the flag through capture, keeping the unit in the
-- interface, MSTG and class names consistent. A serialized input already
-- owns its identity. On a real single-unit production executable
-- link the selected unit is forwarded to packaging, which admits a
-- named root only when it equals the captured, declaring-document,
-- entry-record and manifest units; every other door keeps the
-- compile-only admission below.
-- The testsuite adapter handles shell quoting. Accept only a bare unit
-- here so capture and the raw -fno-code argv agree on its spelling.
-- See Note [Goal 0037 -main-is production entry].

-- | ASCII alphanumeric test (deliberately not Unicode 'isAlphaNum').
isAsciiAlphaNum :: Char -> Bool
isAsciiAlphaNum c =
  ('0' <= c && c <= '9') || ('A' <= c && c <= 'Z') || ('a' <= c && c <= 'z')

-- | Home-unit identity grammar (see Note above).
validThisUnitId :: String -> Bool
validThisUnitId (c : cs) =
  (isAsciiAlphaNum c || c == '_')
    && all (\x -> isAsciiAlphaNum x || x == '-' || x == '.' || x == '_' || x == '+') cs
validThisUnitId [] = False

-- | Validate and record one @-this-unit-id@ operand; a second
-- occurrence in either spelling refuses.
setThisUnitIdCfg :: String -> CompileCfg -> Either String CompileCfg
setThisUnitIdCfg v cfg
  | ccThisUnitId cfg /= Nothing = Left "duplicate -this-unit-id"
  | validThisUnitId v = Right cfg {ccThisUnitId = Just v}
  | otherwise = Left ("invalid argument to flag -this-unit-id: " ++ v)

-- Note [MHU -this-package-name and -reexported-module identity flags]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pinned @Session.hs@ registers @-this-package-name@ as
-- @hasArg setPackageName@ (last wins: @thisPackageName = Just p@)
-- and @-reexported-module@ as @HasArg addReexportedModule@
-- (accumulates onto @reexportedModules@, each operand parsed by
-- @parseReexportedModule@).  The MHU unit files ride both beside
-- @-this-unit-id@ (w274): ``-this-package-name p1`` on every
-- @unitP*@ file, ``-reexported-module Data.Text`` in
-- @reexport/unitP1@, ``-reexported-module B`` in the warnings
-- unit.  Both compile doors therefore claim the exact pair and
-- @=@ spellings under the adapter grammar -- the package name
-- shares 'validThisUnitId' exactly (adapter @_UNIT_ID_RE@ minus
-- the @-file lead; no quote stripping, that is @-this-unit-id@'s
-- T22424 spelling), a reexported module is dotted uppercase-led
-- segments with primes (adapter @_PACKAGE_MOD@; the pinned
-- parser's @Mod as Alias@ renaming refuses here, as the adapter
-- refuses it) -- and record the validated tokens verbatim, in
-- argv order, repeats included, in 'ccFrontendFlags' for the
-- pinned session's @parseDynamicFlags@, mirroring the
-- @-hide-package@\\/@-trust@ rider shape.  Missing, flag-led,
-- empty, whitespace-carrying and glued spellings refuse at the
-- door.  Serialized inputs carry their own home unit, so
-- 'loadInputsWith' refuses both there; the @--make@ door stays
-- compile-only like @-this-unit-id@ (link/entry doors take no
-- home-unit package identity).  See Note [Goal 0037
-- -this-unit-id home unit identity].
--
-- @-hidden-module@ rides the same lane under the same grammar:
-- the pinned @Session.hs@ registers it as
-- @HasArg addHiddenModule@ (@Set.insert (mkModuleName p)@ --
-- unlike @parseReexportedModule@ there is no @Mod as Alias@
-- renaming parser, so that spelling refuses here too), and the
-- raw MHU unit files carry the pair form (``-hidden-module C``
-- in @unitWarnings@, ``-hidden-module MV2`` in @unitMV@).  Both
-- compile doors therefore claim its exact pair and @=@
-- spellings under 'validHiddenModule' (the
-- 'validReexportedModule' grammar verbatim), record them in
-- 'ccFrontendFlags' in argv order, repeats included, refuse on
-- serialized inputs, and stay compile-only like the flags
-- above.  The @OPTIONS_GHC@ pragma lane is untouched: the
-- pinned frontend itself refuses @-hidden-module=A@ there.

-- | @-this-package-name@ operand grammar: exactly the home-unit
-- identity grammar of 'validThisUnitId' (see Note above).
validThisPackageName :: String -> Bool
validThisPackageName = validThisUnitId

-- | One dotted module segment of a @-reexported-module@ operand:
-- ASCII uppercase-led, alphanumerics/underscore/primes after.
validReexportedSeg :: String -> Bool
validReexportedSeg (c : cs) =
  ('A' <= c && c <= 'Z')
    && all (\x -> ('a' <= x && x <= 'z') || ('A' <= x && x <= 'Z')
               || ('0' <= x && x <= '9') || x == '_' || x == '\'') cs
validReexportedSeg [] = False

-- | Validate one @-reexported-module@ operand (see Note above).
validReexportedModule :: String -> Bool
validReexportedModule v = case mainIsSegs v of
  [] -> False
  segs -> all validReexportedSeg segs

-- | Validate one @-hidden-module@ operand (see Note above):
-- exactly the 'validReexportedModule' dotted grammar.
validHiddenModule :: String -> Bool
validHiddenModule = validReexportedModule

-- Note [Working-dir paths resolved once, never chdir]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pinned @Session.hs@ registers @-working-dir@ as
-- @hasArg setWorkingDirectory@ (@workingDirectory = Just p@,
-- last wins in argv order; pair, @=@ and glued spellings all
-- parse there) and never performs a real @chdir@:
-- @augmentByWorkingDirectory@ offsets every relative path
-- (targets in @Downsweep@/@Pipeline@, import paths in
-- @Finder.augmentImports@, include paths in @Cpp@), leaving
-- absolute paths untouched, so flag position relative to roots
-- or @-i@ is irrelevant -- the final @DynFlags@ value governs.
-- Both compile doors therefore claim exactly the checked pair
-- and @=@ spellings (adapter @_is_working_dir_value@ grammar:
-- nonempty relative components @[A-Za-z0-9_][A-Za-z0-9_.-]*@, so
-- traversal, absolute, dash-led, blank and whitespace values
-- refuse; glued spellings refuse as unknown flags) verbatim, in
-- argv order, repeats included, in 'ccFrontendFlags'.  The
-- effective (last) value is then resolved ONCE here -- never a
-- @chdir@ -- for this driver's own discovery and canonical
-- checks, and handed VERBATIM to the pinned capture on the real
-- capture path: 'capturePinnedSources' passes raw spellings and
-- intact @ccFrontendFlags@, so pinned GHC offsets targets,
-- @-i@/@-I@/@-hidir@/@-odir@ exactly once inside its own
-- session AND @qGetPackageRoot@ returns the effective dir for
-- TH splices (stripping the token made it fall back to @"."@,
-- e.g. @multipleHomeUnits_single5@ reading @./data@).  The
-- capture's own existence preflight (in
-- @GHC.Driver.MstgCapture@) offsets raw paths once for its
-- filesystem probes and error spelling only.  The @--make@
-- door offsets its discovery roots/search dirs (and the
-- canonical-root checks that read files themselves) the same
-- way for driver-side use; only the deferred lanes that hand
-- pinned driver-discovered actuals (non-production topo,
-- 'compileRoot') keep strip+offset, with the token removed so
-- pinned offsets nothing.  Serialized inputs
-- carry their own paths, so 'loadInputsWith' refuses the flag
-- there; output paths keep their private-output guards
-- untouched (never offset here).  Under an effective
-- working-dir the ACTUAL paths are also guarded once, before
-- any discovery, file access, or publication
-- ('guardWorkingDirPaths'): the working-dir itself, every
-- explicit root, and every @-i@ include dir (relative-offset
-- or absolute) must resolve inside the canonical invocation
-- directory, and the directories must exist as directories --
-- a symlinked/traversing escape, or a missing, file-shaped,
-- dangling, or inaccessible directory, refuses
-- deterministically.  Symlinks resolving inside, legitimate
-- absolute paths inside, and the no-working-dir behaviour are
-- unchanged.  The direct (@parseCompileOpts@), @--make@
-- (@parseMakeOptsFor@), typecheck-only, and capture doors all
-- call the same guard; never a @chdir@.

-- | One @-working-dir@ path component: ASCII alphanumerics,
-- underscore or @-@ after an alphanumeric/underscore lead.
validWorkingDirSeg :: String -> Bool
validWorkingDirSeg (c : cs) =
  (isAsciiAlphaNum c || c == '_')
    && all (\x -> isAsciiAlphaNum x || x == '.' || x == '-' || x == '_') cs
validWorkingDirSeg [] = False

-- | Validate one @-working-dir@ operand (see Note above): a
-- nonempty relative path of valid components, no @.@/@..@
-- traversal smuggling.
validWorkingDir :: String -> Bool
validWorkingDir v =
  let segs = splitOnChar '/' v
  in not (null v) && all validWorkingDirSeg segs

splitOnChar :: Char -> String -> [String]
splitOnChar c s = case break (== c) s of
  (a, []) -> [a]
  (a, _ : rest) -> a : splitOnChar c rest

-- | Effective @-working-dir@ of a frontend-flag list: the last
-- validated pair\/@=@ operand (pinned last-wins), 'Nothing' when
-- absent.  Both parsers record only validated tokens, so any
-- token seen here is well-formed.
workingDirOfFlags :: [String] -> Maybe String
workingDirOfFlags = go Nothing
  where
    go acc [] = acc
    go _acc ("-working-dir" : v : rest) = go (Just v) rest
    go acc (a : rest)
      | Just v <- stripPrefix "-working-dir=" a = go (Just v) rest
      | otherwise = go acc rest

-- | Offset a relative path by the effective working-dir,
-- pinned-style: absolute paths and the no-working-dir case pass
-- through unchanged.
offsetByWorkingDir :: Maybe String -> FilePath -> FilePath
offsetByWorkingDir Nothing p = p
offsetByWorkingDir (Just wd) p = case p of
  ('/' : _) -> p
  _ -> wd </> p

-- | Is the canonical path @p@ the canonical directory @dir@
-- itself or underneath it?  Both sides are canonical
-- ('canonicalizePath'), so a string prefix test on a
-- separator boundary is exact.
pathInsideDir :: FilePath -> FilePath -> Bool
pathInsideDir dir p
  | dir == "/" = "/" `isPrefixOf` p
  | otherwise = p == dir || (dir ++ "/") `isPrefixOf` p

-- | Canonicalize an existing path, refusing deterministically.
canonOrLeft :: String -> FilePath -> IO (Either String FilePath)
canonOrLeft what p = do
  r <- try (canonicalizePath p) :: IO (Either SomeException FilePath)
  pure $ case r of
    Left e -> Left (what ++ ": cannot resolve " ++ p
                    ++ " under -working-dir: " ++ show e)
    Right q -> Right q

-- | The actual @what@ path must name an existing directory
-- resolving inside the canonical invocation directory @cwd@.
checkDirPath :: FilePath -> String -> FilePath -> IO (Either String ())
checkDirPath cwd what actual = do
  r <- try (doesDirectoryExist actual) :: IO (Either SomeException Bool)
  case r of
    Left e -> pure (Left (what ++ " is inaccessible under -working-dir: "
                         ++ actual ++ ": " ++ show e))
    Right False ->
      pure (Left (what ++ " does not name an existing directory "
                 ++ "under -working-dir: " ++ actual))
    Right True -> do
      q <- canonOrLeft what actual
      pure $ case q of
        Left e -> Left e
        Right qq
          | pathInsideDir cwd qq -> Right ()
          | otherwise -> Left (what ++ " resolves outside the invocation "
                               ++ "directory (symlink escape through "
                               ++ "-working-dir): " ++ actual ++ " -> " ++ qq)

-- | The actual @what@ path must name an existing file resolving
-- inside the canonical invocation directory @cwd@.
checkFilePath :: FilePath -> String -> FilePath -> IO (Either String ())
checkFilePath cwd what actual = do
  r <- try (doesFileExist actual) :: IO (Either SomeException Bool)
  case r of
    Left e -> pure (Left (what ++ " is inaccessible under -working-dir: "
                         ++ actual ++ ": " ++ show e))
    Right False ->
      pure (Left (what ++ " does not name an existing file "
                 ++ "under -working-dir: " ++ actual))
    Right True -> do
      q <- canonOrLeft what actual
      pure $ case q of
        Left e -> Left e
        Right qq
          | pathInsideDir cwd qq -> Right ()
          | otherwise -> Left (what ++ " resolves outside the invocation "
                               ++ "directory (symlink escape through "
                               ++ "-working-dir): " ++ actual ++ " -> " ++ qq)

-- | Guard the ACTUAL (offset-once) paths under an effective
-- @-working-dir@ before any discovery, access, or publication
-- (see Note [Working-dir paths resolved once, never chdir]):
-- the working-dir itself, every Haskell/@.hs-boot@/@.c@ root, and
-- every @-i@ include dir must exist in kind and resolve inside
-- the canonical invocation directory.  No working-dir is the
-- identity, preserving the existing behaviour exactly.
guardWorkingDirPaths :: Maybe String -> [FilePath] -> [FilePath]
                     -> IO (Either String ())
guardWorkingDirPaths Nothing _roots _incs = pure (Right ())
guardWorkingDirPaths (Just wd) roots incs = do
  cwdR <- try (canonicalizePath ".") :: IO (Either SomeException FilePath)
  case cwdR of
    Left e -> pure (Left ("-working-dir: cannot resolve the invocation "
                          ++ "directory: " ++ show e))
    Right cwd -> do
      let rootPaths = [p | p <- roots
                         , isHsInput p || isBootInput p || ".c" `isSuffixOf` p]
          checks = checkDirPath cwd "-working-dir" wd
                   : [ checkDirPath cwd "include directory"
                         (offsetByWorkingDir (Just wd) d)
                     | d <- incs ]
                   ++ [ checkFilePath cwd "root"
                            (offsetByWorkingDir (Just wd) p)
                      | p <- rootPaths ]
      results <- sequence checks
      pure $ case [e | Left e <- results] of
        (e : _es) -> Left e
        [] -> Right ()

-- | Guard reported home-graph source paths under an effective
-- @-working-dir@: every path must exist as a file resolving
-- inside the canonical invocation directory (see
-- 'guardWorkingDirPaths').  Graph reports list home sources
-- only, so shipped-library and absolute package paths never
-- reach this check; callers run it before any publication
-- driven by a report.  No working-dir is the identity.
guardHomeSourcePaths :: Maybe String -> String -> [FilePath]
                     -> IO (Either String ())
guardHomeSourcePaths Nothing _what _paths = pure (Right ())
guardHomeSourcePaths (Just _wd) what paths = do
  cwdR <- try (canonicalizePath ".") :: IO (Either SomeException FilePath)
  case cwdR of
    Left e -> pure (Left ("-working-dir: cannot resolve the invocation "
                         ++ "directory: " ++ show e))
    Right cwd -> do
      results <- mapM (checkFilePath cwd what) paths
      pure $ case [e | Left e <- results] of
        (e : _es) -> Left e
        [] -> Right ()

-- Note [Working-dir transitive guard on the direct door]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'loadInputsWith' captures explicit Haskell roots through the
-- pinned graph, which also reads transitive home modules found
-- via the offset @-i@ dirs; those paths are not in any caller
-- report on this door.  Under an effective @-working-dir@ the
-- capture therefore runs in a graph-reporting mode (see
-- 'captureSourcesWithGraph') and every reported graph source
-- is guarded with 'guardHomeSourcePaths' before the captured
-- modules are used -- the same post-capture guard the link
-- lane runs.  The graph is the pinned frontend's own, so
-- multiline and CPP-generated imports are resolved exactly as
-- the capture resolves them; no working-dir is the identity
-- (the plain capture runs verbatim).  A capture that succeeds
-- without ever reporting its graph refuses fail-closed.
-- Reported paths are the capture's actual (offset-once) paths
-- and are guarded as-is: offsetting them again would resolve
-- the working-dir twice.  Roots stay raw into the capture,
-- whose pinned offset is applied exactly once there.

-- | Drop every @-working-dir@ pair\/@=@ token, preserving the
-- order of all remaining tokens.
stripWorkingDirFlags :: [String] -> [String]
stripWorkingDirFlags [] = []
stripWorkingDirFlags ("-working-dir" : _v : rest) = stripWorkingDirFlags rest
stripWorkingDirFlags (a : rest)
  | "-working-dir=" `isPrefixOf` a = stripWorkingDirFlags rest
  | otherwise = a : stripWorkingDirFlags rest

parseCompileOpts :: [String] -> Either String (CompileCfg, [FilePath])
parseCompileOpts = go defaultCompileCfg []
  where
    finish cfg inputs = case invalidPkgName (ccPackages cfg) of
      Just bad -> Left ("invalid package name for flag -package: " ++ bad)
      Nothing -> case checkHaddockOpts (ccHaddockOpts cfg) of
        Just badOpt -> Left ("invalid argument to flag -haddock-opts: " ++ badOpt)
        Nothing -> Right (cfg, reverse inputs)
    go cfg inputs [] = finish cfg inputs
    go cfg inputs ("--" : rest) = case invalidPkgName (ccPackages cfg) of
      Just bad -> Left ("invalid package name for flag -package: " ++ bad)
      Nothing -> case checkHaddockOpts (ccHaddockOpts cfg) of
        Just badOpt -> Left ("invalid argument to flag -haddock-opts: " ++ badOpt)
        Nothing -> Right (cfg, reverse inputs ++ rest)
    go cfg inputs ("-i" : rest) = needOpt cfg inputs "-i" rest (\v c -> c {ccIncludeDirs = ccIncludeDirs c ++ [v]})
    go cfg inputs ("-package-db" : rest) = needOpt cfg inputs "-package-db" rest (\v c -> c {ccPkgDbs = ccPkgDbs c ++ [v]})
    go cfg inputs ("--package-db" : rest) = needOpt cfg inputs "-package-db" rest (\v c -> c {ccPkgDbs = ccPkgDbs c ++ [v]})
    go cfg inputs ("-package" : rest) = needOpt cfg inputs "-package" rest addPackage
    go cfg inputs ("--package" : rest) = needOpt cfg inputs "-package" rest addPackage
    go cfg inputs ("-hide-all-packages" : rest) = go (cfg {ccHideAll = True}) inputs rest
    go cfg inputs ("--hide-all-packages" : rest) = go (cfg {ccHideAll = True}) inputs rest
    -- See Note [hide-package on the compile doors].
    go cfg inputs ("-hide-package" : rest) = case rest of
      [] -> Left "missing argument to flag -hide-package"
      (v : more)
        | validHidePkgName v ->
            go (cfg {ccFrontendFlags = ccFrontendFlags cfg ++ ["-hide-package", v]}) inputs more
        | otherwise -> Left (hideValueRefusal v)
    -- See Note [ignore-package on the regular compile lane]: no
    -- clause here -- the direct door takes no -ignore-package.
    -- See Note [Safe Haskell trust flags on the compile doors]:
    -- pair forms record both tokens in ccFrontendFlags, in order.
    go cfg inputs ("-trust" : rest) = case rest of
      [] -> Left "missing argument to flag -trust"
      (v : more)
        | validTrustPkgName v ->
            go (cfg {ccFrontendFlags = ccFrontendFlags cfg ++ ["-trust", v]}) inputs more
        | otherwise -> Left (trustValueRefusal "-trust" v)
    go cfg inputs ("-distrust" : rest) = case rest of
      [] -> Left "missing argument to flag -distrust"
      (v : more)
        | validTrustPkgName v ->
            go (cfg {ccFrontendFlags = ccFrontendFlags cfg ++ ["-distrust", v]}) inputs more
        | otherwise -> Left (trustValueRefusal "-distrust" v)
    go cfg inputs ("-haddock-opts" : rest) = needOpt cfg inputs "-haddock-opts" rest (\v c -> c {ccHaddockOpts = ccHaddockOpts c ++ [v]})
    go cfg inputs ("--haddock-opts" : rest) = needOpt cfg inputs "-haddock-opts" rest (\v c -> c {ccHaddockOpts = ccHaddockOpts c ++ [v]})
    go cfg inputs ("-o" : rest) = needOpt cfg inputs "-o" rest (\v c -> c {ccOut = Just v})
    go cfg inputs ("--entry" : rest) = needOpt cfg inputs "--entry" rest (\v c -> c {ccEntry = v, ccEntrySet = True})
    go cfg inputs ("-main-is" : rest) = case rest of
      [] -> Left "missing argument to flag -main-is"
      (v : more) -> case setMainIsCfg v cfg of
        Left why -> Left why
        Right cfg' -> go cfg' inputs more
    go cfg inputs ("-this-unit-id" : rest) = case rest of
      [] -> Left "missing argument to flag -this-unit-id"
      (v : more) -> case setThisUnitIdCfg v cfg of
        Left why -> Left why
        Right cfg' -> go cfg' inputs more
    -- See Note [MHU -this-package-name and -reexported-module
    -- identity flags]: validated pairs ride ccFrontendFlags in
    -- argv order, repeats included (pinned last-wins/accumulate).
    go cfg inputs ("-this-package-name" : rest) = case rest of
      [] -> Left "missing argument to flag -this-package-name"
      (v : more)
        | validThisPackageName v ->
            go (cfg {ccFrontendFlags = ccFrontendFlags cfg ++ ["-this-package-name", v]}) inputs more
        | otherwise -> Left ("unsupported -this-package-name value: " ++ v)
    go cfg inputs ("-reexported-module" : rest) = case rest of
      [] -> Left "missing argument to flag -reexported-module"
      (v : more)
        | validReexportedModule v ->
            go (cfg {ccFrontendFlags = ccFrontendFlags cfg ++ ["-reexported-module", v]}) inputs more
        | otherwise -> Left ("unsupported -reexported-module value: " ++ v)
    -- See Note [MHU -this-package-name and -reexported-module
    -- identity flags]: -hidden-module rides the same lane.
    go cfg inputs ("-hidden-module" : rest) = case rest of
      [] -> Left "missing argument to flag -hidden-module"
      (v : more)
        | validHiddenModule v ->
            go (cfg {ccFrontendFlags = ccFrontendFlags cfg ++ ["-hidden-module", v]}) inputs more
        | otherwise -> Left ("unsupported -hidden-module value: " ++ v)
    -- See Note [Working-dir paths resolved once, never chdir]:
    -- validated pairs ride ccFrontendFlags in argv order, repeats
    -- included (pinned last-wins); the pinned capture offsets
    -- them exactly once, this driver only guards/discoveries.
    go cfg inputs ("-working-dir" : rest) = case rest of
      [] -> Left "missing argument to flag -working-dir"
      (v : more)
        | validWorkingDir v ->
            go (cfg {ccFrontendFlags = ccFrontendFlags cfg ++ ["-working-dir", v]}) inputs more
        | otherwise -> Left ("unsupported -working-dir value: " ++ v)
    -- See Note [Baked -with-rtsopts on the production link door]:
    -- the payload is consumed verbatim (even dash-led) and recorded,
    -- never forwarded; the direct door gates it to boot-app mode.
    go cfg inputs ("-with-rtsopts" : rest) = case rest of
      [] -> Left "missing argument to flag -with-rtsopts"
      (v : more)
        | validWithRtsOptsPayload v ->
            go (cfg {ccWithRtsOpts = Just v}) inputs more
        | otherwise -> Left ("unsupported -with-rtsopts value: " ++ v)
    go cfg inputs ("--boot-archive" : rest) = go (cfg {ccBootArchive = True}) inputs rest
    go cfg inputs ("--boot-jar" : rest) = case rest of
      [] -> Left "missing argument to flag --boot-jar"
      (v : more)
        | null v -> Left "empty argument to flag --boot-jar"
        | ccBootJar cfg /= Nothing -> Left "duplicate --boot-jar"
        | otherwise -> go (cfg {ccBootJar = Just v}) inputs more
    go cfg inputs ("--out-dir" : rest) = needOpt cfg inputs "--out-dir" rest (\v c -> c {ccOutDir = Just v})
    go cfg inputs ("--stem" : rest) = needOpt cfg inputs "--stem" rest (\v c -> c {ccStem = Just v})
    go cfg inputs ("-odir" : rest) = needOpt cfg inputs "-odir" rest (\v c -> c {ccObjDir = Just v})
    go cfg inputs ("--odir" : rest) = needOpt cfg inputs "--odir" rest (\v c -> c {ccObjDir = Just v})
    go cfg inputs ("-hidir" : rest) = needOpt cfg inputs "-hidir" rest (\v c -> c {ccHiDir = Just v})
    go cfg inputs ("--hidir" : rest) = needOpt cfg inputs "--hidir" rest (\v c -> c {ccHiDir = Just v})
    go cfg inputs (a : rest)
      | Just pv <- parallelJobsOf a = case pv of
          Left why -> Left why
          Right n -> go (cfg {ccJobs = n}) inputs rest
      | isDumpHiFlag a = go (cfg {ccDumpHi = True}) inputs rest
      -- See Note [Keep-hi retention last-wins]: exact toggles only
      -- (plural and pinned singular), last one wins; glued forms
      -- fall through to the unknown-flag refusal below.
      | a == "-keep-hi-files" || a == "-keep-hi-file"
          = go (cfg {ccKeepHiFiles = True}) inputs rest
      | a == "-no-keep-hi-files" || a == "-no-keep-hi-file"
          = go (cfg {ccKeepHiFiles = False}) inputs rest
      | Just why <- dumpFlagArgRefusal a = Left why
      | isDumpMstgFlag a = go (cfg {ccDumpMstg = True}) inputs rest
      | isDumpStgFinalFlag a = go (withStgFinalFrontendFlag cfg) inputs rest
      | Just why <- dynamicTooArgRefusal a = Left why
      | isDynamicTooFlag a = go (cfg {ccDynamicToo = True}) inputs rest
      | Just v <- haddockOptOf a = optEq cfg inputs "-haddock-opts" v rest (\v c -> c {ccHaddockOpts = ccHaddockOpts c ++ [v]})
      | isOptFlagLike a = case optFlagLevel a of
          Left why -> Left why
          Right lvl -> go (cfg {ccOptLevel = lvl}) inputs rest
      | "--entry=" `isPrefixOf` a = optEq cfg inputs "--entry" (drop 8 a) rest (\v c -> c {ccEntry = v, ccEntrySet = True})
      | Just v <- stripPrefix "-main-is=" a = case setMainIsCfg v cfg of
          Left why -> Left why
          Right cfg' -> go cfg' inputs rest
      | Just v <- stripPrefix "-this-unit-id=" a = case setThisUnitIdCfg v cfg of
          Left why -> Left why
          Right cfg' -> go cfg' inputs rest
      -- See Note [MHU -this-package-name and -reexported-module
      -- identity flags]: exact =-joined forms ride verbatim.
      | Just v <- stripPrefix "-this-package-name=" a
          = if validThisPackageName v
              then go (cfg {ccFrontendFlags = ccFrontendFlags cfg ++ [a]}) inputs rest
              else Left ("unsupported -this-package-name value: " ++ v)
      | Just v <- stripPrefix "-reexported-module=" a
          = if validReexportedModule v
              then go (cfg {ccFrontendFlags = ccFrontendFlags cfg ++ [a]}) inputs rest
              else Left ("unsupported -reexported-module value: " ++ v)
      | Just v <- stripPrefix "-hidden-module=" a
          = if validHiddenModule v
              then go (cfg {ccFrontendFlags = ccFrontendFlags cfg ++ [a]}) inputs rest
              else Left ("unsupported -hidden-module value: " ++ v)
      -- See Note [Working-dir paths resolved once, never chdir]:
      -- exact =-joined forms ride verbatim.
      | Just v <- stripPrefix "-working-dir=" a
          = if validWorkingDir v
              then go (cfg {ccFrontendFlags = ccFrontendFlags cfg ++ [a]}) inputs rest
              else Left ("unsupported -working-dir value: " ++ v)
      | "--boot-archive=" `isPrefixOf` a = Left ("--boot-archive takes no argument: " ++ a)
      | "--boot-jar=" `isPrefixOf` a = case drop (length "--boot-jar=") a of
          v | null v -> Left "empty argument to flag --boot-jar"
            | ccBootJar cfg /= Nothing -> Left "duplicate --boot-jar"
            | otherwise -> go (cfg {ccBootJar = Just v}) inputs rest
      | "--out-dir=" `isPrefixOf` a = optEq cfg inputs "--out-dir" (drop 10 a) rest (\v c -> c {ccOutDir = Just v})
      | "--stem=" `isPrefixOf` a = optEq cfg inputs "--stem" (drop 7 a) rest (\v c -> c {ccStem = Just v})
      | "-odir=" `isPrefixOf` a = optEq cfg inputs "-odir" (drop 6 a) rest (\v c -> c {ccObjDir = Just v})
      | "--odir=" `isPrefixOf` a = optEq cfg inputs "--odir" (drop 8 a) rest (\v c -> c {ccObjDir = Just v})
      | "-hidir=" `isPrefixOf` a = optEq cfg inputs "-hidir" (drop 7 a) rest (\v c -> c {ccHiDir = Just v})
      | "--hidir=" `isPrefixOf` a = optEq cfg inputs "--hidir" (drop 8 a) rest (\v c -> c {ccHiDir = Just v})
      | Just ("db", Just v) <- pkgFlagOf a = optEq cfg inputs "-package-db" v rest (\v c -> c {ccPkgDbs = ccPkgDbs c ++ [v]})
      | Just ("pkg", Just v) <- pkgFlagOf a = optEq cfg inputs "-package" v rest addPackage
      | Just ("hide", Just v) <- pkgFlagOf a = Left ("-hide-all-packages takes no argument: " ++ v)
      -- See Note [Safe Haskell trust flags on the compile doors]:
      -- exact =-joined trust values and the two NoArg toggles ride
      -- in ccFrontendFlags order; every other trust-shaped token
      -- refuses below as an unknown compile flag.
      | Just v <- stripPrefix "-trust=" a
          = if validTrustPkgName v
              then go (cfg {ccFrontendFlags = ccFrontendFlags cfg ++ [a]}) inputs rest
              else Left (trustValueRefusal "-trust=" v)
      | Just v <- stripPrefix "-distrust=" a
          = if validTrustPkgName v
              then go (cfg {ccFrontendFlags = ccFrontendFlags cfg ++ [a]}) inputs rest
              else Left (trustValueRefusal "-distrust=" v)
      | a == "-fpackage-trust" || a == "-distrust-all-packages"
          = go (cfg {ccFrontendFlags = ccFrontendFlags cfg ++ [a]}) inputs rest
      | "-hidir" `isPrefixOf` a && length a > 6 =
          go (cfg {ccHiDir = Just (drop 6 a)}) inputs rest
      | "-odir" `isPrefixOf` a && length a > 5 =
          go (cfg {ccObjDir = Just (drop 5 a)}) inputs rest
      -- See Note [ignore-package on the regular compile lane]: the
      -- direct door takes no @-ignore-package@ (exact pair included);
      -- the pinned longest-match @HasArg@ prefix refuses cleanly here
      -- instead of being stripPrefix-swallowed as a glued @-i@ path.
      -- A truncated @-ignore-packag@ lacks the full prefix and falls
      -- through to the genuine @-i@ clause below, exactly as pinned.
      | "-ignore-package" `isPrefixOf` a = Left ("unknown compile flag: " ++ a)
      | a == "-" || not ("-" `isPrefixOf` a) = go cfg (a : inputs) rest
      | Just dir <- stripPrefix "-i" a, not (null dir) =
          go (cfg {ccIncludeDirs = ccIncludeDirs cfg ++ [dir]}) inputs rest
      -- See Note [Baked -with-rtsopts on the production link door]:
      -- joined payload recorded verbatim; bare -rtsopts also records
      -- the explicit all policy while riding the frontend as before.
      -- Supported joined policies record here and are gated to the
      -- boot-app door in 'targetCompileMain'; malformed policies
      -- still ride 'frontendFlag' to GHC's own diagnostic.
      | Just p <- stripPrefix "-rtsopts=" a, p `elem` supportedRtsoptsModes
          = go (cfg {ccRtsOptsPolicy = Just p,
                     ccFrontendFlags = ccFrontendFlags cfg ++ [a]}) inputs rest
      | Just v <- stripPrefix "-with-rtsopts=" a
          = if validWithRtsOptsPayload v
              then go (cfg {ccWithRtsOpts = Just v}) inputs rest
              else Left ("unsupported -with-rtsopts value: " ++ v)
      | a == "-rtsopts"
          = go (cfg {ccRtsOptsPolicy = Just "all",
                     ccFrontendFlags = ccFrontendFlags cfg ++ [a]}) inputs rest
      | frontendFlag a = go (cfg {ccFrontendFlags = ccFrontendFlags cfg ++ [a]}) inputs rest
      | otherwise = Left ("unknown compile flag: " ++ a)
    needOpt _cfg _inputs flag [] _k = Left ("missing argument to flag " ++ flag)
    needOpt cfg inputs flag (v : rest) k
      | null v = Left ("empty argument to flag " ++ flag)
      | otherwise = go (k v cfg) inputs rest
    optEq cfg inputs flag v rest k
      | null v = Left ("empty argument to flag " ++ flag)
      | otherwise = go (k v cfg) inputs rest

-- | Strip the GhcdMain-owned @--entry@ and opt flags (@-O0@\/@-O1@\/@-O2@,
-- @--opt-mstg[=passes]@) before the shared stage parser (which refuses
-- unknown flags) sees the argv. Extraction stops at the first @--@:
-- everything after it is an input path, never an opt flag.
-- See Note [W271 -O / --opt-mstg parity].
extractEntryOpt :: [String] -> Either String (String, Bool, Int, [String])
extractEntryOpt = go "entry" False 0 []
  where
    go entry entrySet lvl acc [] = Right (entry, entrySet, lvl, reverse acc)
    go entry entrySet lvl acc ("--" : rest) = Right (entry, entrySet, lvl, reverse acc ++ "--" : rest)
    go _entry _entrySet lvl acc ("--entry" : rest) = case rest of
      [] -> Left "missing argument to flag --entry"
      (v : more)
        | null v -> Left "empty argument to flag --entry"
        | otherwise -> go v True lvl acc more
    go entry entrySet _lvl acc (a : rest)
      | isOptFlagLike a = case optFlagLevel a of
          Left why -> Left why
          Right lvl' -> go entry entrySet lvl' acc rest
      | "--entry=" `isPrefixOf` a =
          let v = drop (length "--entry=") a
          in if null v then Left "empty argument to flag --entry" else go v True _lvl acc rest
      | otherwise = go entry entrySet _lvl (a : acc) rest

isHsInput :: FilePath -> Bool
isHsInput p = ".hs" `isSuffixOf` p || ".lhs" `isSuffixOf` p

-- | Explicit boot roots (see Note [boot43 explicit .hs-boot lane] in
-- 'makeProductionNoLink']): admitted only on the compile-only
-- production --make door, where the pinned session's genuine
-- .hi-boot bytes are published -- never as a linkable JAR.
isBootInput :: FilePath -> Bool
isBootInput p = ".hs-boot" `isSuffixOf` p

-- | Shape gate for the one explicit checked-C @.c@ positional (see
-- Note [Checked C companion binding door]): the path must be a bare
-- plain filename (no directory component) sitting in the same
-- directory as a @.hs@/@.lhs@ root. No stem relation is required:
-- upstream companions do not follow one (driver t25150 stages @a.c@
-- beside @Main.hs@ under its @-working-dir@), and a filename
-- coincidence is not authentication -- content verification is
-- the companion lane's
-- ('GHC.Driver.CheckedCompanion.loadBindingsInWorkingDir': fresh
-- pinned index, exact signatures, every declared source hashed
-- under the one confined directory); this gate only shapes the
-- explicit positional.
checkedCAlongside :: [FilePath] -> FilePath -> Either String ()
checkedCAlongside hsInputs cPath
  | cPath /= takeFileName cPath || null cStem || "." `isPrefixOf` cStem =
      Left ("checked C: explicit .c must be a bare plain positional filename: " ++ cPath)
  | not (any alongside hsInputs) =
      Left ("checked C: explicit .c must sit alongside a .hs root in the same directory: " ++ cPath)
  | otherwise = Right ()
  where
    cStem = takeBaseName (dropExtension cPath)
    alongside hs = takeDirectory hs == takeDirectory cPath

-- | Effective job count: the @0@ auto sentinel (bare @-j@) resolves
-- to the capability count capped at 'maxParallelJobs'; any recorded
-- positive count is used verbatim. See Note [W277 -j scheduling].
resolveJobs :: CompileCfg -> IO Int
resolveJobs cfg
  | ccJobs cfg > 0 = pure (ccJobs cfg)
  | otherwise = min maxParallelJobs <$> getNumCapabilities

-- | Consecutive chunks of at most @n@ elements (@n < 1@ means @1@).
jobChunks :: Int -> [a] -> [[a]]
jobChunks n xs
  | n <= 1 = map (: []) xs
  | otherwise = go xs
  where
    go [] = []
    go rest = case splitAt n rest of (c, more) -> c : go more

-- | Map with at most @jobs@ concurrent workers, chunk by chunk;
-- results always in input order. The action must be total (every
-- caller here returns @Either String@ instead of throwing).
-- See Note [W277 -j parallel scheduling / -ddump-hi].
mapParJobs :: Int -> (a -> IO b) -> [a] -> IO [b]
mapParJobs jobs f xs
  | jobs <= 1 = mapM f xs
  | otherwise = concat <$> mapM parWave (jobChunks jobs xs)
  where
    parWave items = do
      mvs <- mapM (\x -> do
                    mv <- newEmptyMVar
                    _ <- forkIO (f x >>= putMVar mv)
                    pure mv) items
      mapM takeMVar mvs

-- Note [Source capture in the unified driver]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pinned GHC owns parsing, typechecking and import resolution. Preserve
-- each home module returned by its STG hook, including modules discovered
-- through -i. A diagnostic must end the compilation: trying the bootstrap
-- frontend after a GHC error could change the meaning of the same source.
-- Older bootstrap compilers lack the pinned STG API.
-- Note [Warm daemon capture stays in-process]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The one-shot CLI door renders an already-reported GHC failure once
-- and exits ('cliCaptureAbort' below; see Note [Already reported load
-- failures] in GHC.Driver.MstgCapture). The resident @--daemon@ warm
-- loop must never inherit that callback: 'finishPlanned' loads through
-- 'loadInputsWith' with the library callback (@const (pure ())@, as in
-- 'captureDriverSources'), so a failed capture returns 'Left', the
-- daemon replies one @error:@ line, and the sealed warm cache is
-- retained untouched. Wrapping the warm load in a catch-all @try@
-- instead would also swallow unrelated faults; threading the callback
-- isolates exactly the reported-failure path. Every other
-- 'loadInputs'\/'captureSources' caller is a one-shot CLI process
-- ending in 'eitherOrRefuse' and keeps the CLI callback unchanged.
cliCaptureAbort :: Maybe String -> IO ()
cliCaptureAbort message =
  mapM_ (hPutStrLn stderr) message >> hFlush stderr >> exitFailure

captureSources :: CompileCfg -> [FilePath] -> IO (Either String [MstgModule])
captureSources = captureSourcesWith cliCaptureAbort

captureSourcesWith :: (Maybe String -> IO ()) -> CompileCfg -> [FilePath]
                   -> IO (Either String [MstgModule])
captureSourcesWith onLoadFailure cfg paths =
  captureSourcesImpl onLoadFailure Nothing cfg paths

-- | As 'captureSourcesWith', but the pinned capture runs in a
-- graph-reporting mode: after dependency analysis it calls the
-- callback once with the graph's main source path (or 'Nothing'),
-- every graph Haskell source path, the no-link rows, and the
-- action reporting the final link step (see Note [Implicit-output
-- link progress in capture] and Note [Auto-link graph report] in
-- GHC.Driver.MstgCapture).  The testsuite implicit-output and
-- auto-link lanes ('makeMain') pass a callback only when
-- 'ccTestsuiteImplicitOutput' or 'ccTestsuiteAutoLink' is set, and
-- the @-working-dir@ guards (explicit production-link and direct
-- doors) pass one only under a @-working-dir@ (sole consumer:
-- the post-capture home-source guard); every caller backs it by
-- its own per-call 'IORef' (no global state), and the callback
-- is never threaded through 'CompileCfg'.
captureSourcesWithGraph :: (Maybe String -> IO ())
                        -> (Maybe FilePath -> [FilePath] -> [(FilePath, String, [String])] -> IO () -> IO ())
                        -> CompileCfg -> [FilePath]
                        -> IO (Either String [MstgModule])
captureSourcesWithGraph onLoadFailure cb cfg paths =
  captureSourcesImpl onLoadFailure (Just cb) cfg paths

captureSourcesImpl :: (Maybe String -> IO ())
                   -> Maybe (Maybe FilePath -> [FilePath] -> [(FilePath, String, [String])] -> IO () -> IO ())
                   -> CompileCfg -> [FilePath]
                   -> IO (Either String [MstgModule])
captureSourcesImpl _onLoadFailure graphCb cfg _paths
  | ccTestsuiteImplicitOutput cfg && ccTestsuiteAutoLink cfg =
      pure (Left "capture: testsuite implicit output and auto-link are mutually exclusive (internal)")
  | (ccTestsuiteImplicitOutput cfg || ccTestsuiteAutoLink cfg) && isNothing graphCb =
      pure (Left "capture: testsuite graph lane needs a graph callback (internal)")
#if __GLASGOW_HASKELL__ >= 914
captureSourcesImpl onLoadFailure graphCb cfg paths = do
  -- See Note [Goal 0037 testsuite implicit executable output]:
  -- the implicit lane behaves exactly like Executable, plus
  -- the graph callback (present here by the impl guard above).
  -- See Note [Goal 0037 testsuite auto-link bare --make]: the
  -- auto lane adds the graph-selected dispatch (link iff Main).
  let mode = case (ccTestsuiteImplicitOutput cfg, ccTestsuiteAutoLink cfg, graphCb) of
               (True, False, Just cb) -> ExecutableWithGraph cb
               (False, True, Just cb) -> AutoWithGraph cb
               -- See Note [Working-dir transitive guard on the direct door]:
               -- a graph-reporting capture on neither testsuite lane
               -- exists only so its caller can guard the reported
               -- graph under a -working-dir (production link in
               -- 'makeGraphMain', direct door in 'loadInputsWith');
               -- it keeps its plain lane's intent below (executable
               -- lanes stay executable, library lanes stay library).
               (False, False, Just cb)
                 | ccCheckMain cfg || (ccBootJar cfg /= Nothing && not (ccBootArchive cfg)) ->
                     ExecutableWithGraph cb
                 | otherwise -> LibraryWithGraph cb
               _ | ccCheckMain cfg || (ccBootJar cfg /= Nothing && not (ccBootArchive cfg)) ->
                   Executable
                 | otherwise -> Library
  capturePinnedSources mode onLoadFailure cfg paths

capturePinnedSources :: CaptureMode -> (Maybe String -> IO ()) -> CompileCfg
                     -> [FilePath] -> IO (Either String [MstgModule])
capturePinnedSources = capturePinnedSourcesStaged Nothing

-- | As 'capturePinnedSources', with an optional BMSTG staging
-- override threaded to 'captureWithStaging' (see Note [Deferred
-- boot-index validation on the fresh private lane] in
-- GHC.Driver.MstgCapture): the deferred lane's capture writes
-- only into the override's staging directory.
capturePinnedSourcesStaged :: Maybe BmstgStagingOverride -> CaptureMode -> (Maybe String -> IO ()) -> CompileCfg
                           -> [FilePath] -> IO (Either String [MstgModule])
capturePinnedSourcesStaged mStaging mode onLoadFailure cfg paths = do
  -- See Note [Working-dir paths resolved once, never chdir]:
  -- backstop guard on the actual paths before the pinned
  -- capture (or its existence preflight) touches any of them.
  -- Callers that already resolved paths strip the tokens, so
  -- the guard is the identity there.
  guarded <- guardWorkingDirPaths (workingDirOfFlags (ccFrontendFlags cfg))
               paths (ccIncludeDirs cfg)
  case guarded of
    Left e -> pure (Left e)
    Right () -> do
      (libdir, optArg, flags, dirs) <- captureParamsOf cfg paths
      -- See Note [Already reported load failures] in GHC.Driver.MstgCapture
      -- and Note [Warm daemon capture stays in-process] above.
      case mStaging of
        Nothing -> captureWith mode onLoadFailure libdir optArg flags dirs paths
        Just override ->
          captureWithStaging override mode onLoadFailure libdir optArg flags dirs paths

-- | The exact libdir\/opt\/flags\/include parameters one pinned
-- capture of @cfg@ over @paths@ runs with. Factored out because
-- the fresh-private-lane predicate (see Note [Deferred
-- boot-index validation on the fresh private lane] in
-- GHC.Driver.MstgCapture) must hash the identical namespace the
-- capture itself will resolve.
captureParamsOf :: CompileCfg -> [FilePath]
                -> IO (FilePath, String, [String], [FilePath])
captureParamsOf cfg paths = do
  libdir <- libdirCandidates >>= pickLibdir >>= canonPath
  -- See Note [Working-dir paths resolved once, never chdir]:
  -- raw spellings and intact -working-dir tokens ride to
  -- the pinned capture, which offsets exactly once inside
  -- its session (and answers qGetPackageRoot for TH); the
  -- capture's preflight offsets once for its own probes.
  -- Callers on the deferred lanes strip the tokens and
  -- pass actuals, so pinned offsets nothing there.
  let dirs = dedupDirs (ccIncludeDirs cfg ++ map takeDirectory paths ++ ["."])
      -- See Note [hide-package on the compile doors]: show/hide pairs
      -- ride ccFrontendFlags in argv order; no separate package lane.
      pkgFlags = concatMap (\db -> ["-package-db", db]) (ccPkgDbs cfg)
              ++ ["-hide-all-packages" | ccHideAll cfg]
  jobs <- resolveJobs cfg
  -- See Note [Goal 0037 -main-is production entry]: forward the raw
  -- operand so the pinned session's DynFlags parse records
  -- mainModuleNameIs/mainFunIs and GHC generates :Main.main.
  let mainIsFlags = case ccMainIs cfg of
        Nothing -> []
        Just v -> ["-main-is", v]
      -- See Note [Goal 0037 -this-unit-id home unit identity]: forward
      -- the validated operand so the pinned session's DynFlags parse
      -- records the real homeUnitId (never a synthesized unit here).
      thisUnitFlags = case ccThisUnitId cfg of
        Nothing -> []
        Just v -> ["-this-unit-id", v]
      -- See Note [MHU frozen unit groups in capture] in
      -- GHC.Driver.MstgCapture: frozen groups ride at the very
      -- end of the capture flags and are stripped there before
      -- the session parse; they never enter ccFrontendFlags.
      mhuFlags = concatMap (\toks -> "--ghc-jvm-mhu-unit-begin"
                                     : toks
                                     ++ ["--ghc-jvm-mhu-unit-end"])
                 (ccMhuUnits cfg)
      flags = ("-j" ++ show jobs) : pkgFlags ++ ccFrontendFlags cfg ++ mainIsFlags ++ thisUnitFlags ++ mhuFlags
  pure (libdir, "-O" ++ show (ccOptLevel cfg), flags, dirs)
#else
captureSourcesImpl _onLoadFailure _graphCb cfg paths
  | ccTestsuiteImplicitOutput cfg =
      pure (Left "--testsuite-implicit-output needs the pinned GHC 9.14 frontend (capture unavailable)")
  | ccTestsuiteAutoLink cfg =
      pure (Left "--testsuite-auto-link needs the pinned GHC 9.14 frontend (capture unavailable)")
  | ccMainIs cfg /= Nothing =
      pure (Left "-main-is needs the pinned GHC 9.14 frontend (capture unavailable)")
  | ccThisUnitId cfg /= Nothing =
      pure (Left "-this-unit-id needs the pinned GHC 9.14 frontend (capture unavailable)")
  | workingDirOfFlags (ccFrontendFlags cfg) /= Nothing =
      pure (Left "-working-dir needs the pinned GHC 9.14 frontend (capture unavailable)")
  | otherwise = do
      jobs <- resolveJobs cfg
      texts <- mapParJobs jobs readSourceText paths
      case sequence texts of
        Left e -> pure (Left e)
        Right pairs -> fmap (fmap ((: []) . huModule)) (lowerHsSources 1 pairs)
  where
    readSourceText p = do
      r <- try (B.readFile p) :: IO (Either SomeException B.ByteString)
      pure $ case r of
        Left e -> Left ("cannot read " ++ p ++ ": " ++ show e)
        Right bs -> case utf8ToString bs of
          Left e -> Left (p ++ ": " ++ e)
          Right txt -> Right (p, txt)
#endif

-- | The absent private BMSTG namespace (expected final
-- directory, owned root) for the compile-only @--make -c@
-- capture of @cfg@ over @roots@, or 'Nothing' when this command
-- is not on the deferred-validation lane (see Note [Deferred
-- boot-index validation on the fresh private lane] in
-- GHC.Driver.MstgCapture). The search dirs are the no-link
-- lane's own expression, so the namespace computed here is the
-- one the capture itself resolves.
#if __GLASGOW_HASKELL__ >= 914
bmstgAbsentNamespaceFor :: MakeCfg -> CompileCfg -> [FilePath]
                        -> IO (Maybe (FilePath, FilePath))
bmstgAbsentNamespaceFor mcfg cfg roots = do
  let searchDirs = dedupDirs (mkDirsRev mcfg ++ map takeDirectory roots ++ ["."])
      rootCfg = cfg {ccIncludeDirs = searchDirs}
  (libdir, optArg, flags, dirs) <- captureParamsOf rootCfg roots
  bmstgAbsentNamespace libdir optArg flags dirs (ccObjDir cfg == Nothing)
#else
bmstgAbsentNamespaceFor :: MakeCfg -> CompileCfg -> [FilePath]
                        -> IO (Maybe (FilePath, FilePath))
bmstgAbsentNamespaceFor _mcfg _cfg _roots = pure Nothing
#endif

-- | Dispatch to 'makeProductionNoLink', bracketing the deferred
-- lane's brand-new private staging directory across the capture
-- and the boot-index validation inside it (see Note [Deferred
-- boot-index validation on the fresh private lane] in
-- GHC.Driver.MstgCapture). Only that temporary staging directory
-- is ever removed by the bracket; publication into the final
-- namespace is a rename 'makeProductionNoLink' performs after
-- validation, never a delete. If the staging directory cannot be
-- created, the ordinary archive-first order is restored instead.
#if __GLASGOW_HASKELL__ >= 914
runProductionNoLink :: RtsAbi -> MakeCfg -> CompileCfg -> [MultiTarget]
                    -> [FilePath] -> [CheckedCBinding] -> Maybe [LM.Manifest] -> Bool
                    -> Maybe (FilePath, FilePath) -> IO ()
runProductionNoLink abi mcfg cfg targets hsInputs bindings mBoot tsTiming mAbsent =
  case (mAbsent, mBoot) of
    (Just (expected, root), validated) -> do
      rTmp <- try (mkdtemp (root </> "bmstg-staging-"))
              :: IO (Either SomeException FilePath)
      case rTmp of
        Left _e -> do
          ms <- case validated of
            Nothing -> loadBootJarIndexOn tsTiming (ccBootJar cfg)
            Just _ -> pure validated
          makeProductionNoLink abi mcfg cfg targets hsInputs bindings Nothing ms
        Right staging ->
          bracket (pure staging)
            (\dir -> (try (removePathForcibly dir)
                      :: IO (Either SomeException ())) >> pure ())
            (\_dir -> makeProductionNoLink abi mcfg cfg targets hsInputs bindings
                        (Just (expected, staging)) validated)
    _other ->
      makeProductionNoLink abi mcfg cfg targets hsInputs bindings Nothing mBoot
#else
runProductionNoLink :: RtsAbi -> MakeCfg -> CompileCfg -> [MultiTarget]
                    -> [FilePath] -> [CheckedCBinding] -> Maybe [LM.Manifest] -> Bool
                    -> Maybe (FilePath, FilePath) -> IO ()
runProductionNoLink abi mcfg cfg targets hsInputs bindings mBoot _tsTiming mStaging =
  makeProductionNoLink abi mcfg cfg targets hsInputs bindings mStaging mBoot
#endif

-- Note [Goal 0037 testsuite implicit executable output]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The testsuite adapter emits the private trigger
-- @--testsuite-implicit-output@ on exactly the no-@-o@ executable
-- link lane (no @-o@\/@-odir@\/@--out-dir@, @--entry main@), where
-- GhcdMain's link door would otherwise stream the JAR to stdout.
-- On that lane only, @makeMain@ captures via 'captureSourcesWithGraph'
-- with a per-call 'IORef' callback (no globals): the pinned
-- frontend reports, once after dependency analysis, its main
-- source path (or 'Nothing') and every graph Haskell source path.
-- The output is @dropExtension@ of that *actual* main source path
-- -- upstream @guessOutputFile@ -- never a filename guess:
-- declared modules need not match file names, and the main module
-- may be discovered transitively.  'resolveTestsuiteImplicitOutput'
-- fails closed (before any hi\/dump\/artifact write) when the
-- callback never fired, the main path is missing or not among the
-- graph sources, the resolved stem escapes the working directory,
-- any stem component (including a dangling final link) is a
-- symbolic link, or the stem names -- by canonical path or by
-- device\/file identity (hardlink alias) -- any graph source.
-- Explicit @-o@, @-odir@\/@--out-dir@ lanes and the binary pipe
-- doors never take this path and are unchanged.

-- Note [Goal 0037 testsuite auto-link bare --make]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The testsuite adapter emits the private trigger
-- @--testsuite-auto-link@ (with @--entry main@, instead of @-c@)
-- on exactly the plain explicit @--make@ no-@-o@ lane over
-- Haskell roots plus at most one checked-C @.c@ positional
-- (upstream t25150; that companion is validated by the checked-C
-- door before capture and refuses the no-@Main@ case below, never
-- silently dropped by per-root publication). One pinned graph and load
-- ('AutoWithGraph' in GHC.Driver.MstgCapture) selects the actual
-- executable: when the graph contains @Main@ the build links
-- through the implicit-output validation and genuine GHC link
-- progress above (announced only after successful publish);
-- when it does not, the same load's rows feed the per-root
-- no-link publication ('publishProductionNoLink') with the same
-- protections as the @--make -c@ lane. No output is guessed from
-- filenames, no graph is loaded twice, and an explicit entry
-- (@-main-is@) never falls back to no-main. Explicit
-- @-c@\/@-no-link@, @-fno-code@, @-o@, @-main-is@, @-no-hs-main@,
-- @-odir@\/@--out-dir@ and non-Haskell roots other than the one
-- checked-C @.c@ positional
-- refuse this trigger at the parser finish gate and keep their
-- existing behaviour; user verbosity (including @-v0@) is
-- preserved by parsing it after the make default.  Sole-unit
-- MHU elaboration may add @-this-unit-id@ \/ @-this-package-name@
-- identities to this lane: the parser gate above admits the
-- validated unit id, the make-door identity gate below admits
-- the package name on this lane only, and packaging re-checks
-- the selected unit against the captured root before linking.

#if __GLASGOW_HASKELL__ >= 914
-- | Canonicalize a path that must exist, refusing fail-closed.
canonStrictPath :: FilePath -> IO FilePath
canonStrictPath p = do
  r <- try (canonicalizePath p) :: IO (Either SomeException FilePath)
  case r of
    Left e ->
      refuseBackend ("--testsuite-implicit-output: cannot resolve " ++ p ++ ": " ++ show e) >> exitFailure
    Right q -> pure q

-- | First symbolic-link component under @base@ (lstat; a dangling
-- final link still counts), or 'Nothing' when no component links.
firstSymlinkComponent :: FilePath -> [String] -> IO (Maybe FilePath)
firstSymlinkComponent base comps = go base comps
  where
    go _prefix [] = pure Nothing
    go prefix (c : cs) = do
      let p = prefix </> c
      r <- try (getSymbolicLinkStatus p) :: IO (Either IOException FileStatus)
      case r of
        Left err
          | null cs && isDoesNotExistError err -> pure Nothing
          | otherwise -> refuseBackend ("--testsuite-implicit-output: cannot inspect " ++ p
                                         ++ ": " ++ show err) >> exitFailure
        Right st
          | isSymbolicLink st -> pure (Just p)
          | null cs && not (isRegularFile st) ->
              refuseBackend ("--testsuite-implicit-output: not a regular file: " ++ p) >> exitFailure
          | otherwise -> go p cs
-- | Name and guard the implicit output from the reported graph.
-- Refuses (no writes by the caller yet) on every unsafe shape
-- listed in Note [Goal 0037 testsuite implicit executable output].
resolveTestsuiteImplicitOutput :: Maybe (Maybe FilePath, [FilePath], [(FilePath, String, [String])], IO ()) -> IO FilePath
resolveTestsuiteImplicitOutput mGraph = do
  (mainSrc, graphSrcs) <- case mGraph of
    Nothing ->
      refuseBackend "--testsuite-implicit-output: module graph was never reported (fail closed)" >> exitFailure
    Just (Nothing, _srcs, _rows, _announce) ->
      refuseBackend "--testsuite-implicit-output: module graph has no main source (fail closed)" >> exitFailure
    Just (Just s, ss, _rows, _announce) -> pure (s, ss)
  when (null mainSrc || mainSrc == "-" || null graphSrcs)
    (refuseBackend "--testsuite-implicit-output: invalid module graph report (fail closed)" >> exitFailure)
  let stem = dropExtension mainSrc
  when (null stem || takeFileName stem `elem` ["", "-", "."])
    (refuseBackend ("--testsuite-implicit-output: invalid implicit output stem from " ++ mainSrc) >> exitFailure)
  cwd <- getCurrentDirectory
  canonCwd <- canonStrictPath cwd
  canonSrcs <- mapM canonStrictPath (dedupDirs graphSrcs)
  canonMain <- canonStrictPath mainSrc
  when (canonMain `notElem` canonSrcs)
    (refuseBackend "--testsuite-implicit-output: main source is not in the module graph (fail closed)" >> exitFailure)
  let absStem = normalise (if isAbsolute stem then stem else canonCwd </> stem)
      parent = takeDirectory absStem
      base = takeFileName absStem
  canonParent <- canonStrictPath parent
  -- A spelling such as /tmp/x need not have as many components as
  -- /private/tmp/x. Strip only a proved prefix. Inspect the actual
  -- destination leaf even when the caller used a different alias.
  let belowCwd = stripPrefix (splitDirectories canonCwd) . splitDirectories
  relativeParent <- case belowCwd canonParent of
    Nothing -> refuseBackend "--testsuite-implicit-output: implicit output escapes the working directory (fail closed)" >> exitFailure
    Just components -> pure components
  let lexicalParent = case belowCwd parent of
        Just components -> components
        Nothing -> relativeParent
  linked <- firstSymlinkComponent canonCwd (lexicalParent ++ [base])
  case linked of
    Just p ->
      refuseBackend ("--testsuite-implicit-output: implicit output would follow a symbolic link: " ++ p) >> exitFailure
    Nothing -> pure ()
  let resolved = canonParent </> base
  when (resolved `elem` canonSrcs)
    (refuseBackend "--testsuite-implicit-output: implicit output would overwrite a graph source (fail closed)" >> exitFailure)
  isDir <- doesDirectoryExist resolved
  when isDir
    (refuseBackend ("--testsuite-implicit-output: implicit output names a directory: " ++ resolved) >> exitFailure)
  exists <- doesFileExist resolved
  when exists $ do
    outR <- try (getFileStatus resolved) :: IO (Either SomeException FileStatus)
    case outR of
      Left e ->
        refuseBackend ("--testsuite-implicit-output: cannot stat " ++ resolved ++ ": " ++ show e) >> exitFailure
      Right outSt -> do
        srcR <- try (mapM getFileStatus canonSrcs) :: IO (Either SomeException [FileStatus])
        case srcR of
          Left e ->
            refuseBackend ("--testsuite-implicit-output: cannot stat graph sources: " ++ show e) >> exitFailure
          Right srcSts ->
            when (any (\ss -> deviceID ss == deviceID outSt && fileID ss == fileID outSt) srcSts)
              (refuseBackend "--testsuite-implicit-output: implicit output is a hardlink alias of a graph source (fail closed)" >> exitFailure)
  pure resolved

#else
resolveTestsuiteImplicitOutput :: Maybe (Maybe FilePath, [FilePath], [(FilePath, String, [String])], IO ()) -> IO FilePath
resolveTestsuiteImplicitOutput _mGraph =
  refuseBackend "--testsuite-implicit-output needs the pinned GHC 9.14 frontend (capture unavailable)" >> exitFailure

#endif

-- | Preserve the order of serialized inputs and contiguous source groups.
-- See Note [Source capture in the unified driver].
loadInputs :: CompileCfg -> [FilePath] -> TargetProfile -> IO (Either String [MstgModule])
loadInputs = loadInputsWith cliCaptureAbort

-- | Does this frontend lane carry a @-hide-package@ pair? Drivers
-- record only validated exact pairs there, so token presence is
-- the pair. See Note [hide-package on the compile doors].
hasHidePackageFlag :: [String] -> Bool
hasHidePackageFlag flags = "-hide-package" `elem` flags

-- | Does this frontend lane carry a @-this-package-name@ or
-- @-reexported-module@ token (pair or @=@ form)?  Drivers record
-- only validated exact tokens there, so presence is the pair.
-- See Note [MHU -this-package-name and -reexported-module
-- identity flags].
hasHomeUnitIdentityFlag :: [String] -> Bool
hasHomeUnitIdentityFlag flags =
  any (\f -> f `elem` ["-this-package-name", "-reexported-module"]
          || "-this-package-name=" `isPrefixOf` f
          || "-reexported-module=" `isPrefixOf` f) flags

-- | Does this frontend lane carry a @-this-package-name@ token
-- (pair or @=@ form)?  The sole-unit MHU auto-link admission in
-- the testsuite adapter admits this identity alone on the
-- graph-selected auto-link lane, while @-reexported-module@
-- below refuses on every link lane.
hasThisPackageNameFlag :: [String] -> Bool
hasThisPackageNameFlag flags =
  any (\f -> f == "-this-package-name"
          || "-this-package-name=" `isPrefixOf` f) flags

-- | Does this frontend lane carry a @-reexported-module@ token
-- (pair or @=@ form)?  See 'hasThisPackageNameFlag'.
hasReexportedModuleFlag :: [String] -> Bool
hasReexportedModuleFlag flags =
  any (\f -> f == "-reexported-module"
          || "-reexported-module=" `isPrefixOf` f) flags

-- | Does this frontend lane carry a @-hidden-module@ token
-- (pair or @=@ form)?  Drivers record only validated exact
-- tokens there, so presence is the pair.  See Note [MHU
-- -this-package-name and -reexported-module identity flags]
-- (-hidden-module paragraph).
hasHiddenModuleFlag :: [String] -> Bool
hasHiddenModuleFlag flags =
  any (\f -> f == "-hidden-module"
          || "-hidden-module=" `isPrefixOf` f) flags

loadInputsWith :: (Maybe String -> IO ()) -> CompileCfg -> [FilePath] -> TargetProfile
               -> IO (Either String [MstgModule])
loadInputsWith _onLoadFailure _cfg [] _prof = pure (Left "no input files (want .bmstg/.mstg/.jstg/.hs or -)")
loadInputsWith onLoadFailure cfg paths prof
  -- See Note [Goal 0037 -this-unit-id home unit identity]: the home
  -- unit is stamped only by a pinned capture of Haskell sources;
  -- serialized inputs carry their own unit, so the flag must refuse
  -- there instead of being silently dropped.
  | ccThisUnitId cfg /= Nothing && any (not . isHsInput) paths =
      pure (Left "-this-unit-id needs Haskell sources (serialized inputs carry their own home unit)")
  -- See Note [hide-package on the compile doors]: a hide pair is
  -- consumed only by a pinned capture of Haskell sources; on any
  -- serialized input it would be silently dropped, so refuse.
  | hasHidePackageFlag (ccFrontendFlags cfg) && any (not . isHsInput) paths =
      pure (Left "-hide-package needs Haskell sources (serialized inputs carry their own package selection)")
  -- See Note [MHU -this-package-name and -reexported-module
  -- identity flags]: both are consumed only by a pinned capture
  -- of Haskell sources; on any serialized input they would be
  -- silently dropped, so refuse.
  | hasHomeUnitIdentityFlag (ccFrontendFlags cfg) && any (not . isHsInput) paths =
      pure (Left "-this-package-name/-reexported-module need Haskell sources (serialized inputs carry their own home unit)")
  | hasHiddenModuleFlag (ccFrontendFlags cfg) && any (not . isHsInput) paths =
      pure (Left "-hidden-module needs Haskell sources (serialized inputs carry their own module visibility)")
  -- See Note [Working-dir paths resolved once, never chdir]: the
  -- offset is consumed only by a pinned capture of Haskell
  -- sources; on any serialized input it would be silently
  -- dropped, so refuse.
  | workingDirOfFlags (ccFrontendFlags cfg) /= Nothing && any (not . isHsInput) paths =
      pure (Left "-working-dir needs Haskell sources (serialized inputs carry their own paths)")
  | otherwise = go [] paths
  where
    go acc [] = pure (Right (reverse acc))
    go acc (p : rest)
      | isHsInput p = do
          let (run, more) = span isHsInput (p : rest)
          -- See Note [Working-dir transitive guard on the direct door]:
          -- under a -working-dir the capture reports the pinned
          -- graph and every reported source is guarded before the
          -- modules are used; roots stay raw (pinned offsets
          -- once) and reported paths are guarded as-is (actuals,
          -- never offset a second time).  No working-dir is the
          -- identity: the plain capture runs verbatim.
          case workingDirOfFlags (ccFrontendFlags cfg) of
            Nothing -> do
              result <- captureSourcesWith onLoadFailure cfg run
              case result of
                Left e -> pure (Left e)
                Right modules -> go (reverse modules ++ acc) more
            wd@(Just _) -> do
              graphRef <- newIORef (Nothing :: Maybe (Maybe FilePath, [FilePath], [(FilePath, String, [String])]))
              let captureGraph mainP graphSrcs rows _announce =
                    writeIORef graphRef (Just (mainP, graphSrcs, rows))
              result <- captureSourcesWithGraph onLoadFailure captureGraph cfg run
              case result of
                Left e -> pure (Left e)
                Right modules -> do
                  mGraph <- readIORef graphRef
                  case mGraph of
                    Nothing -> pure (Left ("-working-dir: module graph was never "
                                           ++ "reported by the pinned capture (fail closed)"))
                    Just (mainP, graphSrcs, rows) -> do
                      guarded <- guardHomeSourcePaths wd "graph source"
                                   ([q | Just q <- [mainP]]
                                    ++ graphSrcs ++ map (\(q, _, _) -> q) rows)
                      case guarded of
                        Left e -> pure (Left e)
                        Right () -> go (reverse modules ++ acc) more
      | otherwise = do
          result <- if p == "-" then readBmstgStdinChecked else loadOne p
          case result of
            Left e -> pure (Left e)
            Right mm -> go (mm : acc) rest
    loadOne p = do
      r <- try (B.readFile p) :: IO (Either SomeException B.ByteString)
      pure $ case r of
        Left e -> Left ("cannot read " ++ p ++ ": " ++ show e)
        Right bs -> case resolveInputLang Nothing p of
          Left e -> Left e
          -- See Note [W297 Library Mode And Boot Archive]: jstg
          -- locals are alpha-renamed before the lint boundary
          -- (the plain decodeInputBytes door lints first and
          -- refuses boot docs as binder rep drift); the boot door
          -- decodes alpha-renamed with no lint gate at all.
          Right lang
            | ccBootArchive cfg -> decodeBootInputBytes prof lang bs
            | lang == LangJstg -> decodeJstgInputBytes prof bs
            | otherwise -> decodeBmstgStreamChecked bs

eitherOrRefuse :: Either String a -> IO a
eitherOrRefuse (Left e) = refuseBackend e >> exitFailure
eitherOrRefuse (Right x) = pure x

-- Note [W273 -hidir/-odir/--show-iface/--abi-hash]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC metadata flags on both compile doors (@--target=@ and @--make@,
-- spellings @-odir@\/@--odir@ and @-hidir@\/@--hidir@, pair or @=@ form,
-- last wins, missing\/empty operands refuse): @-odir@ is the object
-- root -- artifacts land at @<odir>\/<stem><suffix>@ exactly as with
-- @--out-dir@, and combining it with @-o@\/@--out-dir@ refuses (the
-- @-o@+@--out-dir@ refusal text is unchanged). @-hidir@ writes one
-- deterministic @GHCD-HI 1@ interface per compiled module at
-- @<hidir>\/<Module\/Path>.hi@: version, module, unit, sorted top-level
-- binders, then @abi-hash:@ the SHA-256 (OS library via 'PkgCasHash')
-- of the preceding header lines; without @-hidir@ no interface file
-- is written (existing stdout\/cwd behaviour is unchanged). The query
-- doors mirror 'UnifiedMstgDriverMain': @--show-iface FILE@ prints the
-- normalized interface (a @GHCD-HI 1@ file is re-rendered from its
-- validated fields only when the presented @abi-hash:@ equals the
-- recomputed one -- a tampered hash refuses, w277; any other file must
-- decode as a serialized MSTG module and prints its canonical text),
-- and @--abi-hash FILE@ prints the FNV-1a64 hex digest of exactly one
-- file's bytes. Missing, malformed, or multiple operands fail closed
-- with nothing on stdout. See Note [Unified multi-target / pipe dispatch].

joinCommaMain :: [String] -> String
joinCommaMain [] = ""
joinCommaMain [x] = x
joinCommaMain (x : xs) = x ++ "," ++ joinCommaMain xs

hiBindersOf :: MstgModule -> [String]
hiBindersOf mm = dedupSortedMain (sort
  [ miName (binderIdent b)
  | MBindGroup _rec binds <- mstgItems mm
  , MstgBind b _rhs <- binds
  ])

hiHeaderLines :: String -> MstgModule -> [String]
hiHeaderLines modN mm =
  [ "GHCD-HI 1"
  , "module: " ++ modN
  , "unit: " ++ mstgUnit mm
  , "binders: " ++ case hiBindersOf mm of
      [] -> "-"
      bs -> joinCommaMain bs
  ]

-- Note [GHCD-HI header encoding]
-- 'parseGhcdHi' decodes UTF-8 strictly. Char8 packing truncates a
-- non-ASCII binder to its low byte, which can corrupt its name or
-- produce an interface we cannot read back. Hash exactly the bytes
-- we write, including the newline at the end of each header field.
hiHeaderBytes :: [String] -> B.ByteString
hiHeaderBytes hdr = stringToUtf8 (unlines hdr)

hiAbiHash :: [String] -> String
hiAbiHash = toHexLower . sha256 . hiHeaderBytes

renderHi :: [String] -> B.ByteString
renderHi hdr =
  let bytes = hiHeaderBytes hdr
  in bytes <> B8.pack ("abi-hash: " ++ toHexLower (sha256 bytes) ++ "\n")

hiTextFor :: String -> MstgModule -> B.ByteString
hiTextFor modN mm = renderHi (hiHeaderLines modN mm)

-- | Serialized modules carry their real-MstgModule name; a lowered .hs
-- unit is named @Unit@, so the door's source-header hint wins there.
emitHiFiles :: CompileCfg -> [String] -> [MstgModule] -> IO ()
emitHiFiles cfg hints modules = mapM_ emitAt (zip [0 ..] modules)
  where
    nameAt i mm = case mstgName mm of
      "Unit" -> hintAt i
      "" -> hintAt i
      n -> n
      where
        hintAt j = case drop j hints of
          (h : _h) | not (null h) -> h
          _any -> mstgName mm
    emitAt (i, mm) = do
      let modN = nameAt i mm
          txt = hiTextFor modN mm
      case ccHiDir cfg of
        Nothing -> pure ()
        Just dir -> writeHiText (keepPublicHi cfg) dir modN txt "compile"
      whenDumpHi cfg txt

-- | Write one interface file under @dir@. See Note [W273] and
-- Note [Keep-hi retention last-wins]: when retention is off
-- (explicit @--make@ under no-keep) public emission is skipped
-- entirely -- nothing is written, so no public file is ever
-- created just to be deleted and a pre-existing destination
-- (a sentinel) is retained untouched.
writeHiText :: Bool -> FilePath -> String -> B.ByteString -> String -> IO ()
writeHiText keep dir modN txt who =
  when keep $ do
    let rel = map (\c -> if c == '.' then '/' else c) modN
        path = dir </> (rel ++ ".hi")
    r <- try (createDirectoryIfMissing True (takeDirectory path)
              >> B.writeFile path txt) :: IO (Either SomeException ())
    case r of
      Left e -> refuseBackend (who ++ ": cannot write interface " ++ path
        ++ ": " ++ show e) >> exitFailure
      Right () -> pure ()

-- | @-ddump-hi@: interface text to stderr (stdout is the artifact
-- channel). See Note [W277 -j parallel scheduling / -ddump-hi].
whenDumpHi :: CompileCfg -> B.ByteString -> IO ()
whenDumpHi cfg txt
  | ccDumpHi cfg = B.hPut stderr txt
  | otherwise = pure ()

-- | @-ddump-mstg@ only: canonical text @.mstg@ of each lowered
-- module to stderr (stdout is the artifact channel).
-- @-ddump-stg-final@ never reaches here: the pinned frontend emits
-- it during capture (see 'withStgFinalFrontendFlag').
-- See Note [W280 -ddump-stg-final / -ddump-mstg parity].
emitDumpMstg :: CompileCfg -> [MstgModule] -> IO ()
emitDumpMstg cfg modules = mapM_ emitOne modules
  where
    emitOne mm
      | ccDumpMstg cfg = hPutStr stderr (B8.unpack (freezeText mm))
      | otherwise = pure ()

-- | @GHCD-HI 1@ text for one module with explicit unit and binders.
-- See Note [W276 --make multi-target].
hiTextForBinders :: String -> String -> [String] -> B.ByteString
hiTextForBinders modN unit binders =
  let hdr = [ "GHCD-HI 1"
            , "module: " ++ modN
            , "unit: " ++ unit
            , "binders: " ++ case dedupSortedMain (sort binders) of
                [] -> "-"
                bs -> joinCommaMain bs
            ]
  in renderHi hdr

-- | Unit string of the combined @--make@ lowering (every module of the
-- graph shares it). See Note [W276 --make multi-target].
makeUnitOf :: [MstgModule] -> String
makeUnitOf (m : _ms) = mstgUnit m
makeUnitOf [] = ""

-- | One @.hi@ per discovered module (not per lowered unit): the graph
-- was lowered as a single unit, so module identity and binders come
-- from 'ModInfo'. See Note [W276 --make multi-target].
emitMakeHiFiles :: CompileCfg -> String -> [ModInfo] -> IO ()
emitMakeHiFiles cfg unit infos = mapM_ emitOne infos
  where
    emitOne info = do
      let txt = hiTextForBinders (modName info) unit (modBinders info)
      case ccHiDir cfg of
        Nothing -> pure ()
        Just d -> writeHiText (keepPublicHi cfg) d (modName info) txt "make"
      whenDumpHi cfg txt

hiHintOf :: FilePath -> IO String
hiHintOf p
  | isHsInput p = do
      r <- readModInfo p
      pure $ case r of
        Right info -> modName info
        Left _e -> takeBaseName (dropExtension p)
  | otherwise = pure ""

refuseQuery :: String -> IO ()
refuseQuery msg = hPutStrLn stderr ("ghc: refusing: " ++ msg) >> exitFailure

showIfaceMain :: FilePath -> IO ()
showIfaceMain fp
  | null fp = refuseQuery "--show-iface requires a file argument"
  | otherwise = do
      r <- try (B.readFile fp) :: IO (Either SomeException B.ByteString)
      case r of
        Left e -> refuseQuery ("--show-iface: cannot read " ++ fp ++ ": " ++ show e)
        Right bytes -> case renderIface bytes of
          Left why -> refuseQuery ("--show-iface: " ++ fp ++ ": " ++ why)
          Right txt -> writeBytesStdout txt

renderIface :: B.ByteString -> Either String B.ByteString
renderIface bytes
  | B8.pack "GHCD-HI 1\n" `B8.isPrefixOf` bytes = parseGhcdHi bytes
  | otherwise = case decodeBmstgStreamChecked bytes of
      Left e -> Left e
      Right mm -> Right (freezeText mm)

parseGhcdHi :: B.ByteString -> Either String B.ByteString
parseGhcdHi bytes = case utf8ToString bytes of
  Left e -> Left e
  Right txt -> case lines txt of
    [v, modL, unitL, bindL, abiL]
      | v == "GHCD-HI 1" -> do
          modN <- fieldOf "module: " modL
          unit <- fieldOf "unit: " unitL
          bindTxt <- fieldOf "binders: " bindL
          abi <- fieldOf "abi-hash: " abiL
          if null modN || null unit || not (isAbiHex abi)
            then Left "malformed GHCD-HI interface fields"
            else
              let bs = case bindTxt of
                    "-" -> []
                    _any -> dedupSortedMain (sort (splitComma bindTxt))
                  hdr = [v, "module: " ++ modN, "unit: " ++ unit,
                         "binders: " ++ case bs of
                           [] -> "-"
                           _any -> joinCommaMain bs]
              in if any null bs
                 then Left "malformed GHCD-HI binder list"
                 else if abi /= hiAbiHash hdr
                   then Left "malformed GHCD-HI interface (abi-hash mismatch)"
                   -- See Note [GHCD-HI header encoding].
                   else Right (renderHi hdr)
      | otherwise -> Left "malformed GHCD-HI interface (want 5 lines)"
    _other -> Left "malformed GHCD-HI interface (want 5 lines)"
  where
    fieldOf pfx line = case stripPrefix pfx line of
      Just v -> Right v
      Nothing -> Left ("malformed GHCD-HI field: " ++ line)
    isAbiHex s = length s == 64
      && all (\c -> isDigit c || (c >= 'a' && c <= 'f')) s
    splitComma s = case break (== ',') s of
      (x, ',' : rest) -> x : splitComma rest
      (x, _done) -> [x]

abiHashHexMain :: B.ByteString -> String
abiHashHexMain bytes = padLeft (showHex fnv "")
  where
    fnv = go 14695981039346656037 0
    go acc i
      | i >= B.length bytes = acc
      | otherwise = let acc' = (acc `xor` fromIntegral (B.index bytes i))
                            * 1099511628211 :: Word64
                    in acc' `seq` go acc' (i + 1)
    padLeft ds = replicate (16 - length ds) '0' ++ ds

abiHashMain :: [String] -> IO ()
abiHashMain [fp]
  | not (null fp) && not ("-" `isPrefixOf` fp) = do
      r <- try (B.readFile fp) :: IO (Either SomeException B.ByteString)
      case r of
        Left e -> refuseQuery ("--abi-hash: cannot read " ++ fp ++ ": " ++ show e)
        Right bytes -> putStrLn (abiHashHexMain bytes)
  | otherwise = refuseQuery "--abi-hash requires exactly one input file"
abiHashMain _other = refuseQuery "--abi-hash requires exactly one input file"

-- Note [W297 Parallel Boot Verify]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Emission verification is per-class apart from main-class
-- presence and duplicate-name shape, so the boot door runs the
-- two set-level checks once, then verifies round-robin chunks
-- concurrently (compile job count, else capability count) through
-- 'verifyClassesAgainst' against the full program-name set:
-- identical per-class checks and refusal text, first failure in
-- chunk-index order wins. A 207-module archive emits ~72k
-- classes and single-threaded verification dominates the whole
-- compile (measured: tens of seconds to lower, many minutes to
-- verify serially). The pure pipeline door keeps the serial
-- 'verifyEmittedClasses' call for small closures.
-- See Note [W297 Parallel Boot Verify].

-- | Verify a boot class set concurrently by round-robin chunks.
verifyBootClassesPar :: Int -> (String, [(String, B.ByteString)]) -> IO (Either String ())
verifyBootClassesPar jobs (verifierName, allClasses)
  | null allClasses = pure (Left "emit-verify: empty program has no classes to verify")
  | lookup verifierName allClasses == Nothing =
      pure (Left ("emit-verify: main class " ++ verifierName ++ " missing from program"))
  | otherwise = case firstDupBoot (sort (map fst allClasses)) of
      Just dup -> pure (Left ("emit-verify: duplicate class name " ++ dup))
      Nothing -> do
        caps <- getNumCapabilities
        -- Verification is pure checking with no ordering
        -- semantics: the default -j1 compile setting must not
        -- serialize it (a 207-module archive verifies serially
        -- for many minutes), so an unset/single job count falls
        -- back to the capability count.
        let n = if jobs <= 1 then max 1 caps else jobs
            names = map fst allClasses
            chunks = filter (not . null) [[c | (j, c) <- zip [0 ..] allClasses, j `mod` n == i] | i <- [0 .. n - 1]]
        results <- mapParJobs n (\chunk -> pure (verifyClassesAgainst names chunk)) chunks
        pure (case [e | Left e <- results] of
                (e : _es) -> Left e
                [] -> Right ())

firstDupBoot :: [String] -> Maybe String
firstDupBoot (a : b : rest)
  | a == b = Just a
  | otherwise = firstDupBoot (b : rest)
firstDupBoot _ = Nothing

-- Note [RTS selection at emission]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Select the JVM ABI once per request. Production emission must never
-- retry a rejected module through the bridge. Both archive and compile-only
-- requests preserve module boundaries, identities and linker tables.
extractRtsAbi :: [String] -> Either String (RtsAbi, [String])
extractRtsAbi raw = do
  (found, rest) <- extractRtsAbiExplicit raw
  pure (maybe defaultRtsAbi id found, rest)

-- | As 'extractRtsAbi', but also reports whether @--rts-abi@ was
-- given at all ('Nothing' = absent). Duplicate and unparseable
-- operands refuse identically, before any defaulting.
extractRtsAbiExplicit :: [String] -> Either String (Maybe RtsAbi, [String])
extractRtsAbiExplicit = go Nothing []
  where
    go found acc [] = Right (found, reverse acc)
    go found acc rest@("--" : _) = Right (found, reverse acc ++ rest)
    go found acc (arg : rest)
      | Just abi <- stripPrefix "--rts-abi=" arg = case found of
          Just _ -> Left "duplicate --rts-abi"
          Nothing -> do
            parsed <- parseRtsAbi abi
            go (Just parsed) acc rest
      | otherwise = go found (arg : acc) rest

-- Note [Installed boot-companion default]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- In a real installed prefix (See Note [Installed layout
-- detection] in 'GHC.Driver.InstalledLayout'), the two runnable-app
-- doors -- standalone @--target=jvm INPUT... -o OUT@ and the
-- @--make@ link door -- default to the actual production boot
-- companion: with no explicit @--rts-abi@, exactly the JVM jar
-- target, no explicit @--boot-jar@, and no library mode
-- (@--boot-archive@ standalone, @-c@ under @--make@), the ABI
-- becomes 'RtsAbiProduction' and the boot jar is the
-- @GHC_JVM_PRODUCTION_BOOT_JAR@ value 'configureInstalledLayoutRoot'
-- bound at startup (an explicit non-empty environment value wins,
-- an unset one already names @ROOT/boot.jar@), falling back to
-- @ROOT/boot.jar@ only if that variable is somehow still unset or
-- empty. Every explicit choice is preserved untouched: an explicit
-- @--rts-abi@ (bridge or production), an explicit @--boot-jar@ flag
-- (including its existing misplaced-flag refusals), library modes,
-- and @-main-is@, which flows through the resulting runnable-app
-- door exactly as with an explicit @--boot-jar@. Outside an
-- installed tree (@Nothing@ root) nothing changes: the ABI is the
-- explicit flag or 'defaultRtsAbi'. The stage-pipe door keeps the
-- plain 'extractRtsAbi' default; only the two app doors below call
-- this helper.
installedBootDefault :: Maybe FilePath -> Maybe RtsAbi -> Bool -> [MultiTarget] -> CompileCfg -> IO (RtsAbi, CompileCfg)
installedBootDefault mroot found appDoor targets cfg
  | Just root <- mroot, found == Nothing, appDoor
  , targets == [TargetJvmJar], ccBootJar cfg == Nothing
  , not (ccBootArchive cfg) = do
      envJar <- lookupEnv "GHC_JVM_PRODUCTION_BOOT_JAR"
      let bootPath = case envJar of
            Just value | not (null value) -> value
            _unsetOrEmpty -> root </> "boot.jar"
      pure (RtsAbiProduction, cfg {ccBootJar = Just bootPath})
  | otherwise = pure (maybe defaultRtsAbi id found, cfg)

compileForAbi :: RtsAbi -> PipelineOpts -> [MstgModule] -> Either String [TargetArtifact]
compileForAbi RtsAbiBridge = compileModulesToTargets
compileForAbi RtsAbiProduction = \opts modules ->
  if TargetJvmJar `elem` poTargets opts
    then compileModulesWithJvm emitProduction opts modules
    else Left "--rts-abi=production requires a JVM target"
  where
    -- See Note [RTS selection at emission].
    emitProduction mm entry = do
      prog <- lowerProductionModule mm entry
      assertNoBridgeRt (prodClasses prog)
      _ <- verifyProductionAbiClasses [productionHostClass mm] (prodClasses prog)
      productionJar prog

-- | Keep the serialized MSTG unchanged. The lazy producer rewrite
-- creates a local recursive function, so it must precede lifting on
-- every production archive path. See Note [Counted Iterate Fusion].
prepareJvmArchiveModule :: MstgModule -> MstgModule
prepareJvmArchiveModule = lambdaLift . fuseCountedIterate

-- | Whole modules have no host launcher. Check every guest before
-- making any output available, including in multi-target builds.
compileJvmArchive :: RtsAbi -> Int -> [MstgModule] -> IO (Either String B.ByteString)
compileJvmArchive RtsAbiProduction _ modules = pure $ do
  -- Captured join points need explicit parameters before they become
  -- separate methods. Reuse the saturated-call lifting pass on this
  -- private lowering input. Serialized phase boundaries stay unchanged.
  (classes, jar) <- lowerProductionArchive (map prepareJvmArchiveModule modules)
  assertNoBridgeRt classes
  _ <- verifyProductionAbiClasses [] classes
  pure jar
compileJvmArchive RtsAbiBridge jobs modules =
  case compileModulesToBootClasses modules of
    Left err -> pure (Left err)
    Right pair -> do
      checked <- verifyBootClassesPar jobs pair
      pure (checked >> packBootJar pair)

-- Note [Goal 0037 --boot-jar production boot index]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @--boot-jar PATH@ (pair or @=@ form, at most once) names a previously
-- built production boot library archive. It is honoured only on the
-- production JVM archive doors: @--target=jvm --rts-abi=production
-- --boot-archive@ and @--make -c --target=jvm --rts-abi=production@
-- (library mode, no @--entry@). The archive is read and its manifest
-- index decoded ('readProductionBootIndex') before any @.hs@ is
-- compiled and before anything is written, so a missing, unreadable,
-- empty, corrupted, duplicate-bearing or target-incompatible archive
-- refuses fail-closed with no writes. Only the app modules are then
-- lowered ('lowerProductionArchiveWith') into a separate app jar to be
-- run alongside the boot jar. No environment variable is consulted:
-- the explicit flag is the only source. Without the flag both doors
-- keep their existing @lowerProductionArchive@ behaviour.
--
-- The runnable-app form is the sibling door: @--target=jvm
-- --rts-abi=production --boot-jar PATH [-o OUT] INPUT...@ (no
-- @--boot-archive@) and its @--make@ link-mode equivalent (never
-- @-c@). It requires the entry to be exactly @main@: an explicit
-- @--entry@ other than @main@ refuses before capture, and inputs
-- without a @main@ binder refuse after capture, on both doors. The
-- executable inputs are loaded as one snapshot from the same
-- explicit boot jar ('loadPinnedProductionJarSnapshot': the validated
-- boot index and the packaging cache are the same single read),
-- the app modules are lowered with 'compileJvmArchiveWith', and
-- the result is packaged runnable from that snapshot
-- ('packageProductionExecutableSnapshot') before any artifact, interface or
-- dump output is written, so every refusal leaves no output file.
-- Non-JVM targets and the bridge ABI refuse as misplaced
-- @--boot-jar@. The library forms above (@--boot-archive@ here,
-- @--make -c@ there, both without an entry) are unchanged.
-- See Note [RTS selection at emission].

-- | Load and validate the @--boot-jar@ index, refusing fail-closed on
-- any unreadable, empty, corrupt or empty-index archive. Called
-- before source capture and before any output write on both doors.
loadBootJarIndex :: Maybe FilePath -> IO (Maybe [LM.Manifest])
loadBootJarIndex = loadBootJarIndexOn False

-- | 'loadBootJarIndex' with the boot-index phase bracketed by
-- archive-timing events when the flag is set (see Note [Archive
-- timing integration] and Note [Testsuite production-path timing
-- phases] below). The read and index parse run inside the bracket,
-- and a refusal still emits the @end@ line before the process
-- exits. Semantics, diagnostics and results are otherwise identical.
loadBootJarIndexOn :: Bool -> Maybe FilePath -> IO (Maybe [LM.Manifest])
loadBootJarIndexOn _timing Nothing = pure Nothing
loadBootJarIndexOn timing (Just path) =
  timedGhcdPhase timing "boot-index" (loadBootJarIndexJust path)

loadBootJarIndexJust :: FilePath -> IO (Maybe [LM.Manifest])
loadBootJarIndexJust path =
  fmap Just <$> readBootJarIndex path >>= eitherOrRefuse

-- | The boot-index read and validation as a value, with refusal
-- texts identical to 'loadBootJarIndexJust'. The deferred
-- fresh-private-lane load (see Note [Deferred boot-index
-- validation on the fresh private lane] in
-- GHC.Driver.MstgCapture) needs the 'Left' shape so it can
-- refuse with the upfront load's own text after its capture;
-- its staging directory is removed by the caller's bracket.
readBootJarIndex :: FilePath -> IO (Either String [LM.Manifest])
readBootJarIndex path = do
  r <- try (B.readFile path) :: IO (Either SomeException B.ByteString)
  pure (case r of
    Left e -> Left ("--boot-jar: cannot read " ++ path ++ ": " ++ show e)
    Right bs
      | B.null bs -> Left ("--boot-jar: empty boot archive: " ++ path)
      | otherwise -> case readProductionBootIndex bs of
          Left e -> Left ("--boot-jar: " ++ path ++ ": " ++ e)
          Right [] -> Left ("--boot-jar: empty boot index: " ++ path)
          Right ms -> Right ms)

-- Note [Archive timing integration]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @GHC_JVM_ARCHIVE_TIMING=1@ (exact value @1@; absent or any
-- other value is off) turns on per-phase stderr timing for the
-- with-archive production lowering in this function only. Every
-- door that reaches 'compileJvmArchiveWith' inherits it with no
-- further wiring: the direct door
-- (@--target=jvm --rts-abi=production --boot-archive
-- --boot-jar PATH -o OUT INPUT@, 'targetCompileMain') and both
-- @--make@ doors (@--make -c@ library mode via 'compileRoot',
-- and runnable app mode via 'makeMain'/'targetCompileMain'
-- boot-app paths). Doors that never reach this function
-- (@compileJvmArchive@ without @--boot-jar@, the
-- 'lowerProductionProgram' entry door) are untimed. When off,
-- the original pure 'lowerProductionArchiveWith' call runs and
-- stderr stays clean; when on, the identical pipeline runs via
-- 'lowerProductionArchiveWithTimed' in @IO@ plus a bracketed
-- @verification@ phase here. Start lines are flushed to stderr
-- before each phase, so they survive a later timeout kill.
-- See Note [Archive phase timing (instrumentation only)] in
-- 'JvmProductionLower'.

-- Note [Testsuite production-path timing phases]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The archive phases above attribute lowering time once capture
-- has produced modules, but a testsuite production compile that
-- times out before lowering (the T8431 shape: a bare @-c@ of a
-- one-token parse error killed with empty stderr) leaves no phase
-- attribution at all. On the @--make@ production doors only
-- (@makeMain@ boot-app and boot-lib modes -- the lanes the
-- testsuite adapter drives), three further phases bracket the
-- observable pre-lowering work in this module, under the same
-- @GHC_JVM_ARCHIVE_TIMING=1@ protocol and line format:
-- @preflight@ (the post-classification root-identity and
-- duplicate checks in 'makeGraphMain'/'makeProductionNoLink'),
-- @boot-index@ ('loadBootJarIndexOn', including the archive read;
-- on the boot-app door the single snapshot read that supplies the
-- same index), and @capture@ (the pinned GHC capture calls).
-- Each bracket emits its @end@ line from a 'finally' handler, so
-- a failed frontend -- a capture abort or a boot-index refusal
-- exiting nonzero -- still logs the completed phase before the
-- process exits, and a @start@ line flushed before the work
-- survives a later timeout kill. Doors that never classify as
-- @--make@ production (the direct @--target=jvm@ door, no-code and
-- Backpack doors, the resident daemon) keep the untimed
-- 'loadBootJarIndex' and capture call sites, so their timing
-- output is unchanged. Instrumentation only: no result,
-- diagnostic, ordering or output change, with or without timing.

-- | The archive-timing gate: exact env value @1@ only.
archiveTimingOn :: IO Bool
archiveTimingOn = (== Just "1") <$> lookupEnv "GHC_JVM_ARCHIVE_TIMING"

-- | Bracket an action with @start@\/@end@ archive-timing events
-- when enabled; run it untouched when disabled. The @end@ line is
-- emitted in a 'finally' handler, so exits and exceptions from
-- the action (capture aborts, refusals) still log the phase and
-- propagate unchanged. See Note [Testsuite production-path
-- timing phases].
timedGhcdPhase :: Bool -> String -> IO a -> IO a
timedGhcdPhase False _phase action = action
timedGhcdPhase True phase action = do
  t0 <- atNowNs ioArchiveTimer
  atEmit ioArchiveTimer (archiveTimingEvent "start" phase "" t0 0 Nothing)
  let ending = do
        t1 <- atNowNs ioArchiveTimer
        atEmit ioArchiveTimer (archiveTimingEvent "end" phase "" t1 (t1 - t0) Nothing)
  action `finally` ending

-- | Production archive lowering against a prebuilt boot index.
-- See Note [Goal 0037 --boot-jar production boot index] and
-- Note [Archive timing integration].
compileJvmArchiveWith :: [LM.Manifest] -> [MstgModule] -> IO (Either String B.ByteString)
compileJvmArchiveWith manifests modules = do
  timingOn <- archiveTimingOn
  lowered <- if timingOn
    then lowerProductionArchiveWithTimed ioArchiveTimer manifests (map prepareJvmArchiveModule modules)
    else pure (lowerProductionArchiveWith manifests (map prepareJvmArchiveModule modules))
  finishCompileJvmArchive timingOn lowered

-- Note [Checked C companion binding door]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- No ambient authority: the environment is never consulted for a
-- checked-C binding (any ambient checked-C binding variable present
-- in the environment is ignored entirely). The sole authority is
-- an explicit bare plain positional @Foo.c@ input on the installed
-- @--make@ production
-- boot-jar app door in 'makeMain' below -- alongside its @Foo.hs@,
-- with @.hs@ inputs, @--entry@ and @--boot-jar@, never @-c@ --
-- or on the bare @-c@ one-shot compile-only door there (no
-- explicit @--make@, exactly one @.hs@ root, no explicit output),
-- never @--boot-archive@, stdin, serialized IR, multiple @.c@
-- inputs or other targets. When (and only when) such a @.c@ is explicit, the
-- door validates it once via
-- @GHC.Driver.CheckedCompanion.loadBindingsInWorkingDir@ (the
-- no-working-dir case is exactly @loadBinding@), whose verified
-- @<64 lowercase hex image sha256>:<C identifier>:<signature>@
-- string (see Note [Checked C companion binding] in
-- @JvmProductionLower@) is parsed strictly by 'parseCheckedCBinding'
-- and threaded as a pure '[CheckedCBinding]' argument through this
-- sibling into 'lowerProductionArchiveWithTimedCheckedCs'; every
-- other door keeps the plain 'compileJvmArchiveWith' above with no
-- binding. Timing semantics are unchanged: the
-- @GHC_JVM_ARCHIVE_TIMING@ branch selects the timed sibling exactly
-- as before, with or without a binding.

-- Plural form: one provisioned @.c@ may carry 1..8 distinct
-- symbols for its one image (T11983's two pointer-sized void
-- imports), so this door carries the whole validated list from
-- 'Companion.loadBindingsInWorkingDir' (each member parsed by
-- 'parseCheckedCBinding') into the plural lowering siblings;
-- every member must be consumed by some lowered call or the
-- archive refuses. The empty list is the plain no-binding door.

-- | 'compileJvmArchiveWith' carrying the checked-C bindings for
-- one explicit @.c@ (empty on every non-companion door).
compileJvmArchiveWithCheckedC :: [CheckedCBinding] -> [LM.Manifest] -> [MstgModule] -> IO (Either String B.ByteString)
compileJvmArchiveWithCheckedC bindings manifests modules = do
  timingOn <- archiveTimingOn
  lowered <- if timingOn
    then lowerProductionArchiveWithTimedCheckedCs bindings ioArchiveTimer manifests (map prepareJvmArchiveModule modules)
    else pure (lowerProductionArchiveWithCheckedCs bindings manifests (map prepareJvmArchiveModule modules))
  finishCompileJvmArchive timingOn lowered

-- | Shared verification tail of the two archive doors above.
finishCompileJvmArchive :: Bool -> Either String ([(String, B.ByteString)], B.ByteString) -> IO (Either String B.ByteString)
finishCompileJvmArchive timingOn lowered =
  case lowered of
    Left e -> pure (Left e)
    Right (classes, jar) -> do
      verified <- if timingOn
        then timedVerifyClasses classes
        else pure (assertNoBridgeRt classes >> verifyProductionAbiClasses [] classes >> Right ())
      pure (verified >> Right jar)

-- | @IO@ timer for archive phase timing: monotonic nanoseconds
-- from 'GHC.Clock.getMonotonicTimeNSec' (base only) and one
-- flushed stderr line per event. Sink failures are swallowed:
-- a closed diagnostic stream must never change a compile
-- result. See Note [Archive timing integration].
ioArchiveTimer :: ArchiveTimer IO
ioArchiveTimer = ArchiveTimer
  { atNowNs = toInteger <$> getMonotonicTimeNSec
  , atEmit = \line -> do
      _r <- try (hPutStrLn stderr line >> hFlush stderr) :: IO (Either IOException ())
      pure ()
  }

-- | Bracket @assertNoBridgeRt@ + 'verifyProductionAbiClasses'
-- with @verification@ timing events (the phase the pure timed
-- core cannot see). The result is forced to its @Either@
-- constructor inside the bracket so verification work is not
-- deferred past the @end@ line.
timedVerifyClasses :: [(String, B.ByteString)] -> IO (Either String ())
timedVerifyClasses classes = do
  t0 <- atNowNs ioArchiveTimer
  atEmit ioArchiveTimer (archiveTimingEvent "start" "verification" "" t0 0 Nothing)
  let verified = assertNoBridgeRt classes >> verifyProductionAbiClasses [] classes >> Right ()
  _ <- seq verified (pure ())
  t1 <- atNowNs ioArchiveTimer
  atEmit ioArchiveTimer (archiveTimingEvent "end" "verification" "" t1 (t1 - t0) Nothing)
  pure verified

targetCompileMain :: Maybe FilePath -> [String] -> IO ()
targetCompileMain mroot raw = do
  (mExplicitAbi, args) <- eitherOrRefuse (extractRtsAbiExplicit raw)
  (pref, stripped) <- eitherOrRefuse (extractPkgFlagsMode True args)
  (tname, rest) <- case targetArgRest stripped of
    Just pair -> pure pair
    Nothing -> refuseBackend "--target: missing operand" >> exitFailure
  (cfg0, inputs) <- eitherOrRefuse (parseCompileOpts rest)
  -- See Note [Working-dir paths resolved once, never chdir]:
  -- guard actual roots/includes before any access or write.
  _ <- guardWorkingDirPaths (workingDirOfFlags (ccFrontendFlags cfg0))
         inputs (ccIncludeDirs cfg0) >>= eitherOrRefuse
  -- Offset-once actuals for the door's own path uses below (the
  -- boot-archive duplicate check and the .hi hints): they must
  -- never canonicalize or read the raw cwd-relative spellings
  -- under a -working-dir.  The capture input further below stays
  -- raw, because the pinned capture offsets it exactly once.
  let actualInputs = map (offsetByWorkingDir
                            (workingDirOfFlags (ccFrontendFlags cfg0)))
                       inputs
  let requested = withPkgCfg pref cfg0
  _ <- validatePkgCfg (pkgCfgOfCfg requested) >>= eitherOrRefuse
  targets <- eitherOrRefuse (resolveCompileTarget tname)
  prof <- case targets of
    (t : _t) -> pure (targetProfile t)
    [] -> refuseBackend "--target: no targets selected" >> exitFailure
  jobs <- resolveJobs requested
  -- See Note [Installed boot-companion default]: in an installed
  -- tree with no explicit --rts-abi/--boot-jar this standalone app
  -- door (never --boot-archive library mode) defaults to the
  -- production boot companion before any mode is classified.
  (abi, cfg) <- installedBootDefault mroot mExplicitAbi True targets requested
  -- See Note [Goal 0037 --boot-jar production boot index]: refuse a
  -- misplaced --boot-jar, and read/index the archive, before any .hs
  -- capture (loadInputs below) and before any write. The runnable-app
  -- form is the same production JVM door without --boot-archive.
  let bootAppMode = abi == RtsAbiProduction && ccBootJar cfg /= Nothing
                    && not (ccBootArchive cfg) && targets == [TargetJvmJar]
      bootLibMode = abi == RtsAbiProduction && ccBootJar cfg /= Nothing
                    && ccBootArchive cfg && targets == [TargetJvmJar]
  when (ccBootJar cfg /= Nothing && not (bootAppMode || bootLibMode))
    (refuseBackend "--boot-jar needs --target=jvm --rts-abi=production --boot-archive (library), --target=jvm --rts-abi=production with a main entry (runnable app), or --make -c/--make equivalents" >> exitFailure)
  when (bootAppMode && ccEntrySet cfg && ccEntry cfg /= "main")
    (refuseBackend "--boot-jar app mode needs --entry main (or no --entry with a main binder)" >> exitFailure)
  -- See Note [Goal 0037 -main-is production entry]: -main-is is
  -- admitted only on the runnable-app door, where GHC generates
  -- the synthetic root inside the declaring module.
  when (ccMainIs cfg /= Nothing && not bootAppMode)
    (refuseBackend "-main-is needs --target=jvm --rts-abi=production --boot-jar PATH --entry main (runnable app), or --make --target=jvm --rts-abi=production --boot-jar PATH --entry main" >> exitFailure)
  -- See Note [Baked -with-rtsopts on the production link door]: a
  -- payload bakes only into a linked production executable jar.
  when (ccWithRtsOpts cfg /= Nothing && not bootAppMode)
    (refuseBackend "-with-rtsopts needs --target=jvm --rts-abi=production --boot-jar PATH --entry main (runnable app), or --make --target=jvm --rts-abi=production --boot-jar PATH --entry main" >> exitFailure)
  -- Supported joined -rtsopts policies were admitted by the direct
  -- parser only to bake on this door (bare -rtsopts stays inert on
  -- library doors, malformed policies keep GHC's diagnostic there).
  let joinedPolicy flag = case stripPrefix "-rtsopts=" flag of
        Just mode -> mode `elem` supportedRtsoptsModes
        Nothing -> False
  when (not bootAppMode && any joinedPolicy (ccFrontendFlags cfg))
    (refuseBackend "-rtsopts=<mode> needs --target=jvm --rts-abi=production --boot-jar PATH --entry main (runnable app), or --make --target=jvm --rts-abi=production --boot-jar PATH --entry main" >> exitFailure)
  -- See Note [Goal 0037 -this-unit-id home unit identity]: the direct
  -- door admits the home-unit identity in --boot-archive library
  -- (compile-only, exactly the JVM target, no entry) mode and on the
  -- real single-unit production executable link ('bootAppMode'
  -- above; a non-main --entry already refused there).  The selected
  -- unit is forwarded to packaging below; standalone and every
  -- other door never default or accept it, and serialized inputs
  -- still refuse in 'loadInputsWith'.
  when (ccThisUnitId cfg /= Nothing && not (bootAppMode || (ccBootArchive cfg && not (ccEntrySet cfg) && targets == [TargetJvmJar])))
    (refuseBackend "-this-unit-id needs compile-only library mode (--target=jvm --boot-archive without --entry, or --make -c) or a single-unit production executable link (--target=jvm --rts-abi=production --boot-jar, --entry main or no --entry); other link/entry doors take no -this-unit-id" >> exitFailure)
  -- App mode: one snapshot read supplies both the boot index and
  -- the packaging cache, so validated and packaged bytes are the
  -- same immutable read. Library/compile-only modes keep the
  -- index-only load and never package.
  (mBoot, mSnap) <- case (bootAppMode, ccBootJar cfg) of
    (True, Just bootPath) -> do
      snap <- loadPinnedProductionJarSnapshot bootPath >>= eitherOrRefuse
      pure (Just (pjsManifests snap), Just snap)
    _other -> do
      ms <- loadBootJarIndex (ccBootJar cfg)
      pure (ms, Nothing)
  -- GHC coalesces repeated home targets. Reject duplicate archive
  -- inputs before that can conceal a second definition.
  when (ccBootArchive cfg) $ do
    paths <- mapM canonPath actualInputs
    case firstDupBoot (sort paths) of
      Nothing -> pure ()
      Just path -> refuseBackend ("duplicate boot input " ++ path) >> exitFailure
  modules <- loadInputs cfg inputs prof >>= eitherOrRefuse
  arts <- if ccBootArchive cfg
    then case targets of
      [TargetJvmJar] -> case modules of
        (m0 : _) -> do
          jar <- case mBoot of
            Just ms -> compileJvmArchiveWith ms modules >>= eitherOrRefuse
            Nothing -> compileJvmArchive abi jobs modules >>= eitherOrRefuse
          pure [TargetArtifact TargetJvmJar jar m0]
        [] -> refuseBackend "--boot-archive: no input modules" >> exitFailure
      _other -> refuseBackend "--boot-archive needs exactly --target=jvm (boot-archive jar)" >> exitFailure
    else if bootAppMode
      then case (mBoot, mSnap) of
        (Just ms, Just snap) -> case modules of
          (m0 : _) -> do
            checkRedirectedOutputMain cfg modules
            appJar <- compileJvmArchiveWith ms modules >>= eitherOrRefuse
            -- See Note [Goal 0037 -main-is production entry]: the
            -- requested declaring module is the one GHC recorded
            -- for -main-is (default Main), never a renamed module.
            let snap' = snap {pjsSpec = (pjsSpec snap)
                  {ejsEntryModuleName = mainIsDeclaringModule (ccMainIs cfg)}}
            -- See Note [Prim-bounds marker verdict].
            -- See Note [Baked -with-rtsopts on the production link door].
            packaged <- eitherOrRefuse (packageProductionExecutableSnapshotForUnit (fromMaybe "main" (ccThisUnitId cfg))
                                          (primBoundsVerdict (ccFrontendFlags cfg))
                                          (bakedRtsOptions cfg) snap' modules appJar)
            pure [TargetArtifact TargetJvmJar packaged m0]
          [] -> refuseBackend "--boot-jar: no input modules" >> exitFailure
        _other -> refuseBackend "--boot-jar app mode: missing boot index or executable spec" >> exitFailure
      else do
        let opts = PipelineOpts (ccEntry cfg) targets (ccOptLevel cfg >= 1) True
        eitherOrRefuse (compileForAbi abi opts modules)
  hints <- mapM hiHintOf actualInputs
  emitHiFiles cfg hints modules
  emitDumpMstg cfg modules
  emitArtifacts cfg arts

-- | Write one artifact file, refusing fail-closed (clean message, no
-- stack trace, nothing on stdout) when the path is unwritable.
writeFileChecked :: FilePath -> B.ByteString -> IO ()
writeFileChecked path bytes = do
  r <- try (B.writeFile path bytes) :: IO (Either SomeException ())
  case r of
    Left e -> refuseBackend ("compile: cannot write " ++ path ++ ": " ++ show e) >> exitFailure
    Right () -> pure ()

-- | See Note [Goal 0037 testsuite implicit executable output].
-- Publish a complete JAR in its checked directory. Replacing the leaf
-- avoids following a link substituted while the module was compiled.
publishImplicitJar :: FilePath -> B.ByteString -> IO ()
publishImplicitJar dest bytes = do
  let discard (tmp, h) = do
        _ <- try (hClose h) :: IO (Either IOException ())
        removeFile tmp
      publish (tmp, h) = B.hPut h bytes >> hClose h >> renameFile tmp dest
  result <- try (bracketOnError (openBinaryTempFile (takeDirectory dest) ".ghc-jar") discard publish)
  case result of
    Left err -> refuseBackend ("compile: cannot publish " ++ dest ++ ": " ++ show (err :: IOException)) >> exitFailure
    Right () -> pure ()

-- | Magic gate before writing artifacts. 'verifyArtifactMagic' has no
-- PE case (its fallback demands ELF), so PE is checked here as MZ;
-- the emitter already structurally verified it ('verifyPeWithGot').
verifyArtifact :: MultiTarget -> B.ByteString -> Either String ()
verifyArtifact TargetX86_64Pe bytes
  | B.unpack (B.take 2 bytes) == [0x4D, 0x5A] = Right ()
  | otherwise = Left "x86_64-pe: artifact lacks MZ magic"
verifyArtifact t bytes = verifyArtifactMagic t bytes

emitArtifacts :: CompileCfg -> [TargetArtifact] -> IO ()
emitArtifacts cfg arts
  | ccOut cfg /= Nothing && ccOutDir cfg /= Nothing =
      refuseBackend "compile: at most one of -o and --out-dir" >> exitFailure
  | ccObjDir cfg /= Nothing && (ccOut cfg /= Nothing || ccOutDir cfg /= Nothing) =
      refuseBackend "compile: at most one of -o/--out-dir and -odir" >> exitFailure
  | otherwise = case (ccOut cfg, effDir) of
      (Just _out, Just _dir) ->
        refuseBackend "compile: at most one of -o/--out-dir and -odir" >> exitFailure
      (Just out, Nothing) -> case arts of
        [TargetArtifact t bytes _mod] -> do
          _ <- eitherOrRefuse (verifyArtifact t bytes)
          if out == "-"
            then if ccDynamicToo cfg
                   then refuseBackend "compile: -dynamic-too cannot write a dynamic companion to stdout (-o -)" >> exitFailure
                   else writeBytesStdout bytes
            else do
              if ccTestsuiteImplicitOutput cfg
                then publishImplicitJar out bytes
                else writeFileChecked out bytes
              if ccDynamicToo cfg
                then writeFileChecked (out ++ dynamicTooSuffix) bytes
                else pure ()
        _otherwise -> refuseBackend "compile: -o needs exactly one --target" >> exitFailure
      (Nothing, Just dir) -> do
        r <- try (createDirectoryIfMissing True dir) :: IO (Either SomeException ())
        case r of
          Left e -> refuseBackend ("compile: cannot create --out-dir " ++ dir ++ ": " ++ show e) >> exitFailure
          Right () -> pure ()
        let stem = case ccStem cfg of
              Just s -> s
              Nothing -> ccEntry cfg
        mapM_ (\(TargetArtifact t bytes _mod) -> do
                 _ <- eitherOrRefuse (verifyArtifact t bytes)
                 writeFileChecked (dir </> (stem ++ targetSuffix t)) bytes
                 if ccDynamicToo cfg
                   then writeFileChecked (dir </> (stem ++ targetSuffix t ++ dynamicTooSuffix)) bytes
                   else pure ()) arts
      (Nothing, Nothing) -> case arts of
        [TargetArtifact t bytes _mod] -> do
          _ <- eitherOrRefuse (verifyArtifact t bytes)
          if ccDynamicToo cfg
            then refuseBackend "compile: -dynamic-too needs -o FILE or --out-dir DIR (stdout carries one artifact)" >> exitFailure
            else writeBytesStdout bytes
        _otherwise ->
          refuseBackend "compile: multiple targets need --out-dir DIR" >> exitFailure
  where
    effDir = case ccOutDir cfg of
      Just d -> Just d
      Nothing -> ccObjDir cfg

-- Note [W272 --make source-graph dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @--make@ (and bare @-c@) is the source-graph door: roots must be
-- @.hs@\ / @.lhs@ files; transitive local imports are discovered by
-- 'discoverMakeGraph' over the @-i@ dirs, each root file's directory,
-- then @.@, in dependency (post-order) sequence. Imports that resolve
-- to no local file are external (base\/boot) and skipped; a local
-- import cycle or two files claiming one module name refuses
-- fail-closed. Link mode (no @-c@) lowers the whole discovered graph
-- as one unit and routes artifacts exactly like @--target=@
-- ('emitArtifacts': @-o FILE@\/@-o -@ for one target, @--out-dir DIR@
-- for many, stdout for a single target). @-c@ is compile-only: each
-- root is compiled over its own transitive closure and written to
-- files, never stdout -- @-o FILE@ (exactly one root and target),
-- else @--out-dir DIR@ or the cwd at @<RootStem><targetSuffix>@ per
-- root per target. Entry resolution in this mode only: an explicit
-- @--entry@ wins, else @entry@, else @main@, else the first top-level
-- binder. @--target=@\/@--backend=@ select targets (default @jvm@,
-- mirroring the stage default); unknown flags, @-@ roots and
-- serialized roots refuse with no stdout bytes.
-- See Note [Unified multi-target / pipe dispatch].
--
-- Note [W276 --make multi-target -hidir/-odir]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @exe:ghc --make --target=B -hidir DIR -odir DIR@ over a multi-module
-- package (B in jvm\/llvm\/clr\/wasmgc, via 'resolveCompileTarget')
-- writes one artifact per target at @<odir>\/entry<suffix>@ and ONE
-- @GHCD-HI 1@ interface PER DISCOVERED MODULE at
-- @<hidir>\/<Module\/Path>.hi@ ('emitMakeHiFiles': module names and
-- binders from 'ModInfo', unit from the combined lowering). The graph
-- lowers as one unit, so the older per-unit emission wrote only the
-- first module's interface. Attached @-hidirDIR@\/@-odirDIR@ spellings
-- (alongside pair and @=@ forms) parse on both compile doors and
-- dispatch; @-odir@ never masquerades as the @-o@ attached form.
-- See Note [W272 --make source-graph dispatch].
--
-- Note [W279 repeated --target accumulation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @exe:ghc --make@ accepts repeated @--target=B@\/@--backend=B@
-- (pair and @=@ forms): spellings accumulate in argv order on
-- @mkTargetsRev@ and resolve once via 'resolveMakeTargets'
-- ('accumulateTargetSpellings' in 'GHC.Driver.Daemon': canonicalise,
-- alias-collapse dedup, @all@ only alone), so one invocation builds
-- a library chain (@--make -c@ over a library root) and a binary
-- (@--make@ link mode) for @jvm\/llvm\/clr\/wasmgc@ simultaneously.
-- No spelling at all keeps the @jvm@ default; a lone @--target=all@
-- keeps its pipeline meaning. Emission still routes through
-- 'emitArtifacts'\/'compileOnlyPath', so @-o@ with several targets
-- and @-c -o@ with several roots\/targets refuse fail-closed.
-- See Note [W279 repeated --target accumulation] in
-- 'GHC.Driver.Daemon'.

-- | @--make@ or @-c@ before any @--@ selects the make door. Stage
-- flags still win (checked first in 'main'), so pipe stages that
-- happen to carry a later @-c@ keep their meaning.
isMakeArgs :: [String] -> Bool
isMakeArgs args = any (`elem` ["--make", "-c"]) (takeWhile (/= "--") args)

-- Note [Make-door code-mode selection (-fobject-code)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Upstream GHC @-fobject-code@ selects the platform object-code
-- backend and @-fbyte-code@ (and the both-forms) select the bytecode
-- interpreter backend, last selector winning (@Session.hs@
-- @fobject-code@\/@fbyte-code@). On this door the compiled product is
-- JVM JAR\/classes: @-fobject-code@ records 'MkObjectCode' here and is
-- consumed by this parser -- never forwarded to the pinned session
-- (whose platform default backend is native, not JVM) and never
-- dropped. A final byte-code mode refuses at parse end: there is no
-- JVM bytecode interpreter lane on this door, so silently compiling
-- it as object code would be a fake flag. The selector is admitted
-- on the executable link lane and on the production compile-only
-- (@-c@) lane: that door publishes per-root JVM JAR\\/classes and
-- honestly names the JVM product (never a conventional native
-- @.o@), so upstream @-c -fobject-code@ rows compile for real with
-- pinned-frontend diagnostics preceding codegen. Dispatch below
-- still requires a production JVM door for the selector (boot-app
-- link with @--entry@, or the compile-only boot-lib lane) -- other
-- doors refuse it. The typecheck-only (@-fno-code@) parser keeps
-- refusing both spellings, exactly like
-- 'GHC.Driver.NativeSession.validateNoCodeArgs'.

-- Note [Goal 0037 -no-hs-main compile-only lane]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Exact @-no-hs-main@ is admitted by the @--make@ parser only
-- (mode-local, never 'frontendFlag': the direct @--target=jvm@,
-- @--run@ and Backpack doors keep refusing it as unknown), and
-- recorded verbatim in 'ccFrontendFlags' in argv order, so the
-- pinned capture session's @parseDynamicFlags@ sets
-- @Opt_NoHsMain@.  That session ('GHC.Driver.MstgCapture')
-- prepends @-no-link@, so @ghcLink = NoLink@ beside it: no link
-- node, no synthesized @Main@, exactly the upstream
-- @multimod_compile{,_fail}@ @-c@ shapes.  Admission is gated at
-- parse finish on the final mode: @mkCompileOnly@ set, no
-- @--entry@, and Haskell (.hs/.lhs) roots only -- link/entry
-- doors, the typecheck-only parser (Backpack/@-fno-code@ lanes,
-- which never admit it), serialized/foreign roots and any
-- checked-C companion (.c root) refuse.  Glued spellings
-- (@--no-hs-main@, @-no-hs-main=x@) are not the exact token and
-- refuse as unknown make flags.  See Note [Goal 0037
-- -this-unit-id home unit identity] for the same compile-only
-- gating shape.

data MakeCodeMode = MkDefaultCode | MkObjectCode | MkByteCode
  deriving (Eq, Show)

data MakeCfg = MakeCfg
  { mkCfg :: CompileCfg
  , mkTargetsRev :: [String]
  , mkCompileOnly :: Bool
  , mkDirsRev :: [FilePath]
  , mkEntrySet :: Bool
  , mkCodeMode :: MakeCodeMode
    -- Frozen MHU unit token groups, reverse argv order (see
    -- Note [MHU compile-only same-session graph lane] below).
  , mkUnitsRev :: [[String]]
  }

defaultMakeCfg :: MakeCfg
defaultMakeCfg = MakeCfg defaultCompileCfg [] False [] False MkDefaultCode []

-- | Parser for the make door: the compile flags of 'parseCompileOpts'
-- plus @--make@, @-c@, @--target@\/@--backend@ and @-i@ search dirs.
parseMakeOpts :: [String] -> Either String (MakeCfg, [FilePath])
parseMakeOpts = parseMakeOptsFor False

parseMakeOptsFor :: Bool -> [String] -> Either String (MakeCfg, [FilePath])
parseMakeOptsFor typecheckOnly = go defaultMakeCfg []
  where
    -- Auto-link roots (see Note [Goal 0037 testsuite auto-link
    -- bare --make] at the finish gate below): Haskell roots plus
    -- at most one explicit checked-C @.c@ positional, whose bare
    -- name, same-directory shape and exact hash binding the
    -- makeMain checked-C door validates before any write. Every
    -- other non-Haskell root (serialized, stdin, a second @.c@)
    -- keeps the lane refusal.
    autoLinkBadInputs :: [FilePath] -> Bool
    autoLinkBadInputs ins =
      any (\p -> not (isHsInput p) && not (".c" `isSuffixOf` p)) ins
        || length [p | p <- ins, ".c" `isSuffixOf` p] > 1
    pkgBad cfg = case invalidPkgName (ccPackages (mkCfg cfg)) of
      Just bad -> Just ("invalid package name for flag -package: " ++ bad)
      Nothing -> case checkHaddockOpts (ccHaddockOpts (mkCfg cfg)) of
        Just badOpt -> Just ("invalid argument to flag -haddock-opts: " ++ badOpt)
        Nothing -> Nothing
    finish cfg inputs rest = case pkgBad cfg of
      Just e -> Left e
      Nothing
        -- Note [Native Cmm diagnostics on JVM no-link builds]
        -- The pinned backend can dump Cmm before JVM code generation.
        -- Permit its native selector only for this diagnostic on an
        -- explicit JVM compile, where stdout cannot carry an artifact.
        | "-fasm" `elem` ccFrontendFlags (mkCfg cfg)
          && (typecheckOnly || not (mkCompileOnly cfg) || mkEntrySet cfg
              || mkTargetsRev cfg /= ["jvm"] || ccOut (mkCfg cfg) == Just "-"
              || not (null (mkUnitsRev cfg))
              || "-ddump-cmm-from-stg" `notElem` ccFrontendFlags (mkCfg cfg)) ->
            Left "-fasm requires JVM -c -ddump-cmm-from-stg"
        -- See Note [Goal 0037 -no-hs-main compile-only lane]: the
        -- final mode must be compile-only library compilation
        -- over Haskell roots only; link/entry, bare (no -c) and
        -- foreign/checked-C (.c, serialized, stdin) roots refuse.
        | "-no-hs-main" `elem` ccFrontendFlags (mkCfg cfg)
          && (not (mkCompileOnly cfg) || mkEntrySet cfg
              || any (not . isHsInput) (reverse inputs ++ rest)) ->
            Left "-no-hs-main needs compile-only --make -c without --entry over .hs/.lhs sources only (link/entry/foreign-source doors take no -no-hs-main)"
        -- See Note [Goal 0037 testsuite implicit executable output]:
        -- the private trigger is admitted only in the adapter's
        -- exact no-output executable lane: link mode, --entry main,
        -- no -o/--out-dir/-odir/--stem, no library/boot-archive or
        -- this-unit identity, Haskell sources only (never -c,
        -- serialized, stdin or checked-C roots).
        | ccTestsuiteImplicitOutput (mkCfg cfg)
          && (mkCompileOnly cfg || ccDynamicToo (mkCfg cfg) || not (mkEntrySet cfg)
              || ccEntry (mkCfg cfg) /= "main"
              || ccOut (mkCfg cfg) /= Nothing
              || ccOutDir (mkCfg cfg) /= Nothing
              || ccObjDir (mkCfg cfg) /= Nothing
              || ccStem (mkCfg cfg) /= Nothing
              || ccBootArchive (mkCfg cfg)
              || ccThisUnitId (mkCfg cfg) /= Nothing
              || any (not . isHsInput) (reverse inputs ++ rest)) ->
            Left "--testsuite-implicit-output needs the no--o executable link lane (--make --entry main, no -o/--out-dir/-odir/--stem/--boot-archive/-this-unit-id, over .hs/.lhs sources only)"
        -- See Note [Goal 0037 testsuite auto-link bare --make]:
        -- the private trigger is admitted only on the plain
        -- explicit --make no-output lane: link mode (never -c,
        -- -no-link or -fno-code), --entry main, no -main-is (an
        -- explicit entry always links on its own lane), no
        -- -no-hs-main/-o/--out-dir/-odir/--stem, no
        -- library/boot-archive, no implicit-output trigger,
        -- Haskell sources plus at most one checked-C @.c@
        -- positional (upstream t25150's no-@-o@ multimod shape;
        -- 'autoLinkBadInputs').  A validated -this-unit-id is
        -- admitted here (sole-unit MHU elaboration only, at the
        -- adapter): packaging re-checks selected == captured ==
        -- declaring == entry-record == manifest unit before any
        -- root is substituted, exactly as on explicit-output
        -- links; the implicit-output gate above keeps refusing it.
        | ccTestsuiteAutoLink (mkCfg cfg)
          && (ccTestsuiteImplicitOutput (mkCfg cfg) || mkCompileOnly cfg
              || ccDynamicToo (mkCfg cfg) || not (mkEntrySet cfg)
              || ccEntry (mkCfg cfg) /= "main"
              || ccMainIs (mkCfg cfg) /= Nothing
              || "-no-hs-main" `elem` ccFrontendFlags (mkCfg cfg)
              || "-no-link" `elem` ccFrontendFlags (mkCfg cfg)
              || "-fno-code" `elem` ccFrontendFlags (mkCfg cfg)
              || ccOut (mkCfg cfg) /= Nothing
              || ccOutDir (mkCfg cfg) /= Nothing
              || ccObjDir (mkCfg cfg) /= Nothing
              || ccStem (mkCfg cfg) /= Nothing
              || ccBootArchive (mkCfg cfg)
              || autoLinkBadInputs (reverse inputs ++ rest)) ->
            Left "--testsuite-auto-link needs the plain bare --make lane (--make --entry main, no -c/-no-link/-fno-code/-o/--out-dir/-odir/--stem/--boot-archive/-main-is/-no-hs-main/--testsuite-implicit-output, over .hs/.lhs sources plus at most one checked-C .c source)"
        | mkCodeMode cfg == MkByteCode ->
            Left "byte-code mode has no JVM bytecode interpreter lane (use -fobject-code)"
        -- See Note [ignore-package on the regular compile lane]:
        -- compile-only -c (regular) or the typecheck-only parser
        -- (-fno-code via 'noCodeDispatch') only; link shapes refuse.
        | "-ignore-package" `elem` ccFrontendFlags (mkCfg cfg)
          && not (mkCompileOnly cfg) && not typecheckOnly ->
            Left "-ignore-package needs the regular compile-only lane (--make -c, or the -fno-code typecheck-only lane)"
        -- See Note [Baked -with-rtsopts on the production link door]:
        -- a payload exists only on a linked executable; compile-only
        -- output has no jar row to bake it into.
        | mkCompileOnly cfg && ccWithRtsOpts (mkCfg cfg) /= Nothing ->
            Left "-with-rtsopts needs a linked executable (compile-only --make -c takes no -with-rtsopts; use the --make link door)"
        -- See Note [MHU compile-only same-session graph lane]:
        -- frozen unit groups ride only the compile-only --make
        -- door with no entry/output/identity selection and no
        -- positional sources (the units define their own roots,
        -- exactly like pinned doMake); link, typecheck-only and
        -- every output-shaped lane refuse here fail-closed.
        | not (null (mkUnitsRev cfg))
          && (typecheckOnly || not (mkCompileOnly cfg) || mkEntrySet cfg
              || not (null inputs) || not (null rest)
              || ccOut (mkCfg cfg) /= Nothing
              || ccOutDir (mkCfg cfg) /= Nothing
              || ccObjDir (mkCfg cfg) /= Nothing
              || ccStem (mkCfg cfg) /= Nothing
              || ccMainIs (mkCfg cfg) /= Nothing
              || ccThisUnitId (mkCfg cfg) /= Nothing
              || ccTestsuiteImplicitOutput (mkCfg cfg)
              || ccTestsuiteAutoLink (mkCfg cfg)
              || "-fno-code" `elem` ccFrontendFlags (mkCfg cfg)
              || "-no-hs-main" `elem` ccFrontendFlags (mkCfg cfg)) ->
            Left "--ghc-jvm-mhu-unit groups need compile-only --make -c without --entry/-o/--out-dir/-odir/--stem/-main-is/-this-unit-id/-fno-code/-no-hs-main and no positional sources"
        | otherwise ->
            Right (cfg {mkDirsRev = reverse (mkDirsRev cfg)}, reverse inputs ++ rest)
    go cfg inputs [] = finish cfg inputs []
    -- See Note [Typecheck-only option operands].
    go cfg inputs (arg : rest)
      | typecheckOnly && arg `elem` ["-fno-code", "-fwrite-interface"] = go cfg inputs rest
      | typecheckOnly && arg `elem` ["--", "-i"] = Left ("unexpected argument: " ++ arg)
    -- See Note [Make-door code-mode selection (-fobject-code)]:
    -- last selector wins; the typecheck-only parser above/below
    -- keeps refusing both spellings as unknown flags.
    go cfg inputs (arg : rest)
      -- See Note [Goal 0037 -no-hs-main compile-only lane]: exact
      -- token only, --make door only; the typecheck-only parser
      -- keeps refusing it as an unknown flag.  Final-mode gating
      -- happens at 'finish' above.
      | not typecheckOnly && arg `elem` ["-no-hs-main", "-fasm"] =
          go (cfg {mkCfg = (mkCfg cfg) {ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ [arg]}}) inputs rest
      -- See Note [Goal 0037 testsuite implicit executable output]:
      -- exact token only, --make door only (never the typecheck-only
      -- parser, never parseCompileOpts/the direct door); final-lane
      -- gating happens at 'finish' above and boot-app gating in
      -- 'makeMain'.  Glued/payload spellings refuse as unknown flags.
      | not typecheckOnly && arg == "--testsuite-implicit-output" =
          if ccTestsuiteImplicitOutput (mkCfg cfg)
            then Left "duplicate --testsuite-implicit-output"
            else go (cfg {mkCfg = (mkCfg cfg) {ccTestsuiteImplicitOutput = True}}) inputs rest
      -- See Note [Goal 0037 testsuite auto-link bare --make]:
      -- exact token only, --make door only (never the
      -- typecheck-only parser, never parseCompileOpts/the direct
      -- door); final-lane gating happens at 'finish' above and
      -- boot-app gating in 'makeMain'.  Glued/payload spellings
      -- refuse as unknown flags.
      | not typecheckOnly && arg == "--testsuite-auto-link" =
          if ccTestsuiteAutoLink (mkCfg cfg)
            then Left "duplicate --testsuite-auto-link"
            else go (cfg {mkCfg = (mkCfg cfg) {ccTestsuiteAutoLink = True}}) inputs rest
      | not typecheckOnly && arg == "-fobject-code" =
          go (cfg {mkCodeMode = MkObjectCode}) inputs rest
      | not typecheckOnly && arg `elem` ["-fbyte-code", "-fbyte-code-and-object-code"] =
          go (cfg {mkCodeMode = MkByteCode}) inputs rest
    go cfg inputs ("--" : rest) = finish cfg inputs rest
    -- See Note [Baked -with-rtsopts on the production link door]:
    -- pair form consumes exactly the next token verbatim (even
    -- dash-led) on the real make door only; the typecheck-only door
    -- keeps refusing it as an unknown flag. Compile-only gating is
    -- the finish check above; non-production gating is in 'makeMain'.
    go cfg inputs ("-with-rtsopts" : rest)
      | typecheckOnly = Left "unknown make flag: -with-rtsopts"
      | otherwise = case rest of
          [] -> Left "missing argument to flag -with-rtsopts"
          (v : more)
            | validWithRtsOptsPayload v ->
                go (cfg {mkCfg = (mkCfg cfg) {ccWithRtsOpts = Just v}}) inputs more
            | otherwise -> Left ("unsupported -with-rtsopts value: " ++ v)
    go cfg inputs ("-package-db" : rest) = needOpt cfg inputs "-package-db" rest (\v c -> c {mkCfg = (mkCfg c) {ccPkgDbs = ccPkgDbs (mkCfg c) ++ [v]}})
    go cfg inputs ("--package-db" : rest) = needOpt cfg inputs "-package-db" rest (\v c -> c {mkCfg = (mkCfg c) {ccPkgDbs = ccPkgDbs (mkCfg c) ++ [v]}})
    go cfg inputs ("-package" : rest) = needOpt cfg inputs "-package" rest (\v c -> c {mkCfg = addPackage v (mkCfg c)})
    go cfg inputs ("--package" : rest) = needOpt cfg inputs "-package" rest (\v c -> c {mkCfg = addPackage v (mkCfg c)})
    go cfg inputs ("-hide-all-packages" : rest) = go (cfg {mkCfg = (mkCfg cfg) {ccHideAll = True}}) inputs rest
    go cfg inputs ("--hide-all-packages" : rest) = go (cfg {mkCfg = (mkCfg cfg) {ccHideAll = True}}) inputs rest
    -- See Note [hide-package on the compile doors].
    go cfg inputs ("-hide-package" : rest) = case rest of
      [] -> Left "missing argument to flag -hide-package"
      (v : more)
        | validHidePkgName v ->
            go (cfg {mkCfg = (mkCfg cfg) {ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ ["-hide-package", v]}}) inputs more
        | otherwise -> Left (hideValueRefusal v)
    -- See Note [ignore-package on the regular compile lane]:
    -- the only GhcdMain clause; same gate/refusal helpers as
    -- trust, real spelling recorded in order.  The finish gate
    -- below keeps it on the compile-only/-fno-code lanes.
    go cfg inputs ("-ignore-package" : rest) = case rest of
      [] -> Left "missing argument to flag -ignore-package"
      (v : more)
        | validTrustPkgName v ->
            go (cfg {mkCfg = (mkCfg cfg) {ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ ["-ignore-package", v]}}) inputs more
        | otherwise -> Left (trustValueRefusal "-ignore-package" v)
    -- See Note [Safe Haskell trust flags on the compile doors]:
    -- pair forms record both tokens in ccFrontendFlags, in order.
    go cfg inputs ("-trust" : rest) = case rest of
      [] -> Left "missing argument to flag -trust"
      (v : more)
        | validTrustPkgName v ->
            go (cfg {mkCfg = (mkCfg cfg) {ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ ["-trust", v]}}) inputs more
        | otherwise -> Left (trustValueRefusal "-trust" v)
    go cfg inputs ("-distrust" : rest) = case rest of
      [] -> Left "missing argument to flag -distrust"
      (v : more)
        | validTrustPkgName v ->
            go (cfg {mkCfg = (mkCfg cfg) {ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ ["-distrust", v]}}) inputs more
        | otherwise -> Left (trustValueRefusal "-distrust" v)
    -- See Note [diag218 SepArg check operands]: exact bare tokens
    -- only, pair claimed on both parsers (the typecheck-only parser
    -- shares this clause so the operand never becomes a root);
    -- glued spellings fall through to the unknown-make-flag refusal.
    go cfg inputs ("-dinline-check" : rest) = case rest of
      [] -> Left "missing argument to flag -dinline-check"
      (v : more)
        | validCheckOperand v ->
            go (cfg {mkCfg = (mkCfg cfg) {ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ ["-dinline-check", v]}}) inputs more
        | otherwise -> Left ("unsupported -dinline-check operand: " ++ v)
    go cfg inputs ("-drule-check" : rest) = case rest of
      [] -> Left "missing argument to flag -drule-check"
      (v : more)
        | validCheckOperand v ->
            go (cfg {mkCfg = (mkCfg cfg) {ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ ["-drule-check", v]}}) inputs more
        | otherwise -> Left ("unsupported -drule-check operand: " ++ v)
    go cfg inputs ("-haddock-opts" : rest) = needOpt cfg inputs "-haddock-opts" rest (\v c -> c {mkCfg = (mkCfg c) {ccHaddockOpts = ccHaddockOpts (mkCfg c) ++ [v]}})
    go cfg inputs ("--haddock-opts" : rest) = needOpt cfg inputs "-haddock-opts" rest (\v c -> c {mkCfg = (mkCfg c) {ccHaddockOpts = ccHaddockOpts (mkCfg c) ++ [v]}})
    go cfg inputs ("--boot-jar" : rest) = case rest of
      [] -> Left "missing argument to flag --boot-jar"
      (v : more)
        | null v -> Left "empty argument to flag --boot-jar"
        | ccBootJar (mkCfg cfg) /= Nothing -> Left "duplicate --boot-jar"
        | otherwise -> go (cfg {mkCfg = (mkCfg cfg) {ccBootJar = Just v}}) inputs more
    go cfg inputs ("--make" : rest) = go (cfg {mkCfg = (mkCfg cfg) {ccExplicitMake = True}}) inputs rest
    go cfg inputs ("-c" : rest) = go (cfg {mkCompileOnly = True}) inputs rest
    -- See Note [MHU compile-only same-session graph lane]:
    -- private adapter-generated marker groups only, on this door
    -- (never the typecheck-only parser).  Tokens between begin/end
    -- are collected verbatim as one frozen unit -- never opened,
    -- never re-parsed as this door's flags -- and re-validated at
    -- the capture point of use.  Nested, stray, empty or
    -- unterminated groups refuse here.
    go cfg inputs ("--ghc-jvm-mhu-unit-begin" : rest)
      | typecheckOnly = Left "unknown make flag: --ghc-jvm-mhu-unit-begin"
      | otherwise = collectMhuUnit cfg inputs rest
    go _cfg _inputs ("--ghc-jvm-mhu-unit-end" : _rest)
      | typecheckOnly = Left "unknown make flag: --ghc-jvm-mhu-unit-end"
      | otherwise = Left "stray --ghc-jvm-mhu-unit-end without a begin marker"
    go cfg inputs ("--target" : rest) = needOpt cfg inputs "--target" rest (\v c -> c {mkTargetsRev = v : mkTargetsRev c})
    go cfg inputs ("--backend" : rest) = needOpt cfg inputs "--backend" rest (\v c -> c {mkTargetsRev = v : mkTargetsRev c})
    go cfg inputs ("-o" : rest) = needOpt cfg inputs "-o" rest (\v c -> c {mkCfg = (mkCfg c) {ccOut = Just v}})
    go cfg inputs ("-i" : rest) = needOpt cfg inputs "-i" rest (\v c -> c {mkDirsRev = v : mkDirsRev c})
    go cfg inputs ("-main-is" : rest) = case rest of
      [] -> Left "missing argument to flag -main-is"
      (v : more) -> case setMainIsCfg v (mkCfg cfg) of
        Left why -> Left why
        Right cfg' -> go (cfg {mkCfg = cfg'}) inputs more
    go cfg inputs ("-this-unit-id" : rest) = case rest of
      [] -> Left "missing argument to flag -this-unit-id"
      (v : more) -> case setThisUnitIdCfg v (mkCfg cfg) of
        Left why -> Left why
        Right cfg' -> go (cfg {mkCfg = cfg'}) inputs more
    -- See Note [MHU -this-package-name and -reexported-module
    -- identity flags]: validated pairs ride ccFrontendFlags in
    -- argv order, repeats included (pinned last-wins/accumulate);
    -- the typecheck-only parser shares this clause so the
    -- -fno-code lane validates the same envelope before the
    -- pinned session parses the raw argv.
    go cfg inputs ("-this-package-name" : rest) = case rest of
      [] -> Left "missing argument to flag -this-package-name"
      (v : more)
        | validThisPackageName v ->
            go (cfg {mkCfg = (mkCfg cfg) {ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ ["-this-package-name", v]}}) inputs more
        | otherwise -> Left ("unsupported -this-package-name value: " ++ v)
    go cfg inputs ("-reexported-module" : rest) = case rest of
      [] -> Left "missing argument to flag -reexported-module"
      (v : more)
        | validReexportedModule v ->
            go (cfg {mkCfg = (mkCfg cfg) {ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ ["-reexported-module", v]}}) inputs more
        | otherwise -> Left ("unsupported -reexported-module value: " ++ v)
    go cfg inputs ("-hidden-module" : rest) = case rest of
      [] -> Left "missing argument to flag -hidden-module"
      (v : more)
        | validHiddenModule v ->
            go (cfg {mkCfg = (mkCfg cfg) {ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ ["-hidden-module", v]}}) inputs more
        | otherwise -> Left ("unsupported -hidden-module value: " ++ v)
    -- See Note [Working-dir paths resolved once, never chdir]:
    -- validated pairs ride ccFrontendFlags in argv order, repeats
    -- included (pinned last-wins); the typecheck-only parser
    -- shares this clause so the -fno-code lane validates the
    -- same envelope before the pinned session parses raw argv.
    go cfg inputs ("-working-dir" : rest) = case rest of
      [] -> Left "missing argument to flag -working-dir"
      (v : more)
        | validWorkingDir v ->
            go (cfg {mkCfg = (mkCfg cfg) {ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ ["-working-dir", v]}}) inputs more
        | otherwise -> Left ("unsupported -working-dir value: " ++ v)
    go cfg inputs ("--entry" : rest) = needOpt cfg inputs "--entry" rest (\v c -> c {mkCfg = (mkCfg c) {ccEntry = v, ccEntrySet = True}, mkEntrySet = True})
    go cfg inputs ("--out-dir" : rest) = needOpt cfg inputs "--out-dir" rest (\v c -> c {mkCfg = (mkCfg c) {ccOutDir = Just v}})
    go cfg inputs ("--stem" : rest) = needOpt cfg inputs "--stem" rest (\v c -> c {mkCfg = (mkCfg c) {ccStem = Just v}})
    go cfg inputs ("-odir" : rest) = needOpt cfg inputs "-odir" rest (\v c -> c {mkCfg = (mkCfg c) {ccObjDir = Just v}})
    go cfg inputs ("--odir" : rest) = needOpt cfg inputs "--odir" rest (\v c -> c {mkCfg = (mkCfg c) {ccObjDir = Just v}})
    go cfg inputs ("-hidir" : rest) = needOpt cfg inputs "-hidir" rest (\v c -> c {mkCfg = (mkCfg c) {ccHiDir = Just v}})
    go cfg inputs ("--hidir" : rest) = needOpt cfg inputs "--hidir" rest (\v c -> c {mkCfg = (mkCfg c) {ccHiDir = Just v}})
    go cfg inputs (a : rest)
      | Just pv <- parallelJobsOf a = case pv of
          Left why -> Left why
          Right n -> go (cfg {mkCfg = (mkCfg cfg) {ccJobs = n}}) inputs rest
      | isDumpHiFlag a = go (cfg {mkCfg = (mkCfg cfg) {ccDumpHi = True}}) inputs rest
      -- See Note [Keep-hi retention last-wins]: exact toggles only
      -- (plural and pinned singular), last one wins; glued forms
      -- fall through to the unknown-make-flag refusal below.  The
      -- shared typecheck-only door parses the same clause.
      | a == "-keep-hi-files" || a == "-keep-hi-file"
          = go (cfg {mkCfg = (mkCfg cfg) {ccKeepHiFiles = True}}) inputs rest
      | a == "-no-keep-hi-files" || a == "-no-keep-hi-file"
          = go (cfg {mkCfg = (mkCfg cfg) {ccKeepHiFiles = False}}) inputs rest
      | Just why <- dumpFlagArgRefusal a = Left why
      | isDumpMstgFlag a = go (cfg {mkCfg = (mkCfg cfg) {ccDumpMstg = True}}) inputs rest
      | isDumpStgFinalFlag a = go (cfg {mkCfg = withStgFinalFrontendFlag (mkCfg cfg)}) inputs rest
      | Just why <- dynamicTooArgRefusal a = Left why
      | isDynamicTooFlag a = go (cfg {mkCfg = (mkCfg cfg) {ccDynamicToo = True}}) inputs rest
      | Just v <- haddockOptOf a = optEq cfg inputs "-haddock-opts" v rest (\v c -> c {mkCfg = (mkCfg c) {ccHaddockOpts = ccHaddockOpts (mkCfg c) ++ [v]}})
      | isOptFlagLike a = case optFlagLevel a of
          Left why -> Left why
          Right lvl -> go (cfg {mkCfg = (mkCfg cfg) {ccOptLevel = lvl}}) inputs rest
      | "--target=" `isPrefixOf` a = optEq cfg inputs "--target" (drop 9 a) rest (\v c -> c {mkTargetsRev = v : mkTargetsRev c})
      | "--backend=" `isPrefixOf` a = optEq cfg inputs "--backend" (drop 10 a) rest (\v c -> c {mkTargetsRev = v : mkTargetsRev c})
      | Just v <- stripPrefix "-main-is=" a = case setMainIsCfg v (mkCfg cfg) of
          Left why -> Left why
          Right cfg' -> go (cfg {mkCfg = cfg'}) inputs rest
      | Just v <- stripPrefix "-this-unit-id=" a = case setThisUnitIdCfg v (mkCfg cfg) of
          Left why -> Left why
          Right cfg' -> go (cfg {mkCfg = cfg'}) inputs rest
      -- See Note [MHU -this-package-name and -reexported-module
      -- identity flags]: exact =-joined forms ride verbatim.
      | Just v <- stripPrefix "-this-package-name=" a
          = if validThisPackageName v
              then go (cfg {mkCfg = (mkCfg cfg) {ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ [a]}}) inputs rest
              else Left ("unsupported -this-package-name value: " ++ v)
      | Just v <- stripPrefix "-reexported-module=" a
          = if validReexportedModule v
              then go (cfg {mkCfg = (mkCfg cfg) {ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ [a]}}) inputs rest
              else Left ("unsupported -reexported-module value: " ++ v)
      | Just v <- stripPrefix "-hidden-module=" a
          = if validHiddenModule v
              then go (cfg {mkCfg = (mkCfg cfg) {ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ [a]}}) inputs rest
              else Left ("unsupported -hidden-module value: " ++ v)
      -- See Note [Working-dir paths resolved once, never chdir]:
      -- exact =-joined forms ride verbatim.
      | Just v <- stripPrefix "-working-dir=" a
          = if validWorkingDir v
              then go (cfg {mkCfg = (mkCfg cfg) {ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ [a]}}) inputs rest
              else Left ("unsupported -working-dir value: " ++ v)
      | "--entry=" `isPrefixOf` a = optEq cfg inputs "--entry" (drop 8 a) rest (\v c -> c {mkCfg = (mkCfg c) {ccEntry = v, ccEntrySet = True}, mkEntrySet = True})
      | "--boot-jar=" `isPrefixOf` a = case drop (length "--boot-jar=") a of
          v | null v -> Left "empty argument to flag --boot-jar"
            | ccBootJar (mkCfg cfg) /= Nothing -> Left "duplicate --boot-jar"
            | otherwise -> go (cfg {mkCfg = (mkCfg cfg) {ccBootJar = Just v}}) inputs rest
      | "--out-dir=" `isPrefixOf` a = optEq cfg inputs "--out-dir" (drop 10 a) rest (\v c -> c {mkCfg = (mkCfg c) {ccOutDir = Just v}})
      | "--stem=" `isPrefixOf` a = optEq cfg inputs "--stem" (drop 7 a) rest (\v c -> c {mkCfg = (mkCfg c) {ccStem = Just v}})
      | "-odir=" `isPrefixOf` a = optEq cfg inputs "-odir" (drop 6 a) rest (\v c -> c {mkCfg = (mkCfg c) {ccObjDir = Just v}})
      | "--odir=" `isPrefixOf` a = optEq cfg inputs "--odir" (drop 8 a) rest (\v c -> c {mkCfg = (mkCfg c) {ccObjDir = Just v}})
      | "-hidir=" `isPrefixOf` a = optEq cfg inputs "-hidir" (drop 7 a) rest (\v c -> c {mkCfg = (mkCfg c) {ccHiDir = Just v}})
      | "--hidir=" `isPrefixOf` a = optEq cfg inputs "--hidir" (drop 8 a) rest (\v c -> c {mkCfg = (mkCfg c) {ccHiDir = Just v}})
      | Just ("db", Just v) <- pkgFlagOf a = optEq cfg inputs "-package-db" v rest (\v c -> c {mkCfg = (mkCfg c) {ccPkgDbs = ccPkgDbs (mkCfg c) ++ [v]}})
      | Just ("pkg", Just v) <- pkgFlagOf a = optEq cfg inputs "-package" v rest (\v c -> c {mkCfg = addPackage v (mkCfg c)})
      | Just ("hide", Just v) <- pkgFlagOf a = Left ("-hide-all-packages takes no argument: " ++ v)
      -- See Note [Safe Haskell trust flags on the compile doors]:
      -- exact =-joined trust values and the two NoArg toggles ride
      -- in ccFrontendFlags order; every other trust-shaped token
      -- refuses below as an unknown make flag. The typecheck-only
      -- door shares this parser but never sees trust tokens: the
      -- Python backpack door refuses them before this door.
      | Just v <- stripPrefix "-trust=" a
          = if validTrustPkgName v
              then go (cfg {mkCfg = (mkCfg cfg) {ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ [a]}}) inputs rest
              else Left (trustValueRefusal "-trust=" v)
      | Just v <- stripPrefix "-distrust=" a
          = if validTrustPkgName v
              then go (cfg {mkCfg = (mkCfg cfg) {ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ [a]}}) inputs rest
              else Left (trustValueRefusal "-distrust=" v)
      | a == "-fpackage-trust" || a == "-distrust-all-packages"
          = go (cfg {mkCfg = (mkCfg cfg) {ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ [a]}}) inputs rest
      | "-hidir" `isPrefixOf` a && length a > 6 =
          go (cfg {mkCfg = (mkCfg cfg) {ccHiDir = Just (drop 6 a)}}) inputs rest
      | "-odir" `isPrefixOf` a && length a > 5 =
          go (cfg {mkCfg = (mkCfg cfg) {ccObjDir = Just (drop 5 a)}}) inputs rest
      -- Reserve tool options before parsing attached -oFILE. Otherwise
      -- "-optc-Wall" silently creates a file named "ptc-Wall".
      | "-opt" `isPrefixOf` a = Left ("make: unsupported tool option " ++ a)
      | "-o" `isPrefixOf` a && length a > 2 =
          go (cfg {mkCfg = (mkCfg cfg) {ccOut = Just (drop 2 a)}}) inputs rest
      -- See Note [ignore-package on the regular compile lane]: the
      -- pinned longest-match @HasArg@ name claims every token with
      -- the full @-ignore-package@ prefix; the exact space pair is
      -- handled by its clause above, so glued/= spellings reaching
      -- here refuse instead of riding as a glued @-i@ path.  A
      -- truncated @-ignore-packag@ lacks the full prefix and falls
      -- through to the genuine @-i@ clause below, exactly as pinned.
      | "-ignore-package" `isPrefixOf` a = Left ("unknown make flag: " ++ a)
      | "-i" `isPrefixOf` a && length a > 2 =
          go (cfg {mkDirsRev = drop 2 a : mkDirsRev cfg}) inputs rest
      | a == "-" || not ("-" `isPrefixOf` a) = go cfg (a : inputs) rest
      -- See Note [rtsopt150 malformed joined -rtsopts mode
      -- diagnostic]: the supported valid joined modes ride on the
      -- make door only (never the typecheck-only door); misspelt
      -- modes ride via frontendFlag below to GHC's diagnostic.
      | not typecheckOnly, Just p <- stripPrefix "-rtsopts=" a, p `elem` supportedRtsoptsModes
          = go (cfg {mkCfg = (mkCfg cfg) {ccRtsOptsPolicy = Just p,
                                          ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ [a]}}) inputs rest
      -- See Note [Baked -with-rtsopts on the production link door]:
      -- joined payload recorded verbatim (never forwarded); bare
      -- -rtsopts records the explicit all policy and still rides.
      | not typecheckOnly, Just v <- stripPrefix "-with-rtsopts=" a
          = if validWithRtsOptsPayload v
              then go (cfg {mkCfg = (mkCfg cfg) {ccWithRtsOpts = Just v}}) inputs rest
              else Left ("unsupported -with-rtsopts value: " ++ v)
      | not typecheckOnly, a == "-rtsopts"
          = go (cfg {mkCfg = (mkCfg cfg) {ccRtsOptsPolicy = Just "all",
                                          ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ [a]}}) inputs rest
      | frontendFlag a = go (cfg {mkCfg = (mkCfg cfg) {ccFrontendFlags = ccFrontendFlags (mkCfg cfg) ++ [a]}}) inputs rest
      | otherwise = Left ("unknown make flag: " ++ a)
    collectMhuUnit cfg inputs = collect []
      where
        collect _acc [] = Left "missing --ghc-jvm-mhu-unit-end for --ghc-jvm-mhu-unit-begin"
        collect acc ("--ghc-jvm-mhu-unit-end" : more)
          | null acc = Left "empty --ghc-jvm-mhu-unit group"
          | otherwise = go (cfg {mkUnitsRev = reverse acc : mkUnitsRev cfg}) inputs more
        collect _acc ("--ghc-jvm-mhu-unit-begin" : _more) =
          Left "nested --ghc-jvm-mhu-unit-begin"
        collect acc (t : more) = collect (t : acc) more
    needOpt _cfg _inputs flag [] _k = Left ("missing argument to flag " ++ flag)
    needOpt cfg inputs flag (v : rest) k
      | null v = Left ("empty argument to flag " ++ flag)
      | typecheckOnly && "-" `isPrefixOf` v = Left ("missing argument to flag " ++ flag)
      | otherwise = go (k v cfg) inputs rest
    optEq cfg inputs flag v rest k
      | null v = Left ("empty argument to flag " ++ flag)
      | otherwise = go (k v cfg) inputs rest

-- | One discovered source module: header name, file, local imports.
data ModInfo = ModInfo
  { modName :: String
  , modPath :: FilePath
  , modImports :: [String]
  , modBinders :: [String]
  } deriving (Eq, Show)

trimBoth :: String -> String
trimBoth = dropWhileEndSpace . dropWhile isSpace
  where
    dropWhileEndSpace = reverse . dropWhile isSpace . reverse

-- | Bird-style literate lines: strip the leading @>@ marker.
unBird :: String -> String
unBird ('>' : ' ' : rest) = rest
unBird ('>' : rest) = rest
unBird line = line

isModChar :: Char -> Bool
isModChar c = isUpper c || isLower c || isDigit c || c == '_' || c == '.'

startsUpper :: String -> Bool
startsUpper (c : _cs) = isUpper c
startsUpper [] = False

-- | Module name from an explicit header, else the file stem.
headerModuleOf :: [String] -> FilePath -> String
headerModuleOf srcLines path = case named of
  (n : _n) -> n
  [] -> takeBaseName (dropExtension path)
  where
    named =
      [ n
      | line <- srcLines
      , ("module" : rest) <- [words (trimBoth line)]
      , (w : _w) <- [rest]
      , let n = takeWhile isModChar w
      , startsUpper n
      ]

-- | Imported module names: @import [qualified|safe] Name@ per line.
importsOf :: [String] -> [String]
importsOf srcLines =
  [ n
  | line <- srcLines
  , let t = trimBoth line
  , not ("--" `isPrefixOf` t)
  , ("import" : rest) <- [words t]
  , (w : _w) <- [dropQuals rest]
  , let n = takeWhile isModChar w
  , startsUpper n
  ]
  where
    dropQuals ("qualified" : more) = dropQuals more
    dropQuals ("safe" : more) = dropQuals more
    dropQuals ws = ws

-- | Top-level value binders of one source file: the leading token of
-- each column-0 declaration line whose first character is lowercase or
-- @__@ and which is not a keyword or comment (signature lines count
-- once via 'dedupSortedMain'). The @--make@ graph lowers all modules
-- as one unit, so per-module interface binders must come from the
-- source the graph already parsed. See Note [W276 --make multi-target].
topBindersOf :: [String] -> [String]
topBindersOf srcLines = dedupSortedMain (sort
  [n | line <- srcLines, Just n <- [binderOfLine line]])
  where
    keywords = ["module", "import", "data", "type", "newtype", "class"
               , "instance", "deriving", "foreign", "default"
               , "infix", "infixl", "infixr"]
    binderOfLine (c : _rest)
      | isSpace c = Nothing
      | "--" `isPrefixOf` (c : _rest) = Nothing
      | otherwise = case words (c : _rest) of
          (w : _ws)
            | isBinderWord w && not (w `elem` keywords) ->
                Just (takeWhile isBinderChar w)
          _other -> Nothing
    binderOfLine [] = Nothing
    isBinderWord (c : _cs) = isLower c || c == '_'
    isBinderWord [] = False
    isBinderChar c = isAlphaNum c || c == '_' || c == '\''

-- Note [Haskell source bytes reach GHC undecoded]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'utf8ToString' is the strict @.bmstg@ string codec. 'readModInfo'
-- and the warm-cache door use it only as a non-authoritative hint
-- (module header, imports, binders, ABI rows). Treating an ordinary
-- @.hs@ comment with that codec refused the file before the pinned
-- frontend: haddockC011 carries a literal 0xF6 inside a @--@ comment,
-- and the 4-byte lead check reports
-- @invalid UTF-8 continuation in .bmstg, want: 4-byte-1@.
--
-- Hint text is that strict decoding when it succeeds. When it does
-- not, the hint is 'utf8DecodeByteString' on a logical slice of the
-- same bytes with three trailing NUL sentinels. 'B.take' of the
-- original length shares the padded ForeignPtr ('bytestring' shortens
-- the length and does not copy), which is the room 'utf8DecodeChar#'
-- needs: it peeks up to three bytes past a truncated lead with no
-- bounds check. Pinned 'stringBufferFromByteString' appends the same
-- three NULs. A bad sequence becomes NUL and decoding continues,
-- so one bad comment byte leaves a later UTF-8 module name, import,
-- or binder as the characters in the source. A whole-buffer Latin-1
-- view does not: it splits every later multibyte character.
--
-- Neither view is the program. @--make@ and the warm daemon still
-- pass the path to pinned GHC, which alone accepts or rejects the
-- source. The hint is not a cache key. A valid UTF-8 file keeps
-- 'contentFingerprint' of that decoding, so its historical key is
-- unchanged. Bytes that fail the codec hash as the raw buffer under
-- the same @"CONTENT\0"@ domain, via the 32-byte SHA-256 digest, so
-- they stay distinct from the UTF-8 decoding of those bytes.
-- See Note [Haskell source bytes reach GHC undecoded].

-- | Hint text for one source buffer. See Note
-- [Haskell source bytes reach GHC undecoded].
sourceHintText :: B.ByteString -> String
sourceHintText bs = case utf8ToString bs of
  Right txt -> txt
  Left _ ->
    let n = B.length bs
        padded = B.append bs (B.pack [0, 0, 0])
    in utf8DecodeByteString (B.take n padded)

-- | Warm-cache content key of one source buffer. See Note
-- [Haskell source bytes reach GHC undecoded].
sourceContentKey :: B.ByteString -> HSig
sourceContentKey bs = case utf8ToString bs of
  Right txt -> contentFingerprint txt
  Left _ ->
    HSig (digestHash (sha256 (B.append (B8.pack "CONTENT\0") bs)))

-- | Four big-endian words from a 32-byte SHA-256 digest.
digestHash :: B.ByteString -> Hash256
digestHash dig = Hash256 (word 0) (word 8) (word 16) (word 24)
  where
    word i =
      B.foldl' (\acc b -> acc * 256 + fromIntegral b) (0 :: Word64)
        (B.take 8 (B.drop i dig))

readModInfo :: FilePath -> IO (Either String ModInfo)
readModInfo path = do
  r <- try (B.readFile path) :: IO (Either SomeException B.ByteString)
  pure $ case r of
    Left e -> Left ("cannot read " ++ path ++ ": " ++ show e)
    Right bs ->
      let srcLines = map unBird (lines (sourceHintText bs))
      in Right (ModInfo (headerModuleOf srcLines path) path (importsOf srcLines)
                  (topBindersOf srcLines))

-- | First @\<dir\>/\<Mod\/Path\>.hs@ (then @.lhs@) for a module name.
resolveMakeImport :: [FilePath] -> String -> IO (Maybe FilePath)
resolveMakeImport searchDirs name = go searchDirs
  where
    rel = map (\c -> if c == '.' then '/' else c) name
    go [] = pure Nothing
    go (d : ds) = do
      eHs <- doesFileExist (d </> (rel ++ ".hs"))
      if eHs
        then pure (Just (d </> (rel ++ ".hs")))
        else do
          eLhs <- doesFileExist (d </> (rel ++ ".lhs"))
          if eLhs then pure (Just (d </> (rel ++ ".lhs"))) else go ds

data DiscState = DiscState
  { discDone :: Map.Map String ModInfo
  , discTopoRev :: [ModInfo]
  }

-- Note [Duplicate module source identity]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A module name seen twice is a duplicate only when the two source
-- paths name different files. Roots keep their argv spelling while
-- imports resolve through search dirs, so one file arrives as both
-- @Lib.hs@ and @./Lib.hs@; comparing spellings refused that genuine
-- graph. 'visitMod' therefore compares canonical paths ('canonPath',
-- which falls back to the spelling only when canonicalisation fails
-- on a file 'readModInfo' just read): equal canonical paths are the
-- same source reached twice and deduplicate, while different
-- canonical paths refuse with both spellings and canonical forms.

-- | Discover the transitive local graph from @roots@ in post-order
-- (dependencies first). Cycles and duplicate module names refuse.
discoverMakeGraph :: [FilePath] -> [FilePath] -> IO (Either String ([ModInfo], Map.Map String ModInfo))
discoverMakeGraph searchDirs roots = do
  r <- goRoots (DiscState Map.empty []) roots
  pure $ case r of
    Left e -> Left e
    Right st -> Right (reverse (discTopoRev st), discDone st)
  where
    goRoots st [] = pure (Right st)
    goRoots st (p : ps) = do
      r <- visitMod st [] p
      case r of
        Left e -> pure (Left e)
        Right st2 -> goRoots st2 ps
    visitMod st stack p = do
      einfo <- readModInfo p
      case einfo of
        Left e -> pure (Left e)
        Right info
          | modName info `elem` stack ->
              pure (Left ("make: import cycle: "
                ++ joinDots (stack ++ [modName info])))
          | otherwise -> case Map.lookup (modName info) (discDone st) of
              Just existing -> do
                -- See Note [Duplicate module source identity]: the
                -- same file reached by different spellings ('Lib.hs'
                -- as a root, './Lib.hs' via a '.' search dir) is one
                -- source, not a duplicate; two genuinely different
                -- files claiming one module name still refuse.
                canonExisting <- canonPath (modPath existing)
                canonP <- canonPath p
                pure $ if canonExisting == canonP
                  then Right st
                  else Left (duplicateModuleDiagnostic (modName info)
                         (modPath existing) p)
              Nothing -> do
                r <- goImports st (stack ++ [modName info]) (modImports info)
                pure $ case r of
                  Left e -> Left e
                  Right st2 -> Right st2
                    { discDone = Map.insert (modName info) info (discDone st2)
                    , discTopoRev = info : discTopoRev st2
                    }
    goImports st _stack [] = pure (Right st)
    goImports st stack (imp : rest) = do
      found <- resolveMakeImport searchDirs imp
      case found of
        Nothing -> goImports st stack rest
        Just p -> do
          r <- visitMod st stack p
          case r of
            Left e -> pure (Left e)
            Right st2 -> goImports st2 stack rest
    joinDots [] = ""
    joinDots [x] = x
    joinDots (x : xs) = x ++ " -> " ++ joinDots xs

-- | Transitive local closure of one root, in discovery (topo) order.
closureOf :: Map.Map String ModInfo -> [ModInfo] -> String -> [ModInfo]
closureOf byName topo root = [i | i <- topo, modName i `Set.member` reached]
  where
    reached = go Set.empty [root]
    go seen [] = seen
    go seen (n : ns)
      | n `Set.member` seen = go seen ns
      | otherwise = case Map.lookup n byName of
          Nothing -> go seen ns
          Just info -> go (Set.insert n seen) (modImports info ++ ns)

-- | Make-mode entry: explicit @--entry@, else @entry@, else @main@,
-- else the first top-level binder (compile refuses cleanly if none).
pickMakeEntry :: Bool -> String -> [MstgModule] -> String
pickMakeEntry entrySet defEntry modules
  | entrySet = defEntry
  | "entry" `elem` names = "entry"
  | "main" `elem` names = "main"
  | otherwise = case names of
      (n : _n) -> n
      [] -> defEntry
  where
    names = topBinderNames modules

-- | The @--make@\/@-c@ door. See Note [W272 --make source-graph dispatch].
makeMain :: Maybe FilePath -> [String] -> IO ()
makeMain = makeMainWith Nothing

makeMainWith :: Maybe PixelBoot -> Maybe FilePath -> [String] -> IO ()
makeMainWith resident mroot raw = do
  (mExplicitAbi, args) <- eitherOrRefuse (extractRtsAbiExplicit raw)
  (mcfg, inputs) <- eitherOrRefuse (parseMakeOpts args)
  let requested = mkCfg mcfg
  _ <- validatePkgCfg (pkgCfgOfCfg requested) >>= eitherOrRefuse
  if null inputs && null (mkUnitsRev mcfg)
    then refuseBackend "make: no input sources (want .hs/.lhs roots)" >> exitFailure
    else pure ()
  -- See Note [Checked C companion binding door]: one explicit bare
  -- plain .c positional may accompany the .hs roots on this door
  -- only; it is stripped from the Haskell inputs here and validated
  -- below once the app-door shape is known. Everything else that is
  -- not .hs/.lhs (stdin '-', serialized IR, ...) keeps the refusal.
  let cInputs = [p | p <- inputs, ".c" `isSuffixOf` p]
      bootInputs = [p | p <- inputs, isBootInput p]
      hsInputs = [p | p <- inputs, isHsInput p]
  case cInputs of
    (_ : _ : _) ->
      refuseBackend "checked C: at most one explicit .c positional is accepted"
        >> exitFailure
    [cPath] -> case checkedCAlongside hsInputs cPath of
      Right () -> pure ()
      Left why -> refuseBackend why >> exitFailure
    [] -> pure ()
  case [p | p <- inputs, not (isHsInput p), not (isBootInput p), not (".c" `isSuffixOf` p)] of
    (bad : _bad) ->
      refuseBackend ("make: roots must be .hs/.lhs sources: " ++ bad
        ++ " (use --target=/--from-mstg for serialized inputs)")
        >> exitFailure
    [] -> pure ()
  -- See Note [boot43 explicit .hs-boot lane]: boot roots are
  -- compile-only roots; link/entry doors refuse them here and the
  -- non-production graph door refuses them below (bootLibMode).
  when (not (null bootInputs) && (not (mkCompileOnly mcfg) || mkEntrySet mcfg))
    (refuseBackend "make: .hs-boot roots need compile-only --make -c without --entry (a .hs-boot file is never a linkable object)"
      >> exitFailure)
  -- See Note [Working-dir paths resolved once, never chdir]:
  -- guard actual roots/includes (and the .c companion) before
  -- the checked-C binding is read, the boot index is loaded, or
  -- any discovery, capture, or publication happens.
  _ <- guardWorkingDirPaths
         (workingDirOfFlags (ccFrontendFlags (mkCfg mcfg)))
         (hsInputs ++ bootInputs ++ cInputs) (mkDirsRev mcfg) >>= eitherOrRefuse
  targets <- eitherOrRefuse $ case reverse (mkTargetsRev mcfg) of
    [] -> Right [TargetJvmJar]
    spellings -> resolveMakeTargets spellings
  -- See Note [Installed boot-companion default]: in an installed
  -- tree with no explicit --rts-abi/--boot-jar the --make link door
  -- (never -c compile-only) defaults to the production boot
  -- companion before any mode is classified.
  (abi, cfg) <- installedBootDefault mroot mExplicitAbi (not (mkCompileOnly mcfg)) targets requested
  -- See Note [Goal 0037 --boot-jar production boot index]: --boot-jar
  -- is honoured by --make -c production JVM library mode (no entry)
  -- and by --make link mode as the runnable-app form (entry exactly
  -- main); the archive is indexed before graph discovery, source
  -- capture and any write (including --out-dir creation in the -c door).
  let bootAppMode = not (mkCompileOnly mcfg) && abi == RtsAbiProduction
                    && ccBootJar cfg /= Nothing && targets == [TargetJvmJar]
      bootLibMode = mkCompileOnly mcfg && abi == RtsAbiProduction
                    && ccBootJar cfg /= Nothing && targets == [TargetJvmJar]
      -- See Note [Checked C companion binding door]: the genuine
      -- one-shot compile-only shape (upstream ``-c T11983.hs
      -- T11983.c``) -- bare ``-c`` only (no explicit ``--make``,
      -- so 'ccExplicitMake' stays false), exactly one Haskell
      -- root, no boot/unit/Backpack/working-dir root and no
      -- explicit output or identity selection. The adapter's
      -- translation synthesizes ``--make`` for every broader
      -- ``-c`` shape, so those refuse here fail-closed; the
      -- validated bindings ride the production no-link lane.
      oneShotCheckedC = bootLibMode
        && length hsInputs == 1 && null bootInputs && null (mkUnitsRev mcfg)
        && not (ccExplicitMake cfg) && not (mkEntrySet mcfg)
        && ccOut cfg == Nothing && ccOutDir cfg == Nothing
        && ccObjDir cfg == Nothing && ccHiDir cfg == Nothing
        && ccStem cfg == Nothing
        && workingDirOfFlags (ccFrontendFlags cfg) == Nothing
        && not (ccTestsuiteAutoLink cfg)
        && not (ccTestsuiteImplicitOutput cfg)
        && "-fno-code" `notElem` ccFrontendFlags cfg
        && "--backpack" `notElem` ccFrontendFlags cfg
        && ccMainIs cfg == Nothing && ccThisUnitId cfg == Nothing
  when (ccBootJar cfg /= Nothing && not (bootAppMode || bootLibMode))
    (refuseBackend "--boot-jar needs --make -c --target=jvm --rts-abi=production (library), --make --target=jvm --rts-abi=production with a main entry (runnable app), or --target=jvm --rts-abi=production --boot-archive equivalents" >> exitFailure)
  -- See Note [Make-door code-mode selection (-fobject-code)]:
  -- admitted on the production boot-app link lane (with --entry)
  -- and on the production compile-only lane (bootLibMode), whose
  -- per-root JAR/classes publication is the honest JVM product.
  when (mkCodeMode mcfg == MkObjectCode && not ((bootAppMode && mkEntrySet mcfg) || bootLibMode))
    (refuseBackend "-fobject-code requires a production JVM executable with --entry main (--make --target=jvm --rts-abi=production --boot-jar) or the production compile-only lane (--make -c --target=jvm --rts-abi=production --boot-jar)" >> exitFailure)
  -- See Note [Checked C companion binding door]: an explicit .c is
  -- accepted only on the production boot-jar app door -- --make with
  -- .hs inputs, --entry and --boot-jar; no -c, no --boot-archive, no
  -- other targets (bootAppMode already pins the latter three) --
  -- or on the bare -c one-shot compile-only door ('oneShotCheckedC'
  -- above), whose bindings ride the production no-link lane.
  when (not (null cInputs) && not bootAppMode && not oneShotCheckedC)
    (refuseBackend "checked C: explicit .c needs the --make production boot-jar app door (--target=jvm --rts-abi=production --boot-jar, no -c, no other targets) or the bare -c one-shot compile-only door (no --make, exactly one .hs root, no -o/--out-dir/-odir/-hidir/--stem/-working-dir/units/Backpack/-fno-code)" >> exitFailure)
  when (not (null cInputs) && ccBootArchive cfg)
    (refuseBackend "checked C: explicit .c refuses --boot-archive (production boot-jar app door only)" >> exitFailure)
  when (not (null cInputs) && not oneShotCheckedC && not (mkEntrySet mcfg))
    (refuseBackend "checked C: explicit .c needs --entry on the --make production boot-jar app door" >> exitFailure)
  when (not (null cInputs) && ccBootJar requested == Nothing)
    (refuseBackend "checked C: explicit .c needs an explicit --boot-jar on the --make production app door" >> exitFailure)
  -- Under an effective -working-dir the companion loader
  -- authenticates the same plain .c basename only under that one
  -- confined directory ('Companion.loadBindingsInWorkingDir' below):
  -- the guard above has already validated the working-dir and
  -- wd/<name>.c as existing files resolving inside the invocation
  -- directory, and the loader re-confines every declared source
  -- to the resolved working-dir before hashing.  No working-dir
  -- keeps the exact invocation-directory loader call.
  when (bootLibMode && mkEntrySet mcfg)
    (refuseBackend "--boot-jar with --make -c needs library mode (no --entry)" >> exitFailure)
  -- See Note [boot43 explicit .hs-boot lane]: only the production
  -- compile-only door publishes genuine .hi-boot bytes; every other
  -- door (graph discovery, link) refuses boot roots fail-closed.
  when (not (null bootInputs) && not bootLibMode)
    (refuseBackend "make: .hs-boot roots need the production compile-only door (--make -c --target=jvm --rts-abi=production --boot-jar)"
      >> exitFailure)
  when (bootAppMode && mkEntrySet mcfg && ccEntry cfg /= "main")
    (refuseBackend "--boot-jar app mode needs --entry main (or no --entry with a main binder)" >> exitFailure)
  -- See Note [Goal 0037 -main-is production entry]: admitted on
  -- the runnable-app door and on the production compile-only
  -- (-c, bootLibMode) door, where the checked operand forwards
  -- to the pinned session with real semantics and no link step
  -- (and no --entry, already refused in library mode above).
  when (ccMainIs cfg /= Nothing && not (bootAppMode || bootLibMode))
    (refuseBackend "-main-is needs --make --target=jvm --rts-abi=production --boot-jar PATH --entry main (runnable app), the production compile-only lane (--make -c --target=jvm --rts-abi=production --boot-jar, no link), or --target=jvm --rts-abi=production --boot-jar PATH --entry main; library (--boot-archive) and other modes take no -main-is" >> exitFailure)
  -- See Note [Baked -with-rtsopts on the production link door]: a
  -- payload bakes only into a linked production executable jar.
  when (ccWithRtsOpts cfg /= Nothing && not bootAppMode)
    (refuseBackend "-with-rtsopts needs --make --target=jvm --rts-abi=production --boot-jar PATH --entry main (runnable app), or --target=jvm --rts-abi=production --boot-jar PATH --entry main" >> exitFailure)
  -- See Note [Goal 0037 testsuite implicit executable output]: the
  -- trigger rides only on the actual boot-app lane it was generated
  -- for; the parser finish gate already pinned the no-output shape.
  when (ccTestsuiteImplicitOutput cfg && not bootAppMode)
    (refuseBackend "--testsuite-implicit-output needs --make --target=jvm --rts-abi=production --boot-jar PATH --entry main (runnable app)" >> exitFailure)
  -- See Note [Goal 0037 testsuite auto-link bare --make]: same
  -- production boot-app preconditions as the implicit lane; the
  -- graph-selected no-main case is the only relaxation, taken
  -- inside 'makeGraphMain' from the single capture.
  when (ccTestsuiteAutoLink cfg && not bootAppMode)
    (refuseBackend "--testsuite-auto-link needs --make --target=jvm --rts-abi=production --boot-jar PATH --entry main (runnable app)" >> exitFailure)
  -- See Note [Goal 0037 -this-unit-id home unit identity]: admitted
  -- on the compile-only (-c, no entry selection) door and on the
  -- real single-unit production executable link ('bootAppMode': a
  -- non-main --entry already refused above, a checked-C companion
  -- keeps the lane Haskell-only, and the synthetic implicit lane
  -- keeps its parse-finish refusal; the auto-link lane admits it
  -- under the same bootAppMode shape, with packaging equality
  -- checks).  The selected unit is forwarded to packaging in
  -- 'makeGraphMain'; never defaulted on any other link door.
  when (ccThisUnitId cfg /= Nothing && not ((mkCompileOnly mcfg && not (mkEntrySet mcfg)) || (bootAppMode && null cInputs)))
    (refuseBackend "-this-unit-id needs compile-only mode (--make -c without --entry, or --target=jvm --boot-archive library) or a single-unit production executable link (--make --target=jvm --rts-abi=production --boot-jar, --entry main or no --entry, Haskell sources only); other link/entry doors take no -this-unit-id" >> exitFailure)
  -- See Note [MHU -this-package-name and -reexported-module
  -- identity flags]: admitted only on the compile-only (-c, no
  -- entry selection) make door, like -this-unit-id above; never
  -- defaulted on link doors.  One exception: -this-package-name
  -- on the auto-link lane (sole-unit MHU elaboration), where the
  -- graph selects link/no-link and packaging re-checks the
  -- selected unit; -reexported-module refuses on every link lane.
  when ((hasReexportedModuleFlag (ccFrontendFlags cfg)
         || (hasThisPackageNameFlag (ccFrontendFlags cfg)
             && not (ccTestsuiteAutoLink cfg)))
        && (not (mkCompileOnly mcfg) || mkEntrySet mcfg))
    (refuseBackend "-this-package-name/-reexported-module needs compile-only mode (--make -c without --entry); link/entry doors take no home-unit package identity" >> exitFailure)
  -- See Note [MHU -this-package-name and -reexported-module
  -- identity flags]: -hidden-module rides the same gate.
  when (hasHiddenModuleFlag (ccFrontendFlags cfg) && (not (mkCompileOnly mcfg) || mkEntrySet mcfg))
    (refuseBackend "-hidden-module needs compile-only mode (--make -c without --entry); link/entry doors take no hidden-module visibility" >> exitFailure)
  -- See Note [Checked C companion binding door]: validate the one
  -- explicit .c (if any) exactly once here, before any discovery or
  -- write; the environment never supplies a binding.
  checkedCs <- case cInputs of
    [] -> pure []
    [cPath] -> do
      verified <- Companion.loadBindingsInWorkingDir
                    (workingDirOfFlags (ccFrontendFlags (mkCfg mcfg))) cPath
                    >>= eitherOrRefuse
      eitherOrRefuse (mapM parseCheckedCBinding verified)
    (_ : _ : _) ->
      refuseBackend "checked C: at most one explicit .c positional is accepted"
        >> exitFailure
  -- App mode: one snapshot read supplies both the boot index and
  -- the packaging cache, so validated and packaged bytes are the
  -- same immutable read. Library/compile-only modes keep the
  -- index-only load and never package.
  -- See Note [Testsuite production-path timing phases]: on these
  -- production doors the read is bracketed as @boot-index@.
  timingOn <- archiveTimingOn
  let tsTiming = timingOn && (bootAppMode || bootLibMode)
  -- See Note [Deferred boot-index validation on the fresh private
  -- lane] in GHC.Driver.MstgCapture: on exactly this narrow
  -- shape -- production compile-only ('bootLibMode'), a single
  -- .hs root (no boot roots, no multi-root), no explicit output
  -- (-o/--out-dir/-odir/-hidir/--stem), no custom dumps or
  -- in-session .hie placement, no -working-dir -- with an absent
  -- adapter-owned private BMSTG namespace, the boot index is
  -- validated after the capture instead of before it, so a
  -- pinned-frontend rejection surfaces first with its exact
  -- diagnostic. Every other shape keeps the archive-first load.
  let bootRoots = [p | p <- inputs, isHsInput p || isBootInput p]
      deferShape = bootLibMode
        && length bootRoots == 1 && all isHsInput bootRoots
        && ccOut cfg == Nothing && ccOutDir cfg == Nothing
        && ccObjDir cfg == Nothing && ccHiDir cfg == Nothing
        && ccStem cfg == Nothing
        && not (ccDumpHi cfg) && not (ccDumpMstg cfg)
        && workingDirOfFlags (ccFrontendFlags cfg) == Nothing
        && not (any (\f -> "-ddump" `isPrefixOf` f
                         || "-hiedir" `isPrefixOf` f
                         || f == "-fwrite-hie") (ccFrontendFlags cfg))
  mAbsent <- if deferShape
             then bmstgAbsentNamespaceFor mcfg cfg bootRoots
             else pure Nothing
  (mBoot, mSnap) <- case (bootAppMode, ccBootJar cfg, mAbsent) of
    _ | Just (path, snap) <- resident -> do
      -- The cache replaces only the validated archive input. Capture,
      -- namespace publication, lowering and linking are per request.
      requirePixelBoot path (ccBootJar cfg)
      unless (bootAppMode || bootLibMode) $
        fail "pixel daemon: expected a production make request"
      timedGhcdPhase tsTiming "boot-index" $
        pure (Just (pjsManifests snap), if bootAppMode then Just snap else Nothing)
    (True, Just bootPath, _ns) -> do
      snap <- timedGhcdPhase tsTiming "boot-index"
                (loadPinnedProductionJarSnapshot bootPath) >>= eitherOrRefuse
      pure (Just (pjsManifests snap), Just snap)
    (_app, _boot, Just _absentNs) ->
      -- Deferred: 'runProductionNoLink' brackets a private
      -- staging directory across the capture and the boot-index
      -- validation 'makeProductionNoLink' runs after it, before
      -- any lowering or publication.
      pure (Nothing, Nothing)
    _other -> do
      ms <- loadBootJarIndexOn tsTiming (ccBootJar cfg)
      pure (ms, Nothing)
  let searchDirs = dedupDirs (mkDirsRev mcfg ++ map takeDirectory hsInputs ++ ["."])
  -- See Note [Production --make -c single load].
  if bootLibMode
    -- Keep boot and ordinary roots in argv order. Repartitioning them
    -- here would also reorder the implicit include path.
    then runProductionNoLink abi mcfg cfg targets
           [p | p <- inputs, isHsInput p || isBootInput p] checkedCs mBoot tsTiming mAbsent
    else makeGraphMain bootAppMode abi mcfg cfg targets hsInputs mBoot mSnap checkedCs searchDirs

-- | Pinned GHC selects the home modules for production executable links.
makeGraphMain :: Bool -> RtsAbi -> MakeCfg -> CompileCfg -> [MultiTarget] -> [FilePath]
              -> Maybe [LM.Manifest] -> Maybe ProductionJarSnapshot -> [CheckedCBinding]
              -> [FilePath] -> IO ()
makeGraphMain bootAppMode abi mcfg cfg targets hsInputs mBoot mSnap checkedCs searchDirs = do
  -- See Note [Production executable roots].
  let productionLink = bootAppMode && not (mkCompileOnly mcfg)
      -- See Note [Working-dir paths resolved once, never chdir]:
      -- discovery and the file-reading root checks see actual
      -- (offset) paths; the production captureCfg below keeps
      -- raw spellings + tokens so pinned offsets exactly once
      -- (and qGetPackageRoot sees the effective dir), while the
      -- deferred topo lane keeps stripped actuals.
      wd = workingDirOfFlags (ccFrontendFlags cfg)
      discDirs = map (offsetByWorkingDir wd) searchDirs
      discRoots = map (offsetByWorkingDir wd) hsInputs
  -- See Note [Testsuite production-path timing phases].
  timingOn <- archiveTimingOn
  when productionLink $
    timedGhcdPhase (timingOn && productionLink) "preflight"
      (checkProductionRootDuplicates discRoots)
  (topo, byName, rootNames) <-
    if productionLink
      then pure ([], Map.empty, [])
      else do
        discovered <- discoverMakeGraph discDirs discRoots
        (scannedTopo, scannedByName) <- eitherOrRefuse discovered
        scannedRootNames <- rootModuleNames discRoots
        pure (scannedTopo, scannedByName, scannedRootNames)
  -- See Note [Working-dir paths resolved once, never chdir]:
  -- transitive sources discovered under the guarded dirs must
  -- also resolve inside the invocation directory before any
  -- capture or publication reads them again by path.
  when (wd /= Nothing) $
    guardHomeSourcePaths wd "discovered source" (map modPath topo)
      >>= eitherOrRefuse
  prof <- case targets of
    (t : _t) -> pure (targetProfile t)
    [] -> refuseBackend "make: no targets selected" >> exitFailure
  if mkCompileOnly mcfg
    then makeCompileOnlyMain abi mcfg cfg targets prof topo byName rootNames mBoot
    else do
      jobs <- resolveJobs cfg
      let localNames = map modName topo
          waveInput = [(modName i, [d | d <- modImports i, d `elem` localNames]) | i <- topo]
      when (not productionLink) $
        eitherOrRefuse (scheduleWaves jobs waveInput) >> pure ()
      -- Stock @ghc-bin@ @Main.main'@ sets verbosity 1 before
      -- @parseDynamicFlags@ for make mode, so this non-compile-only
      -- link lane prepends @-v1@ to the forwarded frontend flags:
      -- capture's quiet @-v0@ base is parsed first, the prepended
      -- @-v1@ next, and any explicit user @-v@ last, so the last
      -- explicit level wins exactly as upstream parses it. The
      -- @-no-link@ capture still loads through the batch messager,
      -- whose @Compiling@ lines gate on verbosity >= 1, so the
      -- real progress bytes reach stderr ahead of diagnostics.
      -- See Note [Goal 0037 testsuite implicit executable output]:
      -- per-call graph report slot (no globals); only the implicit
      -- lane captures through the graph-reporting mode.
      graphRef <- newIORef (Nothing :: Maybe (Maybe FilePath, [FilePath], [(FilePath, String, [String])], IO ()))
      let captureGraph mainSrc graphSrcs rows announce = writeIORef graphRef (Just (mainSrc, graphSrcs, rows, announce))
          -- Use the pinned make default on both graph lanes. The
          -- user's flags follow it, so explicit -v0 still wins.
          -- Working-dir tokens stay intact here with raw dirs
          -- (see Note above); only the deferred topo lane below
          -- strips them and hands pinned offset actuals.
          captureCfg = cfg {ccIncludeDirs = searchDirs,
                            ccFrontendFlags = "-v1" : ccFrontendFlags cfg}
          strippedCaptureCfg = cfg {ccIncludeDirs = discDirs,
                            ccFrontendFlags = "-v1" : stripWorkingDirFlags (ccFrontendFlags cfg)}
      -- The implicit lane hands pinned capture the real user roots
      -- ('hsInputs'), never every topo
      -- path: pinned 'depanalE' derives its missing-home-modules
      -- warning (GHC-32850) from the explicit targets, so listing
      -- transitive files as explicit would silence a warning stock
      -- 'ghc --make' emits (T13727g). Transitive modules are still
      -- captured through the same '-i' search dirs ('searchDirs' in
      -- 'ccIncludeDirs'). The explicit-output production link takes
      -- the same canonical roots (see Note [Production executable roots]); only non-production lanes keep the
      -- whole discovered topo.
      -- See Note [Testsuite production-path timing phases]: the
      -- capture bracket covers the pinned frontend call on the
      -- production/testsuite branches (including the canonical-root
      -- dedup that feeds it); the deferred non-production branch
      -- keeps the untimed call. A capture abort exits inside the
      -- bracket, so the @capture@ end line is still emitted.
      modules <- timedGhcdPhase (timingOn && bootAppMode) "capture" $
        if ccTestsuiteImplicitOutput cfg || ccTestsuiteAutoLink cfg
        then do
          -- See Note [Auto-link graph report]. Bare --make passes the
          -- target list intact so depanal can diagnose repeated roots
          -- before any progress or output. Keep canonical path sharing
          -- for a requested executable.
          implicitRoots <- if ccTestsuiteAutoLink cfg
            then pure hsInputs
            else dedupCanonicalRoots hsInputs wd
          captureSourcesWithGraph cliCaptureAbort captureGraph captureCfg implicitRoots >>= eitherOrRefuse
        else if productionLink
          then do
            productionRoots <- dedupCanonicalRoots hsInputs wd
            -- See Note [Working-dir transitive guard on the direct door]:
            -- under a -working-dir the graph-reporting capture feeds
            -- the post-capture guard below, so transitive home
            -- sources are checked before any emission; without one
            -- the plain capture (and its progress) is unchanged.
            if wd /= Nothing
              then captureSourcesWithGraph cliCaptureAbort captureGraph captureCfg productionRoots >>= eitherOrRefuse
              else captureSources captureCfg productionRoots >>= eitherOrRefuse
          else captureSources strippedCaptureCfg (map modPath topo) >>= eitherOrRefuse
      -- Resolve (and guard) the implicit output from the reported
      -- graph now, before any hi/dump/artifact write below. On
      -- the auto lane a reported main takes this same validated
      -- link path; a reported no-main takes the per-root no-link
      -- publication below instead (never a guessed output).
      mGraph <- readIORef graphRef
      -- Transitive home sources reported by the pinned graph
      -- must resolve inside the invocation directory under a
      -- -working-dir, before any hi/dump/artifact publication
      -- below (the auto no-main lane re-checks inside
      -- 'publishProductionNoLink').  The report lists home
      -- sources only, so shipped libraries never reach this
      -- check; lanes with no graph report keep their guards.
      case mGraph of
        Just (mainP, graphSrcs, graphRows, _announce) ->
          guardHomeSourcePaths wd "graph source"
            ([p | Just p <- [mainP]]
             ++ graphSrcs ++ map (\(p, _, _) -> p) graphRows)
            >>= eitherOrRefuse
        Nothing -> pure ()
      implicitOut <- if ccTestsuiteImplicitOutput cfg
        then do
               resolved <- resolveTestsuiteImplicitOutput mGraph
               pure (Just resolved)
        else if ccTestsuiteAutoLink cfg
          then case mGraph of
                 Just (Just _main, _srcs, _rows, _announce) ->
                   Just <$> resolveTestsuiteImplicitOutput mGraph
                 Just (Nothing, _srcs, _rows, _announce) -> pure Nothing
                 Nothing ->
                   refuseBackend "--testsuite-auto-link: module graph was never reported (fail closed)" >> exitFailure
          else pure Nothing
      -- See Note [Goal 0037 testsuite auto-link bare --make]: the
      -- graph-selected no-main case publishes per-root no-link
      -- artifacts from this single capture and is done; the
      -- reported announce action is never run on this path.
      autoNoMain <- case (ccTestsuiteAutoLink cfg, mGraph) of
        (True, Just (Nothing, sourcePaths, rows, _announce)) -> do
          -- See Note [Make-door code-mode selection (-fobject-code)]:
          -- plain -c admits the selector on the compile-only door,
          -- but this synthesized auto-link lane is not plain -c:
          -- the graph-selected no-Main case refuses it here, after
          -- load and before any per-root no-link publication; it
          -- must not fall through to compile-only publication.
          when (mkCodeMode mcfg == MkObjectCode)
            (refuseBackend "-fobject-code refuses the auto-link no-Main case (executable link mode only: no Main module in graph)" >> exitFailure)
          -- See Note [Baked -with-rtsopts on the production link door]:
          -- the no-Main case links no executable, so a payload would
          -- be silently dropped; refuse it instead.
          when (ccWithRtsOpts cfg /= Nothing)
            (refuseBackend "-with-rtsopts refuses the auto-link no-Main case (no executable is linked)" >> exitFailure)
          -- See Note [Checked C companion binding door]: a validated
          -- companion binds only into a linked executable; the
          -- per-root no-link publication below would silently drop
          -- it, so the no-Main case refuses instead.
          when (not (null checkedCs))
            (refuseBackend "checked C: explicit .c needs a linked executable (auto-link graph has no Main module)" >> exitFailure)
          ms <- case mBoot of
                  Just manifests -> pure manifests
                  Nothing -> refuseBackend "--testsuite-auto-link: --boot-jar index missing" >> exitFailure
          publishProductionNoLink cfg targets discRoots [] ms modules sourcePaths rows []
          pure True
        _ -> pure False
      unless autoNoMain $ do
        let emitCfg = case implicitOut of
          -- The auto-link main case publishes through the same
          -- checked temp-file rename as the implicit lane.
              Nothing -> cfg
              Just out -> cfg {ccOut = Just out, ccTestsuiteImplicitOutput = True}
            entry = pickMakeEntry (mkEntrySet mcfg) (ccEntry cfg) modules
            opts = PipelineOpts entry targets (ccOptLevel cfg >= 1) True
        -- See Note [Driver diagnostics carry no usage banner]: a
        -- genuine -o on this link lane with no Main in the captured
        -- graph is upstream GHC-95379, reported before any artifact
        -- work instead of the production-packaging refusal.
        checkRedirectedOutputMain cfg modules
        arts <- if bootAppMode
          then case (mBoot, mSnap) of
            (Just ms, Just snap) -> case modules of
              (m0 : _) -> do
                -- See Note [Checked C companion binding door]: checkedCs
                -- was validated above from the one explicit .c positional
                -- (or is empty); the environment is never consulted.
                appJar <- compileJvmArchiveWithCheckedC checkedCs ms modules >>= eitherOrRefuse
                -- See Note [Goal 0037 -main-is production entry].
                let snap' = snap {pjsSpec = (pjsSpec snap)
                      {ejsEntryModuleName = mainIsDeclaringModule (ccMainIs cfg)}}
                -- See Note [Prim-bounds marker verdict].
                -- See Note [Baked -with-rtsopts on the production link door].
                packaged <- eitherOrRefuse (packageProductionExecutableSnapshotForUnit (fromMaybe "main" (ccThisUnitId cfg))
                                              (primBoundsVerdict (ccFrontendFlags cfg))
                                              (bakedRtsOptions cfg) snap' modules appJar)
                pure [TargetArtifact TargetJvmJar packaged m0]
              [] -> refuseBackend "--boot-jar: no input modules" >> exitFailure
            _other -> refuseBackend "--boot-jar app mode: missing boot index or executable spec" >> exitFailure
          else eitherOrRefuse (compileForAbi abi opts modules)
        if productionLink
          then emitHiFiles cfg [] modules
          else emitMakeHiFiles cfg (makeUnitOf modules) topo
        emitDumpMstg cfg modules
        emitArtifacts emitCfg arts
        -- Genuine link progress for the implicit/auto-main lanes, emitted
        -- after the artifact is actually published above (a failed
        -- publish exits inside 'emitArtifacts' and never reaches
        -- here). The adapter's synthesised-'Linking' alignment
        -- disables its fake increment when it already sees a real
        -- '] Linking' line, so totals are not counted twice.
        -- Only the implicit/auto lanes announce the reserved link
        -- step; a graph report captured solely for the
        -- working-dir guard above must not add one here.
        when (ccTestsuiteImplicitOutput cfg || ccTestsuiteAutoLink cfg) $ do
          publishedGraph <- readIORef graphRef
          case publishedGraph of
            Just (_, _, _, announce) -> announce
            Nothing -> pure ()

-- | Root module names in argv order, deduplicated.
rootModuleNames :: [FilePath] -> IO [String]
rootModuleNames = go [] []
  where
    go _seen acc [] = pure (reverse acc)
    go seen acc (p : ps) = do
      r <- readModInfo p
      case r of
        Left _e -> go seen (takeBaseName (dropExtension p) : acc) ps
        Right info
          | modName info `elem` seen -> go seen acc ps
          | otherwise -> go (modName info : seen) (modName info : acc) ps

dedupDirs :: [FilePath] -> [FilePath]
dedupDirs = go []
  where
    go _seen [] = []
    go seen (d : ds)
      | d `elem` seen = go seen ds
      | otherwise = d : go (d : seen) ds

-- | Roots deduplicated by canonical source identity, first spelling
-- kept: the implicit-output lane hands the pinned capture the real
-- user roots (see 'makeMain'), and the same file spelled twice
-- ('Lib.hs', './Lib.hs') must not become two pinned roots.
-- Compare paths under the effective working directory, retaining
-- their original spellings for the frontend's own path resolution.
dedupCanonicalRoots :: [FilePath] -> Maybe FilePath -> IO [FilePath]
dedupCanonicalRoots ps wd = go [] ps
  where
    go _seen [] = pure []
    go seen (p : rest) = do
      canon <- canonPath (offsetByWorkingDir wd p)
      more <- go (canon : seen) rest
      pure $ if canon `elem` seen then more else p : more

-- Note [Production executable roots]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Give GHC only the canonical command-line roots. The text scanner
-- sees imports behind inactive CPP branches, which can introduce a
-- cycle or force a module with incompatible dependencies to compile.
-- Keep the existing duplicate diagnostic for distinct explicit roots
-- and let GHC handle transitive imports. Use the captured modules for
-- interface emission so an inactive import cannot leave a .hi file.
-- See Note [W272 --make source-graph dispatch].

checkProductionRootDuplicates :: [FilePath] -> IO ()
checkProductionRootDuplicates = go Map.empty
  where
    go _seen [] = pure ()
    go seen (p : rest) = do
      r <- readModInfo p
      let infoName = case r of
            Right info -> modName info
            Left _e -> takeBaseName (dropExtension p)
      canonP <- canonPath p
      case Map.lookup infoName seen of
        Nothing -> go (Map.insert infoName (p, canonP) seen) rest
        Just (existing, canonExisting)
          | canonExisting == canonP -> go seen rest
          | otherwise ->
              refuseBackend (duplicateModuleDiagnostic infoName existing p)
                >> exitFailure

-- Note [boot43 one-shot .hs-boot dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Stock bare @-c@ one-shot compiles an explicit @.hs-boot@ and keeps
-- its @.hi-boot@ even under @-no-keep-hi-files@. Stock explicit
-- @--make -c@ ignores an isolated boot target entirely: no
-- @.hi-boot@ is published (even under @-hidir@ or @-keep-hi-files@),
-- because the upsweep compiles only boot nodes that close a cycle.
-- The capture load is @--make@ machinery, so the lanes must differ
-- in the capture itself, not only in retention: 'makeProductionNoLink'
-- passes the explicit bare-@-c@ boot roots (none on the explicit
-- @--make@ lane) to 'NoLinkWithGraph', and
-- 'GHC.Driver.MstgCapture' ('compileMissingBootRoots') one-shot
-- compiles only a missing summary that is one of those roots, in
-- its private scratch session. On the explicit lane nothing is
-- compiled for an isolated root and 'matchBootRoots' publishes
-- nothing for it, exactly as stock; a cycle-closing boot summary
-- was already compiled by the load on both lanes and publishes per
-- 'keepPublicHi'. The Python producer mirrors the split: for a
-- bare @-c@ whose roots include an explicit @.hs-boot@ it emits the
-- single-shot form
-- @--target=jvm --rts-abi=production --boot-jar PATH -c ...@
-- with no synthesised @--make@, so @ccExplicitMake@ stays 'False';
-- an explicitly user-supplied @--make@ token keeps it 'True'.
--
-- Note [Bare -c boot-sibling one-shot dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Stock bare @-c Roles12a.hs@ / @-c Roles12.hs@ (Roles12/T9204
-- steps 2-3) is OneShot: it reads the published @.hi-boot@ and the
-- verified private @.hi@ from the preceding step, never chasing
-- dependency sources through the @--make@ downsweep.  The Python
-- producer mirrors the boot split for exactly that shape (bare
-- @-c@, one @.hs@ root, no custom output, a @.hi-boot@ sibling
-- beside the source): it omits the synthesized @--make@, so
-- @ccExplicitMake@ stays 'False' here.  This door then passes the
-- lone root with the bare boot roots; the capture admits the
-- one-shot lane only on the eligible verified cache lane with a
-- published boot interface present (see MstgCapture Note
-- [One-shot for bare -c boot-sibling roots]) and otherwise falls
-- back to the ordinary graph load untouched.

-- Note [Production --make -c single load]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @--make -c --target=jvm --rts-abi=production --boot-jar@ loads
-- every argv Haskell root in one pinned capture. 'NoLinkWithGraph'
-- keeps Executable's main check, does not link, and uses the user
-- object directory only for progress text. The report lists each
-- HsSrcFile's real path, its module name (the captured 'mstgName'),
-- and the transitive home names from 'mgReachableLoop', including
-- itself. Argv roots match that report by canonical file identity.
-- Each root's archive contains exactly those modules. Hint text
-- supplies per-module '.hi' binders only; the module name comes
-- from the graph. Scanned imports are not the graph, and a root's
-- filename is not its module name.
#if __GLASGOW_HASKELL__ >= 914
-- | The deferred boot-index load of the fresh private lane (see
-- Note [Deferred boot-index validation on the fresh private
-- lane] in GHC.Driver.MstgCapture): runs after a successful
-- capture, bracketed as @boot-index@ exactly as the upfront
-- load is, and before any lowering or publication. On refusal
-- nothing is deleted here: the caller's bracket removes only
-- its own brand-new staging directory, so no reusable private
-- cache entry survives a boot failure and no real namespace is
-- ever removed. The refusal text is the upfront load's own.
loadDeferredBootIndex :: CompileCfg -> Bool -> IO [LM.Manifest]
loadDeferredBootIndex cfg timingOn = case ccBootJar cfg of
  Nothing -> refuseBackend "make: --boot-jar index missing" >> exitFailure
  Just bootPath ->
    timedGhcdPhase timingOn "boot-index" (readBootJarIndex bootPath)
      >>= eitherOrRefuse

-- | True iff the path does not exist at all: a symbolic-link
-- status reporting does-not-exist. Any present path, and every
-- other error, is not absent. (The same absent test the capture
-- predicate uses; kept local so publication never deletes or
-- overwrites a namespace someone else created.)
namespacePathAbsent :: FilePath -> IO Bool
namespacePathAbsent dir = do
  r <- try (getSymbolicLinkStatus dir) :: IO (Either IOException FileStatus)
  pure (either isDoesNotExistError (const False) r)

-- | Publish the deferred lane's staging directory into its
-- final namespace, only after the boot index has validated and
-- only if the final namespace is still absent. A namespace a
-- concurrent writer populated in the meantime is a winner: it
-- is never removed, merged or overwritten, and the staging
-- directory is left for the caller's bracket to remove. This
-- is the only operation that ever touches the final namespace
-- on this lane, and it is a rename, never a delete.
publishBmstgStaging :: Maybe (FilePath, FilePath) -> IO ()
publishBmstgStaging Nothing = pure ()
publishBmstgStaging (Just (expected, staging)) = do
  absent <- namespacePathAbsent expected
  when absent $ do
    r <- try (renameDirectory staging expected)
         :: IO (Either SomeException ())
    case r of
      Left e ->
        refuseBackend ("make: cannot publish private BMSTG cache "
                       ++ expected ++ ": " ++ show e) >> exitFailure
      Right () -> pure ()

makeProductionNoLink
  :: RtsAbi -> MakeCfg -> CompileCfg -> [MultiTarget]
  -> [FilePath] -> [CheckedCBinding] -> Maybe (FilePath, FilePath) -> Maybe [LM.Manifest] -> IO ()
makeProductionNoLink abi mcfg cfg targets hsInputs bindings mStaging mBoot = do
  when (abi == RtsAbiProduction && TargetJvmJar `notElem` targets)
    (refuseBackend "--rts-abi=production requires a JVM target" >> exitFailure)
  -- See Note [Checked C companion binding door]: a validated
  -- companion binds only through the single-unit publication
  -- below; the frozen-unit (MHU) lane would silently drop it, so
  -- it refuses instead (the make-door gate already requires the
  -- one-shot shape to carry no units).
  when (not (null bindings) && not (null (mkUnitsRev mcfg)))
    (refuseBackend "checked C: explicit .c refuses multi-unit (MHU) compile-only lanes" >> exitFailure)
  checkCompileOnlyShape (length hsInputs) cfg targets
  when (null hsInputs && null (mkUnitsRev mcfg))
    (refuseBackend "make: no input sources (want .hs/.lhs/.hs-boot roots)" >> exitFailure)
  -- See Note [Working-dir paths resolved once, never chdir]:
  -- canonical identity, duplicate checks and publication use
  -- the actual (offset) roots; the capture itself gets the raw
  -- argv roots with tokens intact so pinned offsets exactly
  -- once and qGetPackageRoot sees the effective dir.  The
  -- bareBootRoots identity list passed to the capture stays
  -- actual-root based (see MstgCapture's boot lanes).
  -- See Note [boot43 explicit .hs-boot lane]: boot roots join the
  -- same single pinned capture; they are matched against the
  -- reported boot rows at publication and never enter a JAR plan.
  -- Only on the bare -c lane are explicit boot roots passed to the
  -- capture for its one-shot compile (see Note [boot43 one-shot
  -- .hs-boot dispatch]); the explicit --make lane passes none.
  let wd = workingDirOfFlags (ccFrontendFlags cfg)
      actualRoots = map (offsetByWorkingDir wd) hsInputs
      -- See Note [Production --make -c single load]: the search
      -- dirs are the bare --make lane's own expression (raw
      -- spellings; pinned offsets them once in-session), so
      -- preliminary -c and final bare --make captures hash
      -- identical include dirs into the BMSTG cache namespace
      -- under a -working-dir.  Flags stay lane-local;
      -- verbosity/trust stripping is the cache's.
      searchDirs = dedupDirs (mkDirsRev mcfg ++ map takeDirectory hsInputs ++ ["."])
  -- See Note [Testsuite production-path timing phases]: this lane
  -- is the --make -c production door, so its root-identity
  -- preflight is bracketed (refusals still emit the end line).
  timingOn <- archiveTimingOn
  timedGhcdPhase timingOn "preflight" $ do
    idents <- mapM canonFileIdent actualRoots >>= eitherOrRefuse . sequence
    case firstSame sameRoot idents of
      Just ((p1, _, _), (p2, _, _)) ->
        duplicateRootRefusal p1 p2 >> exitFailure
      Nothing -> pure ()
  -- A 'Nothing' boot index here is the deferred fresh-private
  -- lane only ('runProductionNoLink' is the sole caller and
  -- passes it only with an explicit --boot-jar, together with
  -- the staging override): the capture runs first into staging
  -- and 'loadDeferredBootIndex' validates before the staging
  -- rename and any publication below. The final namespace is
  -- neither recomputed nor touched here.
  reported <- newIORef Nothing
  let report paths rows boots = do
        prev <- readIORef reported
        writeIORef reported $ Just $ case prev of
          Nothing -> Right (paths, rows, boots)
          Just _ -> Left "make: module graph reported more than once (fail closed)"
  let bareBootRoots = [p | p <- actualRoots, isBootInput p,
                           not (ccExplicitMake cfg)]
        -- See Note [Bare -c boot-sibling one-shot dispatch]: a lone
        -- bare -c .hs root (no explicit --make) joins the bare roots
        -- passed to the capture; it admits the one-shot lane only on
        -- the eligible verified BMSTG cache lane with a published
        -- .hi-boot sibling beside the source, and falls back to the
        -- graph load otherwise.  Explicit --make passes none, as boot.
        ++ [p | p <- actualRoots, isHsInput p,
                not (ccExplicitMake cfg),
                length actualRoots == 1]
      -- See Note [Pinned one-shot lookup for boot SOURCE imports].
      -- The driver consumes -hidir for publication. The one-shot finder
      -- needs the same directory to read a preceding invocation's
      -- .hi-boot. The capture still writes its own files in scratch.
      lookupFlags = case ccHiDir cfg of
        Just dir | [p | p <- bareBootRoots, isBootInput p] == actualRoots -> ["-hidir", dir]
        _ -> []
      rootCfg = cfg { ccIncludeDirs = searchDirs
                    , ccMhuUnits = reverse (mkUnitsRev mcfg)
                    , ccFrontendFlags = ccFrontendFlags cfg
                                        ++ lookupFlags }
  modules <- timedGhcdPhase timingOn "capture"
               (capturePinnedSourcesStaged mStaging (NoLinkWithGraph (ccObjDir cfg) bareBootRoots report)
                cliCaptureAbort rootCfg hsInputs) >>= eitherOrRefuse
  got <- readIORef reported
  (sourcePaths, rows, boots) <- case got of
    Just (Right rs) -> pure rs
    Just (Left why) -> eitherOrRefuse (Left why)
    Nothing -> eitherOrRefuse (Left "make: module graph was never reported (fail closed)")
  ms <- case mBoot of
    Just manifests -> pure manifests
    Nothing -> loadDeferredBootIndex cfg timingOn
  -- Only now, after the boot index has validated, may the
  -- staging directory be renamed into the still-absent final
  -- namespace (a concurrent winner is never removed).
  publishBmstgStaging mStaging
  if null (mkUnitsRev mcfg)
    then publishProductionNoLink cfg targets actualRoots bindings ms modules sourcePaths rows boots
    else publishMhuNoLink cfg targets (reverse (mkUnitsRev mcfg)) ms modules sourcePaths rows boots

-- Note [MHU compile-only same-session graph lane]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Frozen unit groups (adapter-validated, capture-revalidated)
-- reach this door with no positional roots: pinned ``initMulti``
-- in the capture session defined the graph, and the graph report
-- rows are unit-qualified (``unit:name``) whenever more than one
-- home unit contributes modules.  Publication therefore matches
-- unit targets to qualified rows, resolves closures over
-- qualified keys, and requires the root closures to cover exactly
-- the captured modules -- same-named modules of different units
-- are distinct plan members, never merged or refused as
-- duplicates.  Per-root archives carry the stem of
-- Note [MHU per-root jar stems from qualified module names]
-- below, so same-basename roots cannot collide; the
-- single-unit lane above is unchanged.  No ``-unit`` pair, unit
-- file or private package database ever reaches this door.
mhuUnitIdOfToks :: [String] -> String
mhuUnitIdOfToks = go "main"
  where
    go acc [] = acc
    go _acc ("-this-unit-id" : v : rest) = go (stripUnitQuotes v) rest
    go acc (t : rest)
      | Just v <- stripPrefix "-this-unit-id=" t = go (stripUnitQuotes v) rest
      | otherwise = go acc rest
    stripUnitQuotes v = case v of
      ('"' : rest) -> unquote '"' rest v
      ('\'' : rest) -> unquote '\'' rest v
      _other -> v
      where
        unquote q rest orig = case reverse rest of
          (c : revRest) | c == q -> reverse revRest
          _other2 -> orig

-- | Separate-operand flags of the bounded MHU unit grammar (see
-- Note [MHU frozen unit groups in capture] in
-- GHC.Driver.MstgCapture, the point-of-use validator): exactly
-- those ten, so attached @-I@/@-optP@/@-i@ spellings and
-- @flag=value@ forms are flag tokens here, never phantom targets.
mhuPairToks :: [String]
mhuPairToks =
  [ "-this-unit-id", "-this-package-name", "-package"
  , "-package-id", "-hide-package", "-trust"
  , "-distrust", "-reexported-module", "-hidden-module"
  , "-working-dir" ]

-- | Target tokens of one frozen unit: non-flag tokens that are not
-- pair operands (bare @-i@ takes no operand, as pinned).
mhuUnitTargets :: [String] -> [String]
mhuUnitTargets = go
  where
    go [] = []
    go (t : rest)
      | t `elem` mhuPairToks = go (drop 1 rest)
      | "-" `isPrefixOf` t && t /= "-" = go rest
      | otherwise = t : go rest

mhuPlainName :: String -> String
mhuPlainName q = case dropWhile (/= ':') q of
  (':' : rest) -> rest
  _other -> q

mhuRowUnit :: String -> String
mhuRowUnit q = takeWhile (/= ':') q

mhuKeyOf :: MstgModule -> String
mhuKeyOf mm = mstgUnit mm ++ ":" ++ mstgName mm

matchMhuRoots
  :: [[String]] -> [(FilePath, String, [String])]
  -> Either String [(FilePath, String, [String])]
matchMhuRoots units rows = dedupe <$> traverse pick targets
  where
    targets = [ (mhuUnitIdOfToks toks, tok)
              | toks <- units, tok <- mhuUnitTargets toks ]
    dedupe = foldl (\acc r -> if r `elem` acc then acc else acc ++ [r]) []
    pick (uid, tok) =
      case [ row | row <- rows
                 , mhuRowUnit (rowName row) == uid
                 , rowMatches row ] of
        [row] -> Right row
        [] -> Left ("make: MHU unit target " ++ tok ++ " [" ++ uid
                    ++ "] is not a reported source")
        (_ : _ : _) -> Left ("make: ambiguous MHU unit target " ++ tok
                             ++ " [" ++ uid ++ "]")
      where
        rowName (_, n, _) = n
        rowMatches (path, qname, _) =
          mhuPlainName qname == tok
          || takeBaseName (dropExtension path)
             == takeBaseName (dropExtension tok)
             && pathMatches path tok
        pathMatches path tok =
          let norm p = dropDot (dropDot p)
              dropDot ('.' : '/' : rest) = dropDot rest
              dropDot p = p
          in norm path == norm tok
             || ("/" ++ norm tok) `isSuffixOf` norm path

buildNamedMhu :: [MstgModule] -> Either String (Map.Map String MstgModule)
buildNamedMhu = go Map.empty
  where
    go acc [] = Right acc
    go acc (mm : more) =
      case Map.lookup (mhuKeyOf mm) acc of
        Just _ -> Left ("make: ambiguous captured module " ++ mhuKeyOf mm)
        Nothing -> go (Map.insert (mhuKeyOf mm) mm acc) more

-- Note [MHU per-root jar stems from qualified module names]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The jar stem of one MHU root is its unit id, ``-``, and its
-- FULL qualified module name with dots retained (``a-X.Helper``
-- for unit ``a``, module ``X.Helper``), never a source path or
-- file basename: distinct modules sharing a basename in one
-- unit (``x/X/Helper.hs`` / ``y/Y/Helper.hs``) are ordinary
-- valid Haskell and must publish distinct jars instead of
-- refusing on the old ``unit-basename`` collision.  Simple
-- (unqualified) module names keep their existing output names
-- exactly (unit ``order1``, module ``A`` publishes
-- ``order1-A.jar``), because for them the qualified name and
-- the basename coincide.
--
-- Both halves are re-validated at this publication point
-- ('validThisUnitId' for the unit, 'validReexportedModule' for
-- the dotted module name) and anything else refuses fail-closed
-- before any destination is built or written: an unqualified
-- row (no ``unit:`` separator), an empty/invalid unit id, or an
-- invalid module name (empty, lowercase-led or empty dotted
-- segments, or any ``-``, ``/``, ``:`` or whitespace).  The grammars
-- exclude ``-`` from module names, so the ``unit-module`` split
-- is unambiguous even though unit ids may contain ``-``/``.``,
-- and no character is rewritten (the old ``/``/``:`` to ``_``
-- mapping, itself collision-prone, is gone).  Through the
-- installed route the pinned capture only reports valid names,
-- so this validator is publication-point defence in depth.
--
-- Boot and other publication inspected for equivalent
-- collisions: MHU ``.hi-boot`` rows publish beside their source
-- ('bootInterfaceDest' with no -hidir, which this lane refuses
-- above), so two units' same-named boot modules at distinct
-- source paths publish at distinct path-qualified
-- destinations; the shared-``-hidir`` form (destinations by
-- plain module name, where cross-unit same-named boots would
-- collide) is unreachable here because -hidir refuses first.
-- Output identity for this lane is guarded by
-- 'guardOutputDestinations' in MHU mode (see Note [MHU output
-- destination guard]): exact and case-fold destination
-- duplicates, hardlink aliases, boot destinations and
-- non-regular existing destinations all refuse before any
-- write, while one read-only source file backing several
-- units (``multipleHomeUnits_shared``) stays allowed.  The
-- legacy single-unit lane is unchanged: its basename stems
-- still refuse same-basename roots via 'guardDistinctOutputs'
-- (fail-closed, never a silent overwrite).
mhuJarStemOf :: (FilePath, String, [String]) -> Either String String
mhuJarStemOf (_, qname, _) = case break (== ':') qname of
  (uid, ':' : modN)
    | validThisUnitId uid && validReexportedModule modN ->
        Right (uid ++ "-" ++ modN)
  _other ->
    Left ("make: MHU root has no usable unit-qualified module name "
          ++ "for a jar stem: " ++ qname)

selectMhuClosure
  :: Map.Map String MstgModule
  -> (FilePath, String, [String])
  -> Either String [MstgModule]
selectMhuClosure named (_src, qname, deps)
  | null qname = Left "make: graph report has an empty module name"
  | qname `notElem` deps =
      Left ("make: graph module " ++ qname ++ " is missing from its own closure")
  | Just dup <- duplicateOf deps =
      Left ("make: duplicate dependency " ++ dup ++ " in closure of " ++ qname)
  | otherwise = traverse resolve deps
  where
    resolve name = case Map.lookup name named of
      Just mm
        | mhuKeyOf mm == name -> Right mm
        | otherwise -> Left ("make: graph module " ++ name
                             ++ " does not equal captured module " ++ mhuKeyOf mm)
      Nothing -> Left ("make: graph module " ++ name ++ " is not a captured home module")

publishMhuNoLink
  :: CompileCfg -> [MultiTarget] -> [[String]] -> [LM.Manifest]
  -> [MstgModule] -> [FilePath] -> [(FilePath, String, [String])]
  -> [(FilePath, String, B.ByteString)] -> IO ()
publishMhuNoLink cfg targets units ms modules sourcePaths rows boots = do
  guardHomeSourcePaths (workingDirOfFlags (ccFrontendFlags cfg))
    "graph source"
    (sourcePaths ++ map (\(p, _, _) -> p) rows) >>= eitherOrRefuse
  when (ccHiDir cfg /= Nothing)
    (refuseBackend "make: MHU compile-only lane takes no -hidir (unit interfaces stay in the pinned scratch session)" >> exitFailure)
  named <- eitherOrRefuse (buildNamedMhu modules)
  eitherOrRefuse (sameNameSet rows named)
  roots <- eitherOrRefuse (matchMhuRoots units rows)
  planMods <- eitherOrRefuse (traverse (selectMhuClosure named) roots)
  let plans = zip roots planMods
      covered = Set.fromList [mhuKeyOf mm | (_, mods) <- plans, mm <- mods]
  when (covered /= Map.keysSet named)
    (refuseBackend "make: MHU reported modules are not the exact unit root closures" >> exitFailure)
  stems <- eitherOrRefuse (traverse mhuJarStemOf roots)
  let dests = concatMap (\stem -> concatMap (\t -> [compileOnlyPath cfg stem t]
                                                     ++ [compileOnlyPath cfg stem t ++ dynamicTooSuffix
                                                         | ccDynamicToo cfg])
                                           targets)
                        stems
      -- Actual boot destinations this lane will write (non-empty
      -- rows only, exactly the publication condition below), so a
      -- boot path aliasing a jar, another boot path or a source
      -- refuses here, before any artifact is built or written.
      -- See Note [MHU output destination guard].
      bootDests = [bootInterfaceDest cfg src (mhuPlainName n)
                  | (src, n, bytes) <- boots, not (B.null bytes)]
  guardOutputDestinations True (dests ++ bootDests)
    (sourcePaths ++ map (\(p, _, _) -> p) rows)
  built <- mapM (\((rootSrc, _, _), mods) -> compileNoLinkJar ms [] (rootSrc, mods)) plans
  mapM_ (\(_, jar) -> eitherOrRefuse (verifyArtifact TargetJvmJar jar)) built
  createCompileOnlyDir cfg
  emitDumpMstg cfg modules
  mapM_ (\((_src, jar), stem) -> writeMhuArtifacts cfg targets stem jar) (zip built stems)
  forM_ boots $ \(src, n, bytes) ->
    when (not (B.null bytes)) (publishBootInterface cfg (src, mhuPlainName n, bytes))
  where
    writeMhuArtifacts cfg' targets' stem jar = do
      let outs = concatMap (\t -> [compileOnlyPath cfg' stem t]
                                  ++ [compileOnlyPath cfg' stem t ++ dynamicTooSuffix
                                      | ccDynamicToo cfg'])
                 targets'
      mapM_ (`writeFileChecked` jar) outs

-- | Per-root no-link publication from one already-captured load:
-- root identity and duplicate guards, exact root closures,
-- distinct-output and source-alias guards, per-root archive
-- builds, verified before any write. Shared by the
-- @--make -c@ lane above and the graph-selected no-main case of
-- the auto-link lane (see Note [Goal 0037 testsuite auto-link
-- bare --make]), which reaches it with the rows of its single
-- capture instead of a second load.
publishProductionNoLink
  :: CompileCfg -> [MultiTarget] -> [FilePath] -> [CheckedCBinding] -> [LM.Manifest]
  -> [MstgModule] -> [FilePath] -> [(FilePath, String, [String])]
  -> [(FilePath, String, B.ByteString)] -> IO ()
publishProductionNoLink cfg targets hsInputs bindings ms modules sourcePaths rows boots = do
  -- Transitive home sources from the pinned graph report must
  -- resolve inside the invocation directory under a
  -- -working-dir, before any hi/dump/artifact write below.
  -- Rows and sourcePaths are home sources only (no
  -- shipped-library paths), so this cannot false-reject
  -- package sources; both callers pass the flags intact.
  guardHomeSourcePaths (workingDirOfFlags (ccFrontendFlags cfg))
    "graph source"
    (sourcePaths ++ map (\(p, _, _) -> p) rows) >>= eitherOrRefuse
  idents <- mapM canonFileIdent hsInputs >>= eitherOrRefuse . sequence
  case firstSame sameRoot idents of
    Just ((p1, _, _), (p2, _, _)) ->
      duplicateRootRefusal p1 p2 >> exitFailure
    Nothing -> pure ()
  -- See Note [boot43 explicit .hs-boot lane]: only .hs/.lhs roots
  -- enter JAR plans; boot roots match the reported boot rows below.
  let hsIdents = [(p, c, s) | (p, c, s) <- idents, isHsInput p]
      bootIdents = [(p, c, s) | (p, c, s) <- idents, isBootInput p]
  bootPlans <- matchBootRoots (ccExplicitMake cfg) bootIdents boots >>= eitherOrRefuse
  matched <- matchNoLinkRoots hsIdents rows >>= eitherOrRefuse
  named <- eitherOrRefuse (buildNamed modules)
  eitherOrRefuse (sameNameSet rows named)
  plans <- eitherOrRefuse (traverse (selectNoLinkClosure named) matched)
  eitherOrRefuse (exactRootClosures plans named)
  guardDistinctOutputs cfg targets sourcePaths rows (map fst plans) bootPlans
  built <- mapM (compileNoLinkJar ms bindings) plans
  mapM_ (\(_, jar) -> eitherOrRefuse (verifyArtifact TargetJvmJar jar)) built
  infos <- if ccDumpHi cfg || ccHiDir cfg /= Nothing
    then mapM (\(p, n, _) -> ModInfo n p [] <$> (hintBinders p >>= eitherOrRefuse)) rows
    else pure []
  createCompileOnlyDir cfg
  emitMakeHiFiles cfg (makeUnitOf modules) infos
  emitDumpMstg cfg modules
  mapM_ (writeNoLinkArtifacts cfg targets) built
  mapM_ (publishBootInterface cfg) bootPlans

-- | Match each boot root (by canonical identity) to exactly one
-- reported boot row with non-empty genuine interface bytes.  A boot
-- root with no such row -- or an empty row from an unreadable
-- in-session interface -- refuses fail-closed before any write on
-- the bare @-c@ lane.  On the explicit @--make@ lane such a root is
-- an isolated boot target the stock upsweep never compiled: it gets
-- no plan and nothing is published for it (see Note [boot43 one-shot
-- .hs-boot dispatch]).  The distinct-output guard therefore covers
-- exactly the destinations that will be written, on either lane.
matchBootRoots
  :: Bool
  -> [(FilePath, FilePath, FileStatus)]
  -> [(FilePath, String, B.ByteString)]
  -> IO (Either String [(FilePath, String, B.ByteString)])
matchBootRoots explicitMake argv boots = do
  tagged <- mapM tag boots
  pure $ do
    known <- sequence tagged
    catMaybes <$> traverse (pick known) argv
  where
    tag (p, n, b) = do
      ident <- canonFileIdent p
      pure $ case ident of
        Left e -> Left e
        Right (_, canon, st) -> Right (p, canon, st, (p, n, b))
    pick known (orig, canon, st) =
      case [(p, n, b) | (_, c2, s2, (p, n, b)) <- known
                     , sameRoot (orig, canon, st) ("", c2, s2)
                     , not (B.null b)] of
        [row] -> Right (Just row)
        [] | explicitMake -> Right Nothing
        [] -> Left ("make: boot root " ++ orig
                    ++ " is not a reported boot source with a genuine .hi-boot")
        (_ : _ : _) -> Left ("make: ambiguous boot root " ++ orig)

-- | Stock @.hi-boot@ destination for one boot module: under
-- -hidir when one is given, else beside the boot source (the
-- source path with its extension replaced, so @Data/Foo.hs-boot@
-- publishes @Data/Foo.hi-boot@ -- never @Data/Data/...@).
-- @-odir@ never receives a @.hi-boot@.
-- Shared by publication and by 'guardDistinctOutputs', so the
-- guard always covers the exact path publication will write.
bootInterfaceDest :: CompileCfg -> FilePath -> String -> FilePath
bootInterfaceDest cfg src modN =
  case ccHiDir cfg of
    Just d -> d </> (map (\c -> if c == '.' then '/' else c) modN ++ ".hi-boot")
    Nothing -> dropExtension src ++ ".hi-boot"

-- | Publish one genuine @.hi-boot@: the pinned session's own bytes
-- for this boot source, at the stock interface location (see
-- 'bootInterfaceDest').  Never a JAR plan.  The full destination
-- parent is created (nested modules live below the interface
-- directory), matching 'writeHiText'.  See Note [Keep-hi
-- retention last-wins]: when retention is off (explicit
-- @--make@ under no-keep) publication is skipped entirely --
-- nothing is written or deleted, so a pre-existing destination
-- (a sentinel) is retained untouched; the distinct-output
-- guard has already validated the destination by then.
publishBootInterface :: CompileCfg -> (FilePath, String, B.ByteString) -> IO ()
publishBootInterface cfg (src, modN, bytes) =
  when (keepPublicHi cfg) $ do
    let dest = bootInterfaceDest cfg src modN
    createDirectoryIfMissing True (takeDirectory dest)
    writeFileChecked dest bytes

compileNoLinkJar :: [LM.Manifest] -> [CheckedCBinding] -> (FilePath, [MstgModule]) -> IO (FilePath, B.ByteString)
compileNoLinkJar ms bindings (src, mods) = do
  jar <- compileJvmArchiveWithCheckedC bindings ms mods >>= eitherOrRefuse
  pure (src, jar)

hintBinders :: FilePath -> IO (Either String [String])
hintBinders path = do
  r <- try (B.readFile path) :: IO (Either SomeException B.ByteString)
  pure $ case r of
    Left e -> Left ("make: cannot read " ++ path ++ ": " ++ show e)
    Right bs -> Right (topBindersOf (map unBird (lines (sourceHintText bs))))

writeNoLinkArtifacts :: CompileCfg -> [MultiTarget] -> (FilePath, B.ByteString) -> IO ()
writeNoLinkArtifacts cfg targets (src, jar) =
  mapM_ (`writeFileChecked` jar) (plannedOutputs cfg targets src)

canonFileIdent :: FilePath -> IO (Either String (FilePath, FilePath, FileStatus))
canonFileIdent orig = do
  r <- try (canonicalizePath orig) :: IO (Either SomeException FilePath)
  case r of
    Left e -> pure (Left ("make: cannot resolve " ++ orig ++ ": " ++ show e))
    Right canon -> do
      s <- try (getFileStatus canon) :: IO (Either SomeException FileStatus)
      pure $ case s of
        Left e -> Left ("make: cannot stat " ++ canon ++ ": " ++ show e)
        Right st -> Right (orig, canon, st)

sameRoot :: (FilePath, FilePath, FileStatus) -> (FilePath, FilePath, FileStatus) -> Bool
sameRoot (_, c1, s1) (_, c2, s2) =
  c1 == c2 || (deviceID s1 == deviceID s2 && fileID s1 == fileID s2)

matchNoLinkRoots
  :: [(FilePath, FilePath, FileStatus)]
  -> [(FilePath, String, [String])]
  -> IO (Either String [(FilePath, String, [String])])
matchNoLinkRoots argv rows = do
  tagged <- mapM tag rows
  pure $ do
    known <- sequence tagged
    case firstSame sameTagged known of
      Just ((p1, _, _, _), (p2, _, _, _)) ->
        Left ("make: ambiguous graph source " ++ p1 ++ " and " ++ p2)
      Nothing -> traverse (pick known) argv
  where
    tag (p, n, ds) = do
      ident <- canonFileIdent p
      pure $ case ident of
        Left e -> Left e
        Right (_, canon, st) -> Right (p, canon, st, (p, n, ds))
    sameTagged (_, c1, s1, _) (_, c2, s2, _) = sameRoot ("", c1, s1) ("", c2, s2)
    pick known (orig, canon, st) =
      case [row | (_, c2, s2, row) <- known
                , sameRoot (orig, canon, st) ("", c2, s2)] of
        [row] -> Right row
        [] -> Left ("make: root " ++ orig ++ " is not a reported source")
        (_:_:_) -> Left ("make: ambiguous root " ++ orig)

buildNamed :: [MstgModule] -> Either String (Map.Map String MstgModule)
buildNamed = go Map.empty
  where
    go acc [] = Right acc
    go acc (mm : more) =
      let n = mstgName mm
      in if null n
           then Left "make: captured module has an empty mstgName"
           else case Map.lookup n acc of
             Just _ -> Left ("make: ambiguous captured module " ++ n)
             Nothing -> go (Map.insert n mm acc) more

sameNameSet
  :: [(FilePath, String, [String])] -> Map.Map String MstgModule -> Either String ()
sameNameSet rows named
  | Just dup <- duplicateOf [name | (_, name, _) <- rows] =
      Left ("make: ambiguous graph module " ++ dup)
  | Map.keysSet named /= Set.fromList [name | (_, name, _) <- rows] =
      Left "make: captured modules are not the reported home graph"
  | otherwise = Right ()

selectNoLinkClosure
  :: Map.Map String MstgModule
  -> (FilePath, String, [String])
  -> Either String (FilePath, [MstgModule])
selectNoLinkClosure named (src, modN, deps)
  | null modN = Left "make: graph report has an empty module name"
  | modN `notElem` deps =
      Left ("make: graph module " ++ modN ++ " is missing from its own closure")
  | Just dup <- duplicateOf deps =
      Left ("make: duplicate dependency " ++ dup ++ " in closure of " ++ modN)
  | otherwise = fmap ((,) src) (traverse resolve deps)
  where
    resolve name = case Map.lookup name named of
      Just mm
        | mstgName mm == name -> Right mm
        | otherwise ->
            Left ("make: graph module " ++ name ++ " does not equal mstgName " ++ mstgName mm)
      Nothing -> Left ("make: graph module " ++ name ++ " is not a captured home module")

exactRootClosures
  :: [(FilePath, [MstgModule])] -> Map.Map String MstgModule -> Either String ()
exactRootClosures plans named
  | Set.fromList [mstgName mm | (_, mods) <- plans, mm <- mods] == Map.keysSet named = Right ()
  | otherwise = Left "make: reported home modules are not the exact root closures"

-- | Artifact stem is the source filename, never the module name.
plannedOutputs :: CompileCfg -> [MultiTarget] -> FilePath -> [FilePath]
plannedOutputs cfg targets src =
  let stem = case ccStem cfg of
        Just s -> s
        Nothing -> takeBaseName src
      mains = map (compileOnlyPath cfg stem) targets
  in if ccDynamicToo cfg then mains ++ map (++ dynamicTooSuffix) mains else mains

guardDistinctOutputs
  :: CompileCfg -> [MultiTarget] -> [FilePath] -> [(FilePath, String, [String])]
  -> [FilePath] -> [(FilePath, String, B.ByteString)] -> IO ()
guardDistinctOutputs cfg targets sourcePaths rows srcs boots = do
  let interfaces = case ccHiDir cfg of
        Nothing -> []
        Just dir -> [dir </> (map (\c -> if c == '.' then '/' else c) n ++ ".hi")
                    | (_, n, _) <- rows]
      -- Boot destinations are outputs too (see 'bootInterfaceDest'):
      -- a planted symlink or a hardlink to a source there must refuse
      -- here, before the boot rows are published last.
      bootInterfaces = [bootInterfaceDest cfg src n | (src, n, _b) <- boots]
      paths = concatMap (plannedOutputs cfg targets) srcs
              ++ interfaces ++ bootInterfaces
  guardOutputDestinations False paths sourcePaths

-- Note [MHU output destination guard]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Shared destination identity guard for per-root no-link
-- publication.  The single-unit call ('guardDistinctOutputs',
-- flag @False@) keeps its exact historical semantics: exact
-- duplicate destinations refuse, and any destination sharing a
-- canonical path or device/file identity with another
-- destination or with a graph source refuses.  The MHU call
-- (flag @True@) adds what the qualified-stem lane needs and
-- the single-unit lane cannot reach: (1) the caller passes the
-- actual boot destinations of its non-empty boot rows, so a
-- boot path aliasing a jar, another boot path or a source
-- refuses here, before anything is built or written; (2) two
-- pre-existing destination paths that are hardlinks to one
-- inode refuse, instead of a later write silently replacing
-- an earlier artifact; (3) an existing non-regular destination
-- (directory, symlink, FIFO) refuses, instead of being followed
-- or failing mid-publication; and (4) destination paths
-- differing only in case refuse when the destination
-- directory folds case ('guardCaseFoldDests'), while staying
-- distinct on a case-sensitive volume.  In MHU mode read-only
-- graph sources are compared against destinations only, never
-- against each other, so one source file may back several
-- units (``multipleHomeUnits_shared``); the single-unit mode
-- keeps comparing the combined list exactly as before.  See
-- Note [No-link graph report] in GHC.Driver.MstgCapture: a
-- boot file has no class, but an output must never replace it.
guardOutputDestinations :: Bool -> [FilePath] -> [FilePath] -> IO ()
guardOutputDestinations mhuMode paths sourcePaths = do
  sources <- mapM (\p -> canonFileIdent p >>= eitherOrRefuse) sourcePaths
  dests <- mapM checkDest paths
  case duplicateOf (map fst dests) of
    Just p -> refuseBackend ("make: output collision " ++ p) >> exitFailure
    Nothing -> pure ()
  let existing = [(p, p, st) | (p, Just st) <- dests]
  if mhuMode
    then do
      case firstSame sameRoot existing of
        Just ((p, _, _), (q, _, _)) ->
          refuseBackend ("make: output collision " ++ p ++ " and " ++ q) >> exitFailure
        Nothing -> pure ()
      case [(dp, sp) | d@(dp, _, _) <- existing
                     , s@(sp, _, _) <- sources
                     , sameRoot d s] of
        ((p, q) : _) ->
          refuseBackend ("make: output collision " ++ p ++ " and " ++ q) >> exitFailure
        [] -> pure ()
      guardCaseFoldDests (map fst dests)
    else
      case firstSame sameRoot (existing ++ sources) of
        Just ((p, _, _), (q, _, _)) ->
          refuseBackend ("make: output collision " ++ p ++ " and " ++ q) >> exitFailure
        Nothing -> pure ()
  where
    -- A not-yet-created destination (e.g. a nested boot module under
    -- a fresh -hidir) cannot be canonicalized strictly: canonicalize
    -- its parent when that exists, else fall back to a normalized
    -- absolute spelling.  Identity comparisons stay exact for every
    -- existing path; a missing destination cannot alias a source.
    canonLoosePath p = do
      r <- try (canonicalizePath (takeDirectory p)) :: IO (Either SomeException FilePath)
      case r of
        Right parent -> pure (parent </> takeFileName p)
        Left _e -> do
          cwd <- getCurrentDirectory
          pure (normalise (if isAbsolute p then p else cwd </> p))
    checkDest p = do
      found <- try (getSymbolicLinkStatus p) :: IO (Either IOException FileStatus)
      case found of
        Left e | isDoesNotExistError e -> do
                   canon <- canonLoosePath p
                   pure (canon, Nothing)
               | otherwise -> refuseBackend ("make: cannot inspect " ++ p ++ ": " ++ show e) >> exitFailure
        Right st | isRegularFile st -> do
                     canon <- canonStrictPath p
                     pure (canon, Just st)
                 | otherwise -> refuseBackend ("make: output is not a regular file " ++ p) >> exitFailure

-- | Refuse destination pairs whose (loose) canonical paths
-- differ only in case when a destination directory folds
-- case.  Only case-colliding pairs pay for the probe, and the
-- probe is a short-lived file in the nearest existing ancestor
-- directory, removed before this returns, so a case-sensitive
-- volume keeps the distinct qualified stems.  A directory
-- whose sensitivity cannot be probed fails closed (treated as
-- folding).
guardCaseFoldDests :: [FilePath] -> IO ()
guardCaseFoldDests = go
  where
    go [] = pure ()
    go (p : ps) = do
      forM_ [q | q <- ps, q /= p, map Char.toLower q == map Char.toLower p] $ \q -> do
        foldsP <- dirIsCaseInsensitive (takeDirectory p)
        foldsQ <- dirIsCaseInsensitive (takeDirectory q)
        when (foldsP || foldsQ)
          (refuseBackend ("make: output collision " ++ p ++ " and " ++ q
                          ++ " (case-insensitive destination directory)") >> exitFailure)
      go ps

dirIsCaseInsensitive :: FilePath -> IO Bool
dirIsCaseInsensitive dir = do
  anc <- nearestExistingDir dir
  result <- try (bracket (openBinaryTempFile anc ".ghcd-CaseProbe")
                         (\(probe, h) -> hClose h `finally` removeFile probe)
                         (\(probe, _) -> doesFileExist
                             (anc </> swapCase (takeFileName probe))))
            :: IO (Either IOException Bool)
  pure (either (const True) id result)

nearestExistingDir :: FilePath -> IO FilePath
nearestExistingDir dir = go (if null dir then "." else dir)
  where
    go cur = do
      there <- doesDirectoryExist cur
      let parent = takeDirectory cur
      if there then pure cur
      else if null parent || parent == cur then getCurrentDirectory
      else go parent

swapCase :: String -> String
swapCase = map (\c -> if isUpper c then Char.toLower c
                      else if isLower c then Char.toUpper c
                      else c)

duplicateOf :: Eq a => [a] -> Maybe a
duplicateOf = go []
  where
    go _seen [] = Nothing
    go seen (x : xs)
      | x `elem` seen = Just x
      | otherwise = go (x : seen) xs

firstSame :: (a -> a -> Bool) -> [a] -> Maybe (a, a)
firstSame eq = go []
  where
    go _seen [] = Nothing
    go seen (y : ys) =
      case [z | z <- seen, eq y z] of
        (z : _) -> Just (z, y)
        [] -> go (y : seen) ys
#else
makeProductionNoLink
  :: RtsAbi -> MakeCfg -> CompileCfg -> [MultiTarget]
  -> [FilePath] -> [CheckedCBinding] -> Maybe (FilePath, FilePath) -> Maybe [LM.Manifest] -> IO ()
makeProductionNoLink _abi _mcfg _cfg _targets _hsInputs _bindings _mStaging _mBoot =
  refuseBackend "production --make -c --boot-jar needs the pinned GHC 9.14 frontend (capture unavailable)"
    >> exitFailure

publishProductionNoLink
  :: CompileCfg -> [MultiTarget] -> [FilePath] -> [CheckedCBinding] -> [LM.Manifest]
  -> [MstgModule] -> [FilePath] -> [(FilePath, String, [String])]
  -> [(FilePath, String, B.ByteString)] -> IO ()
publishProductionNoLink _cfg _targets _hsInputs _bindings _ms _modules _sourcePaths _rows _boots =
  refuseBackend "production per-root no-link publication needs the pinned GHC 9.14 frontend (capture unavailable)"
    >> exitFailure

publishMhuNoLink _cfg _targets _units _ms _modules _sourcePaths _rows _boots =
  refuseBackend "MHU compile-only publication needs the pinned GHC 9.14 frontend (capture unavailable)"
    >> exitFailure
#endif

-- | Output-shape refusals counted on argv roots, before any write.
checkCompileOnlyShape :: Int -> CompileCfg -> [MultiTarget] -> IO ()
checkCompileOnlyShape nRoots cfg targets = do
  when (null targets)
    (refuseBackend "make: no targets selected" >> exitFailure)
  case (ccOut cfg, ccOutDir cfg, ccObjDir cfg) of
    (Just _out, Just _dir, _od) ->
      refuseBackend "make: at most one of -o and --out-dir" >> exitFailure
    (Just _out, _dir, Just _od) ->
      refuseBackend "make: at most one of -o/--out-dir and -odir" >> exitFailure
    (Nothing, Just _dir, Just _od) ->
      refuseBackend "make: at most one of -o/--out-dir and -odir" >> exitFailure
    (Just "-", _dir, _od) ->
      refuseBackend "make: -c refuses -o - (compile-only never writes stdout)" >> exitFailure
    (Just _out, Nothing, Nothing)
      | nRoots /= 1 || length targets /= 1 ->
          refuseBackend "make: -c -o needs exactly one root and one --target"
            >> exitFailure
    _shape -> pure ()
  case ccStem cfg of
    Just _s
      | nRoots > 1 ->
          refuseBackend "make: --stem with -c needs exactly one root" >> exitFailure
    _stem -> pure ()

createCompileOnlyDir :: CompileCfg -> IO ()
createCompileOnlyDir cfg = do
  let mDir = case ccOutDir cfg of
        Just d -> Just d
        Nothing -> ccObjDir cfg
  case mDir of
    Nothing -> pure ()
    Just dir -> do
      r <- try (createDirectoryIfMissing True dir) :: IO (Either SomeException ())
      case r of
        Left e ->
          refuseBackend ("make: cannot create --out-dir " ++ dir ++ ": " ++ show e) >> exitFailure
        Right () -> pure ()

-- | @-c@ routing: refuse conflicting\/stdout shapes up front, create
-- @--out-dir@ once, then compile each root over its closure.
makeCompileOnlyMain :: RtsAbi -> MakeCfg -> CompileCfg -> [MultiTarget] -> TargetProfile
                    -> [ModInfo] -> Map.Map String ModInfo -> [String] -> Maybe [LM.Manifest] -> IO ()
makeCompileOnlyMain abi mcfg cfg targets prof topo byName rootNames mBoot = do
  when (abi == RtsAbiProduction && TargetJvmJar `notElem` targets)
    (refuseBackend "--rts-abi=production requires a JVM target" >> exitFailure)
  checkCompileOnlyShape (length rootNames) cfg targets
  createCompileOnlyDir cfg
  mapM_ (compileRoot abi mcfg cfg targets prof topo byName mBoot) rootNames

-- Note [Main in separate compilation]
-- GHC checks Main.main against IO even with -c. Suppressing that check
-- leaves the monad in expressions like main = pure () ambiguous.
-- The production --make -c path emits an archive, but the choice of
-- archive decoder must not disable that frontend check. A --boot-jar
-- supplies imports only. The standalone --boot-archive path can still
-- compile libraries declaring Main without a main binding.
compileRoot :: RtsAbi -> MakeCfg -> CompileCfg -> [MultiTarget] -> TargetProfile
            -> [ModInfo] -> Map.Map String ModInfo -> Maybe [LM.Manifest] -> String -> IO ()
compileRoot abi mcfg cfg targets prof topo byName mBoot rootName = do
  let closure = closureOf byName topo rootName
      rootPath = case [modPath i | i <- closure, modName i == rootName] of
        (p : _p) -> p
        [] -> rootName
      stem = case ccStem cfg of
        Just s -> s
        Nothing -> takeBaseName (dropExtension rootPath)
  jobs <- resolveJobs cfg
  -- See Note [Main in separate compilation].
  -- See Note [Working-dir paths resolved once, never chdir]:
  -- closure paths are already offset actuals from discovery, so
  -- the tokens are stripped and the -i dirs offset here.
  let rootCfg = cfg { ccIncludeDirs = map (offsetByWorkingDir (workingDirOfFlags (ccFrontendFlags cfg))) (mkDirsRev mcfg)
                    , ccFrontendFlags = stripWorkingDirFlags (ccFrontendFlags cfg)
                    , ccBootArchive = True
                    , ccCheckMain = abi == RtsAbiProduction }
  modules <- loadInputs rootCfg (map modPath closure) prof >>= eitherOrRefuse
  -- A library has no designated entry. Keep its class and symbol
  -- tables whole when several backends are requested together.
  let topNames = [miName (binderIdent b) | mm <- modules, MBindGroup _r binds <- mstgItems mm, MstgBind b _rhs <- binds]
      libraryMode = not (mkEntrySet mcfg)
        && (abi == RtsAbiProduction || ("entry" `notElem` topNames && "main" `notElem` topNames))
  arts <- case mBoot of
    Just ms -> case modules of
      (m0 : _) -> do
        jar <- compileJvmArchiveWith ms modules >>= eitherOrRefuse
        pure [TargetArtifact TargetJvmJar jar m0]
      [] -> refuseBackend "make: library -c: no input modules" >> exitFailure
    Nothing
      | libraryMode ->
          compileLibraryTargets (compileJvmArchive abi jobs) (ccOptLevel cfg >= 1) targets modules >>= eitherOrRefuse
      | otherwise -> do
          let entry = pickMakeEntry (mkEntrySet mcfg) (ccEntry cfg) modules
              opts = PipelineOpts entry targets (ccOptLevel cfg >= 1) True
          eitherOrRefuse (compileForAbi abi opts modules)
  emitMakeHiFiles cfg (makeUnitOf modules) closure
  emitDumpMstg cfg modules
  mapM_ (\(TargetArtifact t bytes _mod) -> do
           _ <- eitherOrRefuse (verifyArtifact t bytes)
           writeFileChecked (compileOnlyPath cfg stem t) bytes
           if ccDynamicToo cfg
             then writeFileChecked (compileOnlyPath cfg stem t ++ dynamicTooSuffix) bytes
             else pure ()) arts

compileOnlyPath :: CompileCfg -> String -> MultiTarget -> FilePath
compileOnlyPath cfg stem t = case ccOut cfg of
  Just out -> out
  Nothing -> case ccOutDir cfg of
    Just dir -> dir </> (stem ++ targetSuffix t)
    Nothing -> case ccObjDir cfg of
      Just dir -> dir </> (stem ++ targetSuffix t)
      Nothing -> stem ++ targetSuffix t

-- Note [W275 --from-bmstg strict stdin]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @--from-bmstg@ (stdin @-@ or @--from-bmstg=FILE@) refuses any
-- stream without @BMSTG@ magic, unlike auto-detecting
-- @--from-mstg@: text @.mstg@, empty, garbage, truncated,
-- trailing-byte and bad-version streams all fail in
-- 'decodeStrictBmstgBytes' before any backend runs, so the pipe
-- stage exits nonzero with empty stdout deterministically.
-- Stdin is read chunked under the shared 'maxBmstgInputBytes'
-- bound (never unbounded, never quadratic-append).
-- See Note [W275 resumable IR pipe spellings] in 'GHC.Driver.Daemon'.

-- | Strict @.bmstg@ decode: magic required, then the checked
-- canonical decode. See Note [W275 --from-bmstg strict stdin].
decodeStrictBmstgBytes :: B.ByteString -> Either String MstgModule
decodeStrictBmstgBytes bytes
  | B.take 5 bytes == B.pack [0x42, 0x4d, 0x53, 0x54, 0x47] =
      decodeBmstgStreamChecked bytes
  | otherwise =
      Left "bmstg pipe: --from-bmstg requires a BMSTG stream (bad magic)"

-- | Read all of stdin in binary mode under the stream bound.
readStdinBytesBounded :: IO (Either String B.ByteString)
readStdinBytesBounded = do
  hSetBinaryMode stdin True
  go 0 []
  where
    go total chunks = do
      chunk <- B.hGet stdin 65536
      if B.null chunk
        then pure (Right (B.concat (reverse chunks)))
        else
          let total' = total + B.length chunk
          in if total' > maxBmstgInputBytes
               then pure (Left ("bmstg pipe: stream exceeds bound "
                                  ++ show maxBmstgInputBytes ++ " bytes"))
               else go total' (chunk : chunks)

-- | Strict stdin door for @--from-bmstg -@.
readStrictBmstgStdin :: IO (Either String MstgModule)
readStrictBmstgStdin = do
  bytesE <- readStdinBytesBounded
  pure (bytesE >>= decodeStrictBmstgBytes)

-- | Strict single-file door for @--from-bmstg=FILE@.
loadStrictBmstgFile :: FilePath -> IO (Either String [MstgModule])
loadStrictBmstgFile p = do
  r <- try (B.readFile p) :: IO (Either SomeException B.ByteString)
  pure $ case r of
    Left e -> Left ("cannot read " ++ p ++ ": " ++ show e)
    Right bs -> (: []) <$> decodeStrictBmstgBytes bs

-- Note [Executable MSTG pipes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- An explicit production --boot-jar selects the same executable capture
-- as --target=jvm. Preserve the complete module here. Pruning to the
-- user's main would discard GHC's synthetic :Main.main and its IO
-- wrapper. A pipe carries one module. Check the frozen bytes with the
-- receiving stage's decoder before writing anything. As in the direct
-- path, a single boot snapshot supplies the index and packaging inputs.
-- Without this option the stage still emits a linked kernel.

-- | Extract the stage-owned @--boot-jar@ (pair or @=@, at most once),
-- stopping at @--@. Mirrors the direct door's operand refusals.
extractPipeBootJar :: [String] -> Either String (Maybe FilePath, [String])
extractPipeBootJar = go Nothing []
  where
    go found acc [] = Right (found, reverse acc)
    go found acc rest@("--" : _) = Right (found, reverse acc ++ rest)
    go found acc (arg : rest)
      | arg == "--boot-jar" = case rest of
          [] -> Left "missing argument to flag --boot-jar"
          (v : more)
            | null v -> Left "empty argument to flag --boot-jar"
            | "-" `isPrefixOf` v -> Left "missing argument to flag --boot-jar"
            | found /= Nothing -> Left "duplicate --boot-jar"
            | otherwise -> go (Just v) acc more
      | "--boot-jar=" `isPrefixOf` arg = case drop (length "--boot-jar=") arg of
          v | null v -> Left "empty argument to flag --boot-jar"
            | found /= Nothing -> Left "duplicate --boot-jar"
            | otherwise -> go (Just v) acc rest
      | otherwise = go found (arg : acc) rest

-- | Standalone @-ddump-stg-final@ extraction (before @--@): pull the
-- canonical dump token (once) and every sibling 'frontendFlag' token
-- out of the stage argv so they can ride 'ccFrontendFlags' into the
-- pinned capture, exactly as on the compile doors. Operands of the
-- pair-form stage\/pipe flags stay in place verbatim, and any
-- @-ddump-*=@ token refuses fail-closed. Without a bare
-- @-ddump-stg-final@ token this never runs, so every other pipe
-- keeps its previous argv byte-for-byte. Exact matches only: no
-- prefix of @-ddump-mstg@ (or @-ddump-stg-finalx@) is collected.
-- See Note [W280 -ddump-stg-final / -ddump-mstg parity].
extractStgFinalFlags :: [String] -> Either String ([String], [String])
extractStgFinalFlags = go [] [] False
  where
    go fwd out _wantOperand [] = Right (fwd, reverse out)
    go fwd out _wantOperand ("--" : rest) = Right (fwd, reverse out ++ "--" : rest)
    go fwd out wantOperand (a : rest)
      | wantOperand = go fwd (a : out) False rest
      | a `elem` operandFlags = go fwd (a : out) True rest
      | Just why <- dumpFlagArgRefusal a = Left why
      | isDumpStgFinalFlag a = go (appendStgFinal fwd) out False rest
      | frontendFlag a = go (fwd ++ [a]) out False rest
      | otherwise = go fwd (a : out) False rest
    appendStgFinal fwd
      | "-ddump-stg-final" `elem` fwd = fwd
      | otherwise = fwd ++ ["-ddump-stg-final"]
    operandFlags =
      [ "--to-target", "--target", "-fbackend", "--backend"
      , "--entry", "--boot-jar", "--out-dir", "--stem"
      , "-odir", "--odir", "-hidir", "--hidir"
      , "--mstg-out", "--jstg-out", "-o", "-x"
      , "-package-db", "--package-db", "-package", "--package"
      , "-main-is", "-this-unit-id", "-i"
      , "-haddock-opts", "--haddock-opts" ]

stagePipeMain :: [String] -> IO ()
stagePipeMain raw = do
  (abi, rawArgs) <- eitherOrRefuse (extractRtsAbi raw)
  let stgFinalDoor = dumpStgFinalPresent rawArgs
  (stgFlags, strippedArgs) <- if stgFinalDoor
      then eitherOrRefuse (extractStgFinalFlags rawArgs)
      else pure ([], rawArgs)
  when (stgFinalDoor && "-ddump-stg-final" `notElem` stgFlags)
    (refuseBackend "stage: -ddump-stg-final must be a bare flag, not an operand" >> exitFailure)
#if __GLASGOW_HASKELL__ < 914
  when stgFinalDoor
    (refuseBackend "stage: -ddump-stg-final needs the pinned GHC 9.14 frontend" >> exitFailure)
#endif
  let args = normaliseIrPipeArgs strippedArgs
      strictBmstg = irPipeStrictBmstg rawArgs
  (pkgCfg, noPkgs0) <- eitherOrRefuse (extractPkgFlags args)
  _ <- validatePkgCfg pkgCfg >>= eitherOrRefuse
  (mBootJar, noPkgs) <- eitherOrRefuse (extractPipeBootJar noPkgs0)
  (entry, entrySet, optLvl, rest) <- eitherOrRefuse (extractEntryOpt noPkgs)
  (spo, paths) <- eitherOrRefuse (parseStagePipeArgs rest)
  pipeTarget <- case spoToTarget spo of
    Nothing -> pure Nothing
    Just tname -> Just <$> eitherOrRefuse (resolvePipeTarget tname)
  -- See Note [hide-package on the compile doors]: the stdin and
  -- strict-bmstg branches below bypass 'loadInputsWith', so the
  -- serialized-input hide refusal stands here as well, before
  -- any module is loaded. Real .hs pipes keep the pair in order.
  let serializedPipe = spoFromMstgStdout spo
        || any (not . isHsInput) paths
        || (strictBmstg && not (spoFromMstgStdout spo) && not (null paths))
  when (hasHidePackageFlag (pkgVisFlags pkgCfg) && serializedPipe)
    (refuseBackend "-hide-package needs Haskell sources (serialized inputs carry their own package selection)" >> exitFailure)
  -- See Note [Executable MSTG pipes].
  when (abi == RtsAbiProduction && pipeTarget == Nothing &&
        (mBootJar == Nothing || not (spoDumpStdout spo || stgFinalDoor)))
    (refuseBackend "production RTS requires --to-target=jvm" >> exitFailure)
  when (mBootJar /= Nothing && abi /= RtsAbiProduction)
    (refuseBackend "--boot-jar needs --rts-abi=production" >> exitFailure)
  when (mBootJar /= Nothing && pipeTarget /= Nothing && pipeTarget /= Just TargetJvmJar)
    (refuseBackend "--boot-jar needs --to-target=jvm" >> exitFailure)
  when (mBootJar /= Nothing && entrySet && entry /= "main")
    (refuseBackend "--boot-jar pipe mode needs --entry main" >> exitFailure)
  when (pipeTarget /= Nothing && spoDumpStdout spo)
    (refuseBackend "stage: --dump-bmstg/--emit-bmstg with --to-target is ambiguous" >> exitFailure)
  -- See Note [W280 -ddump-stg-final / -ddump-mstg parity]: the
  -- standalone door is dump-only, so a pipe target (which would put
  -- an artifact on stdout) and serialized inputs (which no pinned
  -- frontend session ever compiles) refuse before any capture runs.
  when (stgFinalDoor && pipeTarget /= Nothing)
    (refuseBackend "stage: -ddump-stg-final with --to-target is ambiguous (dump-only door; use a compile door)" >> exitFailure)
  when (stgFinalDoor && (spoFromMstgStdout spo || any (not . isHsInput) paths))
    (refuseBackend "stage: -ddump-stg-final needs Haskell source inputs (serialized inputs have no pinned frontend STG; use -ddump-mstg)" >> exitFailure)
  mSnap <- case mBootJar of
    Nothing -> pure Nothing
    Just bootPath -> Just <$> (loadPinnedProductionJarSnapshot bootPath >>= eitherOrRefuse)
  let prof = targetProfile (case pipeTarget of
        Just t -> t
        Nothing -> TargetJvmJar)
      inputCfg = withPkgCfg pkgCfg defaultCompileCfg
        {ccOptLevel = optLvl, ccBootJar = mBootJar, ccFrontendFlags = stgFlags}
  modules <- if strictBmstg && spoFromMstgStdout spo && null paths
    then readStrictBmstgStdin >>= eitherOrRefuse >>= pure . (: [])
    else if strictBmstg && not (spoFromMstgStdout spo)
    then case paths of
           [p] -> loadStrictBmstgFile p >>= eitherOrRefuse
           [] -> loadInputs inputCfg paths prof >>= eitherOrRefuse
           _many -> refuseBackend "stage: --from-bmstg takes exactly one input" >> exitFailure
    else if spoFromMstgStdout spo
    then if null paths
         then readBmstgStdinChecked >>= eitherOrRefuse >>= pure . (: [])
         else refuseBackend "stage: --from-mstg/--from-bmstg - refuses file inputs" >> exitFailure
    else loadInputs inputCfg paths prof >>= eitherOrRefuse
  let opts = PipelineOpts entry [TargetJvmJar] (optLvl >= 1) True
  case (pipeTarget, spoDumpStdout spo) of
    (Just t, _) -> case mSnap of
      Nothing -> do
        arts <- eitherOrRefuse (compileForAbi abi opts {poTargets = [t]} modules)
        case arts of
          [TargetArtifact _t bytes _mod] -> writeBytesStdout bytes
          _otherwise -> refuseBackend "stage: --to-target produced no artifact" >> exitFailure
      Just snap -> do
        optModules <- if optLvl >= 1
          then eitherOrRefuse (mapM (runMstgOptTier (pipelineOptTier opts) prof) modules)
          else pure modules
        appJar <- compileJvmArchiveWith (pjsManifests snap) optModules >>= eitherOrRefuse
        packaged <- eitherOrRefuse (packageProductionExecutableSnapshot snap optModules appJar)
        writeBytesStdout packaged
    (Nothing, True) -> do
      bytes <- case (mSnap, modules) of
        (Nothing, _) -> eitherOrRefuse (dumpBmstgStdout opts modules)
        (Just _, [mm]) -> do
          let rawModule = freezeBinary mm
          _ <- eitherOrRefuse (decodeBmstgStreamChecked rawModule)
          pure rawModule
        (Just _, _) -> refuseBackend "stage: executable dump requires exactly one module" >> exitFailure
      if spoDumpBinary spo
        then writeBmstgStdoutBytes bytes
        else case decodeBmstgStreamChecked bytes of
          Left e -> refuseBackend e >> exitFailure
          Right mm -> writeBytesStdout (freezeText mm)
    (Nothing, False)
      -- Dump-only door: the capture above already emitted the real
      -- Final STG through the pinned frontend (stderr, or the dump
      -- file under -ddump-to-file). Stdout stays empty: no fake
      -- .mstg body, no JAR. See Note [W280 -ddump-stg-final /
      -- -ddump-mstg parity].
      | stgFinalDoor -> pure ()
      | otherwise ->
          refuseBackend "stage: want --emit-bmstg -/--dump-bmstg - or --from-mstg -/--from-bmstg - --to-target=T" >> exitFailure

-- Note [Pixel daemon snapshot]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The testsuite selects a merged archive on the command line. It is
-- distinct from the installed boot.jar even when the compiler prefix
-- is identical. Retain the pinned, verified snapshot for that path only.
-- The runner supplies the complete toolchain fingerprint and the server
-- independently checks its own files before accepting each request.
-- A change poisons the worker. Never refresh the epoch inside the loop.
--
-- A worker processes one request at a time. No GHC session, diagnostics,
-- package state or mutable output namespace is shared across requests.
-- The no-link path still stages a fresh private namespace before capture.
-- The ordinary interactive daemon keeps its existing command protocol.
type PixelBoot = (FilePath, ProductionJarSnapshot)

requirePixelBoot :: FilePath -> Maybe FilePath -> IO ()
requirePixelBoot path selected = unless (selected == Just path) $
  fail "pixel daemon: boot archive changed"

servePixelCompiler :: Maybe FilePath -> Maybe FilePath -> IO ()
servePixelCompiler mroot selected = do
  supplied <- lookupEnv "GHC_JVM_PIXEL_EPOCH"
  case (mroot, selected, supplied) of
    (Just _, Just boot, Just fingerprint)
      | validDaemonEpochFingerprint fingerprint -> do
          setEnv "GHC_JVM_PRODUCTION_BOOT_JAR" boot
          identity <- capturePixelEpoch
          timing <- archiveTimingOn
          snap <- timedGhcdPhase timing "boot-index"
                    (loadPinnedProductionJarSnapshot boot) >>= eitherOrRefuse
          checkPixelEpoch identity
          let resident = Just (boot, snap)
          servePixel fingerprint $ \args -> do
            -- Apply installed companion defaults exactly as on the cold
            -- door. The explicit closure remains selected by --boot-jar.
            current <- configureInstalledLayoutRoot
            unless (current == Right mroot) $
              fail "pixel daemon: installed layout changed"
            setEnv "GHC_JVM_PRODUCTION_BOOT_JAR" boot
            checkPixelEpoch identity
            let compile = case args of
#if __GLASGOW_HASKELL__ >= 914
                  _ | Just act <- noCodeDispatchWith resident args -> act
#endif
                  _ -> makeMainWith resident mroot args
            compile `finally` checkPixelEpoch identity
    _ -> fail "pixel daemon: installed compiler, boot archive and epoch required"


-- | Line-command daemon loop for @--daemon@: @version@, @health@,
-- @ping@, @info@ answered per line; @compile FILE...@ runs one warm-cache
-- recompile (see Note [Warm recompile cache]); @quit@/@exit@/EOF ends
-- the loop; anything else is @error: unknown command@ and the loop
-- continues. The warm cache lives only in this loop's state: a failed
-- compile leaves it untouched (fail closed, never poisoned).
serveDaemon :: IO ()
serveDaemon = serveDaemonWith Nothing

-- Note [W286-g07 daemon live epoch binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008: the @--daemon@ warm loop is sealed under the live
-- toolchain epoch, the SHA-256 fingerprint ('daemonEpochFingerprint')
-- over the pinned frontend version, the running executable's own
-- SHA-256 (so a replaced compiler/RTS binary changes the epoch), the
-- build optimisation tier, and the qualified target (or the host NCG
-- triple). The cache is seeded bound at startup; every @compile@
-- re-derives the live epoch and handshakes ('checkWarmCacheEpochQ')
-- before planning generation-guarded ('planWarmRecompileForEpochQG').
-- A drifted epoch refuses that compile fail-closed and retains
-- the old cache (never resealed under a new identity; see Note
-- [daemon239 startup toolchain identity]), so no bytecode entry
-- survives an epoch change. The @epoch@ command reports the
-- retained startup fingerprint. See Note
-- [W286-g07 daemon live epoch binding].

-- | Optimisation tier baked into this build (cabal @ghc-options@).
-- See Note [W286-g07 daemon live epoch binding].
daemonOptTier :: String
daemonOptTier = "-O1"

-- Note [daemon239 ghc-jvm-link/v3 warm epoch binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008: the warm-cache epoch must explicitly name the
-- @ghc-jvm-link@ format version its sealed bytecode was minted
-- against. 'liveDaemonEpochInputs' therefore binds
-- @ghc-jvm-link/v3@ (not the retired v2) into 'deiRtsAbi', ahead of
-- the running executable's live SHA-256 digest. A cache sealed
-- under any v2-era epoch consequently never handshakes under the
-- v3 epoch ('checkWarmCacheEpochQ' refuses fail-closed), while a
-- pinned-binary SHA change still changes the epoch through the
-- traced @toolchain-sha256:@ tail (see Note
-- [W286-g07 daemon live epoch binding] and Note
-- [W289-g08 unreadable binary fails closed]). No protocol field
-- is added; the version rides the existing length-prefixed epoch
-- payload. See Note [daemon239 ghc-jvm-link/v3 warm epoch binding]
-- at 'liveDaemonEpochInputs'.

-- | Pure epoch inputs for a target qualifier and executable digest.
-- See Note [W286-g07 daemon live epoch binding] and Note
-- [daemon239 ghc-jvm-link/v3 warm epoch binding].
liveDaemonEpochInputs :: Maybe String -> String -> DaemonEpochInputs
liveDaemonEpochInputs mtarget exeHex = DaemonEpochInputs
  { deiCompiler = "ghc-" ++ ghcNumericVersion
  , deiRtsAbi = "ghc-jvm-link/v3+jvm-rts/v1+toolchain-sha256:" ++ exeHex
  , deiOptTier = daemonOptTier
  , deiTargetTriple = maybe ncgTriple id mtarget
  }

-- Note [W289-g08 unreadable binary fails closed]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008: an unreadable running executable must never mint an
-- epoch. Hashing a placeholder digest (the pre-W289 behaviour)
-- produced a well-formed fingerprint shared by EVERY unreadable
-- binary, so a replaced/corrupted compiler or RTS binary that
-- could no longer be read silently kept the sealed warm cache.
-- 'daemonEpochForExeHex' accepts only a well-formed SHA-256 hex
-- digest of the toolchain bytes, and 'liveDaemonEpochFor' refuses
-- fail-closed ('Left') when the executable cannot be read; every
-- caller then refuses the compile/startup and retains the old
-- cache instead of planning or seeding under a placeholder epoch.
-- See Note [W289-g08 unreadable binary fails closed] at
-- 'daemonEpochForExeHex'.

-- | Pure live epoch for an executable digest: 'Nothing' unless the
-- digest is well-formed SHA-256 hex (a placeholder such as
-- @"unavailable"@ refuses). See Note
-- [W289-g08 unreadable binary fails closed].
daemonEpochForExeHex :: Maybe String -> String -> Maybe String
daemonEpochForExeHex mtarget exeHex
  | validDaemonEpochFingerprint exeHex =
      Just (daemonEpochFingerprint
        (liveDaemonEpochInputs mtarget exeHex))
  | otherwise = Nothing

-- Note [daemon239 startup toolchain identity]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008: the epoch must identify the toolchain this resident
-- process actually loaded, not whatever currently sits at the
-- executable pathname. At startup the daemon captures (a) the
-- executable path and (b) the full set of JVM artifacts that path
-- resolves to, as discovered by 'discoverJvmArtifacts' from
-- 'PkgCasWriter': every file of the consumed RTS tree (not one
-- representative class), the production boot jar, the bcprov
-- validator dependency, and the validator artifacts, each under a
-- unique role-prefixed label and excluding the compiler itself,
-- which item (a) already binds. 'daemonToolchainHex' hashes each
-- artifact's bytes; a discovery failure or an unreadable artifact
-- refuses fail-closed, exactly like an unreadable executable. The
-- startup fingerprint is retained for the life of the loop: every
-- @compile@/@epoch@ boundary REDISCOVERS the artifact set
-- ('daemonToolchainArtifacts' again, so added/removed tree files
-- and retargeted configured symlinks -- whose startup canonical
-- paths the captured list would hide -- appear), compares the
-- discovered @(role, path)@ list exactly with the retained
-- startup list, then digests it and compares with the retained
-- startup fingerprint. Any list or digest drift refuses instead
-- of resealing the warm cache under the new identity while still
-- running the old loaded code; the startup list and fingerprint
-- are never replaced. Recovery is a daemon restart, which loads
-- the new code under its own startup identity. See Note
-- [W289-g08 unreadable binary fails closed] and Note [W291-g09
-- startup epoch refusal exits nonzero].
--
-- | The live toolchain artifacts: the running executable plus
-- every JVM artifact 'discoverJvmArtifacts' resolves from its
-- path, in the discovery's deterministic label order. Captured
-- at startup and rediscovered at each boundary (see
-- 'checkLiveDaemonEpoch'). A discovery failure is a refusal,
-- never an empty or partial artifact set. See Note [daemon239
-- startup toolchain identity].
daemonToolchainArtifacts :: IO (Either String [(String, FilePath)])
daemonToolchainArtifacts = do
  exeResult <- try getExecutablePath :: IO (Either SomeException FilePath)
  case exeResult of
    Left _e -> pure (Left "daemon epoch refused: unreadable executable (binary SHA unavailable)")
    Right exe -> do
      discoveredE <- discoverJvmArtifacts exe
      pure $ case discoveredE of
        Left e -> Left e
        Right extras -> Right (("exe", exe) : extras)

-- | Combined SHA-256 (lowercase hex) over the captured artifacts'
-- bytes, each folded in as a length-prefixed @(label, digest)@
-- pair in capture order. Any unreadable artifact refuses
-- fail-closed. See Note [daemon239 startup toolchain identity].
daemonToolchainHex :: [(String, FilePath)] -> IO (Either String String)
daemonToolchainHex = go []
  where
    go acc [] = pure (Right (toHexLower (sha256 (B8.pack (concatMap fold (reverse acc))))))
      where
        fold (label, hex) = show (length label) ++ ":" ++ label ++ "=" ++ hex ++ "\n"
    go acc ((label, path) : rest) = do
      bytes <- try (B.readFile path) :: IO (Either SomeException B.ByteString)
      case bytes of
        Left _e -> pure (Left ("daemon epoch refused: unreadable toolchain artifact " ++ label ++ " (binary SHA unavailable)"))
        Right bs -> go ((label, toHexLower (sha256 bs)) : acc) rest

-- | Live epoch fingerprint over a captured artifact list: the
-- combined toolchain digest through the pure well-formed-digest
-- gate, plus version, tier, and target. See Note [daemon239
-- startup toolchain identity].
liveDaemonEpochFor :: [(String, FilePath)] -> Maybe String -> IO (Either String String)
liveDaemonEpochFor artifacts mtarget = do
  hexE <- daemonToolchainHex artifacts
  pure $ case hexE of
    Left e -> Left e
    Right hex -> case daemonEpochForExeHex mtarget hex of
      Just fp -> Right fp
      Nothing -> Left "daemon epoch refused: malformed toolchain digest"

-- | Boundary check over a REDISCOVERED artifact set: discovery
-- failures refuse fail-closed; a discovered @(role, path)@ list
-- differing from the retained startup list (added/removed files,
-- retargeted symlink bindings) refuses as drift before any
-- digest is trusted; otherwise the digest must equal the
-- retained startup fingerprint. The startup list/fingerprint
-- are never replaced (no reseal). See Note [daemon239 startup
-- toolchain identity].
checkLiveDaemonEpoch :: [(String, FilePath)] -> String -> Maybe String -> IO (Either String String)
checkLiveDaemonEpoch startupArtifacts startupFp mtarget = do
  liveE <- daemonToolchainArtifacts
  case liveE of
    Left e -> pure (Left e)
    Right liveArtifacts
      | liveArtifacts /= startupArtifacts ->
          pure (Left "daemon epoch refused: toolchain drift since startup; restart the daemon")
      | otherwise -> do
          liveFpE <- liveDaemonEpochFor liveArtifacts mtarget
          pure (case liveFpE of
                  Right liveFp | liveFp /= startupFp ->
                    Left "daemon epoch refused: toolchain drift since startup; restart the daemon"
                  other -> other)

-- Note [W291-g09 startup epoch refusal exits nonzero]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008: when the live binary-SHA epoch is refused at startup
-- (unreadable executable, malformed digest), the daemon must not start,
-- and must not report success for having refused: supervisors and socket
-- clients key liveness on the exit status. 'serveDaemonWith' threads a
-- @Bool@ out of the guarded loop (@False@ = epoch refused before serving)
-- and exits nonzero on it, outside the 'try' that swallows loop I/O
-- failures, whose clean-exit behaviour is unchanged. A refused compile
-- inside the running loop keeps the W289-g08 behaviour: one @error:@
-- reply, old cache retained. See Note [W291-g09 startup epoch refusal
-- exits nonzero].
--
-- See Note [W289-g08 unreadable binary fails closed].

-- | 'serveDaemon' under an optional canonical trailing target: the
-- @info@ reply gains a @target: B@ line iff a qualifier was given.
-- See Note [Unified target qualifier] and Note [W286-g07 daemon live
-- epoch binding].
serveDaemonWith :: Maybe String -> IO ()
serveDaemonWith mtarget = do
  r <- try go :: IO (Either SomeException Bool)
  case r of
    Left _e -> return ()
    -- W291-g09: a refused live binary-SHA epoch at startup is a failed
    -- daemon, not a clean exit. See Note
    -- [W291-g09 startup epoch refusal exits nonzero].
    Right False -> exitFailure
    Right True -> return ()
  where
    daemonInfoLines = infoLines ++ maybe [] (\t -> ["target: " ++ t]) mtarget
    -- 'False' iff the live epoch was refused before the loop started.
    go = do
      hSetBuffering stdin LineBuffering
      hSetBuffering stdout LineBuffering
      -- daemon239: capture the loaded toolchain at startup and
      -- retain list+fingerprint for the loop's life; each boundary
      -- rediscovers and compares against them, never resealing
      -- the serving identity. See Note [daemon239 startup
      -- toolchain identity].
      artifactsE <- daemonToolchainArtifacts
      case artifactsE of
        Left e -> hPutStrLn stderr ("error: " ++ singleLine e) >> pure False
        Right artifacts -> do
          startupFpE <- liveDaemonEpochFor artifacts mtarget
          case startupFpE >>= newWarmCache of
            Left e -> hPutStrLn stderr ("error: " ++ singleLine e) >> pure False
            Right seeded -> case startupFpE of
              Left _e -> pure False
              Right startupFp -> loop artifacts startupFp seeded
    loop artifacts startupFp cache = do
      done <- isEOF
      if done
        then pure True
        else do
          line <- hGetLine stdin
          case line of
            "quit" -> pure True
            "exit" -> pure True
            "version" -> putStrLn ghcdVersion >> loop artifacts startupFp cache
            "health" -> putStrLn ghcdHealth >> loop artifacts startupFp cache
            "ping" -> putStrLn "pong" >> loop artifacts startupFp cache
            "epoch" -> do
              -- Report the retained startup identity, but refuse
              -- to claim it if the rediscovered toolchain set or
              -- its digest drifted from startup (no reseal). See
              -- Note [daemon239 startup toolchain identity].
              liveFpE <- checkLiveDaemonEpoch artifacts startupFp mtarget
              case liveFpE of
                Right fp | fp == startupFp ->
                  putStrLn ("epoch: " ++ startupFp) >> loop artifacts startupFp cache
                Right _fp ->
                  putStrLn (singleLine "error: daemon epoch refused: toolchain drift since startup; restart the daemon") >> loop artifacts startupFp cache
                Left e -> putStrLn (singleLine ("error: " ++ e)) >> loop artifacts startupFp cache
            "info" -> mapM_ putStrLn daemonInfoLines >> loop artifacts startupFp cache
            "" -> loop artifacts startupFp cache
            _other -> case words line of
              ("compile" : files) -> do
                -- See Note [Warm daemon capture stays in-process].
                -- Scratch setup and cleanup can fail outside runGhc.
                -- Keep the last cache on I/O failure. Stream errors
                -- and asynchronous exceptions remain loop-level.
                result <- try (warmCompile artifacts startupFp mtarget files cache)
                  :: IO (Either IOException ([String], WarmCache))
                case result of
                  Left _ -> do
                    putStrLn "error: compile failed: compiler I/O error"
                    loop artifacts startupFp cache
                  Right (replies, cache') -> do
                    mapM_ putStrLn replies
                    loop artifacts startupFp cache'
              _bad -> putStrLn "error: unknown command" >> loop artifacts startupFp cache

-- Note [W293-g06 refusal echo hygiene]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008 (log/plaintext hygiene): refusal and daemon error
-- replies are one line per message on stderr/stdout, so attacker-
-- controlled bytes must never ride along raw. 'resolveBackends'
-- renders operands with 'show' (escaped, quoted), and 'singleLine'
-- strips every C0/DEL/C1 control from the first line -- a carriage
-- return or escape inside an otherwise single line (e.g. in a file
-- path inside a read failure) must not forge reply lines or terminal
-- sequences. See Note [W293-g06 refusal echo hygiene].

-- | One-line, control-free rendering of a failure (daemon replies
-- are one per line). See Note [W293-g06 refusal echo hygiene].
singleLine :: String -> String
singleLine s = filter printable (case lines s of
  (l : _ls) -> l
  [] -> "")
  where
    printable c = let n = ord c in 32 <= n && (n < 127 || 159 < n)

-- | Interface rows for warm-cache ABI fingerprints: signature lines
-- (@name :: sig@, whitespace-normalised) plus top-level binder names,
-- each tagged with its export status from the module header's export
-- list (all binders exported when the header has none). Body text
-- never enters a row, so a body-only edit is 'abiFingerprint'-equal.
-- See Note [Warm recompile cache] in 'DaemonWarmCache'.
ifaceRowsOf :: String -> [(String, Maybe String, Bool)]
ifaceRowsOf src = sigRows ++ binderRows
  where
    srcLines = map unBird (lines src)
    isIdent c = isLower c || isUpper c || isDigit c || c == '_' || c == '\''
    identOf w = takeWhile isIdent w
    startsIdent n = case n of
      (c : _cs) -> isLower c || c == '_'
      [] -> False
    exported n = case exportNames of
      Just ns -> n `elem` ns
      Nothing -> True
    exportNames = case [l | l <- srcLines, ("module" : _r) <- [words (trimBoth l)]] of
      (l : _ls)
        | '(' `elem` l ->
            Just [ identOf (trimBoth chunk)
                 | chunk <- splitComma (insideParen l)
                 , not (null (trimBoth chunk))
                 ]
      _other -> Nothing
    insideParen s = case dropWhile (/= '(') s of
      ('(' : rest) -> takeWhile (/= ')') rest
      _none -> ""
    splitComma [] = []
    splitComma s = let (a, rest) = break (== ',') s
                   in trimBoth a : case rest of
                     (_c : more) -> splitComma more
                     [] -> []
    sigRows =
      [ (n, Just (unwords rest), exported n)
      | l <- srcLines
      , (w : "::" : rest) <- [words (trimBoth l)]
      , let n = identOf w
      , startsIdent n
      ]
    sigNames = [n | (n, _s, _e) <- sigRows]
    colZero [] = False
    colZero (c : _cs) = not (isSpace c)
    binderRows =
      [ (n, Nothing, exported n)
      | l <- srcLines
      , (w : _ws) <- [words l]
      , colZero l
      , let n = identOf w
      , startsIdent n
      , n `notElem` sigNames
      , n `notElem` keywords
      , '=' `elem` l
      , not ("::" `isInfixOf` l)
      ]
    keywords = ["module", "import", "data", "type", "newtype", "class",
                "instance", "deriving", "foreign", "infix", "infixl",
                "infixr", "let", "where", "case", "if", "do"]

-- | @compile FILE...@: discover the home-module graph, plan the warm
-- recompile against the sealed cache, really compile the dirty
-- closure in-process (JVM jar) and only then advance the cache. Any
-- failure replies one @error:@ line and retains the old cache.
-- See Note [Warm recompile cache] in 'DaemonWarmCache'.
warmCompile :: [(String, FilePath)] -> String -> Maybe String -> [FilePath] -> WarmCache -> IO ([String], WarmCache)
warmCompile _artifacts _startupFp _mtarget [] cache =
  pure (["error: compile needs at least one input file"], cache)
warmCompile artifacts startupFp mtarget files cache = do
  let searchDirs = dedupDirs (map takeDirectory files ++ ["."])
  discovered <- discoverMakeGraph searchDirs files
  case discovered of
    Left e -> pure ([singleLine ("error: " ++ e)], cache)
    Right (topo, byName) -> do
      -- See Note [Haskell source bytes reach GHC undecoded].
      raws <- mapM (\i -> (\b -> (i, b)) <$> readSourceBytes (modPath i)) topo
      case [e | (_i, Left e) <- raws] of
        (e : _es) -> pure ([singleLine ("error: " ++ e)], cache)
        [] -> finishWarm topo byName [b | (_i, Right b) <- raws] cache
  where
    readSourceBytes path = do
      r <- try (B.readFile path) :: IO (Either SomeException B.ByteString)
      pure $ case r of
        Left e -> Left ("cannot read " ++ path ++ ": " ++ show e)
        Right bs -> Right bs
    finishWarm topo byName raws oldCache = do
      let entries =
            [ (modName i, abiFingerprint (ifaceRowsOf (sourceHintText bs)), sourceContentKey bs)
            | (i, bs) <- zip topo raws
            ]
          graph = buildModGraph
            [ (modName i, filter (`Map.member` byName) (modImports i))
            | i <- topo
            ]
          seal = warmCacheQuery oldCache
      -- daemon239: rediscover the artifact set, compare its
      -- @(role, path)@ list and digest with the retained startup
      -- list/fingerprint, and refuse on any drift -- before
      -- planning or compiling, and never reseal. The resident
      -- process keeps running the code it loaded at startup;
      -- recovery is a restart. A duplicate-entry or
      -- stale-generation plan likewise refuses and retains the
      -- old cache. See Note [daemon239 startup toolchain identity].
      liveFpE <- checkLiveDaemonEpoch artifacts startupFp mtarget
      case liveFpE of
        -- Unreadable artifact (W289-g08): refuse this compile and
        -- retain the old cache; never plan under a placeholder epoch.
        Left e -> pure ([singleLine ("error: " ++ e)], oldCache)
        Right liveFp | liveFp /= startupFp ->
          pure ([singleLine "error: daemon epoch refused: toolchain drift since startup; restart the daemon"], oldCache)
        Right liveFp ->
          case checkWarmCacheEpochQ oldCache liveFp seal of
            Left e -> pure ([singleLine ("error: " ++ e)], oldCache)
            Right () ->
              case planWarmRecompileForEpochQG (warmCacheGeneration oldCache)
                       False liveFp seal graph oldCache entries of
                Left e -> pure ([singleLine ("error: " ++ e)], oldCache)
                Right (dirty, cached, planned) -> finishPlanned dirty cached planned
      where
        donePlanned dirty cached planned =
          (["compiled: " ++ fmtShown dirty, "cached: " ++ fmtShown cached], planned)
        fmtShown xs = if null xs then "-" else intercalate "," xs
        finishPlanned dirty cached planned
          | null dirty = pure (donePlanned dirty cached planned)
          | otherwise = do
          let depClosure = goDep Set.empty dirty
              goDep seen [] = seen
              goDep seen (n : ns)
                | n `Set.member` seen = goDep seen ns
                | otherwise = case Map.lookup n byName of
                    Nothing -> goDep (Set.insert n seen) ns
                    Just info -> goDep (Set.insert n seen) (modImports info ++ ns)
              compileMods0 = [i | i <- topo, modName i `Set.member` depClosure]
              srcOf = Map.fromList [(modName i, sourceHintText bs) | (i, bs) <- zip topo raws]
              hasEntry ms = any (\i -> case Map.lookup (modName i) srcOf of
                                         Just txt -> let ns = [n | (n, _s, _e) <- ifaceRowsOf txt]
                                                     in "entry" `elem` ns || "main" `elem` ns
                                         Nothing -> False) ms
              -- A dirty subset without the entry module cannot link a
              -- jar (entry arity); compile the full graph then, while
              -- the reported sets stay the planner's cached/compiled.
              compileMods = if hasEntry compileMods0 || not (hasEntry topo)
                            then compileMods0 else topo
          -- Library failure callback only (see Note [Warm daemon
          -- capture stays in-process]): a reported GHC failure returns
          -- 'Left' below instead of exiting this resident daemon.
          loaded <- loadInputsWith (const (pure ())) defaultCompileCfg (map modPath compileMods) (targetProfile TargetJvmJar)
          case loaded of
            Left e -> pure ([singleLine ("error: compile failed: " ++ e)], oldCache)
            Right modules -> do
              let entry = pickMakeEntry False "main" modules
                  opts = PipelineOpts entry [TargetJvmJar] False True
              case compileModulesToTargets opts modules of
                Left e -> pure ([singleLine ("error: compile failed: " ++ e)], oldCache)
                Right _arts -> pure (donePlanned dirty cached planned)

-- ------------------------------------------------------------ LSP

-- | Resident Content-Length-framed LSP loop over the real 'handleJson'
-- handler. See Note [Unified CLI dispatch].
serveLsp :: IO ()
serveLsp = do
  hSetBuffering stdin NoBuffering
  hSetBuffering stdout NoBuffering
  loop (newServer "" [] [] [] [])
  where
    loop srv = do
      mframe <- readFrameLsp
      case mframe of
        Nothing -> return ()
        Just (Left errOut) -> do
          _ok <- tryEmitLsp errOut
          return ()
        Just (Right body) -> do
          let (srv2, outs) = handleJson srv body
          ok <- tryEmitAll outs
          if ok && not (isExitRequest body)
            then loop srv2
            else return ()
    tryEmitAll [] = return True
    tryEmitAll (o : os) = do
      ok <- tryEmitLsp o
      if ok then tryEmitAll os else return False

-- | Emit one framed LSP response; 'False' when the pipe is gone.
tryEmitLsp :: String -> IO Bool
tryEmitLsp out = do
  r <- try (do
    B.hPut stdout (encodeFrameLsp (B8.pack out))
    hFlush stdout) :: IO (Either SomeException ())
  case r of
    Left _e -> return False
    Right () -> return True

-- | Frame a body with its byte length.
encodeFrameLsp :: B.ByteString -> B.ByteString
encodeFrameLsp body = B.concat
  [ B8.pack "Content-Length: "
  , B8.pack (show (B.length body))
  , B8.pack "\r\n\r\n"
  , body
  ]

-- | Largest accepted @Content-Length@ (64 MiB, shared by the @--lsp@
-- and @--dap@ stdio loops): a larger declaration is a framing
-- violation, so a hostile header can never drive an unbounded 'B.hGet'
-- allocation past the @-M@ heap bound. Well-formed control traffic
-- (whole-document @didOpen@ bodies included) stays orders of
-- magnitude below this cap.
-- See Note [Unified CLI dispatch].
maxFrameBytes :: Int
maxFrameBytes = 64 * 1024 * 1024

-- | Digit-word test for the total decimal header parser below.
isDigitW :: Word8 -> Bool
isDigitW w = w >= 48 && w <= 57

-- | One framed JSON-RPC parse error body (id is null: no id survived).
frameErr :: String -> String
frameErr msg =
  "{\"jsonrpc\":\"2.0\",\"id\":null,\"error\":{\"code\":-32700,\"message\":\""
  ++ msg ++ "\"}}"

-- | Read one framed body. 'Nothing' is a clean EOF at a frame
-- boundary; @Just (Left _)@ is a framing violation (one error frame
-- is emitted and the loop terminates); @Just (Right _)@ is a body.
-- See Note [Unified CLI dispatch].
readFrameLsp :: IO (Maybe (Either String String))
readFrameLsp = do
  hdr <- try readHdr :: IO (Either SomeException (Maybe (Either String Int)))
  case hdr of
    Left _e -> return Nothing
    Right Nothing -> return Nothing
    Right (Just (Left e)) -> return (Just (Left e))
    Right (Just (Right n)) -> do
      body <- try (B.hGet stdin n) :: IO (Either SomeException B.ByteString)
      case body of
        Left _e2 -> return Nothing
        Right bs
          | B.length bs < n -> return (Just (Left (frameErr "short body")))
          | otherwise -> return (Just (Right (B8.unpack bs)))
  where
    readHdr :: IO (Maybe (Either String Int))
    readHdr = go []
      where
        go acc = do
          done <- isEOF
          if done
            then return Nothing
            else do
              line <- B8.hGetLine stdin
              let stripped = stripCR line
              if B.null stripped
                then return (Just (contentLengthOf acc))
                else go (stripped : acc)
    contentLengthOf :: [B.ByteString] -> Either String Int
    contentLengthOf hs = case [n | Just n <- map parseCL hs] of
      (n : _) -> Right n
      [] -> Left (frameErr "missing Content-Length")
    -- Total decimal header value: leading whitespace, digits, then
    -- trailing spaces only (no signs, no wrapping 'readInt' overflow,
    -- no trailing garbage), bounded by 'maxFrameBytes' so a hostile
    -- header refuses instead of driving an unbounded 'B.hGet'.
    -- See Note [Unified CLI dispatch].
    parseCL :: B.ByteString -> Maybe Int
    parseCL line =
      case stripPrefixCI clPrefix line of
        Nothing -> Nothing
        Just rest ->
          let (digs, trail) = B.span isDigitW (dropSpaces rest)
          in if B.null digs || not (B.all (== 32) trail)
             then Nothing
             else case reads (B8.unpack digs) :: [(Integer, String)] of
               [(n, "")] | n <= fromIntegral maxFrameBytes -> Just (fromIntegral n)
               _other -> Nothing
    clPrefix = B8.pack "Content-Length:"
    dropSpaces bs = case B.uncons bs of
      Just (w, rest) | w == 32 || w == 9 -> dropSpaces rest
      _otherwise -> bs

-- | Drop one trailing carriage return, so @Content-Length: 3\\r\\n@
-- headers compare without it.
stripCR :: B.ByteString -> B.ByteString
stripCR bs = case B.unsnoc bs of
  Just (ini, w) | w == 13 -> ini
  _otherwise -> bs

-- | Case-insensitive byte-prefix strip (header field names are
-- case-insensitive; the DAP loop keeps its exact historical match).
stripPrefixCI :: B.ByteString -> B.ByteString -> Maybe B.ByteString
stripPrefixCI pre bs
  | B.length bs < B.length pre = Nothing
  | B.map toLower (B.take (B.length pre) bs) == B.map toLower pre =
      Just (B.drop (B.length pre) bs)
  | otherwise = Nothing
  where
    toLower w | w >= 65 && w <= 90 = w + 32
              | otherwise = w

-- ------------------------------------------------------------ DAP

-- | Resident Content-Length-framed DAP loop using the real codec and the
-- real engine 'dispatch' for @threads@; @initialize@ gets capabilities.
-- See Note [Unified CLI dispatch].
serveDap :: IO ()
serveDap = do
  hSetBuffering stdin NoBuffering
  hSetBuffering stdout NoBuffering
  loop emptySession
  where
    loop sess = do
      mbody <- readFrameDap
      case mbody of
        Nothing -> return ()
        Just (Left errMsg) -> do
          _ok <- tryEmit (respEnvelope False (DapJson.JStr errMsg))
          return ()
        Just (Right body) ->
          case DapJson.parseJson body of
            Left _e -> do
              ok <- tryEmit (respEnvelope False (DapJson.JStr "parse error"))
              if ok then loop sess else return ()
            Right req -> do
              let (sess2, resp) = answerDap sess req
              ok <- tryEmit (dapWire resp)
              if ok then loop sess2 else return ()
    tryEmit payload = do
      r <- try (do
        B.hPut stdout (encodeFrame (DapJson.renderJson payload))
        hFlush stdout) :: IO (Either SomeException ())
      case r of
        Left _e -> return False
        Right () -> return True

-- | Read one framed body: header lines up to the blank terminator, then
-- the declared byte count. 'Nothing' is a clean EOF at a frame
-- boundary; @Just (Left _)@ is a framing violation (one error
-- envelope is emitted and the loop terminates); @Just (Right _)@ is a
-- body. See Note [Unified CLI dispatch].
readFrameDap :: IO (Maybe (Either String B.ByteString))
readFrameDap = do
  hdr <- try readHdr :: IO (Either SomeException (Maybe (Either String Int)))
  case hdr of
    Left _e -> return Nothing
    Right Nothing -> return Nothing
    Right (Just (Left e)) -> return (Just (Left e))
    Right (Just (Right n)) -> do
      body <- try (B.hGet stdin n) :: IO (Either SomeException B.ByteString)
      case body of
        Left _e2 -> return Nothing
        Right bs
          | B.length bs < n -> return (Just (Left "short body"))
          | otherwise -> return (Just (Right bs))
  where
    readHdr :: IO (Maybe (Either String Int))
    readHdr = go []
      where
        go acc = do
          done <- isEOF
          if done
            then return Nothing
            else do
              line <- B8.hGetLine stdin
              if line == B.pack [13] || B.null line
                then return (Just (contentLengthOf acc))
                else go (stripCR line : acc)
    contentLengthOf :: [B.ByteString] -> Either String Int
    contentLengthOf hs = case [ n | Just n <- map parseCL hs ] of
      (n : _) -> Right n
      [] -> Left "missing Content-Length"
    -- Total decimal header value: leading whitespace, digits, then
    -- trailing spaces only (no signs, no wrapping 'readInt' overflow,
    -- no trailing garbage), bounded by 'maxFrameBytes' so a hostile
    -- header refuses instead of driving an unbounded 'B.hGet'.
    -- Header lines carry 'stripCR' so the strict trailing check still
    -- accepts the standard @\r@ terminator. See Note [Unified CLI
    -- dispatch].
    parseCL :: B.ByteString -> Maybe Int
    parseCL line =
      case B.stripPrefix clPrefix line of
        Nothing -> Nothing
        Just rest ->
          let (digs, trail) = B.span isDigitW (dropSpaces rest)
          in if B.null digs || not (B.all (== 32) trail)
             then Nothing
             else case reads (B8.unpack digs) :: [(Integer, String)] of
               [(n, "")] | n <= fromIntegral maxFrameBytes -> Just (fromIntegral n)
               _other -> Nothing
    clPrefix = B.pack (map (fromIntegral . fromEnum) "Content-Length:")
    dropSpaces bs = case B.uncons bs of
      Just (w, rest) | w == 32 || w == 9 -> dropSpaces rest
      _otherwise -> bs

-- | Command of a DAP request object: the DAP wire names it @command@,
-- with @method@ accepted as an alias for JSON-RPC-shaped probes.
dapMethod :: Json -> Maybe String
dapMethod (DapJson.JObj kvs) = case lookup "command" kvs of
  Just (DapJson.JStr m) -> Just m
  Just _nonStr -> Nothing
  Nothing -> case lookup "method" kvs of
    Just (DapJson.JStr m) -> Just m
    Just _nonStr -> Nothing
    Nothing -> Nothing
dapMethod (DapJson.JArr _) = Nothing
dapMethod (DapJson.JStr _) = Nothing
dapMethod (DapJson.JNum _) = Nothing
dapMethod (DapJson.JDouble _) = Nothing
dapMethod (DapJson.JBool _) = Nothing
dapMethod DapJson.JNull = Nothing

-- | Object fields of a value: the empty list for non-objects (total,
-- so every argument lookup below stays total on mistyped envelopes).
objFields :: Json -> [(String, Json)]
objFields (DapJson.JObj kvs) = kvs
objFields (DapJson.JArr _) = []
objFields (DapJson.JStr _) = []
objFields (DapJson.JNum _) = []
objFields (DapJson.JDouble _) = []
objFields (DapJson.JBool _) = []
objFields DapJson.JNull = []

-- | The argument object of a DAP request: @arguments@, falling back to
-- @params@ for JSON-RPC-shaped probes, then to the top-level object
-- itself so bare @{"command": ...}@ probes keep working. A mistyped
-- @arguments@ block reads as the empty object (fail-closed per field).
reqArgs :: Json -> [(String, Json)]
reqArgs req = case lookup "arguments" (objFields req) of
  Just (DapJson.JObj kvs) -> kvs
  Just _nonObj -> []
  Nothing -> case lookup "params" (objFields req) of
    Just (DapJson.JObj kvs) -> kvs
    Just _nonObj -> []
    Nothing -> objFields req

-- | Total JSON number to 'Int': fractions and out-of-range magnitudes
-- refuse ('Nothing') instead of truncating.
asInt :: Json -> Maybe Int
asInt (DapJson.JNum n)
  | n >= fromIntegral (minBound :: Int)
      && n <= fromIntegral (maxBound :: Int) = Just (fromIntegral n)
  | otherwise = Nothing
asInt (DapJson.JDouble _) = Nothing
asInt (DapJson.JStr _) = Nothing
asInt (DapJson.JBool _) = Nothing
asInt (DapJson.JArr _) = Nothing
asInt (DapJson.JObj _) = Nothing
asInt DapJson.JNull = Nothing

-- | One integer argument (total: missing or mistyped is 'Nothing').
argInt :: [(String, Json)] -> String -> Maybe Int
argInt kvs key = case lookup key kvs of
  Just v -> asInt v
  Nothing -> Nothing

-- | The addressed thread: an absent @threadId@ addresses the single live
-- thread 1 (still @unknown thread 1@ when nothing is parked); a present
-- but non-integer @threadId@ refuses fail-closed.
-- See Note [DAP live session] (in GhcdDapEngine).
threadArg :: [(String, Json)] -> Either String ThreadId
threadArg kvs = case lookup "threadId" kvs of
  Nothing -> Right 1
  Just v -> case asInt v of
    Just tid -> Right tid
    Nothing -> Left "bad threadId"

-- | Whether an @evaluate@ forces in place: an explicit @forceInPlace@
-- boolean, or a @repl@ context (the explicit user-gesture analogue);
-- @watch@/@hover@ and missing contexts peek without forcing.
forceArg :: [(String, Json)] -> Bool
forceArg kvs = case lookup "forceInPlace" kvs of
  Just (DapJson.JBool b) -> b
  Just _nonBool -> False
  Nothing -> case lookup "context" kvs of
    Just (DapJson.JStr ctx) -> ctx == "repl"
    Just _nonStr -> False
    Nothing -> False

-- | Breakpoint lines: VS Code @breakpoints: [{line}]@ (bare numbers
-- accepted) or the simple @lines: [...]@ shape. Total: unparseable
-- entries are skipped; a wholly missing list is @[]@ (clear).
bpLines :: [(String, Json)] -> [Int]
bpLines kvs = case lookup "breakpoints" kvs of
  Just (DapJson.JArr xs) -> concatMap bpLine xs
  Just _nonArr -> simpleLines kvs
  Nothing -> simpleLines kvs
  where
    simpleLines kvs2 = case lookup "lines" kvs2 of
      Just (DapJson.JArr ys) -> concatMap numLine ys
      Just _nonArr -> []
      Nothing -> []
    bpLine (DapJson.JObj fs) = case lookup "line" fs of
      Just v -> case asInt v of
        Just l -> [l]
        Nothing -> []
      Nothing -> []
    bpLine v = numLine v
    numLine v = case asInt v of
      Just l -> [l]
      Nothing -> []

-- | Per-breakpoint gates of a @setBreakpoints@ request: @(line,
-- condition, hitCount)@ triples in request order for entries naming a
-- valid line. Conditions are validated fail-closed ('condExprOf',
-- 'hitOf'): a mistyped or empty condition, or a malformed hit count,
-- refuses the whole request with the session untouched. Entries
-- without a valid line are skipped exactly like 'bpLines' skips
-- them, so historical leniency on bare line lists is unchanged.
-- See Note [DAP pause and conditional breakpoints] (in
-- GhcdDapEngine) and See Note [Unified CLI dispatch].
bpConds :: [(String, Json)] -> Either String [(Int, Maybe String, Maybe Int)]
bpConds kvs = case lookup "breakpoints" kvs of
  Just (DapJson.JArr xs) -> fmap concat (mapM one xs)
  Just _nonArr -> Right []
  Nothing -> Right []
  where
    one (DapJson.JObj fs) = case lookup "line" fs >>= asInt of
      Nothing -> Right []
      Just l -> case lookup "condition" fs of
        Just (DapJson.JStr "") ->
          Left "bad condition: empty condition"
        _other -> case condExprOf fs of
          Left msg -> Left msg
          Right expr -> case hitOf fs of
            Left msg -> Left msg
            Right hit
              | null expr && hit == Nothing -> Right []
              | null expr -> Right [(l, Nothing, hit)]
              | otherwise -> Right [(l, Just expr, hit)]
    one _bare = Right []

-- | Record one validated gate (total: entries without a gate are
-- unchanged; validated entries cannot fail). See Note [Unified CLI
-- dispatch].
applyCondBp :: String -> Session -> (Int, Maybe String, Maybe Int) -> Session
applyCondBp file sess (l, me, mh) = case (me, mh) of
  (Nothing, Nothing) -> sess
  _gated -> case dispatch sess (ReqSetCondBp file l (maybe "" id me) mh) of
    (sess2, RespOk _body) -> sess2
    (sess2, RespError _msg) -> sess2

-- | Apply validated gates left to right (total strict recursion over
-- the gate list; replaces the qualified strict fold). See Note
-- [Unified CLI dispatch].
applyCondBps :: String -> Session -> [(Int, Maybe String, Maybe Int)] -> Session
applyCondBps _file sess [] = sess
applyCondBps file sess (c : cs) =
  let sess' = applyCondBp file sess c
  in sess' `seq` applyCondBps file sess' cs

-- | A @condition@ field: absent is @""@ (no gate), a string is the
-- gate, anything else refuses fail-closed. See Note [Unified CLI
-- dispatch].
condExprOf :: [(String, Json)] -> Either String String
condExprOf kvs = case lookup "condition" kvs of
  Nothing -> Right ""
  Just (DapJson.JStr s) -> Right s
  Just _nonStr -> Left "bad condition: condition must be a string"

-- | A @hitCondition@ field: absent is 'Nothing', a positive-integer
-- string is the gate, anything else refuses fail-closed. See Note
-- [Unified CLI dispatch].
hitOf :: [(String, Json)] -> Either String (Maybe Int)
hitOf kvs = case lookup "hitCondition" kvs of
  Nothing -> Right Nothing
  Just (DapJson.JStr s) -> case readPos s of
    Just n -> Right (Just n)
    Nothing -> Left ("bad hitCondition: " ++ s)
  Just _nonStr -> Left "bad hitCondition: hitCondition must be a string"

-- | Non-negative decimal to a positive 'Int': total, no overflow (the
-- magnitude check precedes the conversion). See Note [Unified CLI
-- dispatch].
readPos :: String -> Maybe Int
readPos s = case reads s :: [(Integer, String)] of
  [(n, "")]
    | n >= 1 && n <= fromIntegral (maxBound :: Int) -> Just (fromIntegral n)
    | otherwise -> Nothing
  _noParse -> Nothing

-- | Exception-break filters of a @setExceptionBreakpoints@ request:
-- the @filters@ string array. Missing or mistyped arrays refuse
-- fail-closed; unknown names are refused by 'dispatch' with the
-- session untouched. See Note [Unified CLI dispatch].
excFiltersOf :: [(String, Json)] -> Either String [String]
excFiltersOf kvs = case lookup "filters" kvs of
  Nothing -> Left "missing filters"
  Just (DapJson.JArr xs) -> mapM strOf xs
  Just _nonArr -> Left "bad filters: filters must be a string array"
  where
    strOf (DapJson.JStr s) = Right s
    strOf _badFilter = Left "bad filters: filters must be a string array"

-- | Exception options of a @setExceptionBreakpoints@ request:
-- @(filter, path)@ pairs. Malformed shapes refuse fail-closed;
-- unknown filters and empty paths are refused by 'dispatch'.
-- See Note [Unified CLI dispatch].
excOptionsOf :: [(String, Json)] -> Either String [(String, String)]
excOptionsOf kvs = case lookup "exceptionOptions" kvs of
  Nothing -> Right []
  Just (DapJson.JArr xs) -> mapM optOf xs
  Just _nonArr ->
    Left "malformed expression: exceptionOptions must be an array"
  where
    optOf (DapJson.JObj fs) =
      case (lookup "filter" fs, lookup "path" fs) of
        (Just (DapJson.JStr f), Just (DapJson.JStr p)) -> Right (f, p)
        (Just (DapJson.JStr f), Nothing) -> Right (f, "")
        _badOption ->
          Left "malformed expression: exceptionOptions need filter/path strings"
    optOf _badOption =
      Left "malformed expression: exceptionOptions need filter/path strings"

-- | Data breakpoints of a @setDataBreakpoints@ request:
-- @(reference, accessType)@ pairs. Malformed shapes refuse
-- fail-closed; unknown references and access types are refused by
-- 'dispatch' with the session untouched.
-- See Note [Unified CLI dispatch].
dataBpsOf :: [(String, Json)] -> Either String [(Int, String)]
dataBpsOf kvs = case lookup "breakpoints" kvs of
  Nothing -> Left "missing breakpoints"
  Just (DapJson.JArr xs) -> mapM one xs
  Just _nonArr ->
    Left "malformed expression: breakpoints must be an array"
  where
    one (DapJson.JObj fs) =
      case (lookup "dataId" fs, lookup "accessType" fs) of
        (Just didJ, Just (DapJson.JStr a)) -> case dataIdOf didJ of
          Just r -> Right (r, a)
          Nothing ->
            Left "malformed expression: dataId must be an integer"
        _badBp ->
          Left "malformed expression: breakpoints need dataId/accessType"
    one _badBp =
      Left "malformed expression: breakpoints need dataId/accessType"
    dataIdOf (DapJson.JNum n)
      | n >= fromIntegral (minBound :: Int)
          && n <= fromIntegral (maxBound :: Int) = Just (fromIntegral n)
      | otherwise = Nothing
    dataIdOf (DapJson.JStr s) = case reads s of
      [(n, "")] -> Just (n :: Int)
      _noParse -> Nothing
    dataIdOf _nonId = Nothing

-- | A posted function inventory for @hotSwapDiff@: an array of
-- @{function, file, startLine, endLine}@ objects with non-empty
-- names and a valid @1 <= startLine <= endLine@ span. A missing or
-- mistyped array refuses fail-closed; unparseable entries refuse the
-- whole inventory (no partial diffs). See Note [Unified CLI
-- dispatch].
fnInvOf :: [(String, Json)] -> String -> Either String [(String, String, Int, Int)]
fnInvOf kvs key = case lookup key kvs of
  Nothing -> Left ("missing " ++ key)
  Just (DapJson.JArr xs) -> mapM one xs
  Just _nonArr -> Left ("bad " ++ key ++ ": " ++ key ++ " must be an array")
  where
    one (DapJson.JObj fs) =
      case (lookup "function" fs, lookup "file" fs,
            lookup "startLine" fs >>= asInt,
            lookup "endLine" fs >>= asInt) of
        (Just (DapJson.JStr fn), Just (DapJson.JStr f),
         Just s, Just e)
          | not (null fn) && not (null f) && s >= 1 && s <= e ->
              Right (fn, f, s, e)
        _badEntry ->
          Left ("bad " ++ key ++ ": entries need function/file/startLine/endLine")
    one _badEntry =
      Left ("bad " ++ key ++ ": entries need function/file/startLine/endLine")

-- | A @hitCondition@ logpoint threshold: absent is @""@ (no gate),
-- a string is the gate, anything else refuses fail-closed. The
-- numeric validation lives in 'dispatch'. See Note [Unified CLI
-- dispatch].
hitStrOf :: [(String, Json)] -> Either String String
hitStrOf kvs = case lookup "hitCondition" kvs of
  Nothing -> Right ""
  Just (DapJson.JStr s) -> Right s
  Just _nonStr ->
    Left "malformed expression: hitCondition must be a string"

-- | Breakpoint source: VS Code @source: {path|name}@ (or a bare string)
-- or the simple @file@/@path@ shapes. Total: 'Nothing' refuses
-- fail-closed (@missing source@); empty strings never name a file.
bpSource :: [(String, Json)] -> Maybe String
bpSource kvs = case lookup "source" kvs of
  Just (DapJson.JObj fs) -> case lookup "path" fs of
    Just (DapJson.JStr p) | not (null p) -> Just p
    Just _nonPath -> namedSource fs
    Nothing -> namedSource fs
  Just (DapJson.JStr s) | not (null s) -> Just s
  Just _nonObj -> simpleSource kvs
  Nothing -> simpleSource kvs
  where
    namedSource fs = case lookup "name" fs of
      Just (DapJson.JStr n) | not (null n) -> Just n
      Just _nonName -> simpleSource kvs
      Nothing -> simpleSource kvs
    simpleSource kvs2 = case lookup "file" kvs2 of
      Just (DapJson.JStr f) | not (null f) -> Just f
      Just _nonFile -> pathOf kvs2
      Nothing -> pathOf kvs2
    pathOf kvs3 = case lookup "path" kvs3 of
      Just (DapJson.JStr p) | not (null p) -> Just p
      Just _nonPath -> Nothing
      Nothing -> Nothing

-- | Answer one parsed DAP request against the live session.
-- See Note [DAP live session] (in GhcdDapEngine): the session threads
-- through every request, so one framed pipe drives pause
-- (@setBreakpoints@ parks the live fiber, @pause@ records it) ->
-- inspect (@threads@, @stackTrace@, @scopes@, @variables@,
-- @evaluate@, plus the @inspectPaused@/@tsoState@/@costTrace@
-- observers and the Slice 16 @shadowInspect@ structured value
-- inspection) -> resume (@continue@, @next@, @stepIn@, @stepOut@,
-- @stepDemand@, @stepBack@, @reverseContinue@, @epochHistory@,
-- @toggleBreakpoint@), with hot-swap
-- generation tracking (@hotSwap@ installs, @syncBreakpoints@
-- rebinds at a matching generation or refuses stale), with per-breakpoint
-- @condition@\/@hitCondition@ gates validated by 'bpConds' and
-- evaluated by @checkCond@ (See Note [DAP pause and conditional
-- breakpoints] in GhcdDapEngine). Every argument lookup is total and
-- fail-closed: a missing or mistyped thread, frame, reference,
-- expression, source, line, condition or breakpoint list refuses
-- in-band with a stable message and leaves the session untouched.
-- See Note [Unified CLI dispatch].
answerDap :: Session -> Json -> (Session, DapResponse)
answerDap sess req = case dapMethod req of
  Just "initialize" ->
    (sess, RespOk (DapJson.JObj [("capabilities", DapJson.JObj
      [("supportsStepBack", DapJson.JBool True)
      , ("supportsEvaluateForHovers", DapJson.JBool True)
      , ("supportsRestartFrame", DapJson.JBool True)])]))
  Just "threads" -> dispatch sess ReqThreads
  Just "setBreakpoints" ->
    let args = reqArgs req
    in case bpSource args of
      Nothing -> (sess, RespError "missing source")
      Just file -> case bpConds args of
        Left msg -> (sess, RespError msg)
        Right conds ->
          let ls = bpLines args
          in case dispatch sess (ReqSetBreakpoints file ls) of
            (sess2, RespError msg) -> (sess2, RespError msg)
            (sess2, resp) ->
              let sess3 = applyCondBps file sess2 conds
              in (if null ls then sess3 else parkLiveThread sess3, resp)
  Just "setCondBp" ->
    let args = reqArgs req
    in case bpSource args of
      Nothing -> (sess, RespError "missing source")
      Just file -> case argInt args "line" of
        Nothing -> (sess, RespError "missing line")
        Just l -> case condExprOf args of
          Left msg -> (sess, RespError msg)
          Right expr -> case hitOf args of
            Left msg -> (sess, RespError msg)
            Right hit -> dispatch sess (ReqSetCondBp file l expr hit)
  Just "clearCondBp" ->
    let args = reqArgs req
    in case bpSource args of
      Nothing -> (sess, RespError "missing source")
      Just file -> case argInt args "line" of
        Nothing -> (sess, RespError "missing line")
        Just l -> dispatch sess (ReqClearCondBp file l)
  Just "checkCond" ->
    let args = reqArgs req
    in case threadArg args of
      Left msg -> (sess, RespError msg)
      Right tid -> case bpSource args of
        Nothing -> (sess, RespError "missing source")
        Just file -> case argInt args "line" of
          Nothing -> (sess, RespError "missing line")
          Just l -> dispatch sess (ReqCheckCond tid file l)
  Just "stackTrace" ->
    let args = reqArgs req
    in case threadArg args of
      Left msg -> (sess, RespError msg)
      Right tid -> dispatch sess (ReqStackTrace tid)
  Just "scopes" ->
    let args = reqArgs req
    in case (threadArg args, argInt args "frameId") of
      (Left msg, _) -> (sess, RespError msg)
      (_, Nothing) -> (sess, RespError "missing frameId")
      (Right tid, Just fid) -> dispatch sess (ReqScopes tid fid)
  Just "variables" ->
    let args = reqArgs req
    in case argInt args "variablesReference" of
      Nothing -> (sess, RespError "missing variablesReference")
      Just ref -> dispatch sess (ReqVariables ref)
  Just "evaluate" ->
    let args = reqArgs req
    in case lookup "expression" args of
      Just (DapJson.JStr expr) -> case threadArg args of
        Left msg -> (sess, RespError msg)
        Right tid -> case lookup "context" args of
          Just (DapJson.JStr "hover") -> case argInt args "frameId" of
            Nothing -> (sess, RespError "missing frameId")
            Just fid -> dispatch sess (ReqHoverEval tid fid expr)
          _otherwise -> dispatch sess (ReqEvaluate tid expr (forceArg args))
      Just _nonStr -> (sess, RespError "bad expression")
      Nothing -> (sess, RespError "missing expression")
  Just "restartFrame" ->
    let args = reqArgs req
    in case threadArg args of
      Left msg -> (sess, RespError msg)
      Right tid -> case argInt args "frameId" of
        Nothing -> (sess, RespError "missing frameId")
        Just fid -> case argInt args "snapshotDepth" of
          Nothing -> dispatch sess (ReqRestartFrame tid fid 0)
          Just known -> dispatch sess (ReqRestartFrame tid fid known)
  Just "continue" ->
    let args = reqArgs req
    in case threadArg args of
      Left msg -> (sess, RespError msg)
      Right tid -> dispatch sess (ReqContinue tid)
  Just "next" ->
    let args = reqArgs req
    in case threadArg args of
      Left msg -> (sess, RespError msg)
      Right tid -> dispatch sess (ReqNext tid)
  Just "stepIn" ->
    let args = reqArgs req
    in case threadArg args of
      Left msg -> (sess, RespError msg)
      Right tid -> dispatch sess (ReqStepIn tid)
  Just "stepOut" ->
    let args = reqArgs req
    in case threadArg args of
      Left msg -> (sess, RespError msg)
      Right tid -> dispatch sess (ReqStepOut tid)
  Just "stepDemand" ->
    let args = reqArgs req
    in case threadArg args of
      Left msg -> (sess, RespError msg)
      Right tid -> dispatch sess (ReqStepDemand tid)
  Just "stepBack" -> dispatch sess ReqStepBack
  Just "reverseContinue" -> dispatch sess ReqStepBack
  Just "epochHistory" -> dispatch sess ReqEpochHistory
  Just "toggleBreakpoint" ->
    let args = reqArgs req
    in case argInt args "infoId" of
      Nothing -> (sess, RespError "missing infoId")
      Just raw -> dispatch sess (ReqToggleBp raw)
  Just "inspectPaused" ->
    let args = reqArgs req
    in case threadArg args of
      Left msg -> (sess, RespError msg)
      Right tid -> dispatch sess (ReqInspectPaused tid)
  Just "tsoState" ->
    let args = reqArgs req
    in case threadArg args of
      Left msg -> (sess, RespError msg)
      Right tid -> dispatch sess (ReqTsoState tid)
  Just "costTrace" ->
    let args = reqArgs req
    in case threadArg args of
      Left msg -> (sess, RespError msg)
      Right tid -> dispatch sess (ReqCostTrace tid)
  Just "shadowInspect" ->
    let args = reqArgs req
    in case threadArg args of
      Left msg -> (sess, RespError msg)
      Right tid -> case argInt args "variablesReference" of
        Nothing -> (sess, RespError "missing variablesReference")
        Just ref -> case argInt args "fuel" of
          Nothing -> (sess, RespError "missing fuel")
          Just f -> dispatch sess (ReqShadowInspect tid ref f)
  Just "hotSwap" ->
    let args = reqArgs req
    in case argInt args "generation" of
      Nothing -> (sess, RespError "missing generation")
      Just g -> dispatch sess (ReqHotSwap g)
  Just "syncBreakpoints" ->
    let args = reqArgs req
    in case bpSource args of
      Nothing -> (sess, RespError "missing source")
      Just file -> case argInt args "generation" of
        Nothing -> (sess, RespError "missing generation")
        Just known -> dispatch sess (ReqSyncBreakpoints file (bpLines args) known)
  Just "setExceptionBreakpoints" ->
    let args = reqArgs req
    in case excFiltersOf args of
      Left msg -> (sess, RespError msg)
      Right filters -> case excOptionsOf args of
        Left msg -> (sess, RespError msg)
        Right opts -> dispatch sess (ReqSetExceptionBreakpoints filters opts)
  Just "dataBreakpointInfo" ->
    let args = reqArgs req
    in case argInt args "variablesReference" of
      Nothing -> (sess, RespError "missing variablesReference")
      Just ref -> dispatch sess (ReqDataBreakpointInfo ref)
  Just "setDataBreakpoints" ->
    let args = reqArgs req
    in case dataBpsOf args of
      Left msg -> (sess, RespError msg)
      Right pairs -> dispatch sess (ReqSetDataBreakpoints pairs)
  -- | @evalWatchpoint@: read-only conditional watchpoint evaluation
  -- over one heap data id at a pinned snapshot depth (Slice 21).
  -- Missing or mistyped arguments refuse fail-closed before any
  -- dispatch; see Note [Slice 21 conditional watchpoint
  -- evaluation] in GhcdDapEngine for the engine contract.
  Just "evalWatchpoint" ->
    let args = reqArgs req
    in case threadArg args of
      Left msg -> (sess, RespError msg)
      Right tid -> case argInt args "frameId" of
        Nothing -> (sess, RespError "missing frameId")
        Just fid -> case argInt args "dataId" of
          Nothing -> (sess, RespError "missing dataId")
          Just did -> case lookup "condition" args of
            Just (DapJson.JStr cond) -> case argInt args "snapshotDepth" of
              Nothing -> dispatch sess (ReqEvalWatchpoint tid fid did cond 0)
              Just known ->
                dispatch sess (ReqEvalWatchpoint tid fid did cond known)
            Just _nonStr -> (sess, RespError "bad condition")
            Nothing -> (sess, RespError "missing condition")
  Just "setLogpoint" ->
    let args = reqArgs req
    in case bpSource args of
      Nothing -> (sess, RespError "missing source")
      Just file -> case argInt args "line" of
        Nothing -> (sess, RespError "missing line")
        Just l -> case lookup "logMessage" args of
          Just (DapJson.JStr msg) -> case condExprOf args of
            Left errmsg -> (sess, RespError errmsg)
            Right cond -> case hitStrOf args of
              Left errmsg -> (sess, RespError errmsg)
              Right hit -> dispatch sess (ReqSetLogpoint file l msg cond hit)
          Just _nonStr ->
            (sess, RespError "malformed expression: logMessage must be a string")
          Nothing -> (sess, RespError "missing logMessage")
  Just "renameSymbol" ->
    let args = reqArgs req
    in case lookup "oldName" args of
      Just (DapJson.JStr old) -> case lookup "newName" args of
        Just (DapJson.JStr new) -> dispatch sess (ReqRenameSymbol old new)
        Just _nonStr -> (sess, RespError "bad newName")
        Nothing -> (sess, RespError "missing newName")
      Just _nonStr -> (sess, RespError "bad oldName")
      Nothing -> (sess, RespError "missing oldName")
  Just "hotSwapDiff" ->
    let args = reqArgs req
    in case argInt args "generation" of
      Nothing -> (sess, RespError "missing generation")
      Just known -> case fnInvOf args "oldFunctions" of
        Left msg -> (sess, RespError msg)
        Right oldFns -> case fnInvOf args "newFunctions" of
          Left msg -> (sess, RespError msg)
          Right newFns -> dispatch sess (ReqHotSwapDiff known oldFns newFns)
  Just "pause" ->
    let args = reqArgs req
    in case threadArg args of
      Left msg -> (sess, RespError msg)
      Right tid -> dispatch sess (ReqPause tid)
  -- | @launch@ (re)starts the model debuggee parked at entry
  -- (stop-on-entry), so a following @stackTrace@ observes live frames.
  Just "launch" ->
    (parkLiveThread sess, RespOk (DapJson.JObj [("launched", DapJson.JBool True)]))
  Just "disconnect" ->
    (emptySession, RespOk (DapJson.JObj [("disconnected", DapJson.JBool True)]))
  Just _unknown -> (sess, RespError "method not found")
  Nothing -> (sess, RespError "missing method")

-- | DAP wire envelope rendered through the real codec.
dapWire :: DapResponse -> Json
dapWire (RespOk payload) =
  DapJson.JObj [("success", DapJson.JBool True), ("body", payload)]
dapWire (RespError msg) =
  DapJson.JObj [("success", DapJson.JBool False), ("message", DapJson.JStr msg)]

-- | Protocol error envelope rendered through the real codec.
respEnvelope :: Bool -> Json -> Json
respEnvelope ok payload
  | ok = DapJson.JObj [("success", DapJson.JBool True), ("body", payload)]
  | otherwise = DapJson.JObj [("success", DapJson.JBool False), ("message", payload)]

-- ------------------------------------------------------------ MCP

-- | Install seed files as committed base epoch 0: real @.hs@ seeds load
-- through the real GHC parser, @.ws@ seeds through the workspace
-- parser (mirroring @GhcdMcpMain@; the reads are the operator's own
-- inputs, not speculation output). An unreadable seed is refused
-- fail-closed (one stderr line, nonzero exit) before any surface
-- starts: a lazy-IO throw must never escape as an uncaught exception.
initStore :: [FilePath] -> IO RpcEnv
initStore seeds = do
  store <- newStore
  texts <- mapM readSeed seeds
  let files = [(f, lines t) | (f, t) <- texts]
      (hsTexts, wsTexts) =
        partition (\p -> ".hs" `isSuffixOf` fst p) texts
      mWs = applySteps step Map.empty wsTexts
  -- No .hs seeds: skip the GHC session entirely. Opening one to load
  -- zero files derives libdir from the executable path, so a copied
  -- stage binary (stage1/stage2 farms) would fail startup spuriously.
  mHs <- if null hsTexts
    then pure Map.empty
    else do
      eHs <- loadHsWorkspace Nothing hsTexts
      case eHs of
        Left err -> do
          hPutStr stderr ("seed " ++ renderHsLoadError err)
          exitFailure
        Right ws -> pure (Map.fromList (hswDecls ws))
  let m0 = Map.union mWs mHs
  _ <- baseEpoch store files (Map.toList m0)
  pure (RpcEnv store)
  where
    step m (p, t) = insertPairs m (parseWorkspaceFile (WorkspaceFile p (lines t)) m)
    insertPairs acc [] = acc
    insertPairs acc ((k, v) : rest) =
      let acc' = Map.insert k v acc
      in acc' `seq` insertPairs acc' rest
    applySteps _step acc [] = acc
    applySteps go acc (x : xs) =
      let acc' = go acc x
      in acc' `seq` applySteps go acc' xs

-- | Strictly read one seed file. The length forces the lazy read, so a
-- missing or unreadable file raises here, inside 'try', and is
-- reported on stderr instead of escaping mid-serve as an uncaught
-- exception. See Note [Unified CLI dispatch].
readSeed :: FilePath -> IO (FilePath, String)
readSeed f = do
  et <- try (do t <- readFile f
                length t `seq` return t) :: IO (Either SomeException String)
  case et of
    Left e -> do
      hPutStrLn stderr ("ghcd: cannot read seed " ++ show f ++ ": " ++ show e)
      exitFailure
    Right t -> return (f, t)

-- | Resident newline-delimited MCP loop over the real dispatcher and a
-- real epoch store (base epoch 0 installed at startup).
-- See Note [Unified CLI dispatch].
serveMcp :: [FilePath] -> IO ()
serveMcp seeds = do
  hSetBuffering stdin LineBuffering
  hSetBuffering stdout LineBuffering
  env <- initStore seeds
  loop env
  where
    loop env = do
      mdone <- try isEOF :: IO (Either SomeException Bool)
      case mdone of
        Left _e -> return ()
        Right True -> return ()
        Right False -> do
          mline <- try (hGetLine stdin) :: IO (Either SomeException String)
          case mline of
            Left _e2 -> return ()
            Right line -> do
              reply <- try (answerMcp env line)
                :: IO (Either SomeException (Maybe JVal))
              case reply of
                Left _e3 -> return ()
                Right Nothing -> loop env
                Right (Just out) -> do
                  ok <- tryEmitLine (McpJson.renderJson out)
                  if ok then loop env else return ()
    tryEmitLine s = do
      r <- try (do
        hPutStr stdout (s ++ "\n")
        hFlush stdout) :: IO (Either SomeException ())
      case r of
        Left _e -> return False
        Right () -> return True

-- | Answer one JSON-RPC frame; 'Nothing' for notifications (no @id@).
-- The envelope is validated fail-closed before any method runs,
-- mirroring 'GhcdMcpJsonRpc.dispatchOne' (See Note [Strict JSON-RPC
-- framing] there): @jsonrpc@ must be exactly @"2.0"@ (@-32600@,
-- never a silent dispatch), @params@ must be an object when present
-- (@-32602@), @method@ must be a string (@-32600@), and @id@ must be
-- a string, number, or null when present (a boolean, array, or
-- object id is @-32600@ with a null id). Error envelopes echo a
-- valid id and use null otherwise.
answerMcp :: RpcEnv -> String -> IO (Maybe JVal)
answerMcp env line = case McpJson.parseJson line of
  Left _e -> return (Just (jObj [("jsonrpc", jStr "2.0"), ("id", jNull),
                                 ("error", jObj [("code", jNum (-32700)),
                                                 ("message", jStr "parse error")])]))
  Right req -> case req of
    JObject kvs -> case lookup "jsonrpc" kvs of
      Just (JString v2) | v2 == "2.0" -> answerVersioned env kvs
      _badVersion -> return (Just (errObj (idOrNull kvs) (-32600)
        "invalid request: bad jsonrpc version"))
    _nonObject -> return (Just (jObj [("jsonrpc", jStr "2.0"), ("id", jNull),
                      ("error", jObj [("code", jNum (-32600)),
                                      ("message", jStr "not an object")])]))

-- | Version-checked envelope dispatch. See 'answerMcp'.
answerVersioned :: RpcEnv -> [(String, JVal)] -> IO (Maybe JVal)
answerVersioned env kvs = case lookup "params" kvs of
  Just p | not (isObjP p) -> return (Just (errObj (idOrNull kvs) (-32602)
    "invalid params: params must be an object"))
  _okParams ->
    let params = case lookup "params" kvs of
          Just p@(JObject _) -> p
          _otherwise -> jObj []
    in case lookup "method" kvs of
      Just (JString m) -> case lookup "id" kvs of
        Nothing -> return Nothing
        Just i | isValidId i -> callMcp env i m params
        Just _badId -> return (Just (errObj jNull (-32600)
          "invalid request: bad id"))
      _badMethod -> return (Just (errObj (idOrNull kvs) (-32600)
        "missing method"))
  where
    isObjP (JObject _) = True
    isObjP _notObj = False

-- | Dispatch one MCP method. Standard MCP methods first, then the
-- native @ghcd.*@ dialect (plus the @ghcd_@ Slice 18 aliases) passed
-- to the real dispatcher, then the legacy probes; anything else is
-- @-32601@.
-- See Note [Unified CLI dispatch].
callMcp :: RpcEnv -> JVal -> String -> JVal -> IO (Maybe JVal)
callMcp env i m params
  | m == "initialize" =
      return (Just (jObj [("jsonrpc", jStr "2.0"), ("id", i),
        ("result", jObj [("protocolVersion", jStr mcpProtocolVersion),
                         ("capabilities", jObj [("tools", jObj [])]),
                         ("serverInfo", jObj [("name", jStr "ghcd"),
                                              ("version", jStr ghcdVersion)])])]))
  | m == "notifications/initialized" = return Nothing
  | m == "tools/list" =
      return (Just (jObj [("jsonrpc", jStr "2.0"), ("id", i),
        ("result", jObj [("tools", jArr (map toolEntry toolNames))])]))
  | m == "tools/call" = fmap Just (callTool env i params)
  | m == "ghcd.status" = do
      found <- lookupEpoch (rpcStore env) 0
      let live = case found of
                   Just _ep -> True
                   Nothing -> False
      return (Just (jObj [("jsonrpc", jStr "2.0"), ("id", i),
                    ("result", jObj [("epoch", jNum 0),
                                     ("live", jBool live)])]))
  | m == "ping" =
      return (Just (jObj [("jsonrpc", jStr "2.0"), ("id", i),
                    ("result", jObj [("pong", jBool True)])]))
  | "ghcd." `isPrefixOf` m || "ghcd_" `isPrefixOf` m = dispatchOne env
      (jObj [("jsonrpc", jStr "2.0"), ("id", i),
             ("method", jStr m), ("params", params)])
  | otherwise =
      return (Just (errObj i (-32601) ("method not found: " ++ m)))

-- | One @tools/list@ entry: the normative name, a one-line
-- description, and a generic object schema (per-tool argument shapes
-- are validated by the dispatcher, @-32602@ on misuse).
toolEntry :: String -> JVal
toolEntry name = jObj
  [ ("name", jStr name)
  , ("description", jStr (toolDesc name))
  , ("inputSchema", jObj [("type", jStr "object")])
  ]

-- | One-line description per normative tool.
toolDesc :: String -> String
toolDesc name
  | name == "ghcd.speculate_patch" = "Branch the base epoch with text edits and re-check the damaged cone"
  | name == "ghcd.get_decl_slice" = "Minimal self-contained context for one declaration"
  | name == "ghcd.inspect_holes" = "Typed holes with expected types, locals and candidates"
  | name == "ghcd.fill_hole" = "Fill a typed hole with a type-checked candidate"
  | name == "ghcd.audit_perf_facts" = "Stage-B lowered performance facts for one declaration"
  | name == "ghcd.check_equiv" = "Differential equivalence check between two epochs"
  | name == "ghcd.diagnostics" = "Workspace diagnostics for an epoch, optionally filtered by file"
  | name == "ghcd.definition" = "Goto-definition span for a symbol in an epoch"
  | name == "ghcd.references" = "Caller and callee references for a symbol in an epoch"
  | name == "ghcd.dap_inspect" = "Validate and canonicalize a posted paused-thread snapshot"
  | name == "ghcd.type_at" = "Resolve a file line to its innermost declaration and signature"
  | name == "ghcd.eval_shadow" = "Describe an expression against the shadow epoch without forcing"
  | name == "ghcd.workspace_symbol" = "Substring symbol search across home modules"
  | name == "ghcd.document_symbols" = "Document symbols with ranges for one file"
  | name == "ghcd.call_prepare" = "Call-hierarchy prepare for a file position"
  | name == "ghcd.call_incoming" = "Incoming calls for a home symbol"
  | name == "ghcd.call_outgoing" = "Outgoing calls for a home symbol"
  | name == "ghcd.call_hierarchy" = "Unified call hierarchy for a file position"
  | name == "ghcd_call_hierarchy" = "Unified call hierarchy for a file position"
  | name == "ghcd.scc_impact" = "Transitive dependents and invalidation scope for a changed module or symbol"
  | name == "ghcd_scc_impact" = "Transitive dependents and invalidation scope for a changed module or symbol"
  | name == "ghcd.cross_refs" = "Cross references with roles and declaration toggle"
  | name == "ghcd.watchpoint" = "Validate a thunk/MVar/closure watchpoint without forcing"
  | name == "ghcd.symbol_search" = "Fuzzy symbol search with kinds and containers"
  | name == "ghcd.rename_symbol" = "Rename plan for a symbol with a shared rename vocabulary"
  | name == "ghcd_rename_symbol" = "Rename plan for a symbol with a shared rename vocabulary"
  | name == "ghcd.hot_swap_diff" = "Changed functions and affected breakpoints between epochs"
  | name == "ghcd_hot_swap_diff" = "Changed functions and affected breakpoints between epochs"
  | otherwise = "ghcd tool"

-- | Dispatch one @tools/call@: @{"name", "arguments"}@ against the real
-- dispatcher. The ten listed tools plus 'extraCallTools' (the position
-- and shadow queries, see Note [Position and shadow evaluation
-- methods] in 'GhcdMcpJsonRpc') are accepted; an unknown tool name, a
-- non-object @arguments@, or missing @name@\/@arguments@ is @-32602@,
-- and a @file@ argument naming no loaded file is @-32602@; a
-- tool-level failure keeps its dispatcher code (@-32000@ unknown epoch
-- or symbol, @-32602@ bad tool params).
-- See Note [Unified CLI dispatch].
callTool :: RpcEnv -> JVal -> JVal -> IO JVal
callTool env i params = case params of
  JObject kvs -> case (lookup "name" kvs, lookup "arguments" kvs) of
    (Just (JString name), Just args@(JObject _))
      | name `elem` toolNames || name `elem` extraCallTools -> do
          bad <- checkFileArg env args
          case bad of
            Just msg -> return (errObj i (-32602) msg)
            Nothing -> do
              r <- dispatchOne env (jObj [("jsonrpc", jStr "2.0"), ("id", i),
                                         ("method", jStr name),
                                         ("params", args)])
              case r of
                Just env' -> return (toolResult i env')
                Nothing -> return (errObj i (-32600) "missing id")
      | otherwise -> return (errObj i (-32602) ("unknown tool: " ++ name))
    (Just (JString _name), Just _nonObject) ->
      return (errObj i (-32602) "tools/call arguments must be an object")
    (Just (JString _name), _) ->
      return (errObj i (-32602) "tools/call needs name and arguments")
    (Just _nonString, _) ->
      return (errObj i (-32602) "tools/call needs a string name")
    (Nothing, _) ->
      return (errObj i (-32602) "tools/call needs name and arguments")
  _nonObject ->
    return (errObj i (-32602) "tools/call params must be an object")

-- | A @file@ argument must name a file loaded in the target epoch
-- (default epoch 0); anything else is @-32602@ instead of a silently
-- empty diagnostic list. An unknown epoch is left for the dispatcher
-- (@-32000@). A corrupt @epoch@ argument (non-numeric or negative;
-- numbers are integers on this wire) is refused here with @-32602@:
-- silently coercing it to epoch 0 would answer for files the caller
-- never addressed (INV-COMP-008 epoch verification).
-- See Note [Unified CLI dispatch].
checkFileArg :: RpcEnv -> JVal -> IO (Maybe String)
checkFileArg env (JObject kvs) = case lookup "file" kvs of
  Just (JString f) -> case lookup "epoch" kvs of
    Just (JNumber n) | n >= 0 -> checkAt (fromInteger n)
    Just (JNumber _) -> return (Just "epoch must be a non-negative integer")
    Just _nonNumber -> return (Just "epoch must be a non-negative integer")
    Nothing -> checkAt 0
    where
      checkAt eid = do
        mep <- lookupEpoch (rpcStore env) eid
        case mep of
          Nothing -> return Nothing
          Just ep
            | Map.member f (epFiles ep) -> return Nothing
            | otherwise -> return (Just ("unknown file: " ++ f))
  Just _nonString -> return (Just "file must be a string")
  Nothing -> return Nothing
checkFileArg _ _ = return Nothing

-- | Wrap a dispatcher envelope as a @tools/call@ result: a @result@
-- becomes @content@ text, an @error@ keeps its code and message as a
-- JSON-RPC error. See Note [Unified CLI dispatch].
toolResult :: JVal -> JVal -> JVal
toolResult i env' = case env' of
  JObject kvs -> case lookup "result" kvs of
    Just v -> jObj [("jsonrpc", jStr "2.0"), ("id", i),
                    ("result", jObj
                      [ ("content", jArr [jObj [("type", jStr "text"),
                                               ("text", jStr (McpJson.renderJson v))]])
                      , ("isError", jBool False)])]
    Nothing -> case lookup "error" kvs of
      Just (JObject eks) -> jObj [("jsonrpc", jStr "2.0"), ("id", i),
                                  ("error", jObj eks)]
      Just _nonObject -> errObj i (-32600) "bad dispatcher error"
      Nothing -> errObj i (-32600) "bad dispatcher envelope"
  _nonObject -> errObj i (-32600) "bad dispatcher envelope"

-- | JSON-RPC error envelope through the real codec.
errObj :: JVal -> Integer -> String -> JVal
errObj i code msg =
  jObj [("jsonrpc", jStr "2.0"), ("id", i),
        ("error", jObj [("code", jNum code), ("message", jStr msg)])]

-- ------------------------------------------------------------ self-check

-- | Deterministic offline smoke test: GreenCst round-trip, one LSP probe,
-- DAP codec round-trip plus one engine dispatch, MCP codec round-trip
-- plus a live store install. Prints one line per leg.
selfCheck :: IO ()
selfCheck = do
  store <- newStore
  epoch <- baseEpoch store [] []
  found <- lookupEpoch store epoch
  mcpEpId <- baseEpoch store
    [("LibM.hs", ["module LibM where", "incM = 1"])
    ,("AppM.hs", ["module AppM where", "import LibM", "useM = (incM 1)"])]
    [(symIdOf "main" "LibM" "incM" NsValue, Ep.DeclRecord
       { Ep.declSym = symIdOf "main" "LibM" "incM" NsValue
       , Ep.declName = "incM"
       , Ep.declSig = "Int -> Int"
       , Ep.declBody = "1"
       , Ep.declFile = "LibM.hs"
       , Ep.declSpan = Span "LibM.hs" 2 1 2 8
       , Ep.declParams = ["x"]
       , Ep.declHSig = 0
       , Ep.declHSem = 0
       })
    ,(symIdOf "main" "AppM" "useM" NsValue, Ep.DeclRecord
       { Ep.declSym = symIdOf "main" "AppM" "useM" NsValue
       , Ep.declName = "useM"
       , Ep.declSig = "Int"
       , Ep.declBody = "(incM 1)"
       , Ep.declFile = "AppM.hs"
       , Ep.declSpan = Span "AppM.hs" 3 1 3 13
       , Ep.declParams = []
       , Ep.declHSig = 0
       , Ep.declHSem = 0
       })]
  mcpEpFound <- lookupEpoch store mcpEpId
  -- Slice 21 hole epoch: one declaration over a typed hole, so the
  -- candidate tool has snapshot scope to report.
  holeEpId <- baseEpoch store
    [("HoleM.hs", ["module HoleM where", "holeF = _"])]
    [(symIdOf "main" "HoleM" "holeF" NsValue, Ep.DeclRecord
       { Ep.declSym = symIdOf "main" "HoleM" "holeF" NsValue
       , Ep.declName = "holeF"
       , Ep.declSig = "Int"
       , Ep.declBody = "_"
       , Ep.declFile = "HoleM.hs"
       , Ep.declSpan = Span "HoleM.hs" 2 1 2 9
       , Ep.declParams = []
       , Ep.declHSig = 0
       , Ep.declHSem = 0
       })]
  holeEpFound <- lookupEpoch store holeEpId
  let fixture = "module SelfCheck where\nvalue :: Int\nvalue = 1\n"
      roundTrip = renderGreenCst (chunkModule [] fixture) == fixture
      (_srv, lspOuts) = handleJson (newServer "" [] [] [] [])
        "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}"
      lspOk = not (null lspOuts)
      dapPayload = DapJson.JObj [("n", DapJson.JNum 1), ("s", DapJson.JStr "a"),
                                   ("b", DapJson.JBool True)]
      dapOk = case DapJson.parseJson (DapJson.renderJson dapPayload) of
        Right v -> v == dapPayload
        Left _e -> False
      (_sess, dapResp) = dispatch emptySession ReqThreads
      engineOk = case dapResp of
        RespOk _payload -> True
        RespError _msg -> False
      (sessBp, dapBp) = dispatch emptySession (ReqSetBreakpoints "Live.hs" [9])
      sessParked = parkLiveThread sessBp
      bpOk = case dapBp of
        RespOk _payload -> True
        RespError _msg -> False
      continueOk = case dispatch sessParked (ReqContinue 1) of
        (_, RespOk _payload) -> True
        (_, RespError _msg) -> False
      mcpPayload = jObj [("tools", jArr (map jStr toolNames))]
      mcpOk = case McpJson.parseJson (McpJson.renderJson mcpPayload) of
        Right v -> v == mcpPayload
        Left _e -> False
      storeOk = epoch == 0 && (case found of Just _ep -> True; Nothing -> False)
      toolsOk = length toolNames == 10
      graph7 = buildModGraph [("Main", []), ("Lib", ["Main"]), ("App", ["Lib"])]
      multiOk = multiDirtyModules graph7 "Main" True == ["Main", "App", "Lib"]
        && multiDirtyModules graph7 "Main" False == ["Main"]
        && multiDirtyModules graph7 "Nope" True == []
        && mcpMultiDirty [("Main", []), ("Lib", ["Main"])] "Main" True
             == ["Main", "Lib"]
        && mcpMultiDirty [("Main", []), ("Lib", ["Main"])] "Nope" True == []
      xmodOk = bindModuleBreakpoints demoHomeModules "Lib" [5]
                 == Right [("Lib", 5)]
        && resolveFrameSpan demoHomeModules "Lib.hs" 5
             == Right ("Lib", 5, "Lib.frame (Lib.hs:5:1)")
        && bindModuleBreakpoints demoHomeModules "Nope" [1]
             == Left "unknown module Nope"
        && resolveFrameSpan demoHomeModules "Lib" 99
             == Left "unknown span Lib:99"
      slice8Ws =
        workspaceAddFile
          (workspaceAddFile emptyWorkspace 1 "module Lib\nhelper = 1\n" []
            [Decl "helper" (Just "Int") SigComplete True "1" Nothing [] False False False]
            [] [])
          2 "module Main\nimport Lib\nmain = helper\n" []
            [Decl "main" Nothing SigComplete False "helper" Nothing [] False False False]
            [("main", "helper")] []
      probes = [(l, c) | l <- [1 .. 5], c <- [0 .. 20]]
      defHits = [(f, dl, dc) | (l, c) <- probes
                             , (f, dl, dc) <- workspaceDefinitionAt slice8Ws 2 l c]
      slice8DefOk = not (null [() | (f, _dl, _dc) <- defHits, f == 1])
      slice8RefsOk = case defHits of
        ((f, dl, dc) : _rest) ->
          not (null (workspaceReferencesAt slice8Ws f dl dc))
        [] -> False
      slice8CompletionOk =
        any (\(label, _detail, _edit) -> label == "helper")
            (workspaceCompletionAt slice8Ws 2 "hel")
        && workspaceCompletionAt slice8Ws 9 "hel" == []
        && workspaceCompletionAt slice8Ws 2 "zzz-no-such-binder" == []
      slice8NegOk =
        workspaceDefinitionAt slice8Ws 9 1 1 == []
        && workspaceDefinitionAt slice8Ws 2 0 0 == []
        && workspaceDefinitionAt slice8Ws 2 (-1) 3 == []
        && workspaceReferencesAt slice8Ws 9 1 1 == []
        && workspaceReferencesAt slice8Ws 2 1 (-1) == []
        && workspaceCompletionAt slice8Ws 9 "hel" == []
        && workspaceDiagnosticsFor slice8Ws (Just 9) == []
      slice8DiagOk =
        workspaceDiagnosticsFor slice8Ws Nothing == workspaceDiagnostics slice8Ws
      slice8McpOk = case found of
        Just ep0 ->
          mcpSymbolReferencesAt ep0 "Nope.hs" 1 1 4 == Nothing
          && mcpSymbolReferencesAt ep0 "F" 0 0 4 == Nothing
          && mcpSymbolReferencesAt ep0 "F" (-1) 2 4 == Nothing
        Nothing -> False
      slice9Ws =
        workspaceAddFile
          (workspaceAddFile emptyWorkspace 1 "module Lib\nhelper = 1\n" []
            [Decl "helper" (Just "Int") SigComplete True "1" Nothing [] False False False]
            [] [])
          2 "module Main\nimport Lib\nmain = helper\n" []
            [Decl "main" Nothing SigComplete False "helper" Nothing [] False False False]
            [("main", "helper")] []
      slice9BodyOnly =
        [Decl "helper" (Just "Int") SigComplete True "1 -- comment" Nothing [] False False False]
      slice9SigChanged =
        [Decl "helper" (Just "Bool") SigComplete True "1" Nothing [] False False False]
      (cutoffDirty, cutoffChanged) = workspacePlanEdit slice9Ws 1 slice9BodyOnly
      slice9CutoffOk = not cutoffChanged && cutoffDirty == [1]
      (cascadeDirty, cascadeChanged) = workspacePlanEdit slice9Ws 1 slice9SigChanged
      slice9Pairs = [("Lib", []), ("Main", ["Lib"])]
      slice9CascadeOk = cascadeChanged && cascadeDirty == [1, 2]
        && mcpAbiDirty slice9Pairs [("Lib", "aa")] [("Lib", "bb")] "Lib"
             == ["Lib", "Main"]
        && mcpAbiDirty slice9Pairs [("Lib", "aa")] [("Lib", "aa")] "Lib"
             == ["Lib"]
      (appliedDirty, appliedWs) = workspaceApplyDeclEdit slice9Ws 1
        "module Lib\nhelper = 1\n" slice9BodyOnly []
      slice9ApplyOk = appliedDirty == [1]
        && workspaceRefreshDiagnostics appliedWs appliedDirty
             == workspaceDiagnosticsFor appliedWs (Just 1)
        && workspaceDiagnostics appliedWs == workspaceDiagnostics slice9Ws
      -- W291-g09: duplicate entries refuse/plan cold on every warm door;
      -- control-char seals and malformed daemon mints refuse.
      -- See Note [W291-g09 duplicates and seals] in 'DaemonWarmCache'.
      w291Fp = daemonEpochFingerprint
                 (liveDaemonEpochInputs (Just "jvm") (replicate 64 'a'))
      w291Entries =
        [ ("A", abiFingerprint (ifaceRowsOf "a = 1"), contentFingerprint "a = 1")
        , ("B", abiFingerprint (ifaceRowsOf "b = 2"), contentFingerprint "b = 2")
        ]
      w291Graph = buildModGraph [("A", []), ("B", ["A"])]
      w291Ok = case newWarmCache w291Fp >>= \cold ->
                      planWarmRecompileForEpochQ w291Fp "" w291Graph cold w291Entries of
        Right (_d0, _c0, mc1) ->
          case planWarmRecompileForEpochQ w291Fp "" w291Graph mc1
                 (w291Entries ++ w291Entries) of
            Left _e -> case planWarmRecompile w291Graph mc1
                            (w291Entries ++ w291Entries) of
              (dups, cachedDups, _cache1) ->
                dups == ["A", "B"] && null cachedDups
                  && not (validQuerySeal "a\tb")
                  && not (validQuerySeal "a\127b")
                  && null (indexEpochFingerprintForDaemon "nope" emptyIndex)
                  && indexEpochFingerprintForDaemon (replicate 64 'A') emptyIndex == ""
            Right _planned -> False
        Left _e -> False
      slice9FailOk = workspacePlanEdit slice9Ws 9 slice9BodyOnly == ([], False)
        && workspaceRefreshDiagnostics slice9Ws [9] == []
        && workspaceApplyDeclEdit slice9Ws 9 "x" slice9BodyOnly []
             == ([], slice9Ws)
        && detectCycle [("A", ["B"]), ("B", ["A"])] /= Nothing
        && detectCycle [("A", ["B"]), ("B", [])] == Nothing
        && decodeShardSummary (encodeShardSummary emptyShard)
             == Just (0, 0, 0)
        && validateShard emptyShard
        && decodeShardSummary "SHARD1|0|0|0|0" == Nothing
        -- W286-g07: SHA-256 shard seal + index epoch handshake.
        && isPrefixOf "SHARD2|" (encodeShardSummary emptyShard)
        && decodeShardSummary "SHARD1|0|0|0|249681728" == Just (0, 0, 0)
        && decodeShardSummary "SHARD2|00|0|0|0" == Nothing
        && checkIndexEpoch emptyIndex (indexEpochFingerprint emptyIndex)
             == Right ()
        && checkIndexEpoch emptyIndex (replicate 64 '0') /= Right ()
        -- W289-g08: binary SHA drift fails closed (unreadable exe
        -- mints no epoch; daemon-bound index seal refuses drift).
        && daemonEpochForExeHex (Just "jvm") "unavailable" == Nothing
        && daemonEpochForExeHex (Just "jvm") (replicate 64 'A') == Nothing
        && daemonEpochForExeHex (Just "jvm") (replicate 64 'a')
             == Just (daemonEpochFingerprint
                        (liveDaemonEpochInputs (Just "jvm") (replicate 64 'a')))
        && checkIndexEpochForDaemon emptyIndex (replicate 64 'a')
             (indexEpochFingerprintForDaemon (replicate 64 'a') emptyIndex)
             == Right ()
        && checkIndexEpochForDaemon emptyIndex (replicate 64 'b')
             (indexEpochFingerprintForDaemon (replicate 64 'a') emptyIndex)
             /= Right ()
        && checkIndexEpochForDaemon emptyIndex "nope"
             (indexEpochFingerprintForDaemon (replicate 64 'a') emptyIndex)
             /= Right ()
        && resolveClosure [("Main", ["Lib"]), ("Lib", [])]
             [BootIface "Boot" (replicate 32 'a') []] "Nope"
             == Left "unknown module Nope"
      slice10Probes = [(l, c) | l <- [1 .. 5], c <- [0 .. 20]]
      slice10Hit = case [(l, c) | (l, c) <- slice10Probes
                                , (f, _dl, _dc) <- workspaceDefinitionAt slice9Ws 2 l c
                                , f == 1] of
        (h : _restHits) -> Just h
        [] -> Nothing
      (slice10PrepOk, slice10RenameOk, slice10BootOk) = case slice10Hit of
        Nothing -> (False, False, False)
        Just (l, c) ->
          let prepOk = case workspacePrepareRename slice9Ws 2 l c of
                Right (1, "helper", _pos) -> True
                _otherPrep -> False
              plan = workspaceRename slice9Ws 2 l c "helper2"
              planOk = case plan of
                Right sites ->
                  dedupSortedMain (sort [f | (f, _sl, _sc) <- sites]) == [1, 2]
                  && not (null sites)
                Left _r -> False
              noopOk = workspaceRename slice9Ws 2 l c "helper" == plan
              collOk = workspaceRename slice9Ws 2 l c "main"
                         == Left RefCollision
              resOk = workspaceRename slice9Ws 2 l c "where"
                        == Left RefReserved
                      && workspaceRename slice9Ws 2 l c "++"
                           == Left RefReserved
                      && workspaceRename slice9Ws 2 l c ""
                           == Left RefReserved
              forOk = workspaceRename slice9Ws 2 l c "Lib.helper2"
                        == Left RefForeign
              bootOk = workspacePrepareRenameIn (Set.singleton "Lib")
                         slice9Ws 2 l c == Left RefBoot
          in (prepOk, planOk && noopOk && collOk && resOk && forOk, bootOk)
      slice10FailOk =
        workspacePrepareRename slice9Ws 9 1 1 == Left RefUnknownFile
        && workspacePrepareRename slice9Ws 2 0 0 == Left RefBadPosition
        && workspacePrepareRename slice9Ws 2 (-1) 3 == Left RefBadPosition
        && workspacePrepareRename slice9Ws 2 99 1 == Left RefNoSymbol
        && workspaceRename slice9Ws 2 99 1 "x" == Left RefNoSymbol
        && workspaceTokensFull slice9Ws 9 == Nothing
        && workspaceTokensDelta slice9Ws 9 Nothing == Nothing
      slice10TokensOk = case workspaceTokensFull slice9Ws 1 of
        Nothing -> False
        Just t1 ->
          isInfixOf "\"data\":[" t1
          && isInfixOf "\"resultId\":\"epoch-0\"" t1
          && workspaceTokensDelta slice9Ws 1 Nothing == Just t1
          && workspaceTokensDelta slice9Ws 1 (Just "epoch-0")
               == Just "{\"edits\":[]}"
          && case workspaceTokensFull slice9Ws 2 of
               Just t2 -> isInfixOf "\"data\":[" t2
               Nothing -> False
      (slice10McpPrepOk, slice10McpPlanOk, slice10McpFailOk) =
        case mcpEpFound of
          Nothing -> (False, False, False)
          Just mcpEp ->
            let prepOk = mcpPrepareRename mcpEp "AppM.hs" 3 7
                           == Right ("useM", Span "AppM.hs" 3 1 3 13)
                planOk = case mcpRenamePlan mcpEp "LibM.hs" 2 2 "incM2" of
                  Right plan ->
                    mrpSymbol plan == "incM"
                    && mrpNewName plan == "incM2"
                    && sort [n | (n, _sp) <- mrpSites plan]
                         == ["incM", "useM"]
                  Left _e -> False
                failOk =
                  mcpPrepareRename mcpEp "Nope.hs" 1 1
                    == Left "rename-unknown-file: unknown file: Nope.hs"
                  && mcpPrepareRename mcpEp "LibM.hs" 0 1
                       == Left ("rename-bad-position: "
                                ++ "rename needs a positive line "
                                ++ "and non-negative col")
                  && mcpPrepareRename mcpEp "LibM.hs" 99 1
                       == Left "rename-no-symbol: no symbol at LibM.hs:99:1"
                  && mcpRenamePlan mcpEp "LibM.hs" 2 2 "where"
                       == Left
                            ("rename-reserved-name: reserved rename target: "
                             ++ "where")
                  && mcpRenamePlan mcpEp "LibM.hs" 2 2 "useM"
                       == Left ("rename-collision: rename target already "
                                ++ "bound: useM")
                  && mcpRenamePlan mcpEp "LibM.hs" 2 2 "LibM.incM2"
                       == Left ("rename-foreign-symbol: target outside home "
                                ++ "modules: LibM.incM2")
                  && mcpTokensFull mcpEp "Nope.hs" == Nothing
                  && case mcpTokensFull mcpEp "LibM.hs" of
                       Just t ->
                         isInfixOf "\"data\":[" t
                         && isInfixOf ("\"resultId\":\"epoch-"
                                       ++ show mcpEpId ++ "\"") t
                       Nothing -> False
            in (prepOk, planOk, failOk)
      slice11Probes = [(l, c) | l <- [1 .. 5], c <- [0 .. 20]]
      slice11Hit = case [(l, c) | (l, c) <- slice11Probes
                                , (f, _dl, _dc) <- workspaceDefinitionAt slice9Ws 2 l c
                                , f == 1] of
        (h : _restHits) -> Just h
        [] -> Nothing
      slice11SymHits = workspaceSymbol slice9Ws "help"
      slice11SymOk =
        [(f, b) | (f, b, _sl, _sc) <- slice11SymHits] == [(1, "helper")]
        && workspaceSymbol slice9Ws "" == []
        && workspaceSymbol slice9Ws "zzz-no-such-binder" == []
        && workspaceSymbol slice9Ws "hel"
             == workspaceSymbol slice9Ws "hel"
      slice11DocOk = case workspaceDocumentSymbols slice9Ws 1 of
        Just rows ->
          map (\(b, _k, _sl, _sc, _el, _ec) -> b) rows == ["helper"]
          && workspaceDocumentSymbols slice9Ws 9 == Nothing
        Nothing -> False
      (slice11PrepOk, slice11CallOk) = case slice11Hit of
        Nothing -> (False, False)
        Just (l, c) ->
          let prepOk = workspaceCallPrepare slice9Ws 2 l c
                         == (case workspaceDefinitionAt slice9Ws 2 l c of
                               ((f, dl, dc) : _) -> Just (f, "helper", dl, dc)
                               [] -> Nothing)
              incoming = workspaceCallIncoming slice9Ws "helper"
              incomingOk = [(f, b) | (f, b, _sl, _sc) <- incoming]
                             == [(2, "main")]
              outgoing = workspaceCallOutgoing slice9Ws "main"
              outgoingOk = [(f, b) | (f, b, _sl, _sc) <- outgoing]
                             == [(1, "helper")]
              outgoingUnknown = workspaceCallOutgoing slice9Ws "zzz" == []
              incomingUnknown = workspaceCallIncoming slice9Ws "zzz" == []
          in (prepOk, incomingOk && outgoingOk
                      && outgoingUnknown && incomingUnknown)
      slice11FailOk =
        workspaceCallPrepare slice9Ws 9 1 1 == Nothing
        && workspaceCallPrepare slice9Ws 2 0 0 == Nothing
        && workspaceCallPrepare slice9Ws 2 (-1) 3 == Nothing
        && workspaceCallPrepare slice9Ws 2 99 1 == Nothing
        && workspaceDocumentSymbols slice9Ws 9 == Nothing
      (slice11McpSymOk, slice11McpDocOk, slice11McpCallOk,
       slice11McpFailOk) =
        case mcpEpFound of
          Nothing -> (False, False, False, False)
          Just mcpEp ->
            let symOk = case mcpWorkspaceSymbol mcpEp "M" 100 of
                  Right hits ->
                    sort [n | (n, _sp) <- hits] == ["incM", "useM"]
                  Left _e -> False
                emptyOk = case mcpWorkspaceSymbol mcpEp "" 100 of
                  Left _e -> True
                  Right _hits -> False
                docOk = case mcpDocumentSymbols mcpEp "LibM.hs" of
                  Just syms -> [n | (n, _sp) <- syms] == ["incM"]
                  Nothing -> False
                docUnknown = mcpDocumentSymbols mcpEp "Nope.hs" == Nothing
                prepOk = case mcpCallPrepare mcpEp "AppM.hs" 3 7 of
                  Right (name, _sp) -> name == "useM"
                  Left _e -> False
                incomingOk = case mcpCallIncoming mcpEp "incM" of
                  Right callers -> [n | (n, _sp) <- callers] == ["useM"]
                  Left _e -> False
                outgoingOk = case mcpCallOutgoing mcpEp "useM" of
                  Right callees -> [n | (n, _sp) <- callees] == ["incM"]
                  Left _e -> False
                failOk =
                  mcpCallPrepare mcpEp "Nope.hs" 1 1
                    == Left "symbol-unknown-file: unknown file: Nope.hs"
                  && mcpCallPrepare mcpEp "LibM.hs" 0 1
                       == Left ("symbol-bad-position: "
                                ++ "call_prepare needs a positive line "
                                ++ "and non-negative col")
                  && mcpCallIncoming mcpEp "Nope" /= Right []
                  && mcpCallOutgoing mcpEp "" /= Right []
            in (symOk && emptyOk, docOk && docUnknown, prepOk && incomingOk
                && outgoingOk, failOk)
      (slice12HoverOk, slice12SigOk, slice12FailOk) = case slice10Hit of
        Nothing -> (False, False, False)
        Just (l, c) ->
          let hovOk = case workspaceHoverAt slice9Ws 2 l c of
                Right t -> isInfixOf "helper" t
                Left _e -> False
              sigOk = case workspaceSignatureHelpAt slice9Ws 2 l c of
                Right ("helper", sig, _n) -> isInfixOf "Int" sig
                Right _other -> False
                Left _e -> False
              failOk =
                workspaceHoverAt slice9Ws 9 1 1
                  == Left "hover-unknown-file: unknown file"
                && workspaceHoverAt slice9Ws 2 0 0
                     == Left "hover-bad-position: invalid position"
                && workspaceHoverAt slice9Ws 2 99 1
                     == Left "hover-no-symbol: no symbol at cursor"
                && workspaceSignatureHelpAt slice9Ws 9 1 1
                     == Left "sighelp-unknown-file: unknown file"
                && workspaceSignatureHelpAt slice9Ws 2 0 0
                     == Left "sighelp-bad-position: invalid position"
                && workspaceSignatureHelpAt slice9Ws 2 99 1
                     == Left "sighelp-no-symbol: no symbol at cursor"
          in (hovOk, sigOk, failOk)
      (slice12TypeOk, slice12ShadowOk, slice12McpFailOk) =
        case mcpEpFound of
          Nothing -> (False, False, False)
          Just mcpEp ->
            let typeOk = case mcpTypeAt mcpEp "LibM.hs" 2 1 0 of
                  Right ("incM", sig, _sp) -> isInfixOf "Int" sig
                  Right _other -> False
                  Left _e -> False
                shadowOk = case mcpEvalShadow mcpEp "LibM.incM" 8 of
                  Right ("incM", sig, False) -> isInfixOf "Int" sig
                  Right _other -> False
                  Left _e -> False
                failOk =
                  mcpTypeAt mcpEp "Nope.hs" 1 1 0
                    == Left "type-unknown-file: unknown file: Nope.hs"
                  && mcpTypeAt mcpEp "LibM.hs" 0 1 0
                       == Left ("type-bad-position: "
                                ++ "type_at needs a positive line "
                                ++ "and non-negative col")
                  && mcpTypeAt mcpEp "LibM.hs" 2 1 (-1)
                       == Left ("type-bad-depth: "
                                ++ "type_at needs a non-negative depth")
                  && mcpTypeAt mcpEp "LibM.hs" 2 1 100
                       == Left ("type-no-symbol: no declaration at depth 100 "
                                ++ "in LibM.hs:2:1")
                  && mcpEvalShadow mcpEp "" 8
                       == Left ("shadow-bad-expr: "
                                ++ "eval_shadow needs a non-empty expression")
                  && mcpEvalShadow mcpEp "unsafePerformIO incM" 8
                       == Left ("shadow-unsafe: "
                                ++ "eval_shadow never forces unsafe expressions")
                  && mcpEvalShadow mcpEp "(((((((((incM)))))))))" 8
                       == Left ("shadow-too-deep: "
                                ++ "eval_shadow refuses nesting past the depth limit")
            in (typeOk, shadowOk, failOk)
      slice13Ws =
        workspaceAddFile
          (workspaceAddFile
            (workspaceAddFile emptyWorkspace 1 "module Lib\nhelper = 1\nunused = 2\n" []
              [Decl "helper" (Just "Int") SigComplete True "1" Nothing [] False False False
              ,Decl "unused" (Just "Int") SigComplete True "2" Nothing [] False False False]
              [] [])
            2 "module Main\nimport Lib\nmain = helper\n" []
              [Decl "main" Nothing SigComplete False "helper" Nothing [] False False False]
              [("main", "helper")] [])
          3 "module Other\nother = helper\n" []
            [Decl "other" Nothing SigComplete False "helper" Nothing [] False False False]
            [("other", "helper")] []
      slice13LibDs =
        [Decl "helper" (Just "Int") SigComplete True "1" Nothing [] False False False
        ,Decl "unused" (Just "Int") SigComplete True "2" Nothing [] False False False]
      slice13MainDs =
        [Decl "main" Nothing SigComplete False "helper" Nothing [] False False False]
      slice13OtherDs =
        [Decl "other" Nothing SigComplete False "helper" Nothing [] False False False]
      slice13ActOk =
        case workspaceCodeActions slice13Ws 3 1 0 2 20 of
          Right as -> any ((== "add-import:Lib:helper") . caId) as
                      && map caId as == sort (map caId as)
                      && all ((== "quickfix") . caKind) as
          Left _e -> False
        && case workspaceCodeActions slice13Ws 1 1 0 3 20 of
             Right as -> any ((== "remove-binding:unused") . caId) as
             Left _e -> False
      slice13ApplyOk =
        case workspaceApplyCodeAction slice13Ws 3 "add-import:Lib:helper" of
          Right (dirty, wsAfter) ->
            dirty == [3]
            && case workspaceCodeActions wsAfter 3 1 0 3 20 of
                 Right as -> all ((/= "add-import:Lib:helper") . caId) as
                 Left _e -> False
            && workspaceDiagnosticsFor wsAfter (Just 1)
                 == workspaceDiagnosticsFor slice13Ws (Just 1)
          Left _e -> False
        && case workspaceApplyCodeAction slice13Ws 1 "remove-binding:unused" of
             Right (dirty, wsAfter) ->
               dirty == [1, 2]
               && workspaceCodeActions wsAfter 1 1 0 3 20
                    /= workspaceCodeActions slice13Ws 1 1 0 3 20
             Left _e -> False
      slice13WatchOk =
        workspacePlanWatchedDelta slice13Ws
          [WatchedUpsert 1 "module Lib\nhelper = 1\nunused = 2\n" slice13LibDs []]
          == Right [1]
        && workspacePlanWatchedDelta slice13Ws
             [WatchedUpsert 1 "module Lib\nhelper = 1\nunused = 2\n" slice13LibDs []
             ,WatchedUpsert 1 "module Lib\nhelper = 1\nunused = 2\n" slice13LibDs []]
             == workspacePlanWatchedDelta slice13Ws
                  [WatchedUpsert 1 "module Lib\nhelper = 1\nunused = 2\n" slice13LibDs []]
        && case workspaceApplyWatchedDelta slice13Ws [WatchedDelete 1] of
             Right (dirty, wsAfter) ->
               dirty == [2]
               && workspaceDiagnosticsFor wsAfter (Just 1) == []
               && workspaceDiagnosticsFor wsAfter (Just 2)
                    == workspaceDiagnosticsFor slice13Ws (Just 2)
             Left _e -> False
      slice13StaleTwice =
        case workspaceApplyCodeAction slice13Ws 1 "remove-binding:unused" of
          Right (_dirty, wsAfter) ->
            case workspaceApplyCodeAction wsAfter 1 "remove-binding:unused" of
              Left e -> "codeaction-stale-action:" `isPrefixOf` e
              Right _p -> False
          Left _e -> False
      slice13Cyc = [WatchedUpsert 2 "module Main\nimport Lib\nimport Other\nmain = helper\n"
                      slice13MainDs [("main", "helper")]
                   ,WatchedUpsert 3 "module Other\nimport Main\nother = helper\n"
                      slice13OtherDs [("other", "helper")]]
      slice14LibSrc = "module Lib\nunused :: Int\nunused = 1\ninc x = x\n"
      slice14LibDs =
        [Decl "unused" (Just "Int") SigComplete True "1" Nothing [] False False False
        ,Decl "inc" (Just "Int -> Int") SigPartial True "x" Nothing [] False False False]
      slice14MainSrc = "module Main\nimport Lib\nimport Lib\nmain = inc\n"
      slice14MainDs =
        [Decl "main" Nothing SigComplete False "inc" Nothing [] False False False]
      slice14Ws =
        workspaceAddFile
          (workspaceAddFile emptyWorkspace 1 slice14LibSrc []
            slice14LibDs [] [])
          2 slice14MainSrc [] slice14MainDs [("main", "inc")] []
      slice14InlayOk =
        case workspaceInlayHints slice14Ws 1 1 0 9 60 of
          Right hs ->
            [(ihLine h, ihLabel h, ihKind h) | h <- hs]
              == [(2, "unused :: Int", "type")
                 ,(4, "inc :: Int -> Int", "type")]
          Left _e -> False
      slice14SigOk =
        case workspaceSignatureActions slice14Ws 1 1 0 9 60 of
          Right as -> any ((== "add-signature:inc") . caId) as
                      && all ((/= "add-signature:unused") . caId) as
          Left _e -> False
        && case workspaceSignatureActions slice14Ws 2 1 0 9 60 of
             Right as -> as == [CodeAction "remove-unused-import:Lib"
                                           "remove unused import Lib" "quickfix"]
             Left _e -> False
      slice14SigApplyOk =
        case workspaceApplySignatureAction slice14Ws 1 "add-signature:inc" of
          Right (dirty, wsAfter) ->
            dirty == [1]
            && case workspaceSignatureActions wsAfter 1 1 0 9 60 of
                 Right as -> all ((/= "add-signature:inc") . caId) as
                 Left _e -> False
            && workspaceDiagnosticsFor wsAfter (Just 2)
                 == workspaceDiagnosticsFor slice14Ws (Just 2)
          Left _e -> False
        && case workspaceApplySignatureAction slice14Ws 2 "remove-unused-import:Lib" of
             Right (dirty, wsAfter) ->
               dirty == [2]
               && case workspaceSignatureActions wsAfter 2 1 0 9 60 of
                    Right as -> null as
                    Left _e -> False
             Left _e -> False
      slice14Live = parkLiveThread emptySession
      slice14DapOk =
        case dispatch slice14Live (ReqSetCondBp "Main.hs" 9 "Main.Cons" Nothing) of
          (sCond, RespOk _b) ->
            case dispatch sCond (ReqCheckCond 1 "Main.hs" 9) of
              (sPaused, RespOk _b2) ->
                1 `elem` sessPaused sPaused
                && case dispatch sPaused (ReqStepIn 1) of
                     (_s, RespError msg) -> msg == "paused thread 1"
                     (_s, RespOk _b3) -> False
                && case dispatch sPaused (ReqContinue 1) of
                     (sCont, RespOk _b4) ->
                       not (1 `elem` sessPaused sCont)
                       && case dispatch sCont (ReqStepIn 1) of
                            (_s, RespOk _b5) -> True
                            (_s, RespError _m) -> False
                     (_s, RespError _m) -> False
              (_s, RespError _m) -> False
          (_s, RespError _m) -> False
      slice14FailOk =
        workspaceInlayHints slice14Ws 9 1 0 9 60
          == Left "inlayhint-unknown-file: unknown file"
        && workspaceInlayHints slice14Ws 1 9 0 1 0
             == Left "inlayhint-bad-range: invalid range"
        && workspaceInlayHints slice14Ws 1 0 0 9 0
             == Left "inlayhint-bad-range: invalid range"
        && workspaceSignatureActions slice14Ws 9 1 0 9 60
             == Left "sigaction-unknown-file: unknown file"
        && workspaceSignatureActions slice14Ws 1 2 0 1 0
             == Left "sigaction-bad-range: invalid range"
        && workspaceApplySignatureAction slice14Ws 3 "add-signature:inc"
             == Left "sigaction-unknown-file: unknown file"
        && workspaceApplySignatureAction slice14Ws 1 "bogus-action"
             == Left "sigaction-unknown-action: unknown action: bogus-action"
        && case workspaceApplySignatureAction slice14Ws 1 "add-signature:inc" of
             Right (_dirty, wsAfter) ->
               workspaceApplySignatureAction wsAfter 1 "add-signature:inc"
                 == Left ("sigaction-stale-action: action no longer applies: "
                           ++ "add-signature:inc")
             Left _e -> False
        && case dispatch slice14Live (ReqSetCondBp "" 9 "Main.x" Nothing) of
             (s, RespError msg) ->
               msg == "missing source" && s == slice14Live
             (_s, RespOk _b) -> False
        && case dispatch slice14Live (ReqSetCondBp "Main.hs" 0 "Main.x" Nothing) of
             (s, RespError msg) ->
               msg == "bad breakpoint line 0" && s == slice14Live
             (_s, RespOk _b) -> False
        && case dispatch slice14Live (ReqSetCondBp "Main.hs" 9 "" Nothing) of
             (s, RespError msg) ->
               msg == "bad condition: empty condition" && s == slice14Live
             (_s, RespOk _b) -> False
        && case dispatch slice14Live (ReqSetCondBp "Main.hs" 9 "Main.x" (Just 0)) of
             (s, RespError msg) ->
               msg == "bad hitCondition: 0" && s == slice14Live
             (_s, RespOk _b) -> False
        && case dispatch slice14Live (ReqPause 99) of
             (s, RespError msg) ->
               msg == "unknown thread 99" && s == slice14Live
             (_s, RespOk _b) -> False
        && bindModuleBreakpoints demoHomeModules "Nope" [1]
             == Left "unknown module Nope"
        && bindModuleBreakpoints demoHomeModules "Main" [99]
             == Left "unknown span Main:99"
      slice15LibSrc = "module Lib\nhelper :: Int\nhelper =\n  1\nunused = 2\n"
      slice15LibDs =
        [Decl "helper" (Just "Int") SigComplete True "1" Nothing [] False False False
        ,Decl "unused" (Just "Int") SigComplete True "2" Nothing [] False False False]
      slice15MainSrc = "module Main\nimport Lib\nmain = helper\n"
      slice15MainDs =
        [Decl "main" Nothing SigComplete False "helper" Nothing [] False False False]
      slice15Ws =
        workspaceAddFile
          (workspaceAddFile emptyWorkspace 1 slice15LibSrc []
            slice15LibDs [] [])
          2 slice15MainSrc [] slice15MainDs [("main", "helper")] []
      slice15FoldOk =
        case workspaceFoldingRanges slice15Ws 1 of
          Right rs ->
            [(frStartLine r, frEndLine r) | r <- rs]
              == sort [(frStartLine r, frEndLine r) | r <- rs]
            && all (\r -> frStartLine r < frEndLine r
                           && frKind r == "region") rs
            && any (\(s, e) -> s <= 2 && 2 <= e)
                   [(frStartLine r, frEndLine r) | r <- rs]
          Left _e -> False
      slice15SelectOk =
        workspaceSelectionRanges slice15Ws 2 3 0
          == Right [SelectionRange 3 0 3 4, SelectionRange 3 0 3 1000]
        && case workspaceSelectionRanges slice15Ws 2 3 7 of
             Right [one] -> srLine one == 3 && srCol one == 7
             _otherwise -> False
      slice15LinkedOk =
        workspaceLinkedEditingRanges slice15Ws 2 3 7
          == Right (LinkedEdit "helper" [(3, 7)])
      slice15DiagOk =
        workspaceInvalidate slice15Ws 1 True
          == ( [1, 2]
             , sortDiagItems (workspaceRefreshDiagnostics slice15Ws [1, 2]))
        && fst (workspaceInvalidate slice15Ws 1 False) == [1]
        && coalesceDiagBatches [[(2, 1, "b"), (1, 5, "a")], [(1, 9, "c")]]
             == [(1, 9, "c"), (2, 1, "b")]
        && workspaceDiagDelta [(1, 2, "a")] [(1, 2, "a"), (1, 3, "b")]
             == ([], [(1, 3, "b")])
        && case workspaceDiagnosticReport slice15Ws Nothing Nothing of
             Right (items, cur) ->
               items == sortDiagItems (workspaceDiagnostics slice15Ws)
               && take 5 cur == "diag-"
               && workspaceDiagnosticReport slice15Ws Nothing (Just cur)
                    == Right ([], cur)
             Left _e -> False
        && case workspaceApplyIncrementalEdit slice15Ws 1 2 0 3 0
                                              ["helper =", "  1"] of
             Right (dirty, wsAfter) ->
               1 `elem` dirty
               && workspaceDiagnosticsFor wsAfter (Just 2)
                    == workspaceDiagnosticsFor slice15Ws (Just 2)
             Left _e -> False
      slice15FailOk =
        workspaceFoldingRanges slice15Ws 9
          == Left "folding-unknown-file: unknown file"
        && workspaceSelectionRanges slice15Ws 9 1 0
             == Left "select-unknown-file: unknown file"
        && workspaceSelectionRanges slice15Ws 1 0 0
             == Left "select-bad-position: invalid position"
        && workspaceSelectionRanges slice15Ws 1 9 0
             == Left "select-no-symbol: no symbol at cursor"
        && workspaceLinkedEditingRanges slice15Ws 9 3 7
             == Left "linked-unknown-file: unknown file"
        && workspaceLinkedEditingRanges slice15Ws 1 1 (-1)
             == Left "linked-bad-position: invalid position"
        && workspaceLinkedEditingRanges slice15Ws 2 2 6
             == Left "linked-no-word: no identifier at cursor"
        && workspaceApplyIncrementalEdit slice15Ws 9 1 0 2 0 ["x"]
             == Left "edit-unknown-file: unknown file"
        && workspaceApplyIncrementalEdit slice15Ws 1 0 0 2 0 ["x"]
             == Left "edit-bad-range: invalid range"
        && workspaceApplyIncrementalEdit slice15Ws 1 2 0 1 0 ["x"]
             == Left "edit-bad-range: invalid range"
        && workspaceApplyIncrementalEdit slice15Ws 1 1 (-1) 2 0 ["x"]
             == Left "edit-bad-range: invalid range"
        && workspaceDiagnosticReport slice15Ws (Just 9) Nothing
             == Left "diag-unknown-file: unknown file"
        && workspaceInvalidate slice15Ws 9 True == ([], [])
      slice16Live = parkLiveThread emptySession
      slice16ShadowOk =
        dispatch slice16Live (ReqShadowInspect 1 14 64)
          == (slice16Live, RespOk (DapJson.JObj
               [ ("variablesReference", DapJson.JNum 14)
               , ("generation", DapJson.JNum 0)
               , ("state", DapJson.JStr "value")
               , ("result", DapJson.JStr "42")
               , ("children", DapJson.JArr [])
               , ("forced", DapJson.JBool False) ]))
        && dispatch slice16Live (ReqShadowInspect 1 11 64)
             == (slice16Live, RespOk (DapJson.JObj
                  [ ("variablesReference", DapJson.JNum 11)
                  , ("generation", DapJson.JNum 0)
                  , ("state", DapJson.JStr "thunk")
                  , ("result", DapJson.JStr "<thunk: Main.x +env(1W,2R)>")
                  , ("children", DapJson.JArr [])
                  , ("forced", DapJson.JBool False) ]))
        && dispatch slice16Live (ReqShadowInspect 1 12 64)
             == (slice16Live, RespOk (DapJson.JObj
                  [ ("variablesReference", DapJson.JNum 12)
                  , ("generation", DapJson.JNum 0)
                  , ("state", DapJson.JStr "blackholed")
                  , ("result", DapJson.JStr "<blackholed by paused Fiber #1>")
                  , ("children", DapJson.JArr [])
                  , ("forced", DapJson.JBool False) ]))
        && dispatch slice16Live (ReqShadowInspect 1 15 64)
             == (slice16Live, RespOk (DapJson.JObj
                  [ ("variablesReference", DapJson.JNum 15)
                  , ("generation", DapJson.JNum 0)
                  , ("state", DapJson.JStr "cyclic")
                  , ("result", DapJson.JStr "<cyclic 15>")
                  , ("children", DapJson.JArr [])
                  , ("forced", DapJson.JBool False) ]))
        && dispatch slice16Live (ReqShadowInspect 1 13 0)
             == (slice16Live, RespOk (DapJson.JObj
                  [ ("variablesReference", DapJson.JNum 13)
                  , ("generation", DapJson.JNum 0)
                  , ("state", DapJson.JStr "fuel-exhausted")
                  , ("result", DapJson.JStr "<fuel-exhausted 13>")
                  , ("children", DapJson.JArr [])
                  , ("forced", DapJson.JBool False) ]))
        && dispatch slice16Live (ReqShadowInspect 1 13 64)
             == (slice16Live, RespOk (DapJson.JObj
                  [ ("variablesReference", DapJson.JNum 13)
                  , ("generation", DapJson.JNum 0)
                  , ("state", DapJson.JStr "value")
                  , ("result", DapJson.JStr "Main.Cons(<thunk: Main.x +env(1W,2R)>,42)")
                  , ("children", DapJson.JArr
                      [ DapJson.JObj [ ("name", DapJson.JStr "field0")
                                     , ("value", DapJson.JStr "<thunk: Main.x +env(1W,2R)>")
                                     , ("variablesReference", DapJson.JNum 11) ]
                      , DapJson.JObj [ ("name", DapJson.JStr "field1")
                                     , ("value", DapJson.JStr "42")
                                     , ("variablesReference", DapJson.JNum 0) ] ])
                  , ("forced", DapJson.JBool False) ]))
      (slice16Bp, _) = dispatch slice16Live (ReqSetBreakpoints "Live.hs" [9])
      (slice16Swapped, slice16SwapResp) =
        dispatch slice16Bp (ReqHotSwap 7)
      slice16HotSwapOk =
        slice16SwapResp
          == RespOk (DapJson.JObj
               [ ("generation", DapJson.JNum 7)
               , ("breakpoints", DapJson.JArr
                   [ DapJson.JObj [ ("file", DapJson.JStr "Live.hs")
                                  , ("line", DapJson.JNum 9)
                                  , ("verified", DapJson.JBool True) ] ]) ])
        && dispatch slice16Swapped (ReqShadowInspect 1 14 64)
             == (slice16Swapped, RespOk (DapJson.JObj
                  [ ("variablesReference", DapJson.JNum 14)
                  , ("generation", DapJson.JNum 7)
                  , ("state", DapJson.JStr "value")
                  , ("result", DapJson.JStr "42")
                  , ("children", DapJson.JArr [])
                  , ("forced", DapJson.JBool False) ]))
        && case dispatch slice16Swapped (ReqSyncBreakpoints "Live.hs" [3] 7) of
             (sSync, RespOk (DapJson.JObj
               [ ("generation", DapJson.JNum 7)
               , ("breakpoints", DapJson.JArr
                   [ DapJson.JObj [ ("verified", DapJson.JBool True)
                                  , ("line", DapJson.JNum 3) ] ]) ])) ->
               sSync /= slice16Swapped
             (_sSync, _otherResp) -> False
        && dispatch slice16Swapped (ReqSyncBreakpoints "Live.hs" [3] 0)
             == (slice16Swapped, RespError "stale generation 0 (current 7)")
      slice16FailOk =
        dispatch slice16Live (ReqShadowInspect 99 14 64)
          == (slice16Live, RespError "unknown thread 99")
        && dispatch slice16Live (ReqShadowInspect 1 999999 64)
             == (slice16Live, RespError "unknown variablesReference 999999")
        && dispatch slice16Live (ReqShadowInspect 1 14 (-1))
             == (slice16Live, RespError "bad fuel -1")
        && dispatch slice16Live (ReqShadowInspect 1 14 65)
             == (slice16Live, RespError "bad fuel 65")
        && dispatch slice16Live (ReqHotSwap (-1))
             == (slice16Live, RespError "bad generation -1")
        && dispatch slice16Live (ReqSyncBreakpoints "Live.hs" [3] 3)
             == (slice16Live, RespError "stale generation 3 (current 0)")
      slice17Ws =
        workspaceAddFile
          (workspaceAddFile emptyWorkspace 1 "module Lib\nhelper = 1\n" []
            [Decl "helper" (Just "Int") SigComplete True "1" Nothing [] False False False]
            [] [])
          2 "module Main\nimport Lib\nmain = helper\n" []
            [Decl "main" Nothing SigComplete False "helper" Nothing [] False False False]
            [("main", "helper")] []
      slice17Gen = workspaceEpoch slice17Ws
      slice17DefHits =
        [(f, dl, dc, el, ec)
        | (l, c) <- [(t1, t2) | t1 <- [1 .. 5], t2 <- [0 .. 20]]
        , (f, dl, dc, el, ec) <- workspaceDefinitionRangesAt slice17Ws 2 l c]
      slice17NavOk =
        not (null [() | (f, _dl, _dc, _el, _ec) <- slice17DefHits, f == 1])
        && all (\(_f, dl, dc, el, ec) -> (dl, dc) <= (el, ec)) slice17DefHits
        && case slice17DefHits of
             ((f, dl, dc, _el, _ec) : _) ->
               not (null (workspaceReferencesToggled slice17Ws f dl dc True))
               && length (workspaceReferencesToggled slice17Ws f dl dc True)
                    >= length (workspaceReferencesToggled slice17Ws f dl dc False)
               && not (null (workspaceReferencesToggled slice17Ws f dl dc False))
             [] -> False
        && not (null (workspaceSymbolSearch slice17Ws "help" 10))
        && [b | (_f, b, _k, _sl, _sc, _m)
                 <- workspaceSymbolSearch slice17Ws "help" 10]
             == ["helper"]
        && not (null (workspaceSymbolSearch slice17Ws "hlpr" 10))
        && workspaceSymbolSearch slice17Ws "" 10 == []
        && workspaceSymbolSearch slice17Ws "help" 0 == []
        && take 1 (workspaceSymbolSearch slice17Ws "help" 1)
             == take 1 (workspaceSymbolSearch slice17Ws "help" 10)
        && workspaceResolveQualified slice17Ws 2 "Lib.helper"
             `elem` [Just (f, dl, dc)
                    | (f, dl, dc, _el, _ec) <- slice17DefHits]
        && workspaceResolveQualified slice17Ws 2 "Lib.nope" == Nothing
        && workspaceResolveQualified slice17Ws 9 "helper" == Nothing
        && workspaceResolveQualified slice17Ws 2 "Other.helper" == Nothing
        && workspaceDefinitionRangesAt slice17Ws 9 1 1 == []
        && workspaceDefinitionRangesAt slice17Ws 2 0 0 == []
        && workspaceReferencesToggled slice17Ws 9 1 1 True == []
        && workspaceReferencesToggled slice17Ws 2 1 (-1) False == []
        && slice17SymbolCap == 100
        && mcpSlice17Cap == 100
        && (case workspaceDefinitionRangesGen slice17Ws slice17Gen 2 3 8 of
              Right _ranges -> True
              Left _err -> False)
        && (case workspaceDefinitionRangesGen slice17Ws (slice17Gen + 99) 2 3 8 of
              Left e -> e == "stale generation " ++ show (slice17Gen + 99)
                             ++ " (current " ++ show slice17Gen ++ ")"
              Right _ranges -> False)
        && (case workspaceSymbolSearchGen slice17Ws slice17Gen "help" 10 of
              Right hits -> not (null hits)
              Left _err -> False)
        && (case workspaceSymbolSearchGen slice17Ws slice17Gen "" 10 of
              Left e -> "symbol-bad-query:" `isPrefixOf` e
              Right _hits -> False)
        && (case workspaceReferencesGen slice17Ws (slice17Gen + 7) 2 3 8 True of
              Left e -> "stale generation " `isPrefixOf` e
              Right _hits -> False)
      slice17WireOk =
        let srv17 = newServerAt 1 "module Lib\nhelper = 1\n" []
                      [Decl "helper" (Just "Int") SigComplete True "1"
                        Nothing [] False False False]
                      [] []
            run17 msg = snd (handleJson srv17 msg)
            defOut = concat
              [ run17 ("{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":"
                      ++ "\"textDocument/definition\",\"params\":"
                      ++ "{\"file\":1,\"line\":" ++ show l
                      ++ ",\"col\":" ++ show c ++ "}}")
              | l <- [1 .. 3] :: [Int], c <- [0 .. 10] :: [Int] ]
            refsOut = run17 ("{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":"
                             ++ "\"textDocument/references\",\"params\":"
                             ++ "{\"file\":1,\"line\":2,\"col\":2}}")
            refsNoDecl = run17 ("{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":"
                                ++ "\"textDocument/references\",\"params\":"
                                ++ "{\"file\":1,\"line\":2,\"col\":2,"
                                ++ "\"context\":{\"includeDeclaration\":false}}}")
            symOut = run17 ("{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":"
                            ++ "\"workspace/symbol\",\"params\":"
                            ++ "{\"query\":\"help\",\"limit\":10}}")
            symBad = run17 ("{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":"
                            ++ "\"workspace/symbol\",\"params\":"
                            ++ "{\"query\":\"\"}}")
        in any (isInfixOf "\"endLine\"") defOut
           && any (isInfixOf "\"locations\"") refsOut
           && any (isInfixOf "\"locations\"") refsNoDecl
           && any (isInfixOf "helper") symOut
           && any (isInfixOf "containerName") symOut
           && any (isInfixOf "-32602") symBad
      slice17ExcOk =
        validExceptionFilters == ["all", "uncaught"]
        && validWatchAccess == ["read", "write", "readWrite"]
        && (case dispatch slice16Live
                   (ReqSetExceptionBreakpoints ["all", "uncaught"] []) of
              (sExc, RespOk _) -> sessExcFilters sExc == ["all", "uncaught"]
              (_sExc, RespError _msg) -> False)
        && dispatch slice16Live (ReqSetExceptionBreakpoints ["bogus"] [])
             == (slice16Live, RespError "unknown exception filter bogus")
        && dispatch slice16Live
             (ReqSetExceptionBreakpoints ["all"] [("bogus", "p")])
             == (slice16Live, RespError "unknown exception filter bogus")
        && dispatch slice16Live
             (ReqSetExceptionBreakpoints ["all"] [("all", "")])
             == (slice16Live, RespError "bad exception path ")
        && dispatch slice16Live (ReqSetExceptionBreakpoints [] [])
             == (slice16Live, RespOk (DapJson.JObj [("filters", DapJson.JArr [])]))
      slice17WatchOk =
        dispatch slice16Live (ReqDataBreakpointInfo 11)
          == (slice16Live, RespOk (DapJson.JObj
               [ ("dataId", DapJson.JStr "11")
               , ("class", DapJson.JStr "thunk")
               , ("accessTypes", DapJson.JArr
                   [ DapJson.JStr "read"
                   , DapJson.JStr "write"
                   , DapJson.JStr "readWrite" ])
               , ("canWatch", DapJson.JBool True) ]))
        && dispatch slice16Live (ReqDataBreakpointInfo 999)
             == (slice16Live, RespError "unknown variablesReference 999")
        && (case dispatch slice16Live (ReqSetDataBreakpoints [(11, "read")]) of
              (sWp, RespOk _) -> sessWatchpoints sWp == [(11, "read")]
              (_sWp, RespError _msg) -> False)
        && dispatch slice16Live (ReqSetDataBreakpoints [(11, "execute")])
             == (slice16Live, RespError "unknown watchpoint access execute")
        && dispatch slice16Live (ReqSetDataBreakpoints [(999, "read")])
             == (slice16Live, RespError "unknown variablesReference 999")
      slice17LogOk =
        (case dispatch slice16Live
                (ReqSetLogpoint "Live.hs" 9 "hit {x}" "" "") of
           (sLp, RespOk _) ->
             Map.lookup ("Live.hs", 9) (sessLogpoints sLp)
               == Just (Logpoint "hit {x}" "" "")
           (_sLp, RespError _msg) -> False)
        && dispatch slice16Live (ReqSetLogpoint "Live.hs" 0 "m" "" "")
             == (slice16Live, RespError "bad breakpoint line 0")
        && dispatch slice16Live (ReqSetLogpoint "Live.hs" 9 "" "" "")
             == (slice16Live
                , RespError "malformed expression: empty log message")
        && dispatch slice16Live (ReqSetLogpoint "Live.hs" 9 "m" "" "0")
             == (slice16Live
                , RespError "malformed expression: bad hit condition 0")
        && evalLogpointAt slice16Live 1 (Logpoint "m" "" "")
             == Right (Just "m")
        && evalLogpointAt slice16Live 1 (Logpoint "m" "42" "")
             == Right (Just "m")
        && evalLogpointAt slice16Live 1 (Logpoint "m" "Main.x" "")
             == Right Nothing
        && evalLogpointAt slice16Live 1 (Logpoint "m" "takeMVar#" "")
             == Right Nothing
        && evalLogpointAt slice16Live 99 (Logpoint "m" "" "")
             == Left "unknown thread 99"
        && evalLogpointAt slice16Live 1 (Logpoint "" "" "")
             == Left "malformed expression: empty log message"
      slice17McpOk = case mcpEpFound of
        Just ep0 ->
          mcpWatchpoint [11, 13] 11 "read" == Right (11, "read")
          && mcpWatchpoint [11, 13] 11 "execute"
               == Left "unknown watchpoint access execute"
          && mcpWatchpoint [11, 13] 999 "read"
               == Left "unknown variablesReference 999"
          && (case mcpSymbolSearch ep0 "useM" 10 of
                Right hits -> not (null hits)
                Left _err -> False)
          && (case mcpSymbolSearch ep0 "" 10 of
                Left e -> "symbol-bad-query:" `isPrefixOf` e
                Right _hits -> False)
          && (case mcpSymbolSearch ep0 "useM" 0 of
                Left e -> "symbol-bad-query:" `isPrefixOf` e
                Right _hits -> False)
          && (case mcpCrossRefs ep0 "useM" 10 True of
                Right rows -> any (\(_n, _sp, r) -> r == "declaration") rows
                Left _err -> False)
          && (case mcpCrossRefs ep0 "useM" 10 False of
                Right rows -> all (\(_n, _sp, r) -> r == "reference") rows
                Left _err -> False)
          && mcpCrossRefs ep0 "zzz-no-such" 10 True
               == Left "crossrefs-unknown-symbol: unknown symbol: zzz-no-such"
          && mcpCrossRefs ep0 "" 10 True
               == Left "crossrefs-bad-symbol: cross_refs needs a non-empty symbol"
        Nothing -> False
      slice17FailOk =
        dispatch slice16Live (ReqSetExceptionBreakpoints ["all"] [("all", "")])
          == (slice16Live, RespError "bad exception path ")
        && dispatch slice16Live (ReqSetLogpoint "" 9 "m" "" "")
             == (slice16Live, RespError "missing source")
        && singleDefinitionRanges slice17SrvSingle 9 1 1 == []
        && singleDefinitionRanges slice17SrvSingle 1 0 0 == []
        && singleReferencesToggled slice17SrvSingle 9 1 1 True == []
        && singleSymbolSearch slice17SrvSingle "" 10 == []
        && singleSymbolSearch slice17SrvSingle "help" 0 == []
        && workspaceSymbolSearchGen slice17Ws slice17Gen "help" 0
             == Left "symbol-bad-query: workspace/symbol needs a positive limit"
      slice17SrvSingle = newServerAt 1 "module Lib\nhelper = 1\n" []
        [Decl "helper" (Just "Int") SigComplete True "1" Nothing [] False False False]
        [] []
      -- Slice 18 fixtures reuse the Slice 17 two-module workspace
      -- (Lib helper used by Main main) and the parked live session.
      slice18Ws = slice17Ws
      slice18Gen = workspaceEpoch slice17Ws
      slice18Stale g = "stale generation " ++ show g
                        ++ " (current " ++ show slice18Gen ++ ")"
      slice18RenameOk =
        (case workspacePrepareRenameGen slice18Ws slice18Gen 2 3 8 of
           Right (_df, b, _pos) -> b == "helper"
           Left _err -> False)
        && (case workspacePrepareRenameGen slice18Ws (slice18Gen + 3)
                    2 3 8 of
              Left e -> e == slice18Stale (slice18Gen + 3)
              Right _ok -> False)
        && (case workspaceRenameGen slice18Ws slice18Gen 2 3 8 "helper2" of
              Right sites -> sites == sort sites
                             && length sites >= 2
                             && all (\(g, l, c) -> g `elem` [1, 2]
                                                       && l >= 1 && c >= 0)
                                    sites
              Left _err -> False)
        && (case (workspaceRenameGen slice18Ws slice18Gen 2 3 8 "helper2"
                 , workspaceRenameGen slice18Ws slice18Gen 2 3 8 "helper2") of
              (Right s1, Right s2) -> s1 == s2
              (_e1, _e2) -> False)
        && isValidModuleId "Lib"
        && isValidModuleId "Main.Sub"
        && not (isValidModuleId "9bad")
        && not (isValidModuleId "lib")
        && not (isValidModuleId "")
        && workspaceRenameGen slice18Ws slice18Gen 2 3 8 "9bad.helper2"
             == Left ("rename-bad-module: invalid module identifier: "
                     ++ "9bad.helper2")
        && workspaceRenameGen slice18Ws slice18Gen 2 3 8 "Lib.helper2"
             == Left ("rename-foreign-symbol: target outside home "
                     ++ "modules: Lib.helper2")
        && workspaceRenameGen slice18Ws slice18Gen 2 3 8 "where"
             == Left "rename-reserved-name: reserved rename target: where"
        && workspaceRenameGen slice18Ws slice18Gen 2 3 8 "main"
             == Left "rename-collision: rename target already bound: main"
        && (case workspaceRenameGen slice18Ws slice18Gen 2 3 8 "helper2" of
              Right sites ->
                let body = workspaceRenameEditJson sites "helper" "helper2"
                in isInfixOf "\"documentChanges\"" body
                   && isInfixOf "\"uri\":\"file://1\"" body
                   && isInfixOf "\"uri\":\"file://2\"" body
                   && isInfixOf "\"newText\":\"helper2\"" body
              Left _err -> False)
        && (case workspaceRenameGen slice18Ws (slice18Gen + 3) 2 3 8
                    "helper2" of
              Left e -> e == slice18Stale (slice18Gen + 3)
              Right _ok -> False)
      slice18HighOk =
        let hits = workspaceHighlightsAt slice18Ws 2 3 8
        in not (null hits)
           && hits == sort hits
           && any (\(_f, _a, _b, _c, _d, k) -> k == 3) hits
           && any (\(_f, _a, _b, _c, _d, k) -> k == 2) hits
           && workspaceHighlightsAt slice18Ws 9 1 1 == []
           && workspaceHighlightsAt slice18Ws 2 0 0 == []
           && (case workspaceHighlightsGen slice18Ws slice18Gen 2 3 8 of
                 Right h -> h == hits
                 Left _err -> False)
           && workspaceHighlightsGen slice18Ws (slice18Gen + 5) 2 3 8
                == Left (slice18Stale (slice18Gen + 5))
           && slice18WireHigh
      slice18WireHigh =
        let srv18 = newServerAt 1 "module Lib\nhelper = 1\nmain = helper\n"
                      []
                      [Decl "helper" (Just "Int") SigComplete True "1"
                        Nothing [] False False False
                      ,Decl "main" Nothing SigComplete False "helper"
                        Nothing [] False False False]
                      [("main", "helper")] []
            run18 msg = snd (handleJson srv18 msg)
            hlOut = concat
              (run18 ("{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":"
                      ++ "\"textDocument/documentHighlight\",\"params\":"
                      ++ "{\"file\":1,\"line\":3,\"col\":8}}"))
            hlStale = run18 ("{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":"
                             ++ "\"textDocument/documentHighlight\","
                             ++ "\"params\":{\"file\":1,\"line\":3,"
                             ++ "\"col\":8,\"generation\":9999}}")
            hlBad = concat
              (run18 ("{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":"
                      ++ "\"textDocument/documentHighlight\",\"params\":"
                      ++ "{\"file\":1,\"line\":99,\"col\":0}}"))
            rnEdit = concat
              (run18 ("{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":"
                      ++ "\"textDocument/rename\",\"params\":"
                      ++ "{\"file\":1,\"line\":3,\"col\":8,"
                      ++ "\"newName\":\"helper2\","
                      ++ "\"workspaceEdit\":true}}"))
            rnStale = run18 ("{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":"
                             ++ "\"textDocument/rename\",\"params\":"
                             ++ "{\"file\":1,\"line\":3,\"col\":8,"
                             ++ "\"newName\":\"helper2\","
                             ++ "\"generation\":9999}}")
        in isInfixOf "\"kind\":3" hlOut
           && isInfixOf "\"kind\":2" hlOut
           && any (isInfixOf "-32602") hlStale
           && any (isInfixOf "stale generation") hlStale
           && isInfixOf "\"highlights\":[]" hlBad
           && isInfixOf "\"documentChanges\"" rnEdit
           && isInfixOf "\"newText\":\"helper2\"" rnEdit
           && any (isInfixOf "-32602") rnStale
      slice18LensOk =
        let lenses = workspaceCodeLens18 slice18Ws 1
        in not (null lenses)
           && lenses == sort lenses
           && any (\(_l, t) -> "refs: " `isPrefixOf` t) lenses
           && any (\(_l, t) -> ": " `isPrefixOf` t) lenses
           && workspaceCodeLens18 slice18Ws 9 == []
           && (case workspaceCodeLensGen slice18Ws slice18Gen 1 of
                 Right ls -> ls == lenses
                 Left _err -> False)
           && workspaceCodeLensGen slice18Ws (slice18Gen + 5) 1
                == Left (slice18Stale (slice18Gen + 5))
           && 2 `elem` workspaceDirtyFiles slice18Ws 1 True
           && workspaceDirtyFiles slice18Ws 1 False == [1]
           && workspaceDirtyFiles slice18Ws 9 True == []
           && slice18WireLens
      slice18WireLens =
        let srv18 = newServerAt 1 "module Lib\nhelper = 1\nmain = helper\n"
                      []
                      [Decl "helper" (Just "Int") SigComplete True "1"
                        Nothing [] False False False
                      ,Decl "main" Nothing SigComplete False "helper"
                        Nothing [] False False False]
                      [("main", "helper")] []
            run18 msg = snd (handleJson srv18 msg)
            lensOut = concat
              (run18 ("{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":"
                      ++ "\"textDocument/codeLens\",\"params\":{}}"))
            prepStale = run18 ("{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":"
                               ++ "\"textDocument/prepareRename\","
                               ++ "\"params\":{\"file\":1,\"line\":3,"
                               ++ "\"col\":8,\"generation\":9999}}")
        in isInfixOf "\"refs: " lensOut
           && isInfixOf "\": Int\"" lensOut
           && any (isInfixOf "-32602") prepStale
      slice18SwapOk =
        dispatch slice16Live (ReqRenameSymbol "main" "main2")
          == (slice16Live, RespOk (DapJson.JObj
               [ ("oldName", DapJson.JStr "main")
               , ("newName", DapJson.JStr "main2")
               , ("generation", DapJson.JNum 0)
               , ("affected", DapJson.JArr
                   [ DapJson.JObj [ ("threadId", DapJson.JNum 1)
                                  , ("name", DapJson.JStr "main") ] ]) ]))
        && dispatch slice16Live (ReqRenameSymbol "nope" "x2")
             == (slice16Live
                , RespError "rename-no-symbol: unknown symbol: nope")
        && dispatch slice16Live (ReqRenameSymbol "main" "where")
             == (slice16Live
                , RespError "rename-reserved-name: reserved rename target: where")
        && dispatch slice16Live (ReqRenameSymbol "main" "strictAdd")
             == (slice16Live
                , RespError "rename-collision: rename target already bound: strictAdd")
        && dispatch slice16Live (ReqRenameSymbol "main" "Lib.x2")
             == (slice16Live
                , RespError "rename-foreign-symbol: target outside home modules: Lib.x2")
        && dispatch slice16Live (ReqRenameSymbol "main" "9bad.x2")
             == (slice16Live
                , RespError "rename-bad-module: invalid module identifier: 9bad.x2")
        && hotSwapDiff [("f", "F.hs", 1, 3)] [("f", "F.hs", 1, 4)
                                             ,("g", "G.hs", 1, 2)]
                       [("F.hs", [2]), ("G.hs", [9])]
             == HotSwapDiff ["f"] ["g"] [] [("F.hs", 2)]
        && (case dispatch slice16Live
                   (ReqHotSwapDiff 0 [("main", "Main.hs", 9, 20)]
                                      [("main", "Main.hs", 9, 21)]) of
              (_s, RespOk _) -> True
              (_s, RespError _msg) -> False)
        && dispatch slice16Live (ReqHotSwapDiff 7 [] [])
             == (slice16Live
                , RespError "stale generation 7 (current 0)")
        && slice18HotMcp
      slice18HotMcp = case mcpEpFound of
        Just ep0 ->
          let dSame = mcpHotSwapDiff ep0 ep0 []
              dBps = mcpHotSwapDiff ep0 ep0 [("LibM.hs", [2])]
          in hsdChanged dSame == []
             && hsdAdded dSame == []
             && hsdRemoved dSame == []
             && hsdAffected dSame == []
             && hsdAffected dBps == []
             && hotSwapDiff (mcpInv ep0) (mcpInv ep0) []
                  == HotSwapDiff [] [] [] []
        Nothing -> False
        where
          mcpInv ep = [(n, f, s, e)
                      | d <- Map.elems (Ep.epDecls ep)
                      , let n = Ep.declName d
                      , let f = Ep.declFile d
                      , let s = spanStartLine (Ep.declSpan d)
                      , let e = spanEndLine (Ep.declSpan d)]
      slice18McpOk = case mcpEpFound of
        Just ep0 ->
          (case mcpRenameSymbol ep0 "incM" "incM2" of
             Right plan ->
               mrpSymbol plan == "incM"
               && mrpNewName plan == "incM2"
               && sort [n | (n, _sp) <- mrpSites plan]
                    == ["incM", "useM"]
             Left _err -> False)
          && mcpRenameSymbol ep0 "incM" "where"
               == Left "rename-reserved-name: reserved rename target: where"
          && mcpRenameSymbol ep0 "incM" "useM"
               == Left "rename-collision: rename target already bound: useM"
          && mcpRenameSymbol ep0 "incM" "LibM.incM2"
               == Left ("rename-foreign-symbol: target outside home "
                        ++ "modules: LibM.incM2")
          && mcpRenameSymbol ep0 "incM" "9bad.incM2"
               == Left ("rename-bad-module: invalid module identifier: "
                        ++ "9bad.incM2")
          && mcpRenameSymbol ep0 "" "x"
               == Left ("rename-bad-symbol: "
                        ++ "rename_symbol needs a non-empty symbol")
          && mcpRenameSymbol ep0 "nope" "x"
               == Left "unknown symbol: nope"
          && "ghcd.rename_symbol" `elem` extraCallTools
          && "ghcd.hot_swap_diff" `elem` extraCallTools
          && "ghcd_rename_symbol" `elem` extraCallTools
          && "ghcd_hot_swap_diff" `elem` extraCallTools
        Nothing -> False
      slice18FailOk =
        workspacePrepareRenameGen slice18Ws (slice18Gen + 3) 2 3 8
          == Left (slice18Stale (slice18Gen + 3))
        && workspaceRenameGen slice18Ws (slice18Gen + 3) 2 3 8 "helper2"
             == Left (slice18Stale (slice18Gen + 3))
        && workspaceHighlightsGen slice18Ws (slice18Gen + 5) 2 3 8
             == Left (slice18Stale (slice18Gen + 5))
        && workspaceCodeLensGen slice18Ws (slice18Gen + 5) 1
             == Left (slice18Stale (slice18Gen + 5))
        && singlePrepareGen slice17SrvSingle 41 1 2 1
             == Left "stale generation 41 (current 0)"
        && singleRenameGen slice17SrvSingle 41 1 2 1 "helper2"
             == Left "stale generation 41 (current 0)"
        && singleHighlightsAt slice17SrvSingle 9 1 1 == []
        && singleCodeLens18 slice17SrvSingle
             == sort (singleCodeLens18 slice17SrvSingle)
        && dispatch slice16Live (ReqRenameSymbol "main" "")
             == (slice16Live
                , RespError "rename-reserved-name: reserved rename target: ")
        && dispatch slice16Live (ReqHotSwapDiff 3 [] [])
             == (slice16Live
                , RespError "stale generation 3 (current 0)")
        && "ghcd.rename_symbol" `notElem` toolNames
        && "ghcd.hot_swap_diff" `notElem` toolNames
      -- Slice 19 fixtures reuse the Slice 17/18 workspace plus one
      -- unformatted single-file server, one hole buffer (parsed
      -- diagnostics make formatting refuse) and the parked live
      -- session for history navigation.
      slice19FmtSrv = newServerAt 1 "module Lib\nimport  Data.List\nhelper = 1   \n"
        []
        [Decl "helper" (Just "Int") SigComplete True "1"
          Nothing [] False False False]
        [] []
      slice19HoleSrv = newServerAt 1 "module Lib\nhelper = _\n"
        []
        [Decl "helper" (Just "Int") SigComplete True "1"
          Nothing [] False False False]
        [] []
      slice19FmtText = "module Lib\nimport Data.List\nhelper = 1\n"
      slice19FormatOk =
        singleFormatting slice19FmtSrv == Right slice19FmtText
        && (case singleFormatting slice19HoleSrv of
              Left e -> "format-syntax-error:" `isPrefixOf` e
              Right _t -> False)
        && (case singleFormatting
                   (newServerAt 1 slice19FmtText []
                     [Decl "helper" (Just "Int") SigComplete True "1"
                       Nothing [] False False False]
                     [] []) of
              Right t2 -> t2 == slice19FmtText
              Left _e -> False)
        && (case workspaceFormatting slice18Ws 2 of
              Right _t -> True
              Left _e -> False)
        && workspaceFormatting slice18Ws 2
             == workspaceFormatting slice18Ws 2
      slice19WireOk =
        let run19 msg = snd (handleJson slice19FmtSrv msg)
            fmtOut = concat
              (run19 ("{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":"
                     ++ "\"textDocument/formatting\",\"params\":{}}"))
            fmtAgain = concat
              (run19 ("{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":"
                      ++ "\"textDocument/formatting\",\"params\":{}}"))
            fmtStale = run19 ("{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":"
                              ++ "\"textDocument/formatting\","
                              ++ "\"params\":{\"generation\":9999}}")
            fmtBadFile = run19 ("{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":"
                                ++ "\"textDocument/formatting\","
                                ++ "\"params\":{\"file\":9}}")
            fmtHole = snd (handleJson slice19HoleSrv
              ("{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":"
               ++ "\"textDocument/formatting\",\"params\":{}}"))
            capsOut = concat
              (run19 ("{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":"
                      ++ "\"initialize\",\"params\":{}}"))
            tokOut = concat
              (run19 ("{\"jsonrpc\":\"2.0\",\"id\":6,\"method\":"
                      ++ "\"textDocument/semanticTokens/full\","
                      ++ "\"params\":{}}"))
            prepOut = concat
              (run19 ("{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":"
                      ++ "\"callHierarchy/prepare\",\"params\":"
                      ++ "{\"file\":1,\"line\":3,\"col\":2}}"))
        in isInfixOf ("\"newText\":\"" ++ "module Lib\\nimport Data.List\\nhelper = 1\\n" ++ "\"") fmtOut
           && fmtOut == fmtAgain
           && any (isInfixOf "stale generation") fmtStale
           && any (isInfixOf "-32602") fmtStale
           && any (isInfixOf "format-unknown-file") fmtBadFile
           && any (isInfixOf "format-syntax-error") fmtHole
           && isInfixOf "documentFormatting" capsOut
           && isInfixOf "\"data\":" tokOut
           && isInfixOf "\"items\":" prepOut
      slice19HistOk =
        dispatch emptySession ReqEpochHistory
          == (emptySession, RespOk (DapJson.JObj
               [ ("depth", DapJson.JNum 0)
               , ("generation", DapJson.JNum 0)
               , ("atEpochZero", DapJson.JBool True) ]))
        && epochHistoryDepth emptySession == 0
        && (case dispatch slice16Live (ReqStepIn 1) of
              (stepped, RespOk _b) ->
                epochHistoryDepth stepped == 1
                && dispatch stepped ReqEpochHistory
                     == (stepped, RespOk (epochHistoryJson stepped))
                && (case dispatch stepped ReqStepBack of
                      (restored, RespOk _b2) ->
                        epochHistoryDepth restored == 0
                      (_s, RespError _m) -> False)
              (_s, RespError _m) -> False)
        && dispatch emptySession ReqStepBack
             == (emptySession
                , RespError "empty journal: nothing to step back to")
      (slice19HierOk, slice19McpOk, slice19HierFailOk) =
        case mcpEpFound of
          Nothing -> (False, False, False)
          Just mcpEp ->
            let hierOk =
                  mcpCallHierarchy mcpEp "AppM.hs" 3 7
                    == (case (mcpCallPrepare mcpEp "AppM.hs" 3 7
                             , mcpCallIncoming mcpEp "useM"
                             , mcpCallOutgoing mcpEp "useM") of
                          (Right (n, sp), Right ins, Right outs) ->
                            Right (n, sp, ins, outs)
                          (Left e, _, _) -> Left e
                          (_, Left e, _) -> Left e
                          (_, _, Left e) -> Left e)
                  && (case mcpCallHierarchy mcpEp "AppM.hs" 3 7 of
                        Right ("useM", _sp, [], [("incM", _sp2)]) -> True
                        _other -> False)
                hierMcpOk = "ghcd.call_hierarchy" `elem` extraCallTools
                            && "ghcd_call_hierarchy" `elem` extraCallTools
                            && "ghcd.call_hierarchy" `notElem` toolNames
                            && "ghcd_call_hierarchy" `notElem` toolNames
                hierFailOk =
                  mcpCallHierarchy mcpEp "Nope.hs" 1 1
                    == Left "symbol-unknown-file: unknown file: Nope.hs"
                  && mcpCallHierarchy mcpEp "AppM.hs" 0 1
                       == Left ("symbol-bad-position: "
                                ++ "call_prepare needs a positive line "
                                ++ "and non-negative col")
                  && mcpCallHierarchy mcpEp "AppM.hs" 99 1
                       == Left "symbol-no-symbol: no symbol at AppM.hs:99:1"
            in (hierOk, hierMcpOk, hierFailOk)
      slice19FailOk =
        workspaceFormatting slice18Ws 9
          == Left "format-unknown-file: unknown file"
        && workspaceFormattingGen slice18Ws (slice18Gen + 5) 2
             == Left (slice18Stale (slice18Gen + 5))
        && singleFormattingGen slice19FmtSrv 41
             == Left "stale generation 41 (current 0)"
        && slice19HierFailOk
      -- Slice 20 fixtures reuse the Slice 18 workspace (Lib helper
      -- used by Main main), the parked live session and the MCP
      -- epoch for the folder, watched-overlay, restart, hover and
      -- impact checks.
      slice20FoldersOk =
        workspaceFoldersOf emptyWorkspace == []
        && parseFolderUri "file:///ws" == Right "/ws"
        && parseFolderUri "file:///ws/lib" == Right "/ws/lib"
        && (case parseFolderUri "file:///ws/../etc" of
              Left e -> "folders-bad-uri:" `isPrefixOf` e
              Right _p -> False)
        && parseFolderUri "http:///ws"
             == Left "folders-bad-uri: not a file URI: http:///ws"
        && parseFolderUri "file://"
             == Left "folders-bad-uri: malformed folder URI: file://"
        && (case workspaceApplyFolders emptyWorkspace
                   [FolderAdd "file:///ws", FolderAdd "file:///ws/lib"] of
              Right (_ws, folders) -> folders == ["/ws", "/ws/lib"]
              Left _e -> False)
        && (case workspaceApplyFolders emptyWorkspace
                   [FolderAdd "file:///ws", FolderAdd "file:///ws"] of
              Right (_ws, folders) -> folders == ["/ws"]
              Left _e -> False)
        && (case workspaceApplyFolders emptyWorkspace
                   [FolderRemove "file:///ws"] of
              Left e -> e == "folders-unknown-folder: "
                             ++ "not a workspace folder: file:///ws"
              Right _ok -> False)
      slice20WatchedOk =
        parseWatchedUri "file://2" == Right 2
        && (case parseWatchedUri "file://../evil" of
              Left e -> "watchedfiles-path-escape:" `isPrefixOf` e
              Right _f -> False)
        && (case parseWatchedUri "file://x" of
              Left e -> "watchedfiles-bad-uri:" `isPrefixOf` e
              Right _f -> False)
        && (case parseWatchedUri "other://1" of
              Left e -> "watchedfiles-bad-uri:" `isPrefixOf` e
              Right _f -> False)
        && watchedChangeKind 2 == Right True
        && watchedChangeKind 3 == Right False
        && (case watchedChangeKind 9 of
              Left e -> "watchedfiles-bad-kind:" `isPrefixOf` e
              Right _b -> False)
        && workspaceApplyWatchedOverlay slice18Ws (Set.fromList [2])
             [WatchedDelete 2]
             == Right ([], slice18Ws)
        && workspaceEpoch slice18Ws == slice18Gen
        && (case workspaceApplyWatchedOverlay slice18Ws Set.empty
                   [WatchedDelete 9] of
              Left e -> e == "watcheddelta-unknown-file: unknown file"
              Right _ok -> False)
      slice20WireOk =
        let run20 msg = snd (handleJson slice19FmtSrv msg)
            watched = run20 ("{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":"
                             ++ "\"workspace/didChangeWatchedFiles\","
                             ++ "\"params\":{\"changes\":[{\"uri\":\"file://1\","
                             ++ "\"type\":2}]}}")
            watchedOverlay = run20 ("{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":"
                                    ++ "\"workspace/didChangeWatchedFiles\","
                                    ++ "\"params\":{\"changes\":[{\"uri\":"
                                    ++ "\"file://1\",\"type\":2}],"
                                    ++ "\"overlayDirty\":[1]}}")
            watchedStale = run20 ("{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":"
                                  ++ "\"workspace/didChangeWatchedFiles\","
                                  ++ "\"params\":{\"generation\":41,\"changes\":"
                                  ++ "[{\"uri\":\"file://1\",\"type\":2}]}}")
            (srvFoldersAdded, foldersAddedOut) =
              handleJson slice19FmtSrv
                ("{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":"
                 ++ "\"workspace/didChangeWorkspaceFolders\","
                 ++ "\"params\":{\"event\":{\"added\":[{\"uri\":"
                 ++ "\"file:///ws\"},{\"uri\":\"file:///lib\"}],"
                 ++ "\"removed\":[]}}}")
            foldersListed = snd (handleJson srvFoldersAdded
              ("{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":"
               ++ "\"workspace/workspaceFolders\",\"params\":{}}"))
            foldersBad = run20 ("{\"jsonrpc\":\"2.0\",\"id\":6,\"method\":"
                                ++ "\"workspace/didChangeWorkspaceFolders\","
                                ++ "\"params\":{\"event\":{\"added\":[{\"uri\":"
                                ++ "\"file:///ws/../etc\"}],"
                                ++ "\"removed\":[]}}}")
            foldersUnknown = run20 ("{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":"
                                    ++ "\"workspace/didChangeWorkspaceFolders\","
                                    ++ "\"params\":{\"event\":{\"added\":[],"
                                    ++ "\"removed\":[{\"uri\":\"file:///ws\"}]}}}")
        in any (isInfixOf "\"dirty\":[1]") watched
           && any (isInfixOf "\"generation\":1") watched
           && any (isInfixOf "\"skipped\":[1]") watchedOverlay
           && any (isInfixOf "\"generation\":0") watchedOverlay
           && any (isInfixOf "stale generation 41 (current 0)") watchedStale
           && any (isInfixOf "-32602") watchedStale
           && any (isInfixOf "\"applied\":true") foldersAddedOut
           && any (isInfixOf "/lib") foldersListed
           && any (isInfixOf "/ws") foldersListed
           && any (isInfixOf "folders-bad-uri") foldersBad
           && any (isInfixOf "folders-unknown-folder") foldersUnknown
      slice20RestartOk =
        (case dispatch slice16Live (ReqRestartFrame 1 2 0) of
           (restarted, RespOk body) ->
             body == DapJson.JObj [ ("restarted", DapJson.JBool True)
                                  , ("frameId", DapJson.JNum 2) ]
             && epochHistoryDepth restarted == 1
             && hoverBindingOf restarted livePausedFiber "r0"
                  == hoverBindingOf slice16Live livePausedFiber "r0"
           (_s, RespError _m) -> False)
        && (case dispatch slice16Live (ReqRestartFrame 1 1 0) of
              (_s, RespOk body) ->
                body == DapJson.JObj [ ("restarted", DapJson.JBool True)
                                     , ("frameId", DapJson.JNum 1) ]
              (_s, RespError _m) -> False)
      slice20RestartFailOk =
        dispatch slice16Live (ReqRestartFrame 9 1 0)
          == (slice16Live, RespError "unknown thread 9")
        && dispatch slice16Live (ReqRestartFrame 1 9 0)
          == (slice16Live, RespError "unknown frame 9")
        && dispatch slice16Live (ReqRestartFrame 1 1 5)
          == (slice16Live, RespError "stale snapshot 5 (current 0)")
        && dispatch slice16Swapped (ReqHotSwap 3)
          == (slice16Swapped, RespError "epoch-rollback 3 (current 7)")
        && dispatch slice16Swapped (ReqHotSwap 7) == (slice16Swapped
          , RespOk (DapJson.JObj
              [ ("generation", DapJson.JNum 7)
              , ("breakpoints", DapJson.JArr
                  [ DapJson.JObj [ ("file", DapJson.JStr "Live.hs")
                                 , ("line", DapJson.JNum 9)
                                 , ("verified", DapJson.JBool True) ] ]) ]))
        && restartRefusal livePausedFiber
             (DapFrame "native:rt" ActiveFrame "p" 1 2 Nothing) 1
             == Just "cannot restart native frame native:rt"
        && restartRefusal livePausedFiber
             (DapFrame "ffi:call" ActiveFrame "p" 1 2 Nothing) 1
             == Just "cannot restart native frame ffi:call"
        && restartRefusal livePausedFiber
             (DapFrame "f" CatchFrame "p" 1 2 Nothing) 1
             == Just "cannot restart catch frame 1"
        && restartRefusal
             (livePausedFiber { fiberMask = MaskedUninterruptible })
             (DapFrame "f" ActiveFrame "p" 1 1 Nothing) 1
             == Just "cannot restart uninterruptible frame 1"
        && (let unint = addThread emptySession 1
                          (livePausedFiber
                            { fiberMask = MaskedUninterruptible })
            in dispatch unint (ReqRestartFrame 1 1 0)
                 == (unint
                    , RespError "cannot restart uninterruptible frame 1"))
      slice20HoverOk =
        dispatch slice16Live (ReqHoverEval 1 1 "r0")
          == (slice16Live, RespOk (DapJson.JObj
               [ ("result", DapJson.JStr "Main.x")
               , ("type", DapJson.JStr "binding") ]))
        && dispatch slice16Live (ReqHoverEval 1 2 "Main.x")
          == (slice16Live, RespOk (DapJson.JObj
               [ ("result", DapJson.JStr "<thunk: Main.x +env(1W,2R)>")
               , ("type", DapJson.JStr "thunk") ]))
        && dispatch slice16Live (ReqHoverEval 1 1 "main")
          == (slice16Live, RespOk (DapJson.JObj
               [ ("result", DapJson.JStr
                   "main at line 9 (Main.main (Main.hs:1:1))")
               , ("type", DapJson.JStr "frame") ]))
        && validHoverIdent "r0"
        && validHoverIdent "Main.x"
        && not (validHoverIdent "9lives")
        && hoverRefusal "putStrLn x"
             == "refusing effectful expression: putStrLn x"
        && hoverRefusal "9lives"
             == "bad expression: not a simple snapshot binding: 9lives"
      slice20HoverFailOk =
        dispatch slice16Live (ReqHoverEval 9 1 "r0")
          == (slice16Live, RespError "unknown thread 9")
        && dispatch slice16Live (ReqHoverEval 1 9 "r0")
          == (slice16Live, RespError "unknown frame 9")
        && dispatch slice16Live (ReqHoverEval 1 1 "putStrLn x")
          == (slice16Live
             , RespError "refusing effectful expression: putStrLn x")
        && dispatch slice16Live (ReqHoverEval 1 1 "x = 1")
          == (slice16Live, RespError "refusing effectful expression: x = 1")
        && dispatch slice16Live (ReqHoverEval 1 1 "9lives")
          == (slice16Live
             , RespError "bad expression: not a simple snapshot binding: 9lives")
        && dispatch slice16Live (ReqHoverEval 1 1 "nope")
          == (slice16Live, RespError "unknown symbol nope")
      (slice20SccOk, slice20SccFailOk) =
        case mcpEpFound of
          Nothing -> (False, False)
          Just mcpEp ->
            let sccOk =
                  (case mcpSccImpact mcpEp "incM" of
                     Right impact ->
                       sciChanged impact == ["incM"]
                       && sciDependents impact == ["useM"]
                       && sciScope impact == ["incM", "useM"]
                       && sciFiles impact == ["AppM.hs", "LibM.hs"]
                     Left _e -> False)
                  && (case (mcpSccImpact mcpEp "incM"
                           , mcpSccImpact mcpEp "AppM.hs") of
                        (Right bySym, Right byFile) ->
                          sciDependents byFile == []
                          && sciChanged byFile == ["useM"]
                          && sciScope bySym
                               == sciChanged bySym ++ sciScope byFile
                        (_e1, _e2) -> False)
                  && (case mcpSccImpact mcpEp "incM" of
                        Right impact ->
                          McpJson.renderJson (renderSccImpact impact)
                            == ("{\"changed\":[\"incM\"],"
                                ++ "\"dependents\":[\"useM\"],"
                                ++ "\"scope\":[\"incM\",\"useM\"],"
                                ++ "\"files\":[\"AppM.hs\",\"LibM.hs\"]}")
                        Left _e -> False)
                  && "ghcd.scc_impact" `elem` extraCallTools
                  && "ghcd_scc_impact" `elem` extraCallTools
                  && "ghcd.scc_impact" `notElem` toolNames
                in (sccOk
                   , mcpSccImpact mcpEp "nope"
                       == Left ("symbol-unknown-symbol: "
                                ++ "unknown symbol or module: nope")
                     && mcpSccImpact mcpEp ""
                       == Left ("symbol-bad-query: scc_impact needs "
                                ++ "a non-empty symbol or module"))
      -- Slice 21 fixtures reuse the Slice 19 hole server (a typed
      -- hole over @helper@), the parked live session and the hole
      -- epoch for the pull-diagnostic delta, range inlay,
      -- reversible edits, conditional watchpoints and hole
      -- candidates.
      slice21Ws = workspaceAddFile emptyWorkspace 1 "module Lib\nhelper = _\n" []
        [Decl "helper" (Just "Int") SigComplete True "_" Nothing [] False False False]
        [] []
      slice21First = workspacePullDiagnostic slice19HoleSrv Nothing
      slice21DiagOk =
        case slice21First of
          ("full", tag, items) ->
            take 5 tag == "diag-"
            && not (null items)
            && workspacePullDiagnostic slice19HoleSrv (Just tag)
                 == ("unchanged", tag, [])
            && workspacePullDiagnostic slice19HoleSrv (Just "diag-stale")
                 == ("full", tag, items)
            && pullDiagnosticJson ("full", tag, [(1, 7, "hole \"x\"")])
                 == ("{\"kind\":\"full\",\"resultId\":\"" ++ tag
                     ++ "\",\"items\":[{\"file\":1,\"line\":7,"
                     ++ "\"message\":\"hole \\\"x\\\"\"}]}")
            && case workspacePullDiagnosticReport slice21Ws (Just 1) Nothing of
                 Right ("full", tagB, _itemsB) ->
                   take 5 tagB == "diag-"
                   && workspacePullDiagnosticReport slice21Ws (Just 1)
                                                    (Just tagB)
                        == Right ("unchanged", tagB, [])
                 _otherwise -> False
          _otherwise -> False
      slice21DiagFailOk =
        workspacePullDiagnosticReport slice21Ws (Just 9) Nothing
          == Left "diag-unknown-file: unknown file"
      slice21EditOk =
        case handleJson slice19HoleSrv
               ("{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":"
                ++ "\"textDocument/didChange\",\"params\":"
                ++ "{\"contentChanges\":[{\"text\":"
                ++ "\"module Lib\\nhelper = 1\\n\"}]}}") of
          (srvAfter, _outs) ->
            case (workspacePullDiagnostic slice19HoleSrv Nothing,
                  workspacePullDiagnostic srvAfter Nothing) of
              (("full", tagBefore, _), ("full", tagAfter, _)) ->
                tagBefore /= tagAfter
                && workspacePullDiagnostic srvAfter (Just tagAfter)
                     == ("unchanged", tagAfter, [])
                && case snd (handleJson srvAfter
                              ("{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":"
                               ++ "\"textDocument/diagnostic\","
                               ++ "\"params\":{}}")) of
                     [body] -> isInfixOf "\"kind\":\"full\"" body
                               && isInfixOf tagAfter body
                               && isInfixOf "\"resultId\"" body
                     _otherwise -> False
              _otherwise -> False
      slice21WireOk =
        case workspacePullDiagnostic slice19HoleSrv Nothing of
          ("full", tag, _) ->
            case snd (handleJson slice19HoleSrv
                       ("{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":"
                        ++ "\"textDocument/diagnostic\",\"params\":"
                        ++ "{\"previousResultId\":\"" ++ tag ++ "\"}}")) of
              [body] -> isInfixOf "\"kind\":\"unchanged\"" body
                        && isInfixOf "\"items\":[]" body
                        && isInfixOf tag body
              _otherwise -> False
          _otherwise -> False
        && case snd (handleJson slice19HoleSrv
                     ("{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":"
                      ++ "\"textDocument/diagnostic\","
                      ++ "\"params\":{\"file\":9}}")) of
             [body] -> isInfixOf "diag-unknown-file" body
                       && isInfixOf "-32602" body
             _otherwise -> False
      slice21HintOk =
        let run21 msg = snd (handleJson slice19HoleSrv msg)
            full = concat (run21 ("{\"jsonrpc\":\"2.0\",\"id\":11,\"method\":"
                                  ++ "\"textDocument/inlayHint\","
                                  ++ "\"params\":{}}"))
            narrow = concat (run21 ("{\"jsonrpc\":\"2.0\",\"id\":12,\"method\":"
                                    ++ "\"textDocument/inlayHint\","
                                    ++ "\"params\":{\"range\":{\"start\":"
                                    ++ "{\"line\":0,\"character\":0},"
                                    ++ "\"end\":{\"line\":5,"
                                    ++ "\"character\":0}}}}"))
            legacy = concat (run21 ("{\"jsonrpc\":\"2.0\",\"id\":12,\"method\":"
                                    ++ "\"textDocument/inlayHint\","
                                    ++ "\"params\":{\"startLine\":1,"
                                    ++ "\"endLine\":6}}"))
            bad = concat (run21 ("{\"jsonrpc\":\"2.0\",\"id\":14,\"method\":"
                                 ++ "\"textDocument/inlayHint\","
                                 ++ "\"params\":{\"range\":{\"start\":1,"
                                 ++ "\"end\":{\"line\":5,"
                                 ++ "\"character\":0}}}}"))
        in isInfixOf "\"label\"" full
           && not (null narrow)
           && narrow == legacy
           && isInfixOf "inlay-bad-range" bad
           && isInfixOf "-32602" bad
           && importLineOf ["module Lib", "import Data.List", "helper = 1"]
                           "Data.List"
                == Just 2
           && importLineOf ["  import qualified Data.Map as M", "x = 1"]
                           "Data.Map"
                == Just 1
           && importLineOf ["module Lib", "helper = 1"] "Data.List"
                == Nothing
      slice21ActionsOk =
        let noSigSrv = newServerAt 1 "module Lib\nhelper = 1\n" []
              [Decl "helper" Nothing SigComplete False "1" Nothing [] False False False]
              [] []
            impSrv = newServerAt 1 "module Lib\nimport Lib\nhelper = 1\n" []
              [Decl "helper" (Just "Int") SigComplete True "1" Nothing [] False False False]
              [] []
            docLs = lines "module Lib\nimport Lib\nhelper = 1\n"
        in case workspaceCodeActionEdits noSigSrv 2 of
             ("add missing signature", "quickfix", editJson) : _rest ->
               let s = declStartOf noSigSrv "helper"
               in isInfixOf "\"changes\"" editJson
                  && isInfixOf ("\"startLine\":" ++ show s) editJson
                  && isInfixOf ("\"endLine\":" ++ show s) editJson
                  && isInfixOf "\\n\"" editJson
                  && isInfixOf "\"newText\":\"helper :: " editJson
                  && case workspaceCodeActionEdits impSrv 3 of
                       triples ->
                         any (\(t, k, e) -> t == "remove unused import Lib"
                                             && k == "quickfix"
                                             && isInfixOf "\"newText\":\"\"" e
                                             && isInfixOf "\"startLine\":2" e)
                             triples
                         && case importLineOf docLs "Lib" of
                              Just ln ->
                                case drop (ln - 1) docLs of
                                  (deleted : _restLs) ->
                                    let afterDelete = take (ln - 1) docLs
                                                      ++ drop ln docLs
                                        restored = take (ln - 1) afterDelete
                                                   ++ [deleted]
                                                   ++ drop (ln - 1) afterDelete
                                    in restored == docLs
                                  [] -> False
                              Nothing -> False
             _otherwise -> False
      slice21WatchOk =
        dispatch slice16Live (ReqEvalWatchpoint 1 1 11 "r0" 0)
          == (slice16Live, RespOk (DapJson.JObj
               [ ("dataId", DapJson.JStr "11")
               , ("condition", DapJson.JStr "r0")
               , ("value", DapJson.JStr "Main.x")
               , ("type", DapJson.JStr "binding")
               , ("verified", DapJson.JBool True) ]))
      slice21WatchFailOk =
        dispatch slice16Live (ReqEvalWatchpoint 9 1 11 "r0" 0)
          == (slice16Live, RespError "unknown thread 9")
        && dispatch slice16Live (ReqEvalWatchpoint 1 9 11 "r0" 0)
          == (slice16Live, RespError "unknown frame 9")
        && dispatch slice16Live (ReqEvalWatchpoint 1 1 99 "r0" 0)
          == (slice16Live, RespError "unknown variablesReference 99")
        && dispatch slice16Live (ReqEvalWatchpoint 1 1 11 "r0" 5)
          == (slice16Live, RespError "stale snapshot 5 (current 0)")
        && dispatch slice16Live (ReqEvalWatchpoint 1 1 11 "putStrLn x" 0)
          == (slice16Live
             , RespError "refusing effectful expression: putStrLn x")
        && dispatch slice16Live (ReqEvalWatchpoint 1 1 11 "9lives" 0)
          == (slice16Live
             , RespError ("bad expression: not a simple snapshot binding: "
                          ++ "9lives"))
        && dispatch slice16Live (ReqEvalWatchpoint 1 1 11 "nope" 0)
          == (slice16Live, RespError "unknown symbol nope")
        && case dispatch slice16Live (ReqPause 1) of
             (paused, RespOk _) ->
               dispatch paused (ReqEvalWatchpoint 1 1 11 "r0" 0)
                 == (paused, RespError "paused thread 1")
             (_sess, RespError _m) -> False
      (slice21McpOk, slice21McpFailOk) =
        case (holeEpFound, mcpEpFound) of
          (Just holeEp, Just mcpEp) ->
            let candOk =
                  mcpHoleCandidates holeEp "holeF"
                    == Right ("holeF", ["0", "1", "holeF"])
                  && McpJson.renderJson
                       (renderHoleCandidates ("holeF", ["0", "1", "holeF"]))
                       == ("{\"symbol\":\"holeF\",\"candidates\":"
                           ++ "[\"0\",\"1\",\"holeF\"]}")
                  && "ghcd.type_hole_candidates" `elem` extraCallTools
                  && "ghcd_type_hole_candidates" `elem` extraCallTools
                  && "ghcd.type_hole_candidates" `notElem` toolNames
            in (candOk
               , mcpHoleCandidates holeEp ""
                   == Left ("hole-bad-query: type_hole_candidates needs "
                            ++ "a non-empty symbol")
                 && mcpHoleCandidates holeEp "nope"
                      == Left ("hole-unknown-symbol: unknown declaration: "
                               ++ "nope")
                 && mcpHoleCandidates mcpEp "incM"
                      == Left ("hole-no-hole: no typed holes in "
                               ++ "declaration: incM"))
          (_holeEp, _mcpEp) -> (False, False)
      slice13FailOk =
        workspaceCodeActions slice13Ws 9 1 0 2 20
          == Left "codeaction-unknown-file: unknown file"
        && workspaceCodeActions slice13Ws 1 2 0 1 0
             == Left "codeaction-bad-range: invalid range"
        && workspaceCodeActions slice13Ws 1 0 0 2 0
             == Left "codeaction-bad-range: invalid range"
        && workspaceCodeActions slice13Ws 1 1 5 1 2
             == Left "codeaction-bad-range: invalid range"
        && workspaceApplyCodeAction slice13Ws 3 "bogus-action"
             == Left "codeaction-unknown-action: unknown action: bogus-action"
        && workspaceApplyCodeAction slice13Ws 9 "remove-binding:x"
             == Left "codeaction-unknown-file: unknown file"
        && slice13StaleTwice
        && workspacePlanWatchedDelta slice13Ws [WatchedDelete 9]
             == Left "watcheddelta-unknown-file: unknown file"
        && case workspacePlanWatchedDelta slice13Ws slice13Cyc of
             Left e -> "watcheddelta-cycle:" `isPrefixOf` e
             Right _p -> False
        && case workspaceApplyWatchedDelta slice13Ws slice13Cyc of
             Left e -> "watcheddelta-cycle:" `isPrefixOf` e
             Right _p -> False
      legs = [("green-cst-roundtrip", roundTrip), ("lsp-initialize", lspOk),
              ("dap-codec", dapOk), ("dap-engine-threads", engineOk),
              ("dap-engine-continue", bpOk && continueOk),
              ("mcp-codec", mcpOk), ("mcp-store", storeOk),
              ("mcp-tools", toolsOk),
              ("slice7-multimodule", multiOk),
              ("slice7-dap-xmod", xmodOk),
              ("slice8-xmod-query", slice8DefOk && slice8RefsOk
                                    && slice8CompletionOk),
              ("slice8-fail-closed", slice8NegOk && slice8McpOk),
              ("slice8-diagnostics", slice8DiagOk),
              ("slice9-cutoff", slice9CutoffOk && slice9ApplyOk),
              ("slice9-cascade", slice9CascadeOk),
              ("slice9-fail-closed", slice9FailOk),
              ("w291-warm-epoch", w291Ok),
              ("slice10-prepare", slice10PrepOk),
              ("slice10-rename", slice10RenameOk),
              ("slice10-boot", slice10BootOk),
              ("slice10-fail-closed", slice10FailOk),
              ("slice10-tokens", slice10TokensOk),
              ("slice10-mcp", slice10McpPrepOk && slice10McpPlanOk
                               && slice10McpFailOk),
              ("slice11-symbol", slice11SymOk && slice11DocOk),
              ("slice11-call", slice11PrepOk && slice11CallOk),
              ("slice11-fail-closed", slice11FailOk),
              ("slice11-mcp", slice11McpSymOk && slice11McpDocOk
                               && slice11McpCallOk && slice11McpFailOk),
              ("slice12-hover", slice12HoverOk && slice12SigOk),
              ("slice12-fail-closed", slice12FailOk),
              ("slice12-typeat", slice12TypeOk && slice12ShadowOk),
              ("slice12-mcp-fail-closed", slice12McpFailOk),
              ("slice13-codeaction", slice13ActOk && slice13ApplyOk),
              ("slice13-watched", slice13WatchOk),
              ("slice13-fail-closed", slice13FailOk),
              ("slice14-inlay", slice14InlayOk),
              ("slice14-sigaction", slice14SigOk && slice14SigApplyOk),
              ("slice14-dap", slice14DapOk),
              ("slice14-fail-closed", slice14FailOk),
              ("slice15-folding", slice15FoldOk),
              ("slice15-selection", slice15SelectOk),
              ("slice15-linked", slice15LinkedOk),
              ("slice15-diagnostic", slice15DiagOk),
              ("slice15-fail-closed", slice15FailOk),
              ("slice16-shadow", slice16ShadowOk),
              ("slice16-hotswap", slice16HotSwapOk),
              ("slice16-fail-closed", slice16FailOk),
              ("slice17-nav", slice17NavOk && slice17WireOk),
              ("slice17-exc-watch", slice17ExcOk && slice17WatchOk),
              ("slice17-logpoint", slice17LogOk),
              ("slice17-mcp", slice17McpOk),
              ("slice17-fail-closed", slice17FailOk),
              ("slice18-rename", slice18RenameOk),
              ("slice18-highlight", slice18HighOk),
              ("slice18-codelens", slice18LensOk),
              ("slice18-hotswap", slice18SwapOk),
              ("slice18-mcp", slice18McpOk),
              ("slice18-fail-closed", slice18FailOk),
              ("slice19-format", slice19FormatOk && slice19WireOk),
              ("slice19-history", slice19HistOk),
              ("slice19-hierarchy", slice19HierOk),
              ("slice19-mcp", slice19McpOk),
              ("slice19-fail-closed", slice19FailOk),
              ("slice20-folders", slice20FoldersOk),
              ("slice20-watched", slice20WatchedOk && slice20WireOk),
              ("slice20-restart", slice20RestartOk),
              ("slice20-hover", slice20HoverOk),
              ("slice20-mcp", slice20SccOk),
              ("slice20-fail-closed", slice20RestartFailOk
                                      && slice20HoverFailOk
                                      && slice20SccFailOk),
              ("slice21-diag", slice21DiagOk && slice21EditOk
                               && slice21WireOk),
              ("slice21-hints", slice21HintOk),
              ("slice21-actions", slice21ActionsOk),
              ("slice21-watch", slice21WatchOk),
              ("slice21-mcp", slice21McpOk),
              ("slice21-fail-closed", slice21DiagFailOk
                                      && slice21WatchFailOk
                                      && slice21McpFailOk)]
  mapM_ (\(name, ok) -> putStrLn ("self-check " ++ name ++ ": " ++ if ok then "ok" else "FAIL")) legs
  if all snd legs
    then putStrLn "ghcd self-check: PASS" >> exitSuccess
    else putStrLn "ghcd self-check: FAIL" >> exitFailure
