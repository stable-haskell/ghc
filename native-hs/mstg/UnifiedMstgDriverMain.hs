-- SPDX-License-Identifier: Apache-2.0
-- | Unified STG\/MSTG driver main: one target-bound compiler binary with
-- four staged copies.
--
-- Each copy is named @\<triple\>-ghc@ ('UnifiedTargetSettings') and
-- compiles Haskell sources (plus @.mstg@\/@.mstg.sexpr@\/@.jstg@ inputs
-- and stdin @-@) to exactly one bound target object:
--
-- * @jvm-unknown-java25-ghc@ links an executable @ClassFile v69@ JAR,
-- * @clr-unknown-net10-ghc@ links a verified ECMA-335 @PE32+@ @.dll@
--   plus its @.runtimeconfig.json@ sidecar (net10, @LatestMajor@),
-- * @wasm32-wasi-wasmgc-ghc@ links a deterministic @.wasm@ image whose
--   entry closure is exported as @main@ (run it with
--   @wasmtime run -W gc=y,function-references=y,tail-call=y --invoke main@;
--   the module deliberately carries no WASI imports and no start
--   function, so a bare @wasmtime foo.wasm@ instantiates and exits 0),
-- * @aarch64-apple-darwin-ghc@ links a @Mach-O arm64@ executable.
--
-- Supported flags: @--info@, @--print-libdir@ (with @--ghc-settings@),
-- @--help@, @--version@, @-E@ (byte-passthrough preprocess), @-c@
-- (per-module @.mstg@ objects), @-C@\/@-S@ (refused on every target in
-- this slice: there is no C or assembly product), @-prof@ (refused:
-- profiling lives in the separate @\<triple\>-prof-ghc@ bindist),
-- @-fallow-java-ffi@\/@-fno-allow-java-ffi@,
-- @-fallow-clr-ffi@\/@-fno-allow-clr-ffi@ and
-- @-fallow-js-ffi@\/@-fno-allow-js-ffi@ (default-closed host-VM FFI
-- capabilities, last flag wins; a foreign operation on a managed
-- target requires the target-bound capability),
-- @-ddump-mstg@ (pre-opt normalized module), @-ddump-mstg-core@
-- (post-opt module), @--mstg-out DIR@ (write per-module @.mstg@ files;
-- stops unless @-o@ is also given), @--opt-mstg[=PASSES]@ (pass
-- selection), @-dmstg-lint@\/@-fno-mstg-lint@ (lint boundary switch),
-- @-o FILE@ (link), @-x LANG@,
-- @--entry NAME@, @-O0@/@-O@/@-O1@/@-O2@ (higher levels clamp to
-- @-O2@; @-Onot@ means @-O0@), @-outputdir DIR@ (object/interface
-- root; @-odir@ and @-hidir@ override each half; @-hidir@ is accepted
-- with no @.hi@ product in this slice), @--show-iface FILE@,
-- @--abi-hash@, @--numeric-version@, @@@FILE@ response files (nested,
-- quoted, cycle-capped), @--daemon@\/@--daemon-serve@\/
-- @--daemon-status@\/@--daemon-stop@\/@--no-daemon@\/@--socket PATH@
-- (target-isolated persistent compiler daemon, 'UnifiedGhcdDaemon'),
-- plus the live
-- protocol and tool modes (@--lsp@, @--dap@, @--mcp@,
-- @--emit-legacy-hi@, @--pkg-cas@, @--native-cpp@) dispatched to
-- 'runLiveProtocolMode' before compile mode. Backwards
-- compatibility: @-ddump-jstg@ is a spelling of @-ddump-mstg@ and
-- @--jstg-out DIR@ is a spelling of @--mstg-out DIR@; @.jstg@ inputs
-- decode through the same adapter. Parallelism flags (@-j@, @--jobs@,
-- @-jsem@) are accepted and ignored: every compilation is
-- single-worker inside the daemon's bounded pool.
--
-- Every byte of every artifact is produced by linked-in Haskell: no
-- subprocess is ever spawned and no @python@\/@java@\/@javac@\/
-- @dotnet@\/@wasmtime@ tool is ever consulted (INV-COMP-006). Only
-- @base@, @bytestring@, @containers@, @directory@, @filepath@,
-- @process@ and @unix@ are used.
module Main (main) where

import Data.Bits (xor)
import Data.Word (Word64, Word8)
import Numeric (showHex)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import CliHelpAndCompletions
  ( CompletionRequest
  , DriverKind (..)
  , classifyCompletion
  , completionError
  , renderCompletion
  , renderDefaultHelp
  , renderTopicHelp
  , resolveUseColor
  , separateHelpTopic
  )
import Control.Exception (IOException, try)
import Control.Monad (unless)
import Data.List (dropWhileEnd, isPrefixOf, isSuffixOf)
import Data.Maybe (fromMaybe)
import System.Directory (createDirectoryIfMissing, doesFileExist, getCurrentDirectory)
import System.Environment (getArgs, getExecutablePath, getProgName)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath
  ( dropExtension
  , isAbsolute
  , takeDirectory
  , takeFileName
  , (</>)
  )
import System.IO (stderr)
import HostVmFfiAst (HostFfiPolicy (..), defaultHostFfiPolicy)
import MstgAst
import MstgCodec (freezeText, thawText, utf8ToString)
import PureThAst (Exp (..), Lit (..), renderExp)
import PureThBcoV2Eval
  ( EvalConfig (..)
  , SpliceResult (..)
  , defaultEvalConfig
  , evalSplice
  , expandUnit
  , renderSpliceError
  )
import PureThCasCache (CasKey (..), spliceKey)
import PureThCrossTarget (proveCrossTarget, renderXProof)
import PureThImpurityGate (GateResult (..), checkSpliceUnit, renderDiagnosis)
import PureThParser (ParseError (..), SpliceUnit (..), parseSpliceUnit)
import PureThReify (emptyReifyEnv)
import UnifiedCliFlags
  ( CliFlags (..)
  , InputLanguage (..)
  , PureThMode (..)
  , StopPhase (..)
  , expandResponseArgs
  , parseCliFlags
  )
import UnifiedGhcdDaemon
  ( MstgJobRunner
  , daemonDispatch
  , hasStdinSource
  , runLiveProtocolMode
  )
import UnifiedMstgPhasePipe
  ( HsUnit (..)
  , decodeInputBytes
  , lowerHsSources
  , resolveInputLang
  , runMstgOptPhaseLint
  )
import UnifiedReuse (ReuseReport (..), emptyReuseReport, reuseReportText, writeBytesReuse)
import qualified UnifiedMstgPhasePipe as Pipe
import UnifiedMultiTargetLink
  ( LinkArtifact (..)
  , LinkOptions (..)
  , LinkTarget (..)
  , defaultLinkOptions
  , linkManifest
  , linkModules
  , linkTargetProfile
  , prepareForLink
  )
import UnifiedTargetSettings
  ( TargetTriple (..)
  , backendLegName
  , ghcInfoFields
  , mstgAbiVersion
  , printLibdir
  , profRefusal
  , stopRefusal
  , targetBackendLeg
  , targetFromProgramName
  , targetProgramName
  )

-- | Strict left fold over finite lists (total): the INV-QUAL-004
-- replacement for lazy left folds and the banned bare-qualified
-- spelling. Identical values on every input; the accumulator is
-- forced at each step so no thunks accumulate.
strictLeft :: (b -> a -> b) -> b -> [a] -> b
strictLeft f = go
  where
    go acc [] = acc
    go acc (x : xs) = let acc2 = f acc x in acc2 `seq` go acc2 xs

-- ------------------------------------------------------------ pre-pass
-- Compatibility and convenience spellings, removed or rewritten before
-- 'parseCliFlags' sees them ('parseCliFlags' owns the canonical flags).

-- | Pre-pass outcome: cleaned argv plus the compatibility extras.
data PrePass = PrePass
  { ppArgs :: [String]
  , ppDumpMstg :: Bool
  , ppEntry :: String
  , ppHelp :: Bool
  , ppHelpTopic :: Maybe String
  , ppCompletion :: Maybe CompletionRequest
  , ppVersion :: Bool
  } deriving (Eq, Show)

-- | Defaults: link @main@, no compat dumps, no help\/version.
defaultPrePass :: [String] -> PrePass
defaultPrePass args = PrePass
  { ppArgs = args
  , ppDumpMstg = False
  , ppEntry = "main"
  , ppHelp = False
  , ppHelpTopic = Nothing
  , ppCompletion = Nothing
  , ppVersion = False
  }

-- | Strip or rewrite compatibility spellings. Any @Left@ is a usage
-- error (missing option operand).
--
-- A separate help topic word (@--help warnings@) is consumed here so
-- it never reaches flag parsing as an unknown flag; anything else
-- after @--help@ keeps the legacy ignore-the-rest behaviour.
prePass :: [String] -> Either String PrePass
prePass = go (defaultPrePass [])
  where
    helpArg :: PrePass -> [String] -> Either String PrePass
    helpArg acc rest = case separateHelpTopic rest of
      Just topic ->
        go acc {ppHelp = True, ppHelpTopic = Just topic} (drop 1 rest)
      Nothing -> go acc {ppHelp = True} rest
    go acc [] = Right acc {ppArgs = reverse (ppArgs acc)}
    go acc ("-ddump-mstg" : rest) = go acc {ppDumpMstg = True} rest
    go acc ("-ddump-jstg" : rest) = go acc {ppDumpMstg = True} rest
    go acc ("--jstg-out" : dir : rest) =
      go acc {ppArgs = dir : "--mstg-out" : ppArgs acc} rest
    go acc ("--entry" : name : rest) = go acc {ppEntry = name} rest
    go acc ("--help" : rest) = helpArg acc rest
    go acc ("-h" : rest) = helpArg acc rest
    go acc ("-help" : rest) = helpArg acc rest
    go acc ("-?" : rest) = helpArg acc rest
    go acc args
      | Just (req, _) <- classifyCompletion args =
          Right acc {ppCompletion = Just req, ppArgs = reverse (ppArgs acc)}
    go acc ("--version" : rest) = go acc {ppVersion = True} rest
    -- See Note [W310 Jobs And Working-Dir Flags]: @-j@\/@--jobs@ are
    -- owned by 'parseCliFlags' (strict counts, bare default) and pass
    -- through here untouched; @-jsem@ is driver-local and requires a
    -- plain (non-flag-like, non-empty) name operand.
    go acc ("-jsem" : name : rest)
      | null name || ("-" `isPrefixOf` name && name /= "-") =
          Left "-jsem requires a name argument"
      | otherwise = go acc rest
    go acc ("-jsem" : []) = Left "-jsem requires a name argument"
    go acc (arg : rest)
      | "--help=" `isPrefixOf` arg =
          go acc {ppHelp = True, ppHelpTopic = Just (drop (length "--help=") arg)} rest
      | "--jstg-out=" `isPrefixOf` arg =
          go acc {ppArgs = ("--mstg-out=" ++ drop (length "--jstg-out=") arg) : ppArgs acc} rest
      | "--entry=" `isPrefixOf` arg =
          case drop (length "--entry=") arg of
            [] -> Left "--entry requires a binder name argument"
            val -> go acc {ppEntry = val} rest
      | "-jsem=" `isPrefixOf` arg =
          case drop (length "-jsem=") arg of
            [] -> Left "-jsem requires a name argument"
            _ -> go acc rest
      | arg == "--jstg-out" = Left "--jstg-out requires a directory argument"
      | arg == "--entry" = Left "--entry requires a binder name argument"
      | arg == "-jsem" = Left "-jsem requires a name argument"
      | otherwise = go acc {ppArgs = arg : ppArgs acc} rest

-- ------------------------------------------------------------ one-shot

-- | One compilation outcome: exit code plus the exact stdout\/stderr
-- bytes. The daemon runner and the direct driver share this value, so
-- daemonized and single-process compilations observe identical bytes.
data OneShot = OneShot
  { osCode :: Int
  , osOut :: BS.ByteString
  , osErr :: BS.ByteString
  } deriving (Eq, Show)

-- | Encode a diagnostic line (ASCII only; every diagnostic here is).
strBytes :: String -> BS.ByteString
strBytes = BSC.pack

-- | A failing one-shot with its message on stderr.
failShot :: Int -> String -> OneShot
failShot code msg = OneShot code BS.empty (strBytes msg)

-- | Usage text naming the four bound program names.
usageText :: String
usageText = unlines
  [ "usage: <triple>-ghc [options] inputs..."
  , "  triples: jvm-unknown-java25-ghc clr-unknown-net10-ghc"
  , "           wasm32-wasi-wasmgc-ghc aarch64-apple-darwin-ghc"
  , "  --info               print the target info association list"
  , "  --print-libdir       print the per-target library directory"
  , "  --ghc-settings FILE  read the bindist topdir from FILE"
  , "  -E                   preprocess inputs to stdout (passthrough)"
  , "  -c                   stop after per-module .mstg objects"
  , "  -o FILE              link the bound target object to FILE"
  , "  -O0|-O|-O1|-O2      optimization level (-O3+ clamps to -O2; -Onot: -O0)"
  , "  -outputdir DIR      object/interface root (-odir/-hidir override each)"
  , "  -odir DIR            object directory for -c (default: .)"
  , "  -hidir DIR           accepted; no .hi product in this slice"
  , "  --show-iface FILE    print the canonical .mstg of FILE"
  , "  --abi-hash           print the content hash of one input file"
  , "  --numeric-version    print the driver version number"
  , "  @FILE                read more arguments from FILE (nested, quoted)"
  , "  --mstg-out DIR       write per-module .mstg files (--jstg-out: same)"
  , "  -ddump-mstg          dump the pre-opt module (--ddump-jstg: same)"
  , "  -ddump-mstg-core     dump the post-opt module and continue"
  , "  --opt-mstg[=PASSES]  select MstgOpt passes (default: full pipeline)"
  , "  --rts-abi=ABI        jvm runtime ABI: bridge|production (default: bridge)"
  , "  --reuse-abi          reuse warm H_mstg/H_sem CAS entries on digest hit"
  , "  --regen-codegen      bypass the warm cache, re-emit, refresh the entry"
  , "  --pure-th=MODE       expand|check-hermetic: in-process PureTH splice mode"
  , "  -dmstg-lint          fail closed on lint violations (default)"
  , "  -fno-mstg-lint       skip the pre/post-pass lint boundary"
  , "  --lsp/--dap/--mcp    live protocol servers on stdio (see ghcd)"
  , "  --emit-legacy-hi/--pkg-cas/--native-cpp  live tool modes"
  , "  -x LANG              hs|lhs|mstg|bmstg|jstg (c|class|jar|java refused)"
  , "  --entry NAME         entry binder (default: main)"
  , "  --daemon ...         target-isolated persistent compiler daemon"
  , "  -C/-S/-prof          refused: no C/asm product; profiling is a"
  , "                       separate <triple>-prof-ghc bindist"
  , "  -fallow-java-ffi     admit Java host calls on jvm-unknown-java25-ghc"
  , "  -fallow-clr-ffi      admit CLR host calls on clr-unknown-net10-ghc"
  , "  -fallow-js-ffi       admit JavaScript host calls on wasm32-wasi-wasmgc-ghc"
  , "  -fno-allow-*-ffi     re-close the matching capability (default: closed)"
  ]

-- | The @--backend@ leg this target-bound binary is compiled for.
boundBackendLeg :: TargetTriple -> String
boundBackendLeg = backendLegName . targetBackendLeg

-- | Fail-closed @--backend@ agreement check (INV-COMP-007): an explicit
-- @--backend=\<leg\>@ that names another leg conflicts with this
-- binary's bound target and is refused before any protocol, daemon, or
-- compile work starts. 'Nothing' (no @--backend@) selects the bound leg.
-- See Note [W264 Unified Ghcd Fold].
backendMismatch :: TargetTriple -> CliFlags -> Maybe String
backendMismatch target flags = case flagBackend flags of
  Nothing -> Nothing
  Just leg
    | leg == boundBackendLeg target -> Nothing
    | otherwise ->
        Just
          ( "conflicting --backend '"
              ++ leg
              ++ "' with bound target '"
              ++ targetProgramName target
              ++ "' (backend "
              ++ boundBackendLeg target
              ++ ")"
          )

-- | Bound link target for each compiler triple.
boundLink :: TargetTriple -> LinkTarget
boundLink TargetJvm = LinkJvmJar
boundLink TargetClr = LinkCilDll
boundLink TargetWasmGc = LinkWasmGc
boundLink TargetNativeAarch64Darwin = LinkDarwinMachO

-- ------------------------------------------------------------ settings

-- | Default installation top directory: the executable is expected at
-- @\<top\>/bin/\<triple\>-ghc@, so the top is two levels up. Staged
-- bindists that lay the compilers directly next to their @settings@
-- files still resolve (their @--print-libdir@ is simply rooted one
-- level higher); @--ghc-settings@ overrides with an explicit topdir.
defaultTopDir :: FilePath -> FilePath
defaultTopDir exePath = takeDirectory (takeDirectory exePath)

-- | Read the bindist topdir from a @--ghc-settings@ file: the first
-- @topdir:@\/@topdir @\/@topdir=@ line wins. 'Left' names the problem.
settingsTopDir :: FilePath -> IO (Either String (Maybe FilePath))
settingsTopDir path = do
  contentResult <- try (readFile path) :: IO (Either IOException String)
  case contentResult of
    Left ex -> return (Left ("cannot read --ghc-settings file " ++ path ++ ": " ++ show ex))
    Right content -> return (Right (findTop (lines content)))
  where
    findTop [] = Nothing
    findTop (line : rest) = case topValue (dropWhile (== ' ') line) of
      Just dir | not (null dir) -> Just dir
      _ -> findTop rest
    topValue line
      | "topdir:" `isPrefixOf` line = Just (trim (drop (length "topdir:") line))
      | "topdir=" `isPrefixOf` line = Just (trim (drop (length "topdir=") line))
      | "topdir " `isPrefixOf` line = Just (trim (drop (length "topdir") line))
      | otherwise = Nothing
    -- See Note [B3 Mstg Omni Perf]: one pass per end via
    -- 'dropWhileEnd' (was two whole-string 'reverse' allocations).
    trim = dropWhile (== ' ') . dropWhileEnd (== ' ')

-- | Resolve the top directory: @--ghc-settings@ wins, else the
-- executable layout. A missing settings file fails closed. Relative
-- settings paths resolve against the client working directory first
-- (the daemon server's process directory is unrelated).
resolveTopDir :: FilePath -> FilePath -> Maybe FilePath -> IO (Either String FilePath)
resolveTopDir exePath _ Nothing = return (Right (defaultTopDir exePath))
resolveTopDir exePath cwd (Just settingsPath) = do
  let candidate = if isAbsolute settingsPath then settingsPath else cwd </> settingsPath
  have <- doesFileExist candidate
  if not have
    then return (Left ("--ghc-settings file does not exist: " ++ settingsPath))
    else do
      parsed <- settingsTopDir candidate
      case parsed of
        Left err -> return (Left err)
        Right Nothing -> return (Right (defaultTopDir exePath))
        Right (Just dir) -> return (Right dir)

-- ------------------------------------------------------------ inputs

-- | The @-x@ override as a 'resolveInputLang' language name, or 'Left'
-- for input kinds this slice refuses (@c@, @class@, @jar@, @java@).
overrideLanguage :: Maybe InputLanguage -> Either String (Maybe String)
overrideLanguage Nothing = Right Nothing
overrideLanguage (Just LangHs) = Right (Just "hs")
overrideLanguage (Just LangLhs) = Right (Just "lhs")
overrideLanguage (Just LangMstg) = Right (Just "mstg")
overrideLanguage (Just LangBmstg) = Right (Just "bmstg")
overrideLanguage (Just LangJstg) = Right (Just "jstg")
overrideLanguage (Just LangC) = Left "input language c is not supported in this slice (want hs|lhs|mstg|bmstg|jstg)"
overrideLanguage (Just LangClass) = Left "input language class is not supported in this slice (want hs|lhs|mstg|bmstg|jstg)"
overrideLanguage (Just LangJar) = Left "input language jar is not supported in this slice (want hs|lhs|mstg|bmstg|jstg)"
overrideLanguage (Just LangJava) = Left "input language java is not supported in this slice (want hs|lhs|mstg|bmstg|jstg)"

-- | Effective working directory: @-working-dir@ (resolved against
-- the invoking directory when relative) replaces the client cwd
-- for settings, query, and compile path resolution.
-- See Note [W310 Jobs And Working-Dir Flags].
resolveWorkingDir :: FilePath -> CliFlags -> FilePath
resolveWorkingDir cwd flags = case flagWorkingDir flags of
  Nothing -> cwd
  Just dir
    | isAbsolute dir -> dir
    | otherwise -> cwd </> dir

-- | Resolve one input path against the client working directory.
resolveInputPath :: FilePath -> FilePath -> FilePath
resolveInputPath cwd path
  | path == "-" = path
  | isAbsolute path = path
  | otherwise = cwd </> path

-- | Per-module @.mstg@ object name: the input base name with source and
-- IR suffixes stripped plus @.mstg@. Stdin (@-@) maps to @stdin.mstg@.
objectName :: FilePath -> FilePath
objectName "-" = "stdin.mstg"
objectName path = stripSrc (takeFileName path) ++ ".mstg"
  where
    stripSrc name
      | ".mstg.sexpr" `isSuffixOf` name = take (length name - length ".mstg.sexpr") name
      | ".jstg.json" `isSuffixOf` name = take (length name - length ".jstg.json") name
      | ".mstg" `isSuffixOf` name = take (length name - length ".mstg") name
      | ".jstg" `isSuffixOf` name = take (length name - length ".jstg") name
      | ".lhs" `isSuffixOf` name = take (length name - length ".lhs") name
      | ".hs" `isSuffixOf` name = take (length name - length ".hs") name
      | otherwise = name

-- | Read every input: files against @cwd@, @-@ from the stdin bytes
-- (which requires @-x@). Returns @(displayName, bytes)@ pairs in
-- command-line order.
readInputs
  :: FilePath -> Maybe String -> [FilePath] -> BS.ByteString
  -> IO (Either String [(FilePath, BS.ByteString)])
readInputs _ _ [] _ = return (Left "no input files")
readInputs cwd langOpt paths stdinBs = go paths
  where
    go [] = return (Right [])
    go (path : rest)
      | path == "-" = case langOpt of
          Nothing -> return (Left "stdin input - requires -x (want hs|lhs|mstg|jstg)")
          Just _ -> fmap (fmap (("<stdin>", stdinBs) :)) (go rest)
      | otherwise = do
          let full = resolveInputPath cwd path
          contentResult <- try (BS.readFile full) :: IO (Either IOException BS.ByteString)
          case contentResult of
            Left _ -> return (Left ("input file does not exist: " ++ path))
            Right bytes -> fmap (fmap ((path, bytes) :)) (go rest)

-- ------------------------------------------------------------ modules

-- | Lower every input to a normalized module: Haskell sources through
-- the DeclSCC unit frontend ('PhaseHs': all @.hs@\/@.lhs@ files form
-- one unit, so a single Haskell input list yields exactly one module),
-- @.mstg@\/@.mstg.sexpr@ through the canonical thaw and @.jstg@
-- through the target-profile adapter ('PhaseMstg'). Fails closed with
-- the offending input named.
--
-- | Host-VM FFI capability policy for one compilation: the shared
-- ADR 0032 'HostFfiPolicy', default-closed, opened only by the
-- matching @-fallow-*-ffi@ flag. The driver carries no allowlists in
-- this slice (an empty allowlist admits every owner once the
-- capability is enabled, mirroring 'HostVmFfiMain.toPolicy' with no
-- @--*-allowlist@ flags).
driverFfiPolicy :: CliFlags -> HostFfiPolicy
driverFfiPolicy flags = defaultHostFfiPolicy
  { hfpAllowJavaFfi = flagAllowJavaFfi flags
  , hfpAllowClrFfi = flagAllowClrFfi flags
  , hfpAllowJsFfi = flagAllowJsFfi flags
  }

-- | True for foreign operations: the only MSTG-level host-VM channel.
isForeignOp :: MstgOp -> Bool
isForeignOp (MForeignStatic _ _ _ _) = True
isForeignOp (MForeignDynamic _ _) = True
isForeignOp _ = False

-- | Convention spelling carried by a foreign operation (for refusal
-- diagnostics).
foreignConv :: MstgOp -> String
foreignConv (MForeignStatic conv _ _ _) = conv
foreignConv (MForeignDynamic conv _) = conv
foreignConv _ = ""

-- | Every foreign operation in the lowered modules, module-tagged, in
-- item order (the first offense reports).
--
-- See Note [B3 Mstg Omni Perf]: one difference-list pass threads an
-- accumulator through items\/binders\/expressions (was nested 'concatMap'
-- and @(++)@ per node: O(N^2) on deep expressions).
moduleForeignOps :: MstgModule -> [(String, MstgOp)]
moduleForeignOps mm = [(mstgName mm, op) | op <- collectItems (mstgItems mm) []]
  where
    collectItems :: [MstgItem] -> [MstgOp] -> [MstgOp]
    collectItems [] acc = acc
    collectItems (item : rest) acc = collectItem item (collectItems rest acc)
    collectItem (MBindGroup _ binds) acc = collectBinds binds acc
    collectItem (MStringItem _ _) acc = acc
    collectBinds :: [MstgBind] -> [MstgOp] -> [MstgOp]
    collectBinds [] acc = acc
    collectBinds (bind : rest) acc = collectBind bind (collectBinds rest acc)
    collectBind (MstgBind _ rhs) acc = collectRhs rhs acc
    collectRhs (MClosure _ _ _ _ body _ _) acc = collectExpr body acc
    collectRhs (MThunk e) acc = collectExpr e acc
    collectRhs (MSingleEntry e) acc = collectExpr e acc
    collectRhs _ acc = acc
    collectExpr :: MstgExpr -> [MstgOp] -> [MstgOp]
    collectExpr (MOp op _ _ _) acc
      | isForeignOp op = op : acc
      | otherwise = acc
    collectExpr (MCase e _ _ alts) acc =
      collectExpr e (collectAlts alts acc)
    collectExpr (MLet _ binds e) acc =
      collectBinds binds (collectExpr e acc)
    collectExpr (MLetNoEscape _ binds e) acc =
      collectBinds binds (collectExpr e acc)
    collectExpr (MTick _ e) acc = collectExpr e acc
    collectExpr (MSpeculativeEval _ e1 e2) acc =
      collectExpr e1 (collectExpr e2 acc)
    collectExpr (MTmcLoop _ _ e _ _ _) acc = collectExpr e acc
    collectExpr (MSimdCountedLoop _ _ _ e) acc = collectExpr e acc
    collectExpr (MChargeBytes _ e) acc = collectExpr e acc
    collectExpr _ acc = acc
    collectAlts :: [MstgAlt] -> [MstgOp] -> [MstgOp]
    collectAlts [] acc = acc
    collectAlts (MstgAlt _ _ ae : rest) acc =
      collectExpr ae (collectAlts rest acc)

-- | Default-closed host-VM FFI capability gate (ADR 0032 §3). On
-- every managed target, any foreign operation in the lowered modules
-- requires the target-bound capability: there is no C ABI on
-- JVM\/CLR\/WasmGC in this slice, so a foreign operation there can
-- only be a host call and it is refused unless the matching
-- @-fallow-*-ffi@ flag opened the policy. The native target keeps
-- its C FFI outside these flags. With the capability enabled the
-- modules proceed to the backend's own verdict (which still refuses
-- conventions it cannot lower).
checkHostFfi :: TargetTriple -> HostFfiPolicy -> [MstgModule] -> Either String ()
checkHostFfi target pol mods = case firstOffense of
  Nothing -> Right ()
  Just (modName, op)
    | capabilityOn -> Right ()
    | otherwise -> Left ("host-vm-ffi: module " ++ modName
        ++ " uses foreign op (convention \"" ++ foreignConv op ++ "\")"
        ++ " but " ++ capName ++ " host FFI is default-closed"
        ++ " (requires " ++ flagSpelling ++ ")")
  where
    firstOffense = case concatMap moduleForeignOps mods of
      [] -> Nothing
      (offense : _) -> Just offense
    (capabilityOn, capName, flagSpelling) = case target of
      TargetJvm -> (hfpAllowJavaFfi pol, "Java", "-fallow-java-ffi")
      TargetClr -> (hfpAllowClrFfi pol, "CLR", "-fallow-clr-ffi")
      TargetWasmGc -> (hfpAllowJsFfi pol, "JavaScript", "-fallow-js-ffi")
      TargetNativeAarch64Darwin -> (True, "native", "")
lowerInputs
  :: LinkTarget
  -> Maybe String
  -> [(FilePath, BS.ByteString)]
  -> IO (Either String [(FilePath, MstgModule)])
lowerInputs bound langOpt inputs = do
  let (hsInputs, irInputs) = splitInputs inputs
  hsResult <- lowerHsInputs hsInputs
  case hsResult of
    Left err -> return (Left err)
    Right hsMods -> case lowerIrInputs irInputs of
      Left err -> return (Left err)
      Right irMods -> return (Right (hsMods ++ irMods))
  where
    splitInputs = foldr pick ([], [])
    pick (name, bytes) (hs, ir) = case resolveInputLang langOpt name of
      Right Pipe.LangHs -> ((name, bytes) : hs, ir)
      Right Pipe.LangLhs -> ((name, bytes) : hs, ir)
      _ -> (hs, (name, bytes) : ir)
    lowerHsInputs [] = return (Right [])
    lowerHsInputs files@((firstName, _) : _) = do
      texts <- mapM toText files
      case sequence texts of
        Left err -> return (Left err)
        Right sources -> do
          lowered <- lowerHsSources 1 sources
          case lowered of
            Left err -> return (Left ("PhaseHs DeclSCC: " ++ err))
            Right unit -> return (Right [(firstName, huModule unit)])
    toText (name, bytes) = case utf8ToString bytes of
      Left err -> return (Left (name ++ ": " ++ err))
      Right text -> return (Right (name, text))
    lowerIrInputs = mapM lowerIrOne
    lowerIrOne (name, bytes) = case resolveInputLang langOpt name of
      Left err -> Left (name ++ ": " ++ err)
      Right Pipe.LangHs -> Left (name ++ ": internal error: Haskell input reached the IR decoder")
      Right Pipe.LangLhs -> Left (name ++ ": internal error: Haskell input reached the IR decoder")
      Right lang -> case decodeInputBytes (linkTargetProfile bound) lang bytes of
        Left err -> Left (name ++ ": " ++ err)
        Right mm -> Right (name, mm)

-- ------------------------------------------------------------ compile

-- | Format the @--info@ association list.
infoText :: TargetTriple -> String
infoText target = unlines
  [key ++ ": " ++ value | (key, value) <- ghcInfoFields target]

-- | Format the @--version@ line.
versionText :: TargetTriple -> String
versionText target =
  targetProgramName target ++ " unified-mstg 1.0 (MSTG ABI " ++ mstgAbiVersion ++ ")"

-- | The driver version number printed by @--numeric-version@ (the
-- human-readable @--version@ line above carries the same number).
driverNumericVersion :: String
driverNumericVersion = "1.0"

-- | FNV-1a 64-bit content hash of raw input bytes, rendered as 16
-- lowercase hex digits. This backs @--abi-hash@: a stable,
-- dependency-free digest of exactly the file the driver read.
abiHashHex :: BS.ByteString -> String
abiHashHex bytes = padLeft (showHex fnv "")
  where
    fnv :: Word64
    fnv = goB3 14695981039346656037 0
    -- Totality (INV-QUAL-004): explicit strict tail recursion over the
    -- byte indices (identical digest to the retired strict library
    -- fold on every input; no intermediate @[Word8]@ list).
    goB3 :: Word64 -> Int -> Word64
    goB3 acc i
      | i >= BS.length bytes = acc
      | otherwise =
          let acc' = step acc (BS.index bytes i)
           in acc' `seq` goB3 acc' (i + 1)
    step :: Word64 -> Word8 -> Word64
    step acc byte = (acc `xor` fromIntegral byte) * 1099511628211
    padLeft digits = replicate (16 - length digits) '0' ++ digits

-- | @--show-iface FILE@: print the canonical @.mstg@ text of the
-- named file (thaw then re-freeze, so the output is normalized).
-- A missing or non-canonical file fails closed.
showIfaceShot :: FilePath -> FilePath -> IO OneShot
showIfaceShot cwd fp = do
  let full = resolveInputPath cwd fp
  contentResult <- try (BS.readFile full) :: IO (Either IOException BS.ByteString)
  case contentResult of
    Left _ -> return (failShot 1 ("error: --show-iface cannot read file: " ++ fp ++ "\n"))
    Right bytes -> case thawText bytes of
      Left err -> return (failShot 1 ("error: --show-iface " ++ fp ++ ": " ++ err ++ "\n"))
      Right mm -> return (OneShot 0 (freezeText mm) BS.empty)

-- | @--abi-hash@: print the content hash of exactly one input file.
-- Zero or several inputs fail closed (there is no interface to hash).
abiHashShot :: FilePath -> CliFlags -> IO OneShot
abiHashShot cwd flags = case flagInputs flags of
  [single] -> do
    let full = resolveInputPath cwd single
    contentResult <- try (BS.readFile full) :: IO (Either IOException BS.ByteString)
    case contentResult of
      Left _ -> return (failShot 1 ("error: input file does not exist: " ++ single ++ "\n"))
      Right bytes -> return (OneShot 0 (strBytes (abiHashHex bytes ++ "\n")) BS.empty)
  _ -> return (failShot 1 "error: --abi-hash requires exactly one input file\n")

-- | Answer the @--show-iface@\/@--abi-hash@ query flags: 'Just' when
-- one of them is set (handled here, before any compilation), 'Nothing'
-- otherwise. @--numeric-version@ is answered inline in 'runCompile'.
queryShot :: FilePath -> CliFlags -> IO (Maybe OneShot)
queryShot cwd flags = case flagShowIface flags of
  Just fp -> fmap Just (showIfaceShot cwd fp)
  Nothing -> case flagAbiHash flags of
    True -> fmap Just (abiHashShot cwd flags)
    False -> return Nothing

-- | Effective @-c@ object directory: @-odir@ wins, else @-outputdir@
-- sets both roots, else the client working directory. @-hidir@ names
-- the interface root; this slice emits no @.hi@ files, so it has no
-- filesystem effect and is retained for invocation compatibility.
objOutDir :: CliFlags -> Maybe FilePath
objOutDir flags = case flagObjDir flags of
  Just dir -> Just dir
  Nothing -> flagOutputDir flags

-- | Effective optimizer pass selection: an explicit pass list wins;
-- otherwise @-O0@ (or @-Onot@) selects zero passes while @-O1@,
-- @-O2@ (and the clamped higher levels) select the default full
-- pipeline. The single MSTG pipeline has no per-level split; the
-- level boundary that matters is on versus off.
effectiveOptSel :: CliFlags -> Maybe [String]
effectiveOptSel flags = case flagOptMstg flags of
  Just passes -> Just passes
  Nothing
    | flagOptLevel flags <= 0 -> Just []
    | otherwise -> Nothing

-- | Refuse @-C@\/@-S@: managed targets via 'stopRefusal'; the native
-- target has no C or assembly product in this slice either, so it is
-- refused with the same exit code and a slice message.
refuseStop :: TargetTriple -> String -> OneShot
refuseStop target flag = case stopRefusal target flag of
  Left (code, msg) -> OneShot (exitCodeInt code) BS.empty (strBytes (msg ++ "\n"))
  Right () -> failShot 2
    (targetProgramName target ++ ": " ++ flag
      ++ " is not supported on native " ++ targetProgramName target
      ++ " in this slice (no C or assembly product; use -c or --mstg-out)\n")
  where
    exitCodeInt ExitSuccess = 0
    exitCodeInt (ExitFailure n) = n

-- | The full one-shot compile with no daemon involvement: parse,
-- answer queries, enforce refusals, then lower and link. File paths
-- are resolved against @cwd@ (never the process cwd, so concurrent
-- daemon jobs stay isolated); @stdinBytes@ feeds @-@ inputs.
runCompile :: TargetTriple -> FilePath -> [String] -> BS.ByteString -> IO OneShot
runCompile target cwd argv stdinBs = do
  exeResult <- try getExecutablePath :: IO (Either IOException FilePath)
  let exePath = case exeResult of
        Right path -> path
        Left _ -> targetProgramName target
  case prePass argv of
    Left err -> return (failShot 1 ("error: " ++ err ++ "\n" ++ usageText))
    Right pp -> case ppCompletion pp of
      Just req -> return (completionShot target req)
      Nothing -> case parseCliFlags (ppArgs pp) of
        Left err -> return (failShot 1 ("error: " ++ err ++ "\n" ++ usageText))
        Right flags
          | ppHelp pp -> do
              out <- helpShot target (ppHelpTopic pp)
              return (OneShot 0 out BS.empty)
          | ppVersion pp ->
              return (OneShot 0 (strBytes (versionText target ++ "\n")) BS.empty)
          | flagInfo flags ->
              return (OneShot 0 (strBytes (infoText target)) BS.empty)
          | flagPrintLibdir flags -> do
              topResult <- resolveTopDir exePath (resolveWorkingDir cwd flags) (flagGhcSettings flags)
              case topResult of
                Left err -> return (failShot 1 ("error: " ++ err ++ "\n"))
                Right top ->
                  return (OneShot 0 (strBytes (printLibdir top target ++ "\n")) BS.empty)
          | flagNumericVersion flags ->
              return (OneShot 0 (strBytes (driverNumericVersion ++ "\n")) BS.empty)
          | flagShowIface flags /= Nothing || flagAbiHash flags -> do
              query <- queryShot (resolveWorkingDir cwd flags) flags
              case query of
                Just shot -> return shot
                Nothing -> return (failShot 1 "error: internal: query flags accepted but unhandled\n")
          | flagProf flags -> case profRefusal target of
              Left (code, msg) ->
                return (OneShot (exitInt code) BS.empty (strBytes (msg ++ "\n")))
              Right () ->
                return (failShot 1 "error: internal: -prof accepted on a vanilla compiler\n")
          | flagStop flags == Just StopC -> return (refuseStop target "-C")
          | flagStop flags == Just StopAsm -> return (refuseStop target "-S")
          | Just mismatch <- backendMismatch target flags ->
              return (failShot 1 ("error: " ++ mismatch ++ "\n"))
          | otherwise -> do
              settingsCheck <- resolveTopDir exePath (resolveWorkingDir cwd flags) (flagGhcSettings flags)
              case settingsCheck of
                Left err -> return (failShot 1 ("error: " ++ err ++ "\n"))
                Right _ -> compileAndLink target (resolveWorkingDir cwd flags) pp flags stdinBs
  where
    exitInt ExitSuccess = 0
    exitInt (ExitFailure n) = n

-- | Structured @--help@ bytes for one target: the default text for a
-- bare request, drill-down for @--help TOPIC@.
helpShot :: TargetTriple -> Maybe String -> IO BS.ByteString
helpShot target topic = do
  useColor <- resolveUseColor
  return (strBytes (helpBody topic useColor))
  where
    helpBody Nothing color = renderDefaultHelp DriverUnified prog color
    helpBody (Just query) color = renderTopicHelp DriverUnified prog color query
    prog = targetProgramName target

-- | Completion bytes for one target: the rendered script or
-- candidates, or a usage error for an unknown shell.
completionShot :: TargetTriple -> CompletionRequest -> OneShot
completionShot target req = case completionError req of
  Just msg -> failShot 1 ("error: " ++ msg ++ "\n")
  Nothing -> OneShot 0 (strBytes (renderCompletion DriverUnified prog req)) BS.empty
  where
    prog = targetProgramName target

-- | Lower inputs and either preprocess, emit objects, or link. The
-- @--pure-th=@ mode short-circuits before language dispatch: it takes
-- exactly one splice file and expands (or gates) it in-process.
compileAndLink :: TargetTriple -> FilePath -> PrePass -> CliFlags -> BS.ByteString -> IO OneShot
compileAndLink target cwd pp flags stdinBs = case flagPureTh flags of
  Just mode -> runPureThMode cwd flags mode
  Nothing -> do
    let bound = boundLink target
    case overrideLanguage (flagInputLanguage flags) of
      Left err -> return (failShot 1 ("error: " ++ err ++ "\n"))
      Right langOpt -> do
        inputsResult <- readInputs cwd langOpt (flagInputs flags) stdinBs
        case inputsResult of
          Left err -> return (failShot 1 ("error: " ++ err ++ "\n"))
          Right inputs
            | flagStop flags == Just StopPreprocess ->
                return (OneShot 0 (BS.concat (map snd inputs)) BS.empty)
            | otherwise -> do
                lowered <- lowerInputs bound langOpt inputs
                case lowered of
                  Left err -> return (failShot 1 ("error: " ++ err ++ "\n"))
                  Right namedMods ->
                    case checkHostFfi target (driverFfiPolicy flags) (map snd namedMods) of
                      Left err -> return (failShot 1 ("error: " ++ err ++ "\n"))
                      Right () -> finishModules target cwd pp flags namedMods

-- | In-process PureTH splice mode (@--pure-th=@): the @ghc-pure-th@
-- standalone capability folded into the unified entrypoint. Exactly
-- one splice file; @check-hermetic@ runs only the fail-closed impurity
-- gate, @expand@ prints the expanded source on stdout plus the
-- cross-target proof table ('PureThCrossTarget') on stderr, so piping
-- the expansion stays clean. Zero @iserv@.
runPureThMode :: FilePath -> CliFlags -> PureThMode -> IO OneShot
runPureThMode cwd flags mode = case flagInputs flags of
  [file] -> do
    contentResult <- try (BS.readFile (resolveInputPath cwd file)) :: IO (Either IOException BS.ByteString)
    case contentResult of
      Left _ -> return (failShot 1 ("error: input file does not exist: " ++ file ++ "\n"))
      Right bytes -> case utf8ToString bytes of
        Left err -> return (failShot 1 ("error: " ++ file ++ ": " ++ err ++ "\n"))
        Right src -> case parseSpliceUnit src of
          Left perr -> return (failShot 1 ("error: parse error at "
            ++ show (peLine perr) ++ ":" ++ show (peCol perr) ++ ": " ++ peMsg perr ++ "\n"))
          Right unit -> case mode of
            PureThCheckHermetic -> case checkSpliceUnit (1, 1) unit of
              GateClean -> return (OneShot 0 (strBytes "hermetic: clean\n") BS.empty)
              GateRefused ds ->
                return (failShot 1 (unlines (map renderDiagnosis ds)))
            PureThExpand -> runPureThExpand flags unit
  _ -> return (failShot 1 "error: --pure-th requires exactly one input file\n")

-- | Expand one splice unit: the fail-closed impurity gate runs first
-- (an effectful splice is refused before any cache is consulted, so a
-- poisoned @--pure-th-cas-dir@ entry can never launder an ungated
-- expansion), then pure expansion (or the file-backed
-- content-addressed splice cache under @--pure-th-cas-dir@), plus the
-- cross-target proof table on stderr for splice units.
runPureThExpand :: CliFlags -> SpliceUnit -> IO OneShot
runPureThExpand flags unit = case checkSpliceUnit (1, 1) unit of
  GateRefused ds ->
    return (failShot 1 (unlines (map renderDiagnosis ds)))
  GateClean -> do
    let cfg = defaultEvalConfig
          { ecTarget = fromMaybe "jvm-unknown-java25-ghc" (flagPureThTarget flags) }
    expanded <- case (flagPureThCasDir flags, unit) of
      (Just dir, UnitSplice _ e) -> expandCached dir cfg e
      _ -> return (expandUnit cfg unit)
    case expanded of
      Left err -> return (failShot 1 ("error: " ++ err ++ "\n"))
      Right out -> case unit of
        UnitSplice _ e ->
          let proofs = proveCrossTarget cfg e emptyReifyEnv
              table = unlines (map renderXProof proofs)
          in return (OneShot 0 (strBytes (out ++ "\n")) (strBytes table))
        _ -> return (OneShot 0 (strBytes (out ++ "\n")) BS.empty)

-- | Expand an untyped splice with a file-backed content-addressed
-- cache: on a hit the cached value is reused with zero re-evaluation;
-- on a miss the splice runs through BCOv2 once and the result is
-- stored under its content address. Precondition: the caller
-- ('runPureThExpand') already passed the impurity gate, so a
-- cache hit can never admit an effectful splice.
expandCached :: FilePath -> EvalConfig -> Exp -> IO (Either String String)
expandCached dir cfg e = do
  let key = spliceKey e emptyReifyEnv
      path = dir </> ckExprHash key ++ "-" ++ ckEnvHash key ++ ".cache"
  -- Totality (INV-QUAL-004): the cache directory creation and the hit
  -- probe are fail-closed under 'IOException' (an unreadable cache can
  -- never crash the driver; it just re-evaluates).
  createResult <- try (createDirectoryIfMissing True dir) :: IO (Either IOException ())
  case createResult of
    Left ex -> return (Left ("cannot write cache: " ++ show ex))
    Right () -> do
      hitResult <- try (doesFileExist path) :: IO (Either IOException Bool)
      case hitResult of
        Right True -> do
          contentResult <- try (readFile path) :: IO (Either IOException String)
          case contentResult of
            Right content -> case reads content of
              [(v, _)] -> return (Right (renderExp (LitE (IntegerL (v :: Integer)))))
              _ -> evaluateAndStore path
            Left _ -> evaluateAndStore path
        _ -> evaluateAndStore path
  where
    evaluateAndStore path = case evalSplice cfg e of
      Left err -> return (Left (renderSpliceError err))
      Right r -> do
        storeResult <- try (writeFile path (show (srValue r))) :: IO (Either IOException ())
        case storeResult of
          Left ex -> return (Left ("cannot write cache: " ++ show ex))
          Right () -> return (Right (renderExp (srExp r)))

-- | Effective @--mstg-out@ directory. @--jstg-out@ is the
-- backwards-compatible spelling: 'prePass' rewrites it before
-- 'parseCliFlags', and this covers callers that parsed raw argv
-- directly ('flagJstgOut' would otherwise be silently ignored and
-- the compile would link instead of writing the directory).
mstgOutDir :: CliFlags -> Maybe FilePath
mstgOutDir flags = case flagMstgOut flags of
  Just dir -> Just dir
  Nothing -> flagJstgOut flags

-- | Emit objects or link the lowered modules.
finishModules
  :: TargetTriple -> FilePath -> PrePass -> CliFlags -> [(FilePath, MstgModule)] -> IO OneShot
finishModules target cwd pp flags namedMods = do
  let bound = boundLink target
      mods = map snd namedMods
      linkOpts = defaultLinkOptions
        { loEntry = ppEntry pp
        , loOutStem = "a"
        , loRtsAbi = flagRtsAbi flags
        }
      reuseNote rep
        | flagReuseAbi flags || flagRegenCodegen flags = strBytes (reuseReportText rep)
        | otherwise = BS.empty
  case flagStop flags of
    Just StopCompile ->
      emitObjects (flagReuseAbi flags) (flagRegenCodegen flags) cwd (objOutDir flags) (flagOutput flags) namedMods
    _ -> case mstgOutDir flags of
      Just dir -> do
        written <- writeMstgOut (flagReuseAbi flags) cwd dir namedMods
        case written of
          Left err -> return (failShot 1 ("error: " ++ err ++ "\n"))
          Right rep -> case flagOutput flags of
            Nothing -> return (OneShot 0 BS.empty (reuseNote rep))
            Just _ -> linkBound target cwd pp flags bound linkOpts mods
      Nothing -> linkBound target cwd pp flags bound linkOpts mods

-- | Write per-module canonical @.mstg@ files into @dir@ (created).
-- Under @--reuse-abi@ byte-identical files already on disk are reused;
-- the counts say how many were emitted versus reused.
writeMstgOut :: Bool -> FilePath -> FilePath -> [(FilePath, MstgModule)] -> IO (Either String ReuseReport)
writeMstgOut reuse cwd dir namedMods = do
  let full = resolveInputPath cwd dir
  createResult <- try (createDirectoryIfMissing True full) :: IO (Either IOException ())
  case createResult of
    Left ex -> return (Left ("cannot create --mstg-out directory " ++ dir ++ ": " ++ show ex))
    Right () -> do
      results <- mapM writeOne namedMods
      pure (case [err | Left err <- results] of
        (err : _) -> Left err
        [] -> Right (strictLeft addRep emptyReuseReport [rep | Right rep <- results]))
  where
    addRep (ReuseReport e1 r1) (ReuseReport e2 r2) = ReuseReport (e1 + e2) (r1 + r2)
    writeOne (name, mm) = writeCounted reuse (fullOut name) (freezeText mm)
    fullOut name = resolveInputPath cwd dir </> objectName name
    writeCounted doReuse path bytes = do
      res <- writeBytesReuse doReuse path bytes
      pure (case res of
        Left err -> Left err
        Right True -> Right (ReuseReport 1 0)
        Right False -> Right (ReuseReport 0 1))

-- | @-c@: per-module @.mstg@ objects. A single module with @-o FILE@
-- lands at @FILE@ (an explicit @-o@ always wins over @-odir@);
-- multiple modules with @-o@ are refused. Without @-o@, objects land
-- in the effective object directory (@-odir@, else @-outputdir@,
-- else the client working directory), which is created. Under
-- @--reuse-abi@ byte-identical objects already on disk are reused and
-- the counts ride on stderr.
emitObjects
  :: Bool -> Bool -> FilePath -> Maybe FilePath -> Maybe FilePath
  -> [(FilePath, MstgModule)] -> IO OneShot
emitObjects reuse regen cwd objDirOpt outOpt namedMods = case (outOpt, namedMods) of
  (Just _, _ : _ : _) ->
    return (failShot 1 "error: -c with multiple modules requires no -o (one object per module)\n")
  (Just out, [(_, mm)]) -> do
    writeResult <- writeCounted (resolveInputPath cwd out) (freezeText mm)
    case writeResult of
      Left err -> return (failShot 1 ("error: " ++ err ++ "\n"))
      Right rep -> return (OneShot 0 BS.empty (reportBytes rep))
  (_, mods) -> do
    let outBase = case objDirOpt of
          Just dir -> resolveInputPath cwd dir
          Nothing -> cwd
    mkResult <- try (createDirectoryIfMissing True outBase) :: IO (Either IOException ())
    case mkResult of
      Left ex ->
        return (failShot 1 ("error: cannot create object directory: " ++ show ex ++ "\n"))
      Right () -> do
        results <- mapM (writeCwd outBase) mods
        case [err | Left err <- results] of
          (err : _) -> return (failShot 1 ("error: " ++ err ++ "\n"))
          [] -> return (OneShot 0 BS.empty (reportBytes (strictLeft addRep emptyReuseReport [rep | Right rep <- results])))
  where
    writeCwd outBase (name, mm) = writeCounted (outBase </> objectName name) (freezeText mm)
    writeCounted path bytes = do
      res <- writeBytesReuse reuse path bytes
      pure (case res of
        Left err -> Left err
        Right True -> Right (ReuseReport 1 0)
        Right False -> Right (ReuseReport 0 1))
    addRep (ReuseReport e1 r1) (ReuseReport e2 r2) = ReuseReport (e1 + e2) (r1 + r2)
    reportBytes rep
      | reuse || regen = strBytes (reuseReportText rep)
      | otherwise = BS.empty

-- | Merge, optionally dump, and link the bound target object.
linkBound
  :: TargetTriple -> FilePath -> PrePass -> CliFlags -> LinkTarget -> LinkOptions -> [MstgModule]
  -> IO OneShot
linkBound _target cwd pp flags bound linkOpts mods = do
  let outPath = resolveInputPath cwd (fromMaybe "a.out" (flagOutput flags))
      stemmed = linkOpts {loOutStem = dropExtension (takeFileName outPath)}
  case prepareForLink stemmed mods of
    Left err -> return (failShot 1 ("error: link: " ++ err ++ "\n"))
    Right prepared -> do
      let preDump = if ppDumpMstg pp then freezeText prepared else BS.empty
      case runMstgOptPhaseLint (linkTargetProfile bound) (effectiveOptSel flags) (flagLint flags) prepared of
        Left err -> return (failShot 1 ("error: mstg-opt: " ++ err ++ "\n"))
        Right _optimized ->
          let postDump = if flagDumpMstgCore flags then freezeText _optimized else BS.empty
          in case linkModules stemmed [bound] [prepared] of
            Left err -> return (failShot 1 ("error: link: " ++ err ++ "\n"))
            Right [] -> return (failShot 1 "error: link: no artifacts emitted\n")
            Right [artifact] -> do
              stored <- storeArtifact (takeDirectory outPath) outPath artifact
              case stored of
                Left err -> return (failShot 1 ("error: " ++ err ++ "\n"))
                Right () -> return
                  (OneShot 0 (strBytes (linkManifest [artifact] ++ "\n")) (preDump <> postDump))
            Right _ -> return (failShot 1 "error: link: bound compiler emitted several artifacts\n")

-- | Store one linked artifact at the @-o@ path plus every sidecar next
-- to it (so the CIL @.runtimeconfig.json@ sits beside the @.dll@ the
-- real @dotnet@ host resolves). The manifest names the linker's
-- canonical file names; the bytes are identical.
storeArtifact :: FilePath -> FilePath -> LinkArtifact -> IO (Either String ())
storeArtifact outDir outPath artifact = do
  createResult <- try (createDirectoryIfMissing True outDir) :: IO (Either IOException ())
  case createResult of
    Left ex -> return (Left ("cannot create output directory " ++ outDir ++ ": " ++ show ex))
    Right () -> do
      mainResult <- tryWrite outPath (laBytes artifact)
      case mainResult of
        Left err -> return (Left err)
        Right () -> do
          sideResults <- mapM writeSide (laSidecars artifact)
          case [err | Left err <- sideResults] of
            (err : _) -> return (Left err)
            [] -> return (Right ())
  where
    writeSide (name, bytes) = tryWrite (outDir </> name) bytes
    tryWrite path bytes = do
      result <- try (BS.writeFile path bytes) :: IO (Either IOException ())
      case result of
        Left ex -> return (Left ("cannot write " ++ path ++ ": " ++ show ex))
        Right () -> return (Right ())

-- ------------------------------------------------------------ driver

-- | The daemon job runner: the same one-shot compile, in the server
-- process, with paths resolved against the client working directory.
-- No warm in-process state is claimed (@False@); the daemon's own
-- content-addressed cache reports reuse as @cache_hits@.
serverRunner :: TargetTriple -> MstgJobRunner
serverRunner target cwd normArgv stdinBs = do
  shot <- runCompile target cwd normArgv stdinBs
  return (osCode shot, osOut shot, osErr shot, False)

-- | Emit one outcome: stdout bytes, stderr bytes, then the exit code.
emitShot :: OneShot -> IO ()
emitShot shot = do
  unless (BS.null (osOut shot)) (BS.putStr (osOut shot))
  unless (BS.null (osErr shot)) (BS.hPutStr stderr (osErr shot))
  exitWith (if osCode shot == 0 then ExitSuccess else ExitFailure (osCode shot))

-- | Program entry: resolve the bound target from the executable name,
-- expand @-response-files, route daemon modes, otherwise compile once
-- in this process. Expansion happens once up front (relative paths
-- resolve against this process directory), so daemon dispatch, stdin
-- detection and 'runCompile' all see the expanded argument list.
main :: IO ()
main = do
  rawArgs <- getArgs
  expResult <- expandResponseArgs rawArgs
  case expResult of
    Left err -> emitShot (failShot 1 ("error: " ++ err ++ "\n"))
    Right expArgs -> do
      exeResult <- try getExecutablePath :: IO (Either IOException FilePath)
      progBase <- case exeResult of
        Right path -> return (takeFileName path)
        Left _ -> getProgName
      case targetFromProgramName progBase of
        Nothing -> do
          BS.hPutStr stderr (strBytes (progBase ++ ": unknown target program name\n" ++ usageText))
          exitWith (ExitFailure 1)
        Just target -> case prePass expArgs of
          Left err -> emitShot (failShot 1 ("error: " ++ err ++ "\n" ++ usageText))
          Right pp -> case parseCliFlags (ppArgs pp) of
            Left err -> emitShot (failShot 1 ("error: " ++ err ++ "\n" ++ usageText))
            Right flags0 -> case backendMismatch target flags0 of
              Just mismatch
                | not (ppHelp pp) && not (ppVersion pp) ->
                    emitShot (failShot 1 ("error: " ++ mismatch ++ "\n" ++ usageText))
              _ -> do
                liveResult <- runLiveProtocolMode flags0
                case liveResult of
                  Just code ->
                    exitWith (if code == 0 then ExitSuccess else ExitFailure code)
                  Nothing -> do
                    handled <- daemonDispatch expArgs flags0 target (serverRunner target)
                    unless handled $ do
                      stdinBs <- if hasStdinSource (ppArgs pp)
                        then BS.getContents
                        else return BS.empty
                      cwd <- getCurrentDirectory
                      emitShot =<< runCompile target cwd expArgs stdinBs

{-
Note [W264 Unified Ghcd Fold]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The standalone @ghcd@ split is folded into this binary
(INV-COMP-007): @--daemon@ family dispatches through
'daemonDispatch', @--lsp@\/@--dap@\/@--mcp@ through
'runLiveProtocolMode' (real ghcd handler modules, in-process, zero
Python), and conflicting combinations fail closed in
'parseCliFlags' plus the 'backendMismatch' bound-leg check here:
an explicit @--backend=\<leg\>@ naming another leg than this
binary's target is refused in both 'main' (before protocol\/
daemon dispatch) and 'runCompile' (the daemon server's compile
path), while informational probes (@--help@\/@--version@) stay
reachable. The legacy standalone @ghcd@ binary
(@native-hs\/ghcd\/GhcdMain.hs@) is a compatibility shim over the
same handler modules and classified by the same shared
@GHC.Driver.Daemon@ contract.
See Note [W264 Unified Ghcd Fold].

Note [B3 Mstg Omni Perf]
~~~~~~~~~~~~~~~~~~~~~~~~
B3 linearizes the driver's per-module scans with byte-identical
diagnostics and zero new flags (INV-QUAL-006):

* 'moduleForeignOps' threads a difference-list accumulator through
  items\/binders\/expressions in one pass (was nested 'concatMap'
  and @(++)@ per node: O(N^2) on deep expressions). Item order and
  the first-offense report are unchanged.
* The two 'ReuseReport' folds are strict ('strictLeft').
* The settings-file 'trim' is one pass per end via 'dropWhileEnd'
  (was two whole-string 'reverse' allocations).
* Single concatenations of independently built values ('hsMods ++
  irMods', usage text, refusal diagnostics) are O(N) once and are
  untouched.
-}
