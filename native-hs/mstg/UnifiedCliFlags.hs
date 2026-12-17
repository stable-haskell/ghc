-- SPDX-License-Identifier: Apache-2.0
-- | Command-line parser for the unified STG/MSTG driver.
--
-- Covers the stop flags (@-E@/@-c@/@-C@/@-S@), @-prof@, the MSTG/JSTG dump
-- and output flags (@-ddump-mstg-core@, @-ddump-mstg@, @--mstg-out@,
-- @--jstg-out@), input-language selection (@-x@), @--ghc-settings@,
-- @--info@, @--print-libdir@, the daemon mode flags, the unified
-- @ghcd@ multi-protocol modes (@--lsp@, @--dap@, @--mcp@,
-- @--emit-legacy-hi@, @--pkg-cas@, @--native-cpp@; at most one protocol
-- mode, and no engaged daemon mode may combine with one: fail-closed.
-- See Note [W190 Unified CLI Backend Cutover]), the unified
-- single-pass PIC no-ops (@-dynamic-too@, @-dynload@, consumed
-- in-loop; see Note [W310 Jobs And Working-Dir Flags]), the
-- parallelism (@-j@\/@--jobs@) and @-working-dir@ flags, and the
-- default-closed host-VM FFI capabilities
-- (@-fallow-java-ffi@/@-fno-allow-java-ffi@,
-- @-fallow-clr-ffi@/@-fno-allow-clr-ffi@,
-- @-fallow-js-ffi@/@-fno-allow-js-ffi@), the unified single-binary
-- backend selection (@--backend@, @--target@, the GHC-compatible
-- @-fasm@\/@-fllvm@\/@-fjvm@\/@-fclr@\/@-fwasmgc@ switches, and the
-- @-fbackend=@\/@-fbackend@ spellings; at most one backend and at
-- most one spelling per leg, fail-closed on conflict), and the
-- composable-pipe MSTG input (@-fmstg-in@, with optional operand or
-- @-@ for stdin, alongside a bare positional @-@).
-- See Note [W185 Unified Backend CLI].
-- See Note [W190 Unified CLI Backend Cutover].
-- See Note [W285 Unified CLI Flag Parity]). Parsing is pure:
-- 'parseCliFlags' never touches the environment or the filesystem.
-- Response-file expansion ('expandResponseArgs') is the one 'IO'
-- entry point: it reads @-files before parsing. Optimization levels
-- (@-O0@, @-O@, @-O1@, @-O2@, higher levels clamp to @-O2@, @-Onot@
-- means @-O0@), output directories (@-outputdir@, @-odir@, @-hidir@)
-- and query modes (@--show-iface@, @--abi-hash@, @--numeric-version@)
-- are parsed here; their effects live in the driver.
module UnifiedCliFlags
  ( StopPhase (..)
  , stopPhaseName
  , parseStopPhaseName
  , InputLanguage (..)
  , DaemonMode (..)
  , PureThMode (..)
  , CliFlags (..)
  , defaultCliFlags
  , parseCliFlags
  , parsePureThMode
  , parseOptSuffix
  , splitResponseArgs
  , expandResponseArgs
  , maxResponseDepth
  , protocolModeCount
  , daemonModeActive
  , daemonProtocolConflict
  , backendFlagSpellings
  , parseBackendFlag
  , knownBackendNames
  , knownBackendEqualsFlags
  , parseBackendName
  , resolveTargetBackend
  , validateBackendTargets
  , hasStdinInput
  , parseJobCount
  ) where

import CliHelpAndCompletions (DriverKind (..), suggestUnknownFlag)
import Control.Exception (IOException, try)
import Data.Char (isSpace)
import Data.List (sort)

import qualified Data.Set as Set
import JvmRtsAbi (RtsAbi, defaultRtsAbi, parseRtsAbi)
import System.Directory (canonicalizePath, doesFileExist)

-- | Where a one-shot pipeline stops ('-E'/'-c'/'-C'/'-S').
data StopPhase
  = StopPreprocess
  | StopCompile
  | StopC
  | StopAsm
  deriving (Eq, Show)

-- | Canonical resumable-phase name of a stop phase, as accepted by
-- @--phase=\<name\>@ after a partial (@ghc | ghc@) run.
-- See Note [W287 Resumable Stop-Phase Selection].
stopPhaseName :: StopPhase -> String
stopPhaseName StopPreprocess = "preprocess"
stopPhaseName StopCompile = "compile"
stopPhaseName StopC = "c"
stopPhaseName StopAsm = "asm"

-- | Parse one resumable-phase name: the canonical names
-- (@preprocess|compile|c|asm@) or the GHC stop letters
-- (@E|C|S@). Fails closed on empty, unknown, and miscased names,
-- never a silent default phase.
-- See Note [W287 Resumable Stop-Phase Selection].
parseStopPhaseName :: String -> Either String StopPhase
parseStopPhaseName name = case name of
  "preprocess" -> Right StopPreprocess
  "E" -> Right StopPreprocess
  "compile" -> Right StopCompile
  "c" -> Right StopC
  "C" -> Right StopC
  "asm" -> Right StopAsm
  "S" -> Right StopAsm
  other ->
    Left
      ( "unknown stop phase: " ++ other
          ++ " (want preprocess|compile|c|asm)"
      )

-- | Language forced by @-x@ for following positional inputs.
data InputLanguage
  = LangHs
  | LangLhs
  | LangC
  | LangJstg
  | LangMstg
  | LangBmstg
  | LangClass
  | LangJar
  | LangJava
  deriving (Eq, Show)

-- | Daemon driver modes. 'DaemonClient' auto-spawns the server when the
-- socket is cold; 'DaemonNoDaemon' forces a single process.
data DaemonMode
  = DaemonNone
  | DaemonClient
  | DaemonServe
  | DaemonStatus
  | DaemonStop
  | DaemonNoDaemon
  deriving (Eq, Show)

-- | In-process PureTH splice mode (the @ghc-pure-th@ standalone
-- capability folded into the unified driver): expand one splice unit
-- or run only the fail-closed impurity gate. Zero @iserv@ either
-- way ('PureThCrossTarget').
data PureThMode
  = PureThExpand
  | PureThCheckHermetic
  deriving (Eq, Show)

-- | Parse a @--pure-th=@ mode value.
parsePureThMode :: String -> Either String PureThMode
parsePureThMode "expand" = Right PureThExpand
parsePureThMode "check-hermetic" = Right PureThCheckHermetic
parsePureThMode other =
  Left ("unknown --pure-th mode: " ++ other ++ " (want expand|check-hermetic)")

-- | Parsed driver flags. The three host-VM FFI capabilities are
-- default-closed ('False'); each @-fno-allow-*-ffi@ spelling re-closes
-- its capability so a later flag always wins (last-wins, mirroring
-- 'HostVmFfiMain.parseArgs').
data CliFlags = CliFlags
  { flagStop :: Maybe StopPhase
  , flagProf :: Bool
  , flagDumpMstgCore :: Bool
  , flagDumpMstg :: Bool
  , flagMstgOut :: Maybe String
  , flagJstgOut :: Maybe String
  , flagMstgIn :: Maybe String
  -- ^ @-fmstg-in@ source: @Just \"-\"@ reads one MSTG stream from
  -- stdin, @Just path@ reads that file, 'Nothing' selects no
  -- @-fmstg-in@ input. See Note [W285 Unified CLI Flag Parity].
  , flagInputLanguage :: Maybe InputLanguage
  , flagGhcSettings :: Maybe FilePath
  , flagInfo :: Bool
  , flagPrintLibdir :: Bool
  , flagDaemon :: DaemonMode
  , flagDaemonSocket :: Maybe FilePath
  , flagOutput :: Maybe FilePath
  , flagInputs :: [FilePath]
  , flagAllowJavaFfi :: Bool
  , flagAllowClrFfi :: Bool
  , flagAllowJsFfi :: Bool
  , flagOptMstg :: Maybe [String]
  , flagLint :: Bool
  , flagRtsAbi :: RtsAbi
  , flagReuseAbi :: Bool
  , flagRegenCodegen :: Bool
  , flagPureTh :: Maybe PureThMode
  , flagPureThTarget :: Maybe String
  , flagPureThCasDir :: Maybe FilePath
  , flagLsp :: Bool
  , flagDap :: Bool
  , flagMcp :: Bool
  , flagEmitLegacyHi :: Bool
  , flagDynamicTooSeen :: Bool
  , flagPkgCas :: Maybe FilePath
  , flagNativeCpp :: Bool
  , flagOptLevel :: Int
  , flagOutputDir :: Maybe FilePath
  , flagObjDir :: Maybe FilePath
  , flagHiDir :: Maybe FilePath
  , flagShowIface :: Maybe FilePath
  , flagAbiHash :: Bool
  , flagNumericVersion :: Bool
  , flagBackend :: Maybe String
  -- ^ Canonical @--backend@ leg name (@clr|jvm|llvm|ncg|wasmgc@).
  -- 'Nothing' selects the driver's default leg.
  , flagTargets :: [String]
  -- ^ Accepted @--target@ spellings in canonical sorted order
  -- (see 'validateBackendTargets'); '[]' keeps the default target.
  , flagJobs :: Maybe Int
  -- ^ Explicit @-j\<N\>@\/@--jobs=\<N\>@ worker count (@N >= 1@);
  -- 'Nothing' means no @-j@ was given or a bare @-j@ selected the
  -- default pool. See Note [W310 Jobs And Working-Dir Flags].
  , flagWorkingDir :: Maybe FilePath
  -- ^ @-working-dir DIR@: directory relative inputs\/outputs
  -- resolve against; 'Nothing' keeps the invoking directory.
  -- See Note [W310 Jobs And Working-Dir Flags].
  }
  deriving (Eq, Show)

-- | Flags as if no argument had been given.
defaultCliFlags :: CliFlags
defaultCliFlags =
  CliFlags
    { flagStop = Nothing
    , flagProf = False
    , flagDumpMstgCore = False
    , flagDumpMstg = False
    , flagMstgOut = Nothing
    , flagJstgOut = Nothing
    , flagMstgIn = Nothing
    , flagInputLanguage = Nothing
    , flagGhcSettings = Nothing
    , flagInfo = False
    , flagPrintLibdir = False
    , flagDaemon = DaemonNone
    , flagDaemonSocket = Nothing
    , flagOutput = Nothing
    , flagInputs = []
    , flagAllowJavaFfi = False
    , flagAllowClrFfi = False
    , flagAllowJsFfi = False
    , flagOptMstg = Nothing
    , flagLint = True
    , flagRtsAbi = defaultRtsAbi
    , flagReuseAbi = False
    , flagRegenCodegen = False
    , flagPureTh = Nothing
    , flagPureThTarget = Nothing
    , flagPureThCasDir = Nothing
    , flagLsp = False
    , flagDap = False
    , flagMcp = False
    , flagEmitLegacyHi = False
    , flagDynamicTooSeen = False
    , flagPkgCas = Nothing
    , flagNativeCpp = False
    , flagOptLevel = 1
    , flagOutputDir = Nothing
    , flagObjDir = Nothing
    , flagHiDir = Nothing
    , flagShowIface = Nothing
    , flagAbiHash = False
    , flagNumericVersion = False
    , flagBackend = Nothing
    , flagTargets = []
    , flagJobs = Nothing
    , flagWorkingDir = Nothing
    }

-- | Parse driver arguments. 'Left' carries a human-readable diagnostic;
-- callers exit non-zero on it. @--reuse-abi@ and @--regen-codegen@
-- are mutually exclusive (fail-closed when combined), as are the
-- interactive protocol modes (@--lsp@, @--dap@, @--mcp@: at most one)
-- and any engaged daemon mode with any protocol mode (at most one
-- driver owns the process.
-- See Note [W190 Unified CLI Backend Cutover]). Backend selection
-- (@--backend@, @--target@, @-fasm@, @-fllvm@, @-fjvm@, @-fclr@,
-- @-fwasmgc@) is validated the same way: at most one backend, at most
-- one spelling per leg, and no backend/target mismatch.
-- See Note [W185 Unified Backend CLI].
-- See Note [W190 Unified CLI Backend Cutover].
--
-- @-dynamic-too@ and @-dynload@ are consumed in-loop: the unified
-- pipeline is single-pass PIC, so both spellings are accepted no-ops
-- and only remembered in 'flagDynamicTooSeen' (for the default-off
-- deprecation note). See Note [W310 Jobs And Working-Dir Flags].
parseCliFlags :: [String] -> Either String CliFlags
parseCliFlags raw = go defaultCliFlags raw
  where
    -- See Note [W310 Jobs And Working-Dir Flags]: @-dynamic-too@ and
    -- @-dynload@ are consumed in-loop (below) rather than stripped
    -- up front, so an operand position (e.g. @--mstg-out -dynamic-too@)
    -- is governed by that flag's operand rules, never swallowed.
    go acc [] = finish acc
    -- See Note [W287 Resumable Stop-Phase Selection]: every stop
    -- spelling (@-E@\/@-c@\/@-C@\/@-S@, @--phase@, @--stop-phase@)
    -- feeds the one 'noteStopPhase' choke point.
    go acc ("-E" : rest) = noteStopGo acc StopPreprocess rest
    go acc ("-c" : rest) = noteStopGo acc StopCompile rest
    go acc ("-C" : rest) = noteStopGo acc StopC rest
    go acc ("-S" : rest) = noteStopGo acc StopAsm rest
    go acc ("--phase" : val : rest) = case parseStopPhaseName val of
      Left why -> Left why
      Right phase -> noteStopGo acc phase rest
    go acc ("--stop-phase" : val : rest) = case parseStopPhaseName val of
      Left why -> Left why
      Right phase -> noteStopGo acc phase rest
    go acc ("-prof" : rest) = go acc {flagProf = True} rest
    go acc ("-dynamic-too" : rest) = go acc {flagDynamicTooSeen = True} rest
    go acc ("-dynload" : rest) = go acc {flagDynamicTooSeen = True} rest
    -- See Note [W310 Jobs And Working-Dir Flags]: bare @-j@\/@--jobs@
    -- (next token absent or not a digit count) selects the default
    -- pool and consumes nothing; a digit token is consumed and
    -- strictly validated (@0@ and overflows refuse).
    go acc ("-j" : rest) = jobsSpace True acc rest
    go acc ("--jobs" : rest) = jobsSpace False acc rest
    go acc ("-working-dir" : dir : rest) =
      case badOperand "-working-dir" dir of
        Just why -> Left why
        Nothing -> go acc {flagWorkingDir = Just dir} rest
    go acc ("-ddump-mstg-core" : rest) = go acc {flagDumpMstgCore = True} rest
    go acc ("--ddump-mstg-core" : rest) = go acc {flagDumpMstgCore = True} rest
    go acc ("-ddump-mstg" : rest) = go acc {flagDumpMstg = True} rest
    go acc ("--ddump-mstg" : rest) = go acc {flagDumpMstg = True} rest
    go acc ("--dump-mstg" : rest) = go acc {flagDumpMstg = True} rest
    go acc ("-ddump-jstg" : rest) = go acc {flagDumpMstg = True} rest
    go acc ("-dmstg-lint" : rest) = go acc {flagLint = True} rest
    go acc ("-fno-mstg-lint" : rest) = go acc {flagLint = False} rest
    go acc ("--opt-mstg" : val : rest)
      | "-" `isPrefixOf` val || val == "-" = go acc {flagOptMstg = Nothing} (val : rest)
      | otherwise = go acc {flagOptMstg = Just (splitOptPasses val)} rest
    go acc ("--opt-mstg" : rest) = go acc {flagOptMstg = Nothing} rest
    go acc ("--mstg-out" : dir : rest) =
      case badOperand "--mstg-out" dir of
        Just why -> Left why
        Nothing -> go acc {flagMstgOut = Just dir} rest
    go acc ("--jstg-out" : dir : rest) =
      case badOperand "--jstg-out" dir of
        Just why -> Left why
        Nothing -> go acc {flagJstgOut = Just dir} rest
    go acc ("--ghc-settings" : fp : rest) =
      case badOperand "--ghc-settings" fp of
        Just why -> Left why
        Nothing -> go acc {flagGhcSettings = Just fp} rest
    go acc ("--socket" : fp : rest) =
      case badOperand "--socket" fp of
        Just why -> Left why
        Nothing -> go acc {flagDaemonSocket = Just fp} rest
    go acc ("-o" : fp : rest) =
      case badOperand "-o" fp of
        Just why -> Left why
        Nothing -> go acc {flagOutput = Just fp} rest
    go acc ("-outputdir" : dir : rest)
      | Just why <- badOperand "-outputdir" dir = Left why
      | otherwise = go acc {flagOutputDir = Just dir} rest
    go acc ("--outputdir" : dir : rest)
      | Just why <- badOperand "--outputdir" dir = Left why
      | otherwise = go acc {flagOutputDir = Just dir} rest
    go acc ("-odir" : dir : rest)
      | Just why <- badOperand "-odir" dir = Left why
      | otherwise = go acc {flagObjDir = Just dir} rest
    go acc ("--odir" : dir : rest)
      | Just why <- badOperand "--odir" dir = Left why
      | otherwise = go acc {flagObjDir = Just dir} rest
    go acc ("-hidir" : dir : rest)
      | Just why <- badOperand "-hidir" dir = Left why
      | otherwise = go acc {flagHiDir = Just dir} rest
    go acc ("--hidir" : dir : rest)
      | Just why <- badOperand "--hidir" dir = Left why
      | otherwise = go acc {flagHiDir = Just dir} rest
    go acc ("--show-iface" : fp : rest)
      | Just why <- badOperand "--show-iface" fp = Left why
      | otherwise = go acc {flagShowIface = Just fp} rest
    go acc ("--abi-hash" : rest) = go acc {flagAbiHash = True} rest
    go acc ("--numeric-version" : rest) = go acc {flagNumericVersion = True} rest
    go acc ("-x" : lang : rest) =
      case parseInputLanguage lang of
        Just l -> go acc {flagInputLanguage = Just l} rest
        Nothing -> Left ("unknown input language for -x: " ++ lang)
    go acc ("--info" : rest) = go acc {flagInfo = True} rest
    go acc ("--print-libdir" : rest) = go acc {flagPrintLibdir = True} rest
    go acc ("--daemon" : rest) = go acc {flagDaemon = DaemonClient} rest
    go acc ("-fdaemon" : rest) = go acc {flagDaemon = DaemonClient} rest
    go acc ("--daemon-serve" : rest) = go acc {flagDaemon = DaemonServe} rest
    go acc ("--daemon-status" : rest) = go acc {flagDaemon = DaemonStatus} rest
    go acc ("--daemon-stop" : rest) = go acc {flagDaemon = DaemonStop} rest
    go acc ("--stop-daemon" : rest) = go acc {flagDaemon = DaemonStop} rest
    go acc ("--no-daemon" : rest) = go acc {flagDaemon = DaemonNoDaemon} rest
    go acc ("-fallow-java-ffi" : rest) = go acc {flagAllowJavaFfi = True} rest
    go acc ("-fno-allow-java-ffi" : rest) = go acc {flagAllowJavaFfi = False} rest
    go acc ("-fallow-clr-ffi" : rest) = go acc {flagAllowClrFfi = True} rest
    go acc ("-fno-allow-clr-ffi" : rest) = go acc {flagAllowClrFfi = False} rest
    go acc ("-fallow-js-ffi" : rest) = go acc {flagAllowJsFfi = True} rest
    go acc ("-fno-allow-js-ffi" : rest) = go acc {flagAllowJsFfi = False} rest
    go acc ("--reuse-abi" : rest) = go acc {flagReuseAbi = True} rest
    go acc ("--regen-codegen" : rest) = go acc {flagRegenCodegen = True} rest
    go acc ("--pure-th-target" : fp : rest) =
      case badOperand "--pure-th-target" fp of
        Just why -> Left why
        Nothing -> go acc {flagPureThTarget = Just fp} rest
    go acc ("--pure-th-cas-dir" : fp : rest) =
      case badOperand "--pure-th-cas-dir" fp of
        Just why -> Left why
        Nothing -> go acc {flagPureThCasDir = Just fp} rest
    go acc ("--lsp" : rest) = go acc {flagLsp = True} rest
    go acc ("--dap" : rest) = go acc {flagDap = True} rest
    go acc ("--mcp" : rest) = go acc {flagMcp = True} rest
    go acc ("--emit-legacy-hi" : rest) = go acc {flagEmitLegacyHi = True} rest
    go acc ("--native-cpp" : rest) = go acc {flagNativeCpp = True} rest
    go acc ("--pkg-cas" : fp : rest) =
      case badOperand "--pkg-cas" fp of
        Just why -> Left why
        Nothing -> go acc {flagPkgCas = Just fp} rest
    go acc ("--backend" : val : rest) = case noteBackend acc val of
      Left why -> Left why
      Right acc' -> go acc' rest
    -- See Note [W285 Unified CLI Flag Parity]: @-fbackend@ space form
    -- feeds the same 'noteBackend' choke point as @--backend@.
    go acc ("-fbackend" : val : rest) = case noteBackend acc val of
      Left why -> Left why
      Right acc' -> go acc' rest
    -- See Note [W285 Unified CLI Flag Parity]: @-fmstg-in@ with a
    -- plain (or @-@) operand names that source; a following flag-like
    -- token means stdin and is reprocessed, mirroring @--opt-mstg@.
    go acc ("-fmstg-in" : val : rest)
      | val == "-" || not ("-" `isPrefixOf` val) =
          case noteMstgIn acc val of
            Left why -> Left why
            Right acc' -> go acc' rest
      | otherwise = case noteMstgIn acc "-" of
          Left why -> Left why
          Right acc' -> go acc' (val : rest)
    go acc ("-fmstg-in" : rest) = case noteMstgIn acc "-" of
      Left why -> Left why
      Right acc' -> go acc' rest
    go acc ("--target" : val : rest) =
      go acc {flagTargets = val : flagTargets acc} rest
    go _ ("--mstg-out" : []) = Left "--mstg-out requires a directory argument"
    go _ ("--jstg-out" : []) = Left "--jstg-out requires a directory argument"
    go _ ("-outputdir" : []) = Left "-outputdir requires a directory argument"
    go _ ("--outputdir" : []) = Left "--outputdir requires a directory argument"
    go _ ("-odir" : []) = Left "-odir requires a directory argument"
    go _ ("--odir" : []) = Left "--odir requires a directory argument"
    go _ ("-hidir" : []) = Left "-hidir requires a directory argument"
    go _ ("--hidir" : []) = Left "--hidir requires a directory argument"
    go _ ("--show-iface" : []) = Left "--show-iface requires a file argument"
    go _ ("--ghc-settings" : []) = Left "--ghc-settings requires a file argument"
    go _ ("--socket" : []) = Left "--socket requires a path argument"
    go _ ("-o" : []) = Left "-o requires an output file argument"
    go _ ("-x" : []) = Left "-x requires a language argument"
    go _ ("--rts-abi" : []) = Left "--rts-abi requires an argument (want bridge|production)"
    go _ ("--pure-th" : []) = Left "--pure-th requires a mode (want expand|check-hermetic)"
    go _ ("--pure-th-target" : []) = Left "--pure-th-target requires a triple argument"
    go _ ("--pure-th-cas-dir" : []) = Left "--pure-th-cas-dir requires a directory argument"
    go _ ("--pkg-cas" : []) = Left "--pkg-cas requires a path argument"
    go _ ("--backend" : []) =
      Left "--backend requires a backend name (want clr|jvm|llvm|ncg|wasmgc)"
    go _ ("-fbackend" : []) =
      Left "-fbackend requires a backend name (want -fbackend=clr|-fbackend=jvm|-fbackend=llvm|-fbackend=ncg|-fbackend=wasmgc)"
    go _ ("--target" : []) =
      Left "--target requires a target spelling (want jvm25|clr10|wasmgc|llvm-phaseB|aarch64-apple-darwin)"
    go _ ("-working-dir" : []) = Left "-working-dir requires a directory argument"
    go _ ("--phase" : []) =
      Left "--phase requires a stop phase (want preprocess|compile|c|asm)"
    go _ ("--stop-phase" : []) =
      Left "--stop-phase requires a stop phase (want preprocess|compile|c|asm)"
    go acc ("--rts-abi" : val : rest) = case parseRtsAbi val of
      Left why -> Left why
      Right abi -> go acc {flagRtsAbi = abi} rest
    go acc ("--pure-th" : val : rest) = case parsePureThMode val of
      Left why -> Left why
      Right mode -> go acc {flagPureTh = Just mode} rest
    go acc (arg : rest)
      -- See Note [W190 Unified CLI Backend Cutover]: the GHC-compatible
      -- @-f@ codegen switches select exactly the backend leg they name,
      -- through the same fail-closed 'noteBackend' path as @--backend@.
      | arg `elem` backendFlagSpellings = case parseBackendFlag arg of
          Left why -> Left why
          Right name -> case noteBackend acc name of
            Left why -> Left why
            Right acc' -> go acc' rest
      -- See Note [W285 Unified CLI Flag Parity]: @-fbackend=@ form.
      | "-fbackend=" `isPrefixOf` arg = case parseBackendFlag arg of
          Left why -> Left why
          Right name -> case noteBackend acc name of
            Left why -> Left why
            Right acc' -> go acc' rest
      -- See Note [W285 Unified CLI Flag Parity]: @-fmstg-in=@ form.
      | "-fmstg-in=" `isPrefixOf` arg =
          case noteMstgIn acc (drop (length "-fmstg-in=") arg) of
            Left why -> Left why
            Right acc' -> go acc' rest
      | "--rts-abi=" `isPrefixOf` arg =
          case parseRtsAbi (drop (length "--rts-abi=") arg) of
            Left why -> Left why
            Right abi -> go acc {flagRtsAbi = abi} rest
      | "--pure-th=" `isPrefixOf` arg =
          case parsePureThMode (drop (length "--pure-th=") arg) of
            Left why -> Left why
            Right mode -> go acc {flagPureTh = Just mode} rest
      | "--pure-th-target=" `isPrefixOf` arg =
          case drop (length "--pure-th-target=") arg of
            [] -> Left "--pure-th-target requires a triple argument"
            val -> go acc {flagPureThTarget = Just val} rest
      | "--pure-th-cas-dir=" `isPrefixOf` arg =
          case drop (length "--pure-th-cas-dir=") arg of
            [] -> Left "--pure-th-cas-dir requires a directory argument"
            val -> go acc {flagPureThCasDir = Just val} rest
      | "--pkg-cas=" `isPrefixOf` arg =
          case drop (length "--pkg-cas=") arg of
            [] -> Left "--pkg-cas requires a path argument"
            val -> go acc {flagPkgCas = Just val} rest
      | "--backend=" `isPrefixOf` arg =
          case noteBackend acc (drop (length "--backend=") arg) of
            Left why -> Left why
            Right acc' -> go acc' rest
      | "--target=" `isPrefixOf` arg =
          go acc {flagTargets = drop (length "--target=") arg : flagTargets acc} rest
      -- See Note [W287 Resumable Stop-Phase Selection]: @=@ forms
      -- feed the same 'noteStopPhase' choke point as the space forms.
      | "--stop-phase=" `isPrefixOf` arg =
          case parseStopPhaseName (drop (length "--stop-phase=") arg) of
            Left why -> Left why
            Right phase -> noteStopGo acc phase rest
      | "--phase=" `isPrefixOf` arg =
          case parseStopPhaseName (drop (length "--phase=") arg) of
            Left why -> Left why
            Right phase -> noteStopGo acc phase rest
      | "--opt-mstg=" `isPrefixOf` arg =
          go acc {flagOptMstg = Just (splitOptPasses (drop (length "--opt-mstg=") arg))} rest
      | "--mstg-out=" `isPrefixOf` arg =
          case drop (length "--mstg-out=") arg of
            [] -> Left "--mstg-out requires a directory argument"
            val -> go acc {flagMstgOut = Just val} rest
      | "--jstg-out=" `isPrefixOf` arg =
          case drop (length "--jstg-out=") arg of
            [] -> Left "--jstg-out requires a directory argument"
            val -> go acc {flagJstgOut = Just val} rest
      | "--ghc-settings=" `isPrefixOf` arg =
          case drop (length "--ghc-settings=") arg of
            [] -> Left "--ghc-settings requires a file argument"
            val -> go acc {flagGhcSettings = Just val} rest
      | "--socket=" `isPrefixOf` arg =
          case drop (length "--socket=") arg of
            [] -> Left "--socket requires a path argument"
            val -> go acc {flagDaemonSocket = Just val} rest
      -- See Note [W310 Jobs And Working-Dir Flags]: attached
      -- @-jN@\/@--jobs=N@ counts are strictly validated; @-jsem@ is
      -- not a jobs flag and keeps the unknown-flag refusal here
      -- (the driver pre-pass owns @-jsem@ consumption).
      | "-jsem" `isPrefixOf` arg =
          Left ("unknown flag: " ++ arg ++ suggestUnknownFlag DriverUnified arg)
      | "--jobs=" `isPrefixOf` arg = case parseJobCount (drop (length "--jobs=") arg) of
          Left why -> Left why
          Right n -> go acc {flagJobs = Just n} rest
      | "-j" `isPrefixOf` arg && length arg > 2 =
          case parseJobCount (drop 2 arg) of
            Left why -> Left why
            Right n -> go acc {flagJobs = Just n} rest
      | "-working-dir=" `isPrefixOf` arg =
          case drop (length "-working-dir=") arg of
            [] -> Left "-working-dir requires a directory argument"
            val -> go acc {flagWorkingDir = Just val} rest
      | arg == "-O" = go acc {flagOptLevel = 1} rest
      | arg == "-Onot" = go acc {flagOptLevel = 0} rest
      | "-O" `isPrefixOf` arg = case parseOptSuffix (drop 2 arg) of
          Just lvl -> go acc {flagOptLevel = lvl} rest
          Nothing ->
            Left ("unknown flag: " ++ arg ++ suggestUnknownFlag DriverUnified arg)
      | "-outputdir=" `isPrefixOf` arg = case drop (length "-outputdir=") arg of
          [] -> Left "-outputdir requires a directory argument"
          dir -> go acc {flagOutputDir = Just dir} rest
      | "--outputdir=" `isPrefixOf` arg = case drop (length "--outputdir=") arg of
          [] -> Left "--outputdir requires a directory argument"
          dir -> go acc {flagOutputDir = Just dir} rest
      | "-odir=" `isPrefixOf` arg = case drop (length "-odir=") arg of
          [] -> Left "-odir requires a directory argument"
          dir -> go acc {flagObjDir = Just dir} rest
      | "--odir=" `isPrefixOf` arg = case drop (length "--odir=") arg of
          [] -> Left "--odir requires a directory argument"
          dir -> go acc {flagObjDir = Just dir} rest
      | "-hidir=" `isPrefixOf` arg = case drop (length "-hidir=") arg of
          [] -> Left "-hidir requires a directory argument"
          dir -> go acc {flagHiDir = Just dir} rest
      | "--hidir=" `isPrefixOf` arg = case drop (length "--hidir=") arg of
          [] -> Left "--hidir requires a directory argument"
          dir -> go acc {flagHiDir = Just dir} rest
      | "--show-iface=" `isPrefixOf` arg = case drop (length "--show-iface=") arg of
          [] -> Left "--show-iface requires a file argument"
          fp -> go acc {flagShowIface = Just fp} rest
      | "--abi-hash=" `isPrefixOf` arg =
          Left ("unknown flag: " ++ arg ++ suggestUnknownFlag DriverUnified arg)
      | "--numeric-version=" `isPrefixOf` arg =
          Left ("unknown flag: " ++ arg ++ suggestUnknownFlag DriverUnified arg)
      | "--info" `isPrefixOf` arg && arg /= "--info" =
          Left ("unknown flag: " ++ arg ++ suggestUnknownFlag DriverUnified arg)
      | "-" `isPrefixOf` arg && arg /= "-" =
          Left ("unknown flag: " ++ arg ++ suggestUnknownFlag DriverUnified arg)
      | otherwise = go acc {flagInputs = arg : flagInputs acc} rest
    -- See Note [W310 Jobs And Working-Dir Flags]: a following digit
    -- token is the count (strictly validated); anything else makes
    -- the flag bare (default pool) and is reprocessed as its own
    -- flag\/input. An empty token is never a count.
    jobsSpace _ acc [] = go acc {flagJobs = Nothing} []
    jobsSpace _ acc (next : more)
      | isCountToken next = case parseJobCount next of
          Left why -> Left why
          Right n -> go acc {flagJobs = Just n} more
      | otherwise = go acc {flagJobs = Nothing} (next : more)
    isCountToken text = not (null text) && all isDecDigit text
      where
        isDecDigit c = c >= '0' && c <= '9'
    noteStopGo acc phase rest = case noteStopPhase acc phase of
      Left why -> Left why
      Right acc' -> go acc' rest
    finish acc
      | flagReuseAbi acc && flagRegenCodegen acc =
          Left "cannot combine --reuse-abi with --regen-codegen"
      | protocolModeCount acc > 1 =
          Left "cannot combine --lsp with --dap or --mcp: at most one protocol mode"
      | daemonProtocolConflict acc =
          Left "cannot combine --daemon with --lsp/--dap/--mcp: daemon and protocol modes are mutually exclusive"
      -- See Note [W285 Unified CLI Flag Parity]: one stdin stream,
      -- one reader; @-fmstg-in -@ plus a positional @-@ would both
      -- claim it.
      | flagMstgIn acc == Just "-" && "-" `elem` flagInputs acc =
          Left "conflicting stdin sources: -fmstg-in - and positional - both read stdin (at most one)"
      | flagPkgCas acc == Just "" =
          Left "--pkg-cas requires a path argument"
      -- See Note [B3 Mstg Omni Perf]: inputs accumulate newest-first
      -- during the parse (was @flagInputs acc ++ [arg]@ per input) and
      -- are reversed once here, so @-o@\/positional collection is O(N).
      -- Backend targets are validated (and canonically sorted) here
      -- (See Note [W185 Unified Backend CLI] below).
      | otherwise = case validateBackendTargets (flagBackend acc) (flagTargets acc) of
          Left why -> Left why
          Right targets ->
            Right acc {flagInputs = reverse (flagInputs acc), flagTargets = targets}

-- | How many interactive protocol modes (@--lsp@, @--dap@, @--mcp@)
-- are selected. At most one may be active; 'parseCliFlags' enforces
-- this fail-closed in 'finish'.
protocolModeCount :: CliFlags -> Int
protocolModeCount flags =
  length (filter id [flagLsp flags, flagDap flags, flagMcp flags])

-- | 'True' when a daemon mode is engaged that would own the process:
-- client dispatch, serving, or a control probe. 'DaemonNoDaemon'
-- explicitly pins a single process and composes with protocol modes,
-- so it (like 'DaemonNone') is not an engagement.
-- See Note [W190 Unified CLI Backend Cutover].
daemonModeActive :: CliFlags -> Bool
daemonModeActive flags = case flagDaemon flags of
  DaemonNone -> False
  DaemonNoDaemon -> False
  DaemonClient -> True
  DaemonServe -> True
  DaemonStatus -> True
  DaemonStop -> True

-- | 'True' when an engaged daemon mode meets any protocol mode. Two
-- drivers must never own one process, so 'parseCliFlags' refuses the
-- combination fail-closed in 'finish'.
-- See Note [W190 Unified CLI Backend Cutover].
daemonProtocolConflict :: CliFlags -> Bool
daemonProtocolConflict flags =
  daemonModeActive flags && protocolModeCount flags > 0

-- | GHC-compatible @-f@ codegen switches accepted by the unified
-- single binary, in canonical sorted order. Each selects exactly one
-- backend leg (see 'parseBackendFlag').
-- See Note [W190 Unified CLI Backend Cutover].
backendFlagSpellings :: [String]
backendFlagSpellings = ["-fasm", "-fclr", "-fjvm", "-fllvm", "-fwasmgc"]

-- | Map one @-f@ codegen switch to its canonical backend leg name.
-- Fails closed on empty, unknown, and cased spellings, never a
-- silent default; the name feeds 'noteBackend', so @-f@ switches
-- conflict with @--backend@ and @--target@ exactly like a second
-- @--backend@ would. The @-fbackend=@ spelling (GHC 9.14 parity) is
-- accepted here too and delegates the name to 'parseBackendName'.
-- See Note [W190 Unified CLI Backend Cutover].
-- See Note [W285 Unified CLI Flag Parity].
parseBackendFlag :: String -> Either String String
parseBackendFlag flag
  | "-fbackend=" `isPrefixOf` flag =
      parseBackendName (drop (length "-fbackend=") flag)
  | flag == "-fbackend" =
      Left "-fbackend requires a backend name (want -fbackend=clr|-fbackend=jvm|-fbackend=llvm|-fbackend=ncg|-fbackend=wasmgc)"
  | otherwise = case flag of
      "-fasm" -> Right "ncg"
      "-fllvm" -> Right "llvm"
      "-fjvm" -> Right "jvm"
      "-fclr" -> Right "clr"
      "-fwasmgc" -> Right "wasmgc"
      other ->
        Left
          ( "unknown backend flag: " ++ other
              ++ " (want -fasm|-fllvm|-fjvm|-fclr|-fwasmgc|-fbackend=clr|-fbackend=jvm|-fbackend=llvm|-fbackend=ncg|-fbackend=wasmgc)"
          )

-- | Canonical lowercase backend names accepted by @--backend@
-- (mirrors 'GHC.Driver.Backend.parseBackend'; kept literal here so
-- this parser stays free of the GHC API dependency).
-- See Note [W185 Unified Backend CLI].
knownBackendNames :: [String]
knownBackendNames = ["clr", "jvm", "llvm", "ncg", "wasmgc"]

-- | The @-fbackend=@ spellings accepted by the unified single binary,
-- in canonical sorted order (one per 'knownBackendNames' leg).
-- See Note [W285 Unified CLI Flag Parity].
knownBackendEqualsFlags :: [String]
knownBackendEqualsFlags = map ("-fbackend=" ++) knownBackendNames

-- | Parse one @--backend@ name. Fails closed on empty, uppercase,
-- suffixed, and unknown spellings, never a silent default.
-- See Note [W185 Unified Backend CLI].
parseBackendName :: String -> Either String String
parseBackendName name
  | null name =
      Left "empty --backend name (want clr|jvm|llvm|ncg|wasmgc)"
  | name `elem` knownBackendNames = Right name
  | otherwise =
      Left ("unknown backend: " ++ name ++ " (want clr|jvm|llvm|ncg|wasmgc)")

-- | Resolve one @--target@ spelling to its canonical backend name.
-- Mirrors 'GHC.Driver.Backend.resolveBackendForTarget' (same nine
-- spellings, same refusal); kept literal for the same reason as
-- 'knownBackendNames'. Fails closed on empty and unknown spellings.
-- See Note [W185 Unified Backend CLI].
resolveTargetBackend :: String -> Either String String
resolveTargetBackend target = case target of
  "jvm25" -> Right "jvm"
  "jvm" -> Right "jvm"
  "clr10" -> Right "clr"
  "clr" -> Right "clr"
  "wasmgc" -> Right "wasmgc"
  "llvm-phaseB" -> Right "llvm"
  "llvm" -> Right "llvm"
  "aarch64-apple-darwin" -> Right "ncg"
  "ncg" -> Right "ncg"
  "" ->
    Left
      "empty --target spelling (want jvm25|clr10|wasmgc|llvm-phaseB|aarch64-apple-darwin)"
  other ->
    Left
      ( "unknown target: " ++ other
          ++ " (want jvm25|clr10|wasmgc|llvm-phaseB|aarch64-apple-darwin)"
      )

-- | Record one @--backend@ occurrence: unknown names fail closed and
-- a second selection naming a *different* leg is a conflict (an
-- identical repeat is benign). Used by both the space and @=@
-- spellings. See Note [W185 Unified Backend CLI].
noteBackend :: CliFlags -> String -> Either String CliFlags
noteBackend acc val = case parseBackendName val of
  Left why -> Left why
  Right name -> case flagBackend acc of
    Nothing -> Right acc {flagBackend = Just name}
    Just prev
      | prev == name -> Right acc
      | otherwise ->
          Left
            ( "conflicting --backend switches: '" ++ prev ++ "' vs '" ++ name
                ++ "' (at most one backend)"
            )

-- | Record one stop-phase selection: a second selection naming a
-- *different* phase is a conflict (an identical repeat is benign,
-- so @-c --phase=compile@ composes), mirroring 'noteBackend'.
-- Distinct stops were previously last-wins, silently resuming a
-- @ghc | ghc@ pipe at the wrong phase.
-- See Note [W287 Resumable Stop-Phase Selection].
noteStopPhase :: CliFlags -> StopPhase -> Either String CliFlags
noteStopPhase acc phase = case flagStop acc of
  Nothing -> Right acc {flagStop = Just phase}
  Just prev
    | prev == phase -> Right acc
    | otherwise ->
        Left
          ( "conflicting stop phases: '" ++ stopPhaseName prev
              ++ "' vs '" ++ stopPhaseName phase
              ++ "' (at most one stop phase)"
          )

-- | Record one @-fmstg-in@ occurrence: empty values fail closed and
-- a second source naming a *different* path (or stdin) is a conflict
-- (an identical repeat is benign), mirroring 'noteBackend'.
-- See Note [W285 Unified CLI Flag Parity].
noteMstgIn :: CliFlags -> String -> Either String CliFlags
noteMstgIn acc val
  | null val =
      Left "-fmstg-in requires a file argument (or omit the operand to read stdin via '-')"
  | otherwise = case flagMstgIn acc of
      Nothing -> Right acc {flagMstgIn = Just val}
      Just prev
        | prev == val -> Right acc
        | otherwise ->
            Left
              ( "conflicting -fmstg-in switches: '" ++ prev ++ "' vs '" ++ val
                  ++ "' (at most one MSTG input source)"
              )

-- | 'True' when this invocation reads its MSTG (or other) input from
-- stdin: either @-fmstg-in -@ or a bare positional @-@. Drivers use
-- this to decide whether to drain stdin before compiling, exactly as
-- the daemon client's @hasStdinSource@ does over raw argv.
-- See Note [W285 Unified CLI Flag Parity].
hasStdinInput :: CliFlags -> Bool
hasStdinInput flags =
  flagMstgIn flags == Just "-" || "-" `elem` flagInputs flags

-- | Validate the accumulated @--target@ spellings against the
-- @--backend@ selection: every spelling must resolve, at most one
-- spelling may name each leg (an alias pair such as @jvm@\/@jvm25@
-- counts as a duplicate), and every leg must agree with @--backend@
-- when one is given. Returns the spellings in canonical sorted
-- order so downstream @-jN@ workers dispatch deterministically.
-- See Note [W185 Unified Backend CLI].
validateBackendTargets :: Maybe String -> [String] -> Either String [String]
validateBackendTargets backend targets = do
  resolved <- mapM resolveTargetBackend targets
  checkDuplicates (zip targets resolved)
  checkAgreement backend (zip targets resolved)
  Right (sort targets)
  where
    checkDuplicates pairs = goPairs pairs []
      where
        goPairs [] _ = Right ()
        goPairs ((spelling, leg) : more) seen
          | leg `elem` seen =
              Left
                ( "duplicate --target for backend '" ++ leg ++ "': '" ++ spelling
                    ++ "' (at most one spelling per leg)"
                )
          | otherwise = goPairs more (leg : seen)
    checkAgreement Nothing _ = Right ()
    checkAgreement (Just want) pairs = goAgree pairs
      where
        goAgree [] = Right ()
        goAgree ((spelling, leg) : more)
          | leg == want = goAgree more
          | otherwise =
              Left
                ( "conflicting --backend '" ++ want ++ "' with --target '"
                    ++ spelling ++ "' (resolves to '" ++ leg ++ "')"
                )

-- Note [W185 Unified Backend CLI]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The unified single binary (Goal 0037, INV-COMP-007) selects its
-- codegen leg through @--backend@ (one of the five canonical leg
-- names) and @--target@ (one of the nine documented target
-- spellings). 'knownBackendNames' and 'resolveTargetBackend' mirror
-- 'GHC.Driver.Backend.parseBackend' and
-- 'GHC.Driver.Backend.resolveBackendForTarget' spelling-for-spelling
-- (pinned by the w185 triad drift guard) but stay literal so this
-- parser keeps its zero-GHC-API dependency footprint. Selection is
-- fail-closed: unknown or empty names never default, a second
-- @--backend@ naming another leg conflicts (an identical repeat is
-- benign), each leg takes at most one @--target@ spelling (alias
-- pairs count as duplicates), and a @--target@ resolving outside
-- @--backend@ conflicts. 'validateBackendTargets' sorts the accepted
-- spellings so every @-jN@ worker dispatches in the same order.
-- See Note [W185 Unified Backend CLI].

-- Note [W190 Unified CLI Backend Cutover]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The unified single binary (Goal 0037, INV-COMP-007) also accepts
-- the GHC-compatible @-f@ codegen switches (@-fasm@, @-fllvm@,
-- @-fjvm@, @-fclr@, @-fwasmgc@) and refuses to share its process
-- between two drivers. 'backendFlagSpellings' pins the accepted
-- spellings in canonical sorted order; 'parseBackendFlag' maps each
-- to its canonical leg name and fails closed on anything else, so an
-- unknown @-f@ switch is a diagnostic, never a silent default. The
-- mapped name feeds 'noteBackend', which is the single choke point
-- for backend selection: an @-f@ switch conflicting with @--backend@,
-- or a @--target@ resolving outside the @-f@ leg, refuses exactly
-- like a @--backend@\/@--target@ conflict. 'daemonModeActive'
-- distinguishes engaged daemon modes (client, serve, status, stop)
-- from the two that own nothing ('DaemonNone', 'DaemonNoDaemon');
-- 'daemonProtocolConflict' pairs engagement with 'protocolModeCount'
-- so 'finish' refuses any engaged daemon mode combined with any
-- protocol mode. 'DaemonNoDaemon' composes deliberately: it pins a
-- single process, which is exactly what a protocol mode needs.
-- See Note [W190 Unified CLI Backend Cutover].

-- Note [W285 Unified CLI Flag Parity]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC 9.14 flag parity for the unified single binary completes three
-- composable-pipe spellings without new dependencies. @-fbackend=@
-- (and the space form @-fbackend@) select a backend leg through the
-- same 'noteBackend' choke point as @--backend@ and the legacy
-- @-fasm@\/@-fllvm@\/@-fjvm@\/@-fclr@\/@-fwasmgc@ switches, so conflicts
-- and unknown or empty names fail closed identically;
-- 'knownBackendEqualsFlags' pins the five spellings in canonical
-- order. @-fmstg-in@ names the MSTG input source for
-- @ghc | ghc | ghc@ composition: an explicit operand (or @=@ form)
-- names a file, bare @-fmstg-in@ or @-fmstg-in -@ reads stdin, and a
-- following flag-like token is reprocessed rather than swallowed.
-- 'noteMstgIn' admits at most one distinct source, and 'finish'
-- refuses @-fmstg-in -@ together with a positional @-@ (one stdin
-- stream, one reader); 'hasStdinInput' reports either stdin spelling
-- to drivers. @--dump-mstg@ is accepted as a long spelling of
-- @-ddump-mstg@, matching the phase-pipe drivers.
-- See Note [W285 Unified CLI Flag Parity].

-- Note [W287 Resumable Stop-Phase Selection]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A resumable @ghc | ghc@ pipe restarts at the stop phase the
-- previous stage reached, so the stop selection must be nameable
-- ('--phase=\<name\>'\/@--stop-phase\<name\>@, via
-- 'parseStopPhaseName' over 'stopPhaseName') and must never be
-- silently overridden: '-E'\/'-c'\/'-C'\/'-S' and both phase
-- spellings now feed 'noteStopPhase', which refuses distinct
-- phases fail-closed and admits identical repeats (so
-- @-c --phase=compile@ composes). '--ddump-mstg@ is accepted as
-- the double-dash long spelling of '-ddump-mstg' alongside
-- '--ddump-mstg-core'. Daemon\/protocol exclusivity is unchanged:
-- at most one of '--lsp'\/'--dap'\/'--mcp', and no engaged daemon
-- mode with any protocol mode ('DaemonNoDaemon' still composes).
-- See Note [W287 Resumable Stop-Phase Selection].

-- | Parse an @-x@ language name.
parseInputLanguage :: String -> Maybe InputLanguage
parseInputLanguage s = case s of
  "hs" -> Just LangHs
  "lhs" -> Just LangLhs
  "c" -> Just LangC
  "jstg" -> Just LangJstg
  "mstg" -> Just LangMstg
  "bmstg" -> Just LangBmstg
  "class" -> Just LangClass
  "jar" -> Just LangJar
  "java" -> Just LangJava
  _ -> Nothing

-- | Split a comma-separated @--opt-mstg=@ pass list.
splitOptPasses :: String -> [String]
splitOptPasses [] = []
splitOptPasses text =
  let (field, rest) = break (== ',') text
  in field : case rest of
    [] -> []
    (_ : more) -> splitOptPasses more

isPrefixOf :: String -> String -> Bool
isPrefixOf [] _ = True
isPrefixOf _ [] = False
isPrefixOf (p : ps) (x : xs) = p == x && isPrefixOf ps xs

-- | Strictly parse a @-j@\/@--jobs@ count: decimal digits only,
-- @N >= 1@, within 'Int'. Digits fold in unbounded 'Integer' so a
-- huge count is refused rather than wrapping. Empty, non-digit,
-- zero, and over-max counts are 'Left'.
-- See Note [W310 Jobs And Working-Dir Flags].
parseJobCount :: String -> Either String Int
parseJobCount text
  | null text = Left "missing job count (want -j[-N]|--jobs=N with N >= 1)"
  | not (all isDecDigit text) =
      Left ("invalid job count: " ++ text ++ " (want -j[-N]|--jobs=N with N >= 1)")
  | n >= 1 && n <= toInteger (maxBound :: Int) = Right (fromInteger n)
  | otherwise =
      Left ("invalid job count: " ++ text ++ " (want -j[-N]|--jobs=N with N >= 1)")
  where
    isDecDigit c = c >= '0' && c <= '9'
    n = goDigits 0 text
    goDigits acc [] = acc
    goDigits acc (c : cs) =
      goDigits (acc * 10 + toInteger (fromEnum c - fromEnum '0')) cs

-- | Refuse a missing or flag-like space-form operand: empty values
-- and values starting with @-@ (other than the bare @-@) name the
-- flag that required an argument, so a following flag is never
-- silently swallowed as a path. See Note [W310 Jobs And Working-Dir Flags].
badOperand :: String -> String -> Maybe String
badOperand flag val
  | null val = Just (flag ++ " requires an argument")
  | "-" `isPrefixOf` val && val /= "-" =
      Just (flag ++ " requires an argument")
  | otherwise = Nothing

-- | Parse the suffix of a @-O...@ flag to an optimization level 0..2.
-- The empty suffix (bare @-O@) selects 1; @0@ selects 0; @1@ selects
-- 1; @2@ and every higher numeric level clamp to 2. Anything else is
-- 'Nothing': the caller reports it as an unknown flag and fails
-- closed. @-Onot@ never reaches this function (it is matched
-- literally in 'parseCliFlags'), but the mapping is the same 0.
parseOptSuffix :: String -> Maybe Int
parseOptSuffix [] = Just 1
parseOptSuffix text
  -- See Note [B3 Mstg Omni Perf]: explicit strict tail recursion
  -- (was a lazy left fold over the suffix).
  | all isDecDigit text = Just (digitsB3 0 text)
  | otherwise = Nothing
  where
    isDecDigit c = c >= '0' && c <= '9'
    -- Totality (INV-QUAL-004): explicit strict tail recursion
    -- (identical level to the retired strict library fold on every
    -- input; clamping keeps 'min 2').
    digitsB3 acc [] = acc
    digitsB3 acc (c : cs) =
      let acc' = min 2 (acc * 10 + fromEnum c - fromEnum '0')
       in acc' `seq` digitsB3 acc' cs

-- | Tokenizer state for response-file splitting.
data RspState = RspBare | RspSingle | RspDouble deriving (Eq, Show)

-- | Split response-file text into arguments: runs of non-whitespace
-- separated by spaces, tabs, newlines and carriage returns, honoring
-- single quotes (literal), double quotes (backslash escapes) and
-- backslash escapes outside quotes. An unterminated quote or a
-- trailing backslash is a 'Left' diagnostic and fails closed.
splitResponseArgs :: String -> Either String [String]
splitResponseArgs input = finishTop (walk input RspBare [] [])
  where
    walk [] RspBare cur acc = Right (pushToken cur acc)
    walk [] RspSingle _ _ = Left "unterminated single quote in response file"
    walk [] RspDouble _ _ = Left "unterminated double quote in response file"
    walk (c : rest) RspSingle cur acc
      | c == '\'' = walk rest RspBare cur acc
      | otherwise = walk rest RspSingle (c : cur) acc
    walk (c : rest) RspDouble cur acc
      | c == '"' = walk rest RspBare cur acc
      | c == '\\' = case rest of
          [] -> Left "trailing backslash in response file"
          (e : more) -> walk more RspDouble (e : cur) acc
      | otherwise = walk rest RspDouble (c : cur) acc
    walk (c : rest) RspBare cur acc
      | c == '\'' = walk rest RspSingle cur acc
      | c == '"' = walk rest RspDouble cur acc
      | c == '\\' = case rest of
          [] -> Left "trailing backslash in response file"
          (e : more) -> walk more RspBare (e : cur) acc
      | isSpace c = walk rest RspBare [] (pushToken cur acc)
      | otherwise = walk rest RspBare (c : cur) acc
    pushToken [] acc = acc
    pushToken cur acc = reverse cur : acc
    finishTop (Right toks) = Right (reverse toks)
    finishTop (Left err) = Left err

-- | Maximum nesting depth for @-response-files (the initial argument
-- list is depth 0; each nested file adds one level).
maxResponseDepth :: Int
maxResponseDepth = 16

-- | Expand @-response-file references in an argument list. Each
-- @@@path@ argument is replaced by the tokens in that file (see
-- 'splitResponseArgs'); a lone @@@ is a positional argument, not a
-- file. Expansion is recursive with a 'maxResponseDepth' nesting cap
-- and fail-closed cycle detection on canonical paths. A missing or
-- unreadable file, a malformed file, a cycle, or excess nesting is a
-- 'Left' diagnostic; callers exit non-zero on it. Relative paths
-- resolve against the invoking process directory: daemon clients
-- expand before dispatch, so the server only sees expanded arguments.
expandResponseArgs :: [String] -> IO (Either String [String])
expandResponseArgs args = expandStack [] Set.empty args
  where
    -- See Note [B3 Mstg Omni Perf]: cycle detection is a 'Set.member'
    -- lookup and the depth bound is a 'Set.size' comparison (was a
    -- linear @`elem`@ scan plus 'length' per nesting level).
    expandStack _ _ [] = return (Right [])
    expandStack stack seen (first : rest)
      | first == "@" || not ("@" `isPrefixOf` first) = do
          tailResult <- expandStack stack seen rest
          case tailResult of
            Left err -> return (Left err)
            Right toks -> return (Right (first : toks))
      | otherwise = do
          fileResult <- expandFile stack seen (drop 1 first)
          case fileResult of
            Left err -> return (Left err)
            Right toks -> do
              tailResult <- expandStack stack seen rest
              case tailResult of
                Left err -> return (Left err)
                Right more -> return (Right (toks ++ more))
    expandFile stack seen path = do
      usable <- doesFileExist path
      if not usable
        then return (Left ("cannot use response file (missing or unreadable): " ++ path))
        else do
          -- Totality (INV-QUAL-004): narrowed 'IOException'
          -- (canonicalization is plain file I\/O).
          canonResult <- try (canonicalizePath path) :: IO (Either IOException FilePath)
          case canonResult of
            Left ex ->
              return (Left ("cannot resolve response file " ++ path ++ ": " ++ show ex))
            Right canon
              | Set.member canon seen ->
                  return (Left ("response file cycle involving: " ++ path))
              | Set.size seen >= maxResponseDepth ->
                  return (Left ("response files nested too deeply (cap "
                    ++ show maxResponseDepth ++ "): " ++ path))
              | otherwise -> do
                  -- Totality (INV-QUAL-004): narrowed 'IOException'
                  -- (response-file reads are plain file I\/O).
                  textResult <- try (readFile canon >>= forceText) :: IO (Either IOException String)
                  case textResult of
                    Left ex ->
                      return (Left ("cannot read response file " ++ path ++ ": " ++ show ex))
                    Right text -> case splitResponseArgs text of
                      Left err -> return (Left (path ++ ": " ++ err))
                      Right toks -> expandStack (canon : stack) (Set.insert canon seen) toks
    forceText text = length text `seq` return text

{-
Note [W310 Jobs And Working-Dir Flags]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Parallelism and working-directory parity for the unified driver.
@-j@\/@--jobs@ counts are strictly validated ('parseJobCount'):
attached (@-j4@\/@--jobs=4@) and space (@-j 4@\/@--jobs 4@) counts
must be decimal and @>= 1@ within 'Int' -- @-j0@, @-jabc@,
@--jobs=@, and overflowing counts refuse by name, never wrap or
default. A bare @-j@\/@--jobs@ (no following digit token) selects
the default pool ('flagJobs' 'Nothing') and consumes nothing, so
@-j Main.hs@ and a trailing @-j@ both parse. @-working-dir DIR@
(space and @=@ forms) records 'flagWorkingDir'; missing, empty,
and flag-like operands refuse. The same operand discipline
('badOperand') now covers every path-taking space flag
(@--mstg-out@, @-o@, @-outputdir@ family, @--socket@,
@--ghc-settings@, @--show-iface@, @--pure-th-*@, @--pkg-cas@) and
the @=@ forms refuse empty values: a flag-like token in operand
position is a missing-argument diagnostic, not a silent path.
@-dynamic-too@\/@-dynload@ moved from the up-front
'WayErasure.acceptDynamicToo' strip into the parse loop so they
can no longer swallow an operand token; 'acceptDynamicToo' itself
is unchanged for its other callers.
See Note [W310 Jobs And Working-Dir Flags].
-}

{-
Note [B3 Mstg Omni Perf]
~~~~~~~~~~~~~~~~~~~~~~~~
B3 linearizes the parse and response-file paths with byte-identical
diagnostics and zero new flags (INV-QUAL-006):

* Positional inputs accumulate newest-first and reverse once in
  'finish' (was @flagInputs acc ++ [arg]@ per input: O(N^2)).
* Response-file cycle detection is 'Set.member' and the nesting
  bound is 'Set.size' (was a linear @`elem`@ scan plus 'length' per
  nesting level).
* 'parseOptSuffix' walks the suffix with explicit strict recursion
  (was a lazy left fold).
* 'splitResponseArgs' was already newest-first with one reversal
  and is untouched.
-}
