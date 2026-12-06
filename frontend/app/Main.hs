-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE GADTs #-}

-- | ghc-jvm-frontend: the Goal 0020 oracle GHC with a JSTG v2 export hook.
--
-- Usage:
--
-- > ghc-jvm-frontend [--ghc-libdir DIR] --jstg-out DIR [--jstg-no-hook] GHC-FLAGS... MODULES...
--
-- > ghc-jvm-frontend [--ghc-libdir DIR] --discover-sources OUT GHC-FLAGS... MODULES...
--
-- @--discover-sources@ runs only GHC dependency analysis with the
-- caller flags and reports the home source files GHC actually
-- discovered (at @OUT@, a JSON object mapping module names to
-- canonical absolute source paths established by canonicalization)
-- without compiling anything. The installed driver runs it with the
-- compile flags before compilation to anchor the exact helper
-- sources GHC will read; only @--jstg-out@ is refused, keeping one
-- output shape per run.
--
-- It compiles like @ghc --make@, always recompiling, and writes
-- @DIR/<Module>.jstg.json@ for every module it compiles. The hook chains to
-- the default codegen, so interfaces and objects are the oracle's own
-- (ADR 0010 §1). @--jstg-no-hook@ runs the same driver without the hook, as the
-- control for the transparency check.
-- @--jstg-only@ is a separately identified producer route: it exports the
-- actual post-STG bindings and derives top-level LFInfo from GHC's pure
-- STG-to-Cmm helpers, but the STG-to-Cmm hook emits no Cmm groups.
-- The native pipeline downstream still executes on the empty Cmm stream:
-- Cmm pipeline, Cmm-to-raw-Cmm, code output (assembly/LLVM text),
-- assembler/LLVM toolchain, foreign-stub emission, interface writing,
-- and object writing. This route is NOT artifact-free or toolchain-free:
-- every module writes .hi/.o/.hie/stub/dump/tmp/hpc outputs, isolated to
-- owned scratch dirs under @--jstg-out@ (see 'isolateJstgOnlyArtifacts'),
-- never the source tree or shared build dirs. CAF/SRT/IPE metadata
-- remains conservative; this route does not promise native
-- interface/object transparency. Only the oracle default object backend
-- is accepted; any effective bytecode, no-code, mixed bytecode+object
-- (-fbyte-code-and-object-code, pinned Execute.hs:605-608 generates
-- bytecode while the object backend stays selected), or alternate object
-- backend is refused per module (see 'refusedJstgOnlyBackend' and
-- 'refusedFlags'). Intermediate keep modes (-keep-s/hc/hscpp/llvm-files)
-- are refused: pinned Execute.hs:911,925-956 writes persistent
-- intermediate basenames beside the source, bypassing @objectDir@
-- (only final objects use @odir_persistent@). Enforcement happens twice:
-- a @runPhaseHook@ wrapping @T_FileArgs@ before depanal-driven
-- preprocessing (pinned Pipeline.hs:721 precedes CPP at 726, 727
-- precedes HsPp at 733, so pragma tmpdir writes would otherwise precede
-- refusal) and the post-depanal per-module check; @T_Unlit@ before the
-- first @T_FileArgs@ uses already-isolated session flags.
--
-- A refused flag is refused on the command line and in any module's
-- @OPTIONS_GHC@ pragma, naming the module (post-depanal) or the
-- preprocessed file path (pre-depanal hook).
--
-- Exit status: 0 success; 1 compilation failed; 2 usage error or refused flag;
-- 3 a module failed to serialize or produced no document.
module Main (main) where

import Control.Exception (IOException, throwIO, try)
import Control.Monad (forM_, unless, when)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString.Builder as BB
import Data.IORef
import Data.List (group, intercalate, sort, sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist, findExecutable, getPermissions, listDirectory, readable, renameFile)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>), takeDirectory)
import System.IO (hPutStrLn, stderr, withBinaryFile, IOMode (..))

import qualified GHC as G
import GHC.Driver.Backend (backendName)
import GHC.Driver.Backend.Internal (BackendName (..))
import GHC.Driver.Config.Diagnostic (initDiagOpts, initPrintConfig)
import GHC.Driver.Config.Logger (initLogFlags)
import GHC.Driver.Env (hsc_HUG, hsc_all_home_unit_ids, hsc_hooks, hsc_logger, hsc_tmpfs)
import GHC.Driver.Errors (printOrThrowDiagnostics)
import qualified GHC.Driver.Make as Make
import GHC.Driver.Messager (Messager, batchMsg, batchMultiMsg)
import GHC.Driver.Hooks (Hooks (..))
import GHC.Driver.Monad (getSession, modifySession)
import GHC.Driver.Pipeline (runPhase)
import GHC.Driver.Pipeline.Phases (PhaseHook (..), TPhase (..))
import GHC.Driver.Session
  ( DynFlags (..)
  , GeneralFlag (..)
  , GhcLink (..)
  , ParMakeCount (..)
  , addGlobalInclude
  , allNonDeprecatedFlags
  , flagSuggestions
  , gopt
  , gopt_set
  , isNoLink
  , pgm_L
  , xopt
  )
import GHC.Driver.Session.Units (initMulti)
import qualified GHC.LanguageExtensions.Type as LangExt
import GHC.Platform (Platform)
import GHC.ResponseFile (unescapeArgs)
import GHC.Settings (ToolSettings (..))
import GHC.Types.SourceFile (HscSource (..))
import GHC.StgToCmm (codeGen)
import GHC.StgToCmm.Config (stgToCmmOmitIfPragmas, stgToCmmPlatform, stgToCmmThisModule)
import GHC.StgToCmm.Closure (mkConLFInfo, mkLFReEntrant, mkLFStringLit, mkLFThunk)
import GHC.StgToCmm.Layout (mkArgDescr)
import GHC.StgToCmm.Types (LambdaFormInfo (..), ModuleLFInfos)
import GHC.Types.SrcLoc (Located, mkGeneralLocated, unLoc)
import GHC.Types.Basic (TopLevelFlag (TopLevel))
import GHC.Types.Id (Id, idName, idType)
import GHC.Types.Name.Env (mkNameEnv)
import GHC.Types.Unique.Supply (initUniqSupply)
import GHC.Types.Var.Set (isEmptyDVarSet)
import GHC.Utils.Logger (setLogFlags)
import GHC.Utils.Outputable (ppr, text, (<+>))
import GHC.Utils.Panic (GhcException (..), assertPpr, handleGhcException, throwGhcException)
import GHC.Utils.TmpFs (TempDir (..))
import GHC.Unit.Home.Graph (HomeUnitGraph, lookupHugByModule)
import GHC.Unit.Home.ModInfo (hm_iface)
import GHC.Unit.Module (Definite (..), GenUnit (..), GenWithIsBoot (..), Module, ModuleName, mkModule, moduleName, moduleNameString, moduleUnit, unitString)
import GHC.Unit.Module.Deps (Dependencies (dep_direct_mods))
import GHC.Unit.Module.Graph (ModuleGraph, mgModSummaries)
import GHC.Unit.Module.ModIface (mi_deps, mi_mod_hash)
import GHC.Driver.Errors.Types (GhcMessage (GhcDriverMessage))
import GHC.Types.Error (isEmptyMessages, mkUnknownDiagnostic)
import GHC.Types.SourceError (throwErrors)
import GHC.Unit.Module.Location (ml_hs_file)
import GHC.Unit.Module.ModSummary (ModSummary, ms_home_imps, ms_hsc_src, ms_hspp_opts, ms_location, ms_mod, ms_mod_name)
import GHC.Stg.Syntax (CgStgRhs, CgStgTopBinding, GenStgBinding (..), GenStgRhs (..), GenStgTopBinding (..))
import GHC.Version (cProjectVersion)

import GhcJvm.Frontend.Export
import GhcJvm.Frontend.Json (J (..), obj, render)
import qualified GhcJvm.Frontend.Paths as Paths

frontendVersion :: String
frontendVersion = "ghc-jvm-frontend 0.1"

data Opts = Opts
  { optLibdir :: Maybe FilePath
  , optOut :: Maybe FilePath
  , optHook :: Bool
  , optJstgOnly :: Bool
  , optDiscover :: Maybe FilePath
  , optRest :: [String]
  }

parseOpts :: [String] -> Either String Opts
parseOpts = go (Opts Nothing Nothing True False Nothing [])
  where
    go o = \case
      [] -> Right o {optRest = reverse (optRest o)}
      "--ghc-libdir" : d : xs -> go o {optLibdir = Just d} xs
      "--jstg-out" : d : xs -> go o {optOut = Just d} xs
      "--jstg-no-hook" : xs -> go o {optHook = False} xs
      "--jstg-only" : xs -> go o {optJstgOnly = True} xs
      "--discover-sources" : d : xs -> go o {optDiscover = Just d} xs
      [flag] | flag `elem` ["--ghc-libdir", "--jstg-out", "--discover-sources"] -> Left (flag ++ " needs an argument")
      x : xs -> go o {optRest = x : optRest o} xs

-- Note [Compile mode flags are GHC modes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- '-c' and '--make' are GHC driver modes, not dynamic flags: the pinned
-- @ghc/GHC/Driver/Session/Mode.hs@ parses '-c' as @stopBeforeMode NoStop@
-- plus an added @"-no-link"@ flag and '--make' as @doMakeMode@
-- ('parseModeFlags', ahead of dynamic flags), and @ghc/Main.hs@ runs the
-- 'CompManager' for 'DoMake'. 'parseDynamicFlags' leaves both spellings in
-- the leftover operands, so they settle here -- after dynamic flags,
-- before 'refuseUnknownFlags' and target guessing -- exactly where a mode
-- must settle: '--make' selects the 'CompManager' load this frontend
-- always runs ('Make.load'' below), and '-c' forces 'NoLink' (GHC's added
-- @"-no-link"@). Value consumption stays with GHC's own parser, so
-- '-o -c' keeps '-c' as '-o's value exactly like the @ghc@ binary: only
-- genuine leftovers become modes. Duplicates and '-c'/'--make'
-- combinations behave like GHC (@--make -no-link@). Every other dash-led
-- leftover still refuses loudly (see Note [Frontend GHC command-line
-- diagnostics]). '--jstg-only' keeps its explicit-spelling gate (it
-- demands a literal @"-no-link"@ on the command line, checked before flag
-- parsing): '-c' selects no-link on the hook route only.
takeCompileModes :: [Located String] -> (Bool, [Located String])
takeCompileModes = go False
  where
    go noLink [] = (noLink, [])
    go noLink (f : fs)
      | unLoc f == "-c" = go True fs
      | unLoc f == "--make" = go noLink fs
      | otherwise =
          let (noLink', rest) = go noLink fs
          in (noLink', f : rest)

-- Note [Home-unit mode flags are GHC modes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- '-unit' is a GHC driver mode flag, not a dynamic flag: the pinned
-- @ghc/GHC/Driver/Session/Mode.hs@ parses it with 'SepArg' ('addUnit',
-- ahead of dynamic flags), and @ghc/Main.hs@ runs 'initMulti' over the
-- collected unit arguments for 'DoMake'. 'parseDynamicFlags' knows no
-- '-unit' spelling, so it lands in the leftover operands -- where
-- 'refuseUnknownFlags' dies on it ('ghc: unrecognised flag: -unit',
-- exit 1) before any compilation runs. Every 'multiunit_compile' row
-- (e.g. @driver/multipleHomeUnits@) therefore fails at usage.
--
-- The mode settles before dynamic flags, exactly where GHC settles it:
-- 'takeHomeUnits' scans the response-expanded command line for exact
-- '-unit' tokens and consumes the following token as the unit argument
-- (whatever it is, mirroring 'SepArg'; a missing argument is a
-- 'UsageError' like GHC's 'missingArgErr'). '--unit' and glued
-- '-unit@file' never match (GHC's 'arg_ok' demands a null remainder
-- for 'SepArg'), so they fall through to 'refuseUnknownFlags' exactly
-- like upstream. Response files expand recursively here, mirroring
-- 'processArgs', so a top-level '@args' file containing '-unit'
-- behaves like the @ghc@ binary; an unreadable file is a 'UsageError'
-- ('Could not open response file'), never silent. The extracted unit
-- arguments ride 'initMulti' below (the same call 'doMake' makes, with
-- a frontend lint enforcing the refusal contract per unit), which
-- expands each unit file, parses its flags, and builds the
-- multi-home-unit session; targets are then guessed with their unit
-- ('GHC.guessTarget' with 'Just' the unit), never as bare module
-- names. When units are present the units define their own roots and
-- command-line positionals are ignored, exactly like 'doMake'.
-- Stripping here -- before 'parseDynamicFlags' -- is load-bearing: a
-- unit file's own '-this-unit-id'/'-i'/module names would otherwise
-- rewrite the single home unit and poison target guessing before the
-- refusal could fire. '--jstg-only' refuses '-unit' outright (see the
-- call sites): per-unit artifact isolation is unimplemented, and a
-- loud refusal beats silently escaping the owned scratch dirs.
--
-- Response files expand in the same pass ('expandTopArgs'), mirroring
-- 'processArgs': a top-level '@args' file's tokens rejoin the stream
-- and '-unit' inside one still settles as a mode. A '-unit' token
-- always consumes the following token raw -- even an '@file' spelling
-- ('SepArg' takes its argument verbatim; 'initMulti' expands it
-- later) -- so unit arguments never leak into the main parse.
-- Collected units keep 'addUnit' order (prepend, i.e. reverse command
-- line): 'initMulti' receives exactly what 'doMake' receives, so the
-- active unit and target roots agree with @ghc@ whatever they are. An
-- unreadable file is a 'UsageError' ('Could not open response file'),
-- never silent.
takeHomeUnits :: [String] -> Either String ([String], [String])
takeHomeUnits = go [] []
  where
    go units rest [] = Right (units, reverse rest)
    go units rest ("-unit" : arg : xs) = go (arg : units) rest xs
    go _ _ ["-unit"] = Left "missing argument for flag: -unit"
    go units rest (x : xs) = go units (x : rest) xs

-- See Note [Home-unit mode flags are GHC modes].
expandTopArgs :: [String] -> IO [String]
expandTopArgs = go
  where
    go [] = pure []
    go ("-unit" : arg : xs) = (\rest -> "-unit" : arg : rest) <$> go xs
    go ["-unit"] = pure ["-unit"]
    go (('@' : file) : xs) = do
      expanded <- go . unescapeArgs =<< readFile file
      rest <- go xs
      pure (expanded ++ rest)
    go (x : xs) = (x :) <$> go xs

-- See Note [Home-unit mode flags are GHC modes].
lintUnitFlags :: DynFlags -> [(String, Maybe G.Phase)] -> [String] -> [String] -> IO ()
lintUnitFlags df _srcs _objs _ldInputs =
  unless (null refused) (usage ("refused flags: " ++ unwords refused))
  where
    refused = refusedFlags False df

usage :: String -> IO a
usage msg = do
  hPutStrLn stderr ("ghc-jvm-frontend: " ++ msg)
  hPutStrLn stderr "usage: ghc-jvm-frontend [--ghc-libdir DIR] --jstg-out DIR [--jstg-no-hook | --jstg-only] GHC-FLAGS... MODULES..."
  hPutStrLn stderr "   or: ghc-jvm-frontend [--ghc-libdir DIR] --discover-sources OUT GHC-FLAGS... MODULES..."
  exitWith (ExitFailure 2)

-- | True for an explicit verbosity flag (@-v@ or @-v<n>@) on the
-- command line. Like the @ghc@ binary, an explicit level always wins;
-- its absence leaves the session at the binary default (verbosity 1,
-- see the call site below) rather than the GHC-API default of 0.
hasExplicitVerbosity :: [String] -> Bool
hasExplicitVerbosity = any isVerbosityArg
  where
    isVerbosityArg ('-' : 'v' : rest) = null rest || all isDigit rest
    isVerbosityArg _ = False
    isDigit c = c >= '0' && c <= '9'

-- | Flags whose effect on the hook path has not been measured (ADR 0010 §1).
-- See Note [Debug info is backend-transparent] for why @-g@ is accepted.
-- See Note [Profiling ticks are backend-transparent] for why @-prof@ and
-- @-fhpc@ are accepted.
refusedFlags :: Bool -> DynFlags -> [String]
refusedFlags jstgOnly df =
  concat
    [ ["-fobject-determinism" | gopt Opt_ObjectDeterminism df]
    , ["-j (more than one job)" | parallel (parMakeCount df)]
    , ["--jstg-only requires effective -no-link" | jstgOnly && not (isNoLink (ghcLink df))]
    , ["-dcmm-lint is unsupported with --jstg-only" | jstgOnly && gopt Opt_DoCmmLinting df]
    , ["home-module Template Haskell/QuasiQuotes are unsupported with --jstg-only"
      | jstgOnly && (xopt LangExt.TemplateHaskell df || xopt LangExt.QuasiQuotes df)]
    , ["-fbyte-code-and-object-code is unsupported with --jstg-only"
      | jstgOnly && gopt Opt_ByteCodeAndObjectCode df]
    , ["--jstg-only refuses byte-code interpreter backend (effective -fbyte-code)"
      | jstgOnly && gopt Opt_ByteCode df]
    , ["-keep-s-files is unsupported with --jstg-only (artifact isolation)"
      | jstgOnly && gopt Opt_KeepSFiles df]
    , ["-keep-hc-files is unsupported with --jstg-only (artifact isolation)"
      | jstgOnly && gopt Opt_KeepHcFiles df]
    , ["-keep-hscpp-files is unsupported with --jstg-only (artifact isolation)"
      | jstgOnly && gopt Opt_KeepHscppFiles df]
    , ["-keep-llvm-files is unsupported with --jstg-only (artifact isolation)"
      | jstgOnly && gopt Opt_KeepLlvmFiles df]
    ]
  where
    parallel = \case
      Nothing -> False
      Just (ParMakeThisMany n) -> n > 1
      Just _ -> True

-- Note [Debug info is backend-transparent]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @-g@/@-g<n>@ (the debug-info level) is accepted, never refused: it only
-- controls DWARF/object debug emission in the backend, never the STG
-- bindings the hook exports. The hook chains to the default codegen, so
-- the pinned oracle's own backend handles @-g@ exactly as @ghc@ does
-- (ADR 0010 §1 transparency); under @--jstg-only@ every artifact,
-- including debug-bearing objects, stays isolated to owned scratch (see
-- 'isolateJstgOnlyArtifacts'). Refusing @-g@ failed every module carrying
-- @{-# OPTIONS_GHC -g #-}@ or a @-g@ hc flag (bucket-15a) where the
-- oracle exits 0.
--
-- Note [Profiling ticks are backend-transparent]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @-prof@ (profiling) and @-fhpc@ (HPC) are accepted, never refused: they
-- only add 'StgTick' cost-centre annotations around the STG the hook
-- exports, never the bindings themselves. The exporter renders every
-- tickish ('ProfNote', 'HpcTick', 'Breakpoint', 'SourceNote') as a
-- transparent @"tick"@ node over its body, the JSTG schema admits it, and
-- the Java lowering peels it to the body; the hook chains to the default
-- codegen, so profiling/HPC objects and interfaces are the oracle's own
-- (ADR 0010 §1 transparency). Under @--jstg-only@ every artifact stays
-- isolated to owned scratch (see 'isolateJstgOnlyArtifacts'). Refusing
-- them failed every tick-flag row (bucket-15b) where the oracle
-- proceeds: the @compile_fail@ row expects GHC's own @GHC-76176@ SCC
-- error, not a refusal, and the @multimod_compile@ row exits 0.

-- Note [Optimized-way output is GHC's own]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The export hook never perturbs GHC's own diagnostics or @-ddump-*@
-- output at any opt level: co-tuned @-O2@ frontend runs (driver
-- @FRONTEND_COTUNE_FLAGS@ plus @FRONTEND_O2_UNFOLDING_FLAGS@) print
-- byte-identical dumps to the pinned oracle at the same flags
-- (verified for the deSugar/polykinds/deriving O2 cluster:
-- @T2431@/@T19969@ tidy-core, @drv-empty-data@ deriv dump,
-- @T20496@ tc-trace, @T9071@/@T14365@ refusals). Optimized-way dump
-- goldens that mismatch are therefore upstream-owned (stale or
-- normal-only goldens, e.g. @drv-empty-data@ @INLINE@ lines the
-- oracle also emits at @-O2@) and must never be "fixed" by shaping
-- frontend output: shaping would break ADR 0010 §1 transparency and
-- fork every golden. See Note [Desugar polykinds deriving O2 lane]
-- in @tests/foundation/test_p3_desugar_polykinds_triad.py@ for the
-- per-row evidence.
--
-- Note [Deterministic UniqSupply and JSTG emission]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- JSTG export is schedule-blind by construction, with zero new flags:
--
-- * one global 'initUniqSupply' from the session seeds (see the call
--   site): '-j' with more than one job is refused ('refusedFlags'), so
--   no parallel split tags exist and per-module uniques follow GHC's
--   own deterministic sequential assignment for a fixed module set;
-- * no raw unique ever reaches a document (see the Export header:
--   external names are unit/module/namespace/name, internal
--   top-level binders add an ordinal counted in document order, locals
--   within their top binding), so split-tag values are unobservable
--   downstream; the per-module identity is equivalently a deterministic
--   function of the module name, which
--   @tests/foundation/test_reproducible_boot_archive_jn_triad.py@
--   pins directly;
-- * every map crossed during export is ordered ('Map', 'sort',
--   'nubSort', 'sortOn'): the summary index, flag lists, interface
--   deps, and discovery manifest;
-- * 'Json.render' sorts object keys and 'writeDocument' renames
--   atomically, so the same module set exports byte-identical
--   @\<Module>.jstg.json@ regardless of feed order, and the
--   downstream @bootlib.index.json@ (canonical sorted rows) and
--   @boot-archive.jar@ (@TreeMap@ order plus fixed @ENTRY_TIME@)
--   stay schedule-blind with it.
--
-- | Effective-backend boundary for @--jstg-only@.
-- The literal @-fno-code@ argv guard misses pragma and effective settings
-- (e.g. @-fbyte-code@, @-fllvm@, or @OPTIONS_GHC -fno-code@). Any effective
-- backend other than the oracle default object backend captured before user
-- flags is refused loudly.
refusedJstgOnlyBackend :: BackendName -> DynFlags -> [String]
refusedJstgOnlyBackend allowed df =
  case backendName (backend df) of
    name
      | name == allowed -> []
      | name == NoBackend ->
          ["--jstg-only refuses effective no-code backend (effective -fno-code)"]
      | name == Interpreter ->
          ["--jstg-only refuses byte-code interpreter backend (effective -fbyte-code)"]
      | otherwise ->
          [ "--jstg-only refuses effective backend "
              ++ show name
              ++ " (expected "
              ++ show allowed
              ++ ")"
          ]

-- | Per-module output-path boundary for @--jstg-only@.
-- Session dirs are forced to owned scratch (see 'isolateJstgOnlyArtifacts');
-- a module pragma that redirects any output path outside owned scratch is
-- refused loudly, naming the module at the call site.
refusedJstgOnlyPaths :: FilePath -> DynFlags -> [String]
refusedJstgOnlyPaths outDir df =
  concat
    [ ["-odir escapes owned scratch" | objectDir df /= Just objDir]
    , ["-hidir escapes owned scratch" | hiDir df /= Just hi]
    , ["-hiedir escapes owned scratch" | hieDir df /= Just hie]
    , ["-stubdir escapes owned scratch" | stubDir df /= Just stub]
    , ["-dumpdir escapes owned scratch" | dumpDir df /= Just dump]
    , ["-tmpdir escapes owned scratch" | tmpPath /= tmp]
    , ["-hpcdir escapes owned scratch" | hpcDir df /= hpc]
    , ["-o escapes owned scratch" | outputFile_ df /= Nothing]
    , ["-dyno escapes owned scratch" | dynOutputFile_ df /= Nothing]
    , ["-ohi escapes owned scratch" | outputHi df /= Nothing]
    , ["-dynohi escapes owned scratch" | dynOutputHi df /= Nothing]
    , ["-ddump-file-prefix escapes owned scratch" | dumpPrefixForce df /= Nothing]
    ]
  where
    root = outDir </> "ghc-artifacts"
    objDir = root </> "obj"
    hi = root </> "hi"
    hie = root </> "hie"
    stub = root </> "stub"
    dump = root </> "dump"
    tmp = root </> "tmp"
    hpc = root </> "hpc"
    tmpPath = case tmpDir df of TempDir p -> p

-- | Force all GHC file outputs of the @--jstg-only@ route to owned scratch
-- dirs under @--jstg-out@, never the source tree or shared build dirs.
-- Native stages that still execute on the empty Cmm stream and their owned
-- destinations: Cmm pipeline/Cmm-to-raw-Cmm (in-memory; dumps to @dump/@ if
-- enabled), code output (assembly/LLVM text via @tmp/@), assembler/LLVM/C
-- toolchain (objects to @obj/@), foreign stubs (headers to @stub/@, C to
-- @tmp/@), interface writing (.hi to @hi/@), HIE (.hie to @hie/@), HPC
-- (.mix to @hpc/@). Explicit @-outputdir@/@-odir@/@-hidir@/@-stubdir@/
-- @-dumpdir@/@-tmpdir@/@-hpcdir@/@-o@/@-ohi@/@-ddump-file-prefix@ are
-- overridden, not honored.
isolateJstgOnlyArtifacts :: FilePath -> DynFlags -> IO DynFlags
isolateJstgOnlyArtifacts outDir df = do
  let root = outDir </> "ghc-artifacts"
      objDir = root </> "obj"
      hi = root </> "hi"
      hie = root </> "hie"
      stub = root </> "stub"
      dump = root </> "dump"
      tmp = root </> "tmp"
      hpc = root </> "hpc"
  forM_ [root, objDir, hi, hie, stub, dump, tmp, hpc] $ \d ->
    createDirectoryIfMissing True d
  pure
    df
      { objectDir = Just objDir
      , hiDir = Just hi
      , hieDir = Just hie
      , stubDir = Just stub
      , includePaths = addGlobalInclude (includePaths df) [stub]
      , dumpDir = Just dump
      , tmpDir = TempDir tmp
      , hpcDir = hpc
      , outputFile_ = Nothing
      , dynOutputFile_ = Nothing
      , outputHi = Nothing
      , dynOutputHi = Nothing
      , dumpPrefixForce = Nothing
      , prelinkCacheDir = Nothing
      }

-- | Pre-depanal enforcement for @--jstg-only@ via @runPhaseHook@.
-- Wraps @T_FileArgs@: delegates to the prior captured hook (or 'runPhase'
-- when none), inspects the returned effective 'DynFlags', enforces the
-- backend/path/keep boundary, then returns the tuple unchanged.
-- Installed before 'G.depanal' so pragma tmpdir/keep/backend writes can
-- never precede refusal (pinned Pipeline.hs:721 FileArgs precedes CPP at
-- 726; 727 precedes HsPp at 733). 'T_Unlit' before the first 'T_FileArgs'
-- uses already-isolated session flags; no module pragmas exist yet there.
installJstgOnlyPhaseHook :: BackendName -> FilePath -> G.Ghc ()
installJstgOnlyPhaseHook allowed outDir = do
  env <- getSession
  let prior = runPhaseHook (hsc_hooks env)
      runPrior :: TPhase a -> IO a
      runPrior tp = case prior of
        Nothing -> runPhase tp
        Just (PhaseHook h) -> h tp
      hooked :: TPhase a -> IO a
      hooked tp = case tp of
        T_FileArgs hsc_env inp_path -> do
          r@(dflags', _, _) <- runPrior (T_FileArgs hsc_env inp_path)
          let refused =
                refusedFlags True dflags'
                  ++ refusedJstgOnlyBackend allowed dflags'
                  ++ refusedJstgOnlyPaths outDir dflags'
          unless (null refused) $
            usage (inp_path ++ ": refused file-args: " ++ unwords refused)
          pure r
        _ -> runPrior tp
  modifySession $ \e ->
    e {hsc_hooks = (hsc_hooks e) {runPhaseHook = Just (PhaseHook hooked)}}

-- | The batch progress messager 'G.load' uses (@mkBatchMsg@ in
-- @GHC.Driver.Make@, not exported): per-module @[n of m] Compiling@
-- lines stay identical to the two-pass driver.
batchMessager :: Bool -> Bool -> G.Ghc Messager
batchMessager explicitVerbosity hasUnits = do
  env <- getSession
  let stock =
        ( if Set.size (hsc_all_home_unit_ids env) > 1
            then batchMultiMsg
            else batchMsg
        )
  -- See Note [Single-module compiles stay silent].
  pure (if explicitVerbosity || hasUnits then stock else quietUnlessMulti stock)

-- Note [Single-module compiles stay silent]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The @ghc@ binary's progress contract differs by mode: @ghc -c@
-- (one-shot) prints nothing on success while @ghc --make@ prints
-- @[i of n] Compiling@ per module. This frontend always drives
-- @Make.load'@ (make semantics), but its driver callers only ever
-- spell one target: single-module tests correspond to upstream @-c@
-- (whose goldens carry no progress) and multi-target discoveries to
-- upstream @--make@ (whose goldens carry @[i of n]@ lines). The
-- default-verbosity messager therefore stays silent when the build
-- compiles a single module and uses GHC's own batch messager
-- otherwise. An explicit caller @-v@/@-v<n>@ (including @-v0@)
-- bypasses the gate and gets stock messager behavior verbatim, so
-- explicit verbosity stays byte-identical to @ghc@; the gate only
-- shapes the default-verbosity path the drivers use for golden
-- comparison. (A single-module graph reached through @--make@
-- spellings, e.g. @ghc --make Single.hs@, prints @[1 of 1]@ under
-- stock but stays silent here; no driver invokes that shape against
-- a golden. A single-module graph reached through @-unit@ mode
-- arguments is NOT silenced: the upstream multi-unit driver always
-- prints (e.g. @multipleHomeUnits_single1@ goldens
-- @[1 of 1] Compiling A@), so 'hasUnits' bypasses the gate. See
-- Note [Home-unit mode flags are GHC modes].)
quietUnlessMulti :: Messager -> Messager
quietUnlessMulti inner hsc_env ix@(_, total) recomp node
  | total <= 1 = pure ()
  | otherwise = inner hsc_env ix recomp node

-- Note [Literate preprocessing finds unlit]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The oracle's @lib/settings@ names the literate preprocessor
-- @$topdir/../bin/unlit@, but the Goal 0020 oracle derivation splits
-- its outputs: @bin/@ carries only @ghc@ while the real @unlit@
-- ships beside the host GHC (currently @<oracle>/e4-host-ghc/bin/@).
-- Every @.lhs@ input then died in dependency analysis with
-- @Literate pre-processor: could not execute ...@ (testsuite
-- @parser/should_compile:T515@, @parser/should_compile:read041@;
-- @parser/should_fail:T13414@/@T8430@ failed for the wrong reason).
-- The session therefore repoints @pgm_L@ past the missing default to
-- the oracle's own @unlit@ -- one level under the library root, so
-- the lookup tracks the oracle layout without naming its build
-- internals -- falling back to @unlit@ on @PATH@. An explicit @-pgmL@
-- always wins, and when nothing resolves the settings default is
-- kept, so GHC fails with its standard diagnostic (fail closed,
-- never silent).
resolveUnlit :: FilePath -> String -> DynFlags -> IO DynFlags
resolveUnlit libdir settingsUnlit df
  | pgm_L df /= settingsUnlit = pure df
  | otherwise = do
      keep <- doesFileExist (pgm_L df)
      if keep
        then pure df
        else do
          packaged <- firstExisting =<< unlitCandidates libdir
          found <- case packaged of
            Just path -> pure (Just path)
            Nothing -> findExecutable "unlit"
          pure $ case found of
            Just path -> df {toolSettings = (toolSettings df) {toolSettings_pgm_L = path}}
            Nothing -> df

-- See Note [Literate preprocessing finds unlit].
unlitCandidates :: FilePath -> IO [FilePath]
unlitCandidates libdir = do
  let root = takeDirectory libdir
  subs <- try (listDirectory root) :: IO (Either IOException [FilePath])
  pure [root </> sub </> "bin" </> "unlit" | sub <- sort (either (const []) id subs)]

-- See Note [Literate preprocessing finds unlit].
firstExisting :: [FilePath] -> IO (Maybe FilePath)
firstExisting [] = pure Nothing
firstExisting (path : rest) = do
  ok <- doesFileExist path
  if ok then pure (Just path) else firstExisting rest

-- Note [No-code backend is typecheck-only success]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Effective @NoBackend@ (spelled @-fno-code@ on the command line or via
-- an @OPTIONS_GHC@ pragma) means GHC typechecks but runs no codegen, so
-- the codegen hook never fires and no JSTG document exists. A successful
-- load is then success -- exit 0 with no documents -- exactly like
-- @ghc -fno-code@ (testsuite @hiefile/should_compile@, @driver:T8101@,
-- @parser/should_compile:read039@: the oracle exits 0, so the wrapper
-- must too). Diagnostics still print verbatim, so @.stderr@ goldens keep
-- verifying. The drivers consume this outcome through the shared
-- contract "frontend rc 0 with no documents is typecheck-only success"
-- (@executable_build@ in @scripts/ghc_jvm.py@,
-- @DriverPipeline.run@): no validator, compiler, assembly, or publish
-- stage runs and no artifact is produced. @--jstg-only@ keeps its own
-- stricter boundary (literal and effective @-fno-code@ are refused
-- loudly there); this Note governs the hook/driver route only.
main :: IO ()
main = do
  opts <- either usage pure . parseOpts =<< getArgs
  when (optJstgOnly opts && not (optHook opts)) $
    usage "--jstg-only cannot be combined with --jstg-no-hook"
  let linkFlags = filter (`elem` ["-link", "-no-link"]) (optRest opts)
  when (optJstgOnly opts && (null linkFlags || last linkFlags /= "-no-link")) $
    usage "--jstg-only requires explicit -no-link"
  when (optJstgOnly opts && "-fno-code" `elem` optRest opts) $
    usage "--jstg-only is incompatible with -fno-code"
  when (optJstgOnly opts && "-unit" `elem` optRest opts) $
    usage "--jstg-only does not support -unit home units"
  case optDiscover opts of
    -- Discovery reports dependency analysis with the exact caller
    -- flags, so it accepts the compile surface: @--jstg-only@ runs
    -- the identical isolation below, and @--jstg-no-hook@ is inert
    -- (no codegen hook is installed without @--jstg-out@). Only
    -- @--jstg-out@ is refused, keeping one output shape per run.
    Just _ -> case optOut opts of
      Just _ -> usage "--discover-sources cannot be combined with --jstg-out"
      Nothing -> pure ()
    Nothing -> pure ()
  libdir <- maybe (usage "--ghc-libdir is required for a development build") pure (maybe Paths.ghcLibdir Just (optLibdir opts))
  outDir <- case (optDiscover opts, optHook opts, optOut opts) of
    (Just _, _, _) -> pure Nothing
    (Nothing, True, Nothing) -> usage "--jstg-out is required"
    (Nothing, _, d) -> pure d
  -- @--jstg-only@ isolation root: the document directory for compiles,
  -- the manifest parent for discovery, so both run the identical
  -- preprocessing confinement and path checks below.
  let isoDir = case (optJstgOnly opts, outDir, optDiscover opts) of
        (True, Just dir, _) -> Just dir
        (True, Nothing, Just out) -> Just (takeDirectory out)
        _ -> Nothing
  written <- newIORef []
  pending <- newIORef []
  failures <- newIORef []
  -- Like ghc/Main.hs ("Do the business"): parse/type errors surface as
  -- 'SourceError' from dependency analysis/'Make.load'' below. Print the
  -- standard GHC diagnostics and exit 1 instead of letting the
  -- topHandler dump 'Uncaught exception ... SourceError ...' with a
  -- 'HasCallStack' backtrace (the handler runs inside 'Ghc', where the
  -- session logger and DynFlags 'printException' needs are available).
  let onSourceError e = G.printException e >> liftIO (exitWith (ExitFailure 1))
  (ok, noCode, compiled) <- G.runGhc (Just libdir) $ G.handleSourceError onSourceError $ handleGhcException onGhcCommandError $ do
    env0 <- getSession
    df0 <- G.getSessionDynFlags
    -- See Note [Home-unit mode flags are GHC modes]: the mode settles
    -- before dynamic flags, exactly like 'parseModeFlags'.
    eExpanded <- liftIO (try (expandTopArgs (optRest opts)) :: IO (Either IOException [String]))
    expandedArgs <- case eExpanded of
      Left err -> throwGhcException (UsageError ("Could not open response file: " ++ show err))
      Right args -> pure args
    (homeUnits, restArgs) <- case takeHomeUnits expandedArgs of
      Left err -> throwGhcException (UsageError err)
      Right x -> pure x
    when (optJstgOnly opts && not (null homeUnits)) $
      liftIO (usage "--jstg-only does not support -unit home units")
    -- Note [Default verbosity mirrors the ghc binary]
    -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    -- The @ghc@ binary defaults to verbosity 1 for compile modes
    -- (@ghc/Main.hs@ sets @verbosity = 1@ before parsing flags, so an
    -- explicit @-v<n>@ still wins); the GHC API defaults to 0, which
    -- suppresses even @[i of n] Compiling@ progress. Default to 1 here
    -- unless the command line carries an explicit verbosity flag, so
    -- progress, warnings, and dumps render exactly like @ghc@ in every
    -- mode. See Note [Single-module compiles stay silent].
    let explicitV = hasExplicitVerbosity restArgs
        df0' = if explicitV then df0 else df0 {verbosity = 1}
    let allowedBackend = backendName (backend df0')
    (df1, files, flagWarns) <- G.parseDynamicFlags (hsc_logger env0) df0' (map (mkGeneralLocated "on the commandline") restArgs)
    -- See Note [Compile mode flags are GHC modes].
    let (modeNoLink, files') = takeCompileModes files
        df1' = if modeNoLink then df1 { ghcLink = NoLink } else df1
    -- See Notes [Frontend GHC command-line diagnostics],
    -- [Flag warnings use the post-parse logger].
    let logger1 = setLogFlags (hsc_logger env0) (initLogFlags df1')
    liftIO $ printOrThrowDiagnostics logger1 (initPrintConfig df1') (initDiagOpts df1')
      (GhcDriverMessage <$> flagWarns)
    -- See Notes [Frontend GHC command-line diagnostics],
    -- [Compile mode flags are GHC modes].
    liftIO $ refuseUnknownFlags (map unLoc files')
    let refused = refusedFlags (optJstgOnly opts) df1'
    unless (null refused) $ liftIO (usage ("refused flags: " ++ unwords refused))
    let refusedBackend = if optJstgOnly opts then refusedJstgOnlyBackend allowedBackend df1' else []
    unless (null refusedBackend) $ liftIO (usage ("refused backend: " ++ unwords refusedBackend))
    -- As ghc/Main.hs does after parsing flags: without this, -dinitial-unique
    -- and -dunique-increment are silently ignored (regression test in
    -- tests/e2e/test_frontend.py). See Note [Deterministic UniqSupply
    -- and JSTG emission].
    liftIO $ initUniqSupply (initialUnique df1') (uniqueIncrement df1')
    dfIsolated <- case (optJstgOnly opts, isoDir) of
      (True, Just dir) -> liftIO (isolateJstgOnlyArtifacts dir df1')
      _ -> pure df1'
    -- See Note [Literate preprocessing finds unlit].
    dfLiterate <- liftIO (resolveUnlit libdir (pgm_L df0) dfIsolated)
    _ <- G.setSessionDynFlags (gopt_set dfLiterate Opt_ForceRecomp)
    let optArg = last ("-O0" : filter isOptArg restArgs)
    forM_ outDir $ \dir ->
      liftIO (createDirectoryIfMissing True dir)
    -- See Note [Home-unit mode flags are GHC modes]: with '-unit' mode
    -- arguments the units define their own roots ('initMulti', the same
    -- call 'doMake' makes); command-line positionals are ignored,
    -- exactly like @ghc@.
    targets <- case NE.nonEmpty homeUnits of
      Nothing -> mapM (\f -> G.guessTarget (unLoc f) Nothing Nothing) files'
      Just neUnits -> do
        unitSrcs <- initMulti neUnits lintUnitFlags
        mapM (\(src, uid, phase) -> G.guessTarget src uid phase) unitSrcs
    G.setTargets targets
    multiUnits <- (> 1) . Set.size . hsc_all_home_unit_ids <$> getSession
    -- Pre-depanal boundary: pragma flags are applied by T_FileArgs before
    -- CPP/HsPp (pinned Pipeline.hs:721-733), so refuse there, before any
    -- pragma-driven preprocessing write. Post-depanal checks below remain
    -- as the module-naming backstop.
    when (optJstgOnly opts) $ forM_ isoDir $ \dir ->
      installJstgOnlyPhaseHook allowedBackend dir
    -- An OPTIONS_GHC pragma sets a refused flag in its module's own flags,
    -- which the command line never shows (Goal 0005 freeze section 11, N11).
    -- A module that does not parse is left to the 'load'' error path
    -- below, which reports it.
    --
    -- Single dependency-analysis pass: 'G.depanalE' with diagnostics
    -- enabled runs the downsweep once, printing every warning exactly
    -- once (T3731, INV-TEST-003); 'Make.load'' below compiles that graph
    -- directly instead of 'G.load' re-running the whole downsweep (file
    -- hashing, preprocessing and header parsing under 'Opt_ForceRecomp').
    -- On dependency-analysis failure the graph is empty and the errors
    -- rethrow after 'load'', exactly as 'G.load' ('loadWithCache') does.
    -- See Note [Single-module compiles stay silent].
    messager <- batchMessager explicitV (not (null homeUnits))
    (depErrs, graph) <- G.depanalE mkUnknownDiagnostic (Just messager) [] False
    -- A failed downsweep leaves an empty graph (as the old caught probe
    -- did with 'Nothing'): refusal checks see no modules and discovery
    -- refuses loudly below.
    let graph0 = if isEmptyMessages depErrs then Just graph else Nothing
        -- Home file summaries indexed by module for the codegen hook:
        -- one 'Map' lookup per compiled module instead of a linear
        -- graph scan (@O(m log m)@ total instead of @O(m^2)@). The
        -- value lists keep graph order, so the match below sees
        -- exactly what the old comprehension saw.
        summaryIndex =
          Map.fromListWith (flip (++))
            [(ms_mod ms, [ms]) | ms <- mgModSummaries graph, ms_hsc_src ms == HsSrcFile]
    forM_ (maybe [] mgModSummaries graph0) $ \ms -> do
      let refusedHere = refusedFlags (optJstgOnly opts) (ms_hspp_opts ms)
      unless (null refusedHere) $
        liftIO (usage (moduleNameString (ms_mod_name ms) ++ ": refused flags: " ++ unwords refusedHere))
      when (optJstgOnly opts) $ do
        let refusedBackendHere = refusedJstgOnlyBackend allowedBackend (ms_hspp_opts ms)
        unless (null refusedBackendHere) $
          liftIO (usage (moduleNameString (ms_mod_name ms) ++ ": refused backend: " ++ unwords refusedBackendHere))
        forM_ isoDir $ \dir -> do
          let refusedPathsHere = refusedJstgOnlyPaths dir (ms_hspp_opts ms)
          unless (null refusedPathsHere) $
            liftIO (usage (moduleNameString (ms_mod_name ms) ++ ": refused paths: " ++ unwords refusedPathsHere))
    -- Discovery reports the dependency analysis and stops: no load,
    -- no codegen, no documents. Session setup (flags, refusals,
    -- isolation) is identical to the compile path above; passing the
    -- compile flags is the caller's construction, enforced driver-side
    -- by building both argv from one definition.
    -- The codegen hook reads the same graph 'load'' compiles, so it
    -- is installed after dependency analysis with the summary index.
    forM_ outDir $ \_ ->
      installHook (optJstgOnly opts) optArg multiUnits summaryIndex pending failures
    case optDiscover opts of
      Just out -> liftIO (emitDiscovered out graph0) >> liftIO (exitWith ExitSuccess)
      Nothing -> pure ()
    res <- Make.load' Make.noIfaceCache G.LoadAllTargets mkUnknownDiagnostic (Just messager) graph
    unless (isEmptyMessages depErrs) (throwErrors (GhcDriverMessage <$> depErrs))
    finalGraph <- G.getModuleGraph
    -- See Note [Unit-qualified JSTG documents and dependency resolution]:
    -- the home modules of the graph that actually compiled, indexed by
    -- name for the renamer-precise dependency resolution below.
    let nameIndex = Map.fromListWith (++) [(ms_mod_name ms, [ms_mod ms]) | ms <- mgModSummaries finalGraph]
    -- A module's interface, and with it its ABI hash, is made after codegen,
    -- so the documents are completed and written here (spec V2.7).
    when (G.succeeded res) $ forM_ outDir $ \dir -> do
      hug <- hsc_HUG <$> getSession
      held <- liftIO (readIORef pending)
      forM_ (reverse held) $ \(this, ms, doc) -> liftIO $ do
        let name = displayModule multiUnits this
        mIface <- lookupHugByModule this hug
        case mIface of
          Nothing -> modifyIORef' failures ((name, ["no interface after compilation"]) :)
          Just hmi -> do
            let iface = hm_iface hmi
                own = show (mi_mod_hash iface)
                depMods = map (resolveHomeDep nameIndex (mi_deps iface) this) (homeImpNames ms)
            deps <- concat <$> mapM (\m -> maybe [] (\h -> [(moduleNameString (moduleName m), h)]) <$> hashOf hug m) [m | Just m <- depMods]
            writeDocument dir written name (withInterface own (nubSort deps) doc)
    -- See Note [No-code backend is typecheck-only success].
    dfFinal <- G.getSessionDynFlags
    let noCode = backendName (backend dfFinal) == NoBackend
    pure (res, noCode, map (displayModule multiUnits . ms_mod) (mgModSummaries finalGraph))
  unless (G.succeeded ok) (exitWith (ExitFailure 1))
  fails <- readIORef failures
  forM_ (reverse fails) $ \(m, msgs) -> forM_ msgs $ \msg -> hPutStrLn stderr ("ghc-jvm-frontend: " ++ m ++ ": " ++ msg)
  docs <- readIORef written
  let docSet = Set.fromList docs
      missing = if optHook opts && not noCode then filter (`Set.notMember` docSet) compiled else []
  forM_ missing $ \m -> hPutStrLn stderr ("ghc-jvm-frontend: " ++ m ++ ": no JSTG document was written")
  when (not (null fails) || not (null missing)) (exitWith (ExitFailure 3))
  -- No wrapper chatter in any mode: GHC's own progress, warnings, and
  -- errors are the only stdout/stderr content, so builds stay
  -- byte-identical to @ghc --make@ (testsuite @driver:T20030/test2@:
  -- the golden carries GHC's own @[i of n] Compiling@ lines and
  -- nothing else; see Notes [Default verbosity mirrors the ghc
  -- binary] and [Single-module compiles stay silent]). Drivers
  -- discover written documents by listing the @--jstg-out@ directory.

-- Note [Frontend GHC command-line diagnostics]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The frontend links GHC's own command-line machinery, so its
-- command-line errors render exactly like the @ghc@ binary's:
--
-- * Dynamic flag warnings print through 'printOrThrowDiagnostics'
--   (the same call @ghc/Main.hs@ makes): warnings print, and
--   error-valued warnings (e.g. under @-Werror@) throw 'SourceError'
--   for the handler above, like @ghc@ (testsuite @driver:T11429a/c@:
--   the @unrecognised warning flag@ golden lives in these warnings,
--   which the frontend used to drop).
-- * Dash-led leftovers are unrecognised flags: @ghc@'s own
--   @checkOptions@/@unknownFlagsErr@ lint (see
--   @ghc/GHC/Driver/Session/Lint.hs@), recomputed here with GHC's own
--   'flagSuggestions' over 'allNonDeprecatedFlags', so suggestions
--   can never drift from the flag table (testsuite
--   @driver/should_fail:T11789a@, @driver:T7130@, @driver:json_dump@).
--   Without this, unknown flags fell through to 'guessTarget' and
--   died as @Uncaught exception ... HasCallStack@.
-- * 'UsageError'/'CmdLineError' throws from flag parsing and target
--   guessing render through 'onGhcCommandError' below, mirroring
--   @GHC.defaultErrorHandler@: @ProgramError@ carries no location
--   prefix, @CmdLineError@ is located at @\<command line\>@, and
--   every other command-line condition is located at @ghc@ -- GHC's
--   own convention (see the @\<location\> = "ghc"@ note on
--   'GHC.Utils.Panic.GhcException'): the error is GHC's own
--   command-line namespace speaking, even though this binary hosts
--   the parser. Exit status is 1, like @ghc@. Genuine compiler bugs
--   ('Panic' and friends) keep their loud rendering; only the
--   framing prefix changes.
-- * Command-line diagnostics locate at @on the commandline@,
--   exactly like the @ghc@ binary: @parseDynamicFlags@ receives each
--   command-line token wrapped in 'mkGeneralLocated "on the
--   commandline"', the same call-site span the @ghc@ binary attaches
--   (testsuite @driver:T12625@, @driver:T11429a/c@: the
--   missing-argument error and the dynamic-flag warnings render
--   byte-identically). No GHC-generated span is rewritten -- the span
--   is attached at this call site through the public 'Located' API,
--   so the rendering can never drift from the flag table.
--   Deterministic and crash-free, covered by the diagnostics triad
--   (tests/foundation/test_frontend_cli_diagnostics_triad.py).
-- Note [Flag warnings use the post-parse logger]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Flag warnings must render through a logger refreshed from the
-- post-parse 'DynFlags', exactly like @ghc/Main.hs@ does
-- (@setLogFlags logger (initLogFlags dflags)@ before
-- @printOrThrowDiagnostics@). The JSON switch
-- ('log_diagnostics_as_json'), warn-group suffixes
-- ('log_show_warn_groups'), carets, and the 'SDoc' print context all
-- live in the logger's 'LogFlags', so printing with the pre-parse
-- session logger renders flag warnings differently from the @ghc@
-- binary: warn-group suffixes go missing under
-- @-fshow-warning-groups@ (testsuite @rename:T17244A@) and warnings
-- stay text under @-ddump-json@/@-fdiagnostics-as-json@ (testsuite
-- @driver:json2@). The call-site span (see Note [Frontend GHC
-- command-line diagnostics]) is orthogonal: the location comes from
-- the 'Located' tokens, the rendering from this logger.
refuseUnknownFlags :: [String] -> IO ()
refuseUnknownFlags args =
  unless (null unknown) $ throwGhcException (UsageError (concatMap oneError unknown))
  where
    unknown = [f | f@('-' : _) <- args]
    oneError f =
      "unrecognised flag: " ++ f ++ "\n"
        ++ case flagSuggestions (nubSort allNonDeprecatedFlags) f of
          [] -> ""
          suggs -> "did you mean one of:\n" ++ unlines (map ("  " ++) suggs)

-- See Note [Frontend GHC command-line diagnostics].
onGhcCommandError :: GhcException -> G.Ghc a
onGhcCommandError e = do
  case e of
    Signal _ -> pure ()
    _ -> liftIO $ hPutStrLn stderr (renderCliError e)
  liftIO $ exitWith (ExitFailure 1)
  where
    renderCliError fe = case fe of
      ProgramError _ -> show fe
      CmdLineError _ -> "<command line>: " ++ show fe
      _ -> "ghc: " ++ show fe

-- | @-O@, @-O0@, @-O1@, @-O2@: the arguments that select an optimisation level.
isOptArg :: String -> Bool
isOptArg a = a == "-O" || (take 2 a == "-O" && all (`elem` ['0' .. '9']) (drop 2 a) && length a > 2)

nubSort :: Ord a => [a] -> [a]
nubSort = concatMap (take 1) . group . sort

-- | Every general flag that is on, by GHC's Show name, sorted (spec V2.3).
-- GeneralFlag has Show and Enum but no Ord in the pinned GHC: sort by name.
generalFlagsOn :: DynFlags -> [String]
generalFlagsOn df = nubSort [show f | f <- [toEnum 0 ..], gopt f df]

-- | A home module's ABI hash, as 32 lowercase hexadecimal digits (spec V2.7);
-- Nothing for a module that is not in the home unit graph.
hashOf :: HomeUnitGraph -> Module -> IO (Maybe String)
hashOf hug m = fmap (show . mi_mod_hash . hm_iface) <$> lookupHugByModule m hug

-- | The document with its `interface` header (spec V2.7).
withInterface :: String -> [(String, String)] -> J -> J
withInterface h deps (JObj kvs) =
  JObj (("interface", obj [("hash", JStr h), ("imports", JArr [obj [("hash", JStr dh), ("module", JStr dm)] | (dm, dh) <- deps])]) : kvs)
withInterface _ _ _ = error "a JSTG document is an object"

writeDocument :: FilePath -> IORef [String] -> String -> J -> IO ()
writeDocument dir written name doc = do
  let final = dir </> (name ++ ".jstg.json")
      tmp = final ++ ".tmp"
  withBinaryFile tmp WriteMode $ \h -> BB.hPutBuilder h (BB.stringUtf8 (render doc))
  renameFile tmp final
  modifyIORef' written (name :)

-- | GHC-authoritative source discovery (@--discover-sources@): the home
-- file modules dependency analysis actually found, as a JSON manifest
-- mapping module names to source files GHC would read. Every home
-- file module must carry a located source: an unlocated one refuses
-- loudly instead of being silently omitted. Every path is
-- established absolute by canonicalization (never claimed from the
-- Finder spelling), then proved present and readable -- canonicalization
-- alone does not prove the driver can anchor the file, and a file
-- that vanishes or is unreadable refuses loudly instead of emitting
-- a stale manifest. Sorted by module, written atomically; a failed
-- analysis (or an empty home set, which cannot cover the requested
-- target) refuses loudly instead of emitting an empty manifest.
-- Document names stay flat (@\<Module>.jstg.json@); only this manifest
-- carries paths, and only the driver consumes it (pre-frontend anchor
-- and agreement check).
emitDiscovered :: FilePath -> Maybe ModuleGraph -> IO ()
emitDiscovered out mgraph = case mgraph of
  Nothing -> do
    hPutStrLn stderr "ghc-jvm-frontend: dependency analysis failed; refusing discovery"
    exitWith (ExitFailure 1)
  Just graph -> do
    let home = [ms | ms <- mgModSummaries graph, ms_hsc_src ms == HsSrcFile]
        unlocated =
          [ moduleNameString (ms_mod_name ms)
          | ms <- home
          , Nothing <- [ml_hs_file (ms_location ms)]
          ]
    unless (null unlocated) $ do
      hPutStrLn stderr ("ghc-jvm-frontend: dependency analysis found home modules without source files: "
        ++ intercalate ", " unlocated ++ "; refusing discovery")
      exitWith (ExitFailure 1)
    let mods =
          sortOn fst
            [ (moduleNameString (ms_mod_name ms), file)
            | ms <- home
            , Just file <- [ml_hs_file (ms_location ms)]
            ]
    if null mods
      then do
        hPutStrLn stderr "ghc-jvm-frontend: dependency analysis found no home sources; refusing discovery"
        exitWith (ExitFailure 1)
      else do
        canon <- mapM establish mods
        createDirectoryIfMissing True (takeDirectory out)
        let doc =
              obj
                [ ("schema_version", JNum 1)
                , ("sources", JArr [obj [("file", JStr file), ("module", JStr name)] | (name, file) <- canon])
                ]
            tmp = out ++ ".tmp"
        withBinaryFile tmp WriteMode $ \h -> BB.hPutBuilder h (BB.stringUtf8 (render doc))
        renameFile tmp out
        hPutStrLn stderr ("ghc-jvm-frontend: discovered " ++ show (length canon) ++ " sources")
  where
    establish (name, file) = do
      established <- try (canonicalizePath file) :: IO (Either IOException FilePath)
      case established of
        Left err -> do
          hPutStrLn stderr ("ghc-jvm-frontend: cannot establish discovered source for " ++ name ++ ": " ++ show err)
          exitWith (ExitFailure 1)
        Right absolute -> do
          usable <- try (do
            present <- doesFileExist absolute
            if not present
              then pure False
              else readable <$> getPermissions absolute) :: IO (Either IOException Bool)
          case usable of
            Right True -> pure (name, absolute)
            _ -> do
              hPutStrLn stderr ("ghc-jvm-frontend: discovered source for " ++ name ++ " is missing or unreadable: " ++ absolute ++ "; refusing discovery")
              exitWith (ExitFailure 1)

-- Note [Unit-qualified JSTG documents and dependency resolution]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- With more than one home unit, GHC qualifies module names with the
-- unit ('Compiling A[a]', see the @multipleHomeUnits001@ golden), and
-- one JSTG document is written per compiled (unit, module) pair: the
-- file and progress names follow GHC's own rule ('M' for a single home
-- unit, 'M[uid]' otherwise, via 'displayModule'), so a module built in
-- two units ('multipleHomeUnits_shared': 'A[shared1]' plus
-- 'A[shared2]') exports two documents instead of clobbering one
-- 'A.jstg.json'. The document content already carries its unit and
-- module ('ExportInput' identity), so downstream consumers keep
-- reading identity from content while the filename stays unique per
-- pair. The missing-document check compares the same qualified names
-- against the written files, so a lost pair fails loudly (exit 3)
-- instead of hiding behind a name-keyed set.
--
-- Import dependencies resolve to the renamer's choice, not to this
-- module's unit: 'resolveHomeDep' consults the module's own interface
-- ('dep_direct_mods', which covers other home units) first, then the
-- same-unit home module (GHC's home-before-dependency rule, e.g.
-- 'import_order'), then the unique same-named home module (direct
-- cross-unit imports, e.g. 'E[e]' importing 'B[b]'), and drops only
-- what nothing resolves (the old behavior). For single-unit builds the
-- interface always names this unit, so every document is byte-identical
-- to before.
displayModule :: Bool -> Module -> String
displayModule multi m
  | multi = moduleNameString (moduleName m) ++ "[" ++ unitString (moduleUnit m) ++ "]"
  | otherwise = moduleNameString (moduleName m)

-- See Note [Unit-qualified JSTG documents and dependency resolution].
homeImpNames :: ModSummary -> [ModuleName]
homeImpNames ms = [unLoc n | (_, _, n) <- ms_home_imps ms]

-- See Note [Unit-qualified JSTG documents and dependency resolution].
resolveHomeDep :: Map.Map ModuleName [Module] -> Dependencies -> Module -> ModuleName -> Maybe Module
resolveHomeDep index deps this name =
  case nubSort [u | (_, u, mnwib) <- Set.toList (dep_direct_mods deps), gwib_mod mnwib == name] of
    [u] -> Just (mkModule (RealUnit (Definite u)) name)
    _ ->
      case [m | m <- Map.findWithDefault [] name index, moduleUnit m == moduleUnit this] of
        (m : _) -> Just m
        [] ->
          case Map.findWithDefault [] name index of
            [m] -> Just m
            _ -> Nothing

installHook :: Bool -> String -> Bool -> Map.Map Module [ModSummary] -> IORef [(Module, ModSummary, J)] -> IORef [(String, [String])] -> G.Ghc ()
installHook jstgOnly optArg multiUnits summaryIndex pending failures = do
  env <- getSession
  let logger = hsc_logger env
      tmpfs = hsc_tmpfs env
      hook cfg ipm tycons ccs binds = do
        let this = stgToCmmThisModule cfg
            -- See Note [Unit-qualified JSTG documents and dependency resolution].
            name = displayModule multiUnits this
        -- The module's effective flags, with its OPTIONS_GHC, are those of its
        -- summary. The index covers the dependency-analysis graph 'load''
        -- compiles, in graph order, so this lookup sees exactly what the
        -- old per-module graph scan saw, in @O(log m)@.
        liftIO $ case Map.findWithDefault [] this summaryIndex of
          [ms] -> case exportModule (ExportInput this optArg (generalFlagsOn (ms_hspp_opts ms)) cProjectVersion (producerVersion jstgOnly) tycons binds) of
            Left msgs -> modifyIORef' failures ((name, msgs) :)
            Right doc -> modifyIORef' pending ((this, ms, doc) :)
          found -> modifyIORef' failures ((name, ["expected one module summary, found " ++ show (length found)]) :)
        if jstgOnly
          then pure $ if stgToCmmOmitIfPragmas cfg
            then mkNameEnv []
            else stgLFInfos (stgToCmmPlatform cfg) binds
          else fst <$> codeGen logger tmpfs cfg ipm tycons ccs binds
  modifySession $ \e -> e {hsc_hooks = (hsc_hooks e) {stgToCmmHook = Just hook}}

-- The optional producer route derives LFInfo from the actual post-STG bindings
-- using the pinned pure helpers. It still skips Cmm lowering, so CAF/SRT/IPE
-- facts remain conservative and this is not the normal native-transparent route.
stgLFInfos :: Platform -> [CgStgTopBinding] -> ModuleLFInfos
stgLFInfos platform = mkNameEnv . concatMap lfInfos
  where
    lfInfos = \case
      StgTopLifted (StgNonRec binder rhs) -> [(idName binder, stgRhsLFInfo platform binder rhs)]
      StgTopLifted (StgRec bindings) ->
        [(idName binder, stgRhsLFInfo platform binder rhs) | (binder, rhs) <- bindings]
      StgTopStringLit binder _ -> [(idName binder, mkLFStringLit)]

stgRhsLFInfo :: Platform -> Id -> CgStgRhs -> LambdaFormInfo
stgRhsLFInfo platform binder = \case
  StgRhsClosure fvs _ update args _ _ ->
    assertPpr (isEmptyDVarSet fvs) (text "fvs:" <+> ppr fvs) $
      if null args
        then mkLFThunk (idType binder) TopLevel [] update
        else mkLFReEntrant TopLevel [] args (mkArgDescr platform args)
  StgRhsCon _ con _ _ _ _ -> mkConLFInfo con

producerVersion :: Bool -> String
producerVersion jstgOnly
  | jstgOnly = frontendVersion ++ " (conservative-jstg-only)"
  | otherwise = frontendVersion

-- Silence an unused-import warning on platforms where throwIO is not needed.
_unused :: IO ()
_unused = throwIO (userError "unused")
