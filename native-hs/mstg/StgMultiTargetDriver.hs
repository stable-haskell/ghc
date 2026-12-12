-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PackageImports #-}

-- | @ghc-stg-multi-target@: the pinned-GHC STG to multi-target machine-code
-- export driver.
--
-- Usage:
--
-- > ghc-stg-multi-target [--ghc-libdir DIR] [--target T|all ...] [--entry FN]
-- >   [-o FILE | --out-dir DIR [--stem NAME]] [--emit-bmstg DIR]
-- >   (every long option also accepts @--key=value@)
-- >   [--opt-mstg] [--dmstg-lint | --no-dmstg-lint]
-- >   GHC-FLAGS... FILES...
--
-- It drives the pinned GHC 9.14 over the sources through the same
-- Parse->Rename->Typecheck->Desugar->SimplCore->CorePrep->CoreToStg->stg2stg
-- (unarise) pipeline as @ghc-stg-to-mstg@, capturing the codegen-input STG
-- with an @stgToCmmHook@ that calls @StgToMstg.exportMstgModule@ directly in
-- memory (zero @.jstg.json@ read or written anywhere) and returns empty Cmm.
-- All GHC file artifacts are isolated to scratch dirs under the output
-- root, exactly like the @--jstg-only@ route.
--
-- After the whole batch compiles, the per-module direct outputs enter the
-- one shared preparation every compile entry uses
-- ('prepareLinkedModule': top-level worker disambiguation by exact
-- identity, merge, alternative-order normalization, boxed-@Int@ entry
-- unboxing, pruning to the uniform @--entry@ binder, top-level name
-- uniqueness), are linted, optionally optimized with the 6-pass
-- 'MstgOpt' pipeline, and emitted once per target
-- ('compileModulesToTargets') -- the same preparation and emitters
-- @UnifiedMultiTargetLink.linkModules@ routes through, fed directly by
-- the live GHC 9.14 @CgStgTopBinding@s the hook captures (no subprocess
-- frontend, no @.jstg.json@):
--
-- * @--target=jvm-jar -o out.jar@ (executable @ClassFile v69@ JAR),
-- * @--target=cil-dll -o out.dll@ (verified ECMA-335 @PE32+@),
-- * @--target=arm64-macho -o out@ (@Mach-O@ with ad-hoc SHA-256
--   @LC_CODE_SIGNATURE@),
-- * @--target=arm64-elf -o out@ (@ELF64@ PIE),
-- * @--target=x86_64-elf -o out@ (@ELF64@ PIE),
-- * @--target=x86_64-pe -o out@ (@PE32+@),
-- * @--target=wasm-gc -o out.wasm@ (verified @WasmGC@ module),
-- * @--target=llvm-bc -o out.bc@ (wrapperless LLVM bitcode, internally
--   audited by @MstgToLlvmBitcode@; externally verifiable with
--   @llvm-as@\/@opt -passes=verify@),
-- * @--target=all --out-dir DIR [--stem NAME]@ (seven artifacts from a
--   single GHC frontend pass; @wasm-gc@ dispatches opt-in only).
--
-- @--emit-bmstg DIR@ additionally writes the exact per-target emitted
-- module (@<stem>.<target>.bmstg@, interface-completed). @-O0@\/@-O1@\/@-O2@
-- select the GHC STG optimisation level; @--opt-mstg@ toggles the 6-pass
-- 'MstgOpt' pipeline (0-pass otherwise).
--
-- Exit status: 0 success; 1 compilation failed; 2 usage error, refused flag
-- or missing input file; 3 a module failed to lint, link, optimize or emit.
-- Haskell+GHC API+file IO only: no subprocesses.
--
-- Note [B3 PkgCas Slices Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 linearizes this driver to @O(N log N)@: 'groupSummaries'
-- groups per-module summaries in one strict left fold (per-module
-- cons plus a single 'reverse' reproduces 'Map.fromListWith
-- (flip (++))' output exactly, never per-step '(++)'); dependency
-- hashes still deduplicate through 'nubSort'. Emitted artifacts,
-- digests, and refusals are byte-identical.
--
-- Note [Oracle BackendName under the in-tree Backend shadow]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The in-tree @GHC.Driver.Backend@ registry
-- (see Note [Unified Backend Registration] there) shadows the oracle
-- @ghc@ package module of the same name on every @-i@ path that
-- includes @native-hs/mstg@, including this driver's own build. The
-- effective-backend boundary below needs the ORACLE binding
-- @backendName :: Backend -> BackendName@ applied to the oracle
-- @DynFlags@ selector @backend :: DynFlags -> Backend@: resolving the
-- plain import would instead fetch the registry's
-- @backendName :: UnifiedBackend -> String@ and fail to typecheck.
-- The import is therefore package-qualified to @ghc@ (which needs
-- @PackageImports@); the oracle @GHC.Driver.Backend.Internal@ faces
-- no shadow and stays a plain import.
-- Note [Total last-wins resolution]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Applies to the @-link@/@-no-link@ and @-O<n>@ flag resolution here:
-- the last occurrence wins, an absent @-O@ defaults to @-O0@, and an
-- absent or trailing @-link@ is refused with the canonical diagnostic.
-- Partial @last@ and @(!!)@ are banned (INV-QUAL-004) because their
-- emptiness/bounds preconditions live in a distant guard that a later
-- edit can silently detach. Every site is resolved by pattern matching
-- on @reverse xs@ (last-wins: the final element decides) or @drop i xs@
-- with an explicit empty/out-of-range arm, so the failure mode is the
-- documented diagnostic or default, never a Prelude @errorEmptyList@.
-- Behaviour is unchanged on every previously reachable input.

module Main (main) where

import Control.Monad (filterM, forM_, unless, when)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (group, isInfixOf, isSuffixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (maybeToList)
import qualified Data.Set as Set
import System.Directory (createDirectoryIfMissing, doesFileExist, renameFile)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

import qualified GHC as G
-- See Note [Oracle BackendName under the in-tree Backend shadow].
import "ghc" GHC.Driver.Backend (backendName)
import GHC.Driver.Backend.Internal (BackendName (..))
import GHC.Driver.Env (hsc_HUG, hsc_all_home_unit_ids, hsc_hooks, hsc_logger)
import qualified GHC.Driver.Make as Make
import GHC.Driver.Messager (Messager, batchMsg, batchMultiMsg)
import GHC.Driver.Hooks (Hooks (..))
import GHC.Driver.Monad (getSession, modifySession)
import GHC.Driver.Pipeline (runPhase)
import GHC.Driver.Pipeline.Phases (PhaseHook (..), TPhase (..))
import GHC.Driver.Session
  ( DynFlags (..)
  , GeneralFlag (..)
  , ParMakeCount (..)
  , addGlobalInclude
  , gopt
  , gopt_set
  , isNoLink
  , xopt
  )
import qualified GHC.LanguageExtensions.Type as LangExt
import GHC.Platform (Platform)
import GHC.Platform.Ways (Way (..), hasWay)
import GHC.Types.SourceFile (HscSource (..))
import GHC.StgToCmm.Config (stgToCmmOmitIfPragmas, stgToCmmPlatform, stgToCmmThisModule)
import GHC.StgToCmm.Closure (mkConLFInfo, mkLFReEntrant, mkLFStringLit, mkLFThunk)
import GHC.StgToCmm.Layout (mkArgDescr)
import GHC.StgToCmm.Types (LambdaFormInfo (..), ModuleLFInfos)
import GHC.Types.SrcLoc (noLoc, unLoc)
import GHC.Types.Basic (TopLevelFlag (TopLevel))
import GHC.Types.Id (Id, idName, idType)
import GHC.Types.Name.Env (mkNameEnv)
import GHC.Types.Unique.Supply (initUniqSupply)
import GHC.Types.Var.Set (isEmptyDVarSet)
import GHC.Utils.Outputable (ppr, text, (<+>))
import GHC.Utils.Panic (assertPpr)
import GHC.Utils.TmpFs (TempDir (..))
import GHC.Unit.Home.Graph (HomeUnitGraph, lookupHugByModule)
import GHC.Unit.Home.ModInfo (hm_iface)
import GHC.Unit.Module (Module, mkModule, moduleName, moduleNameString, moduleUnit)
import GHC.Unit.Module.ModIface (mi_mod_hash)
import GHC.Unit.Module.Graph (mgModSummaries)
import GHC.Driver.Errors.Types (GhcMessage (GhcDriverMessage))
import GHC.Types.Error (isEmptyMessages, mkUnknownDiagnostic)
import GHC.Types.SourceError (throwErrors)
import GHC.Unit.Module.ModSummary (ModSummary, ms_home_imps, ms_hsc_src, ms_hspp_opts, ms_mod, ms_mod_name)
import GHC.Stg.Syntax (CgStgRhs, CgStgTopBinding, GenStgBinding (..), GenStgRhs (..), GenStgTopBinding (..))
import GHC.Version (cProjectVersion)

import Jstg.Json (JVal (..))
import MstgAst
import MstgCodec (freezeBinary)
import MstgLint (LintError (..), lintModule)
import StgMultiTargetPipeline
import StgToMstg (StgInput (..), exportMstgModule)

driverVersion :: String
driverVersion = "ghc-stg-multi-target 0.1"

data Opts = Opts
  { optLibdir :: Maybe FilePath
  , optTargets :: [MultiTarget]
  , optTargetSpellings :: [String]
  , optEntry :: String
  , optOutput :: Maybe FilePath
  , optOutDir :: Maybe FilePath
  , optStem :: String
  , optBmstgOut :: Maybe FilePath
  , optMstgOpt :: Bool
  , optLint :: Bool
  , optRest :: [String]
  }

-- | Refuse empty values for the driver's own value-taking flags
-- (spelled bare or as @--key=@) and @--stem@ values carrying a path
-- separator or dot segment, which would escape @--out-dir@ when
-- artifacts are named @\<stem\>\<suffix\>@. A trailing flag with no
-- value at all is left to 'go', which refuses it as needing an
-- argument. Total on the normalized argument list.
-- See Note [W293 Strict Driver Values].
emptyValueRefusal :: [String] -> Either String ()
emptyValueRefusal = scan
  where
    valueFlags = ["--ghc-libdir", "--target", "--entry", "-o", "--out-dir", "--stem", "--emit-bmstg"]
    boolFlags = ["--opt-mstg", "--dmstg-lint", "--no-dmstg-lint"]
    scan [] = Right ()
    scan [_flag] = Right ()
    scan (flag : value : rest)
      | flag `elem` valueFlags && null value =
          Left (flag ++ " needs a non-empty argument")
      | flag `elem` valueFlags && (value `elem` valueFlags || value `elem` boolFlags) =
          Left (flag ++ " refuses flag-like value: " ++ value
            ++ " (a value-taking flag must not swallow the next driver flag)")
      | flag == "--stem" && ('/' `elem` value || '\\' `elem` value || value == "." || value == "..") =
          Left ("--stem refuses path separator or dot segment: " ++ value)
      | otherwise = scan (value : rest)
-- Flag-like values (@--entry --target jvm-jar@) used to be consumed
-- as the value itself: the entry became the literal @--target@ and
-- the real target spelling fell into the GHC passthrough tail,
-- failing far from the typo. The pair scan now refuses a driver flag
-- in value position by name (exit 2), like the empty-value refusal.
-- See Note [W296 Flag-Like Driver Values].
--
-- Note [W293 Strict Driver Values]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Empty spellings (@--stem=@, @--entry ""@) used to flow into path
-- and entry resolution: an empty stem wrote @\<out-dir\>/.jar@ and
-- an empty entry silently fell back to the first binder. The
-- driver now refuses them (exit 2) before parsing, and a stem with
-- a separator cannot escape the output directory either. GHC flags
-- in the passthrough tail keep their historical treatment.
--
-- Note [W296 Flag-Like Driver Values]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The same pair scan also refuses a driver flag sitting in value
-- position (@--entry --target@, @--stem --opt-mstg@): consuming it
-- silently re-routes every following token into the GHC passthrough
-- tail. Exit 2 naming both flags; GHC's own flags are untouched.
-- See Note [W296 Flag-Like Driver Values].

parseOpts :: [String] -> Either String Opts
parseOpts args = case emptyValueRefusal normalized of
  Left err -> Left err
  Right () -> go (Opts Nothing allTargets [] "entry" Nothing Nothing "prog" Nothing False True []) normalized
  where
    normalized = normalize args
    -- Accept @--key=value@ for every long driver option (the check suite
    -- spells @--target=all@); anything else passes through untouched so
    -- GHC @--flag=value@ forms still reach the frontend.
    normalize [] = []
    normalize (a : rest) = case splitDriverEq a of
      Just (k, v) -> k : v : normalize rest
      Nothing -> a : normalize rest
    splitDriverEq s = case break (== '=') s of
      (k, '=' : v)
        | k `elem` ["--target", "--ghc-libdir", "--entry", "--out-dir", "--stem", "--emit-bmstg"] -> Just (k, v)
      _ -> Nothing
    -- Repeated @--target@ flags compose and resolve once through
    -- 'parseTargetsStrict' at the end (see Note [W287 Unified
    -- Multi-Target Routing] in 'StgMultiTargetPipeline'): duplicated
    -- legs, @all@ plus a member, unknown and empty spellings refuse
    -- here with exit 2 instead of silently last-wins emitting one
    -- leg twice or dropping the earlier request. No @--target@ at
    -- all keeps the historical @all@ default.
    go o = \case
      [] -> case reverse (optTargetSpellings o) of
        [] -> Right o {optRest = reverse (optRest o)}
        spellings -> case parseTargetsStrict spellings of
          Right ts -> Right o {optTargets = ts, optRest = reverse (optRest o)}
          Left err -> Left err
      "--ghc-libdir" : d : xs -> go o {optLibdir = Just d} xs
      "--target" : t : xs -> go o {optTargetSpellings = t : optTargetSpellings o} xs
      "--entry" : e : xs -> go o {optEntry = e} xs
      "-o" : f : xs -> go o {optOutput = Just f} xs
      "--out-dir" : d : xs -> go o {optOutDir = Just d} xs
      "--stem" : s : xs -> go o {optStem = s} xs
      "--emit-bmstg" : d : xs -> go o {optBmstgOut = Just d} xs
      "--opt-mstg" : xs -> go o {optMstgOpt = True} xs
      "--dmstg-lint" : xs -> go o {optLint = True} xs
      "--no-dmstg-lint" : xs -> go o {optLint = False} xs
      [flag] | flag `elem` ["--ghc-libdir", "--target", "--entry", "-o", "--out-dir", "--stem", "--emit-bmstg"] ->
        Left (flag ++ " needs an argument")
      x : xs -> go o {optRest = x : optRest o} xs

usage :: String -> IO a
usage msg = do
  hPutStrLn stderr ("ghc-stg-multi-target: " ++ msg)
  hPutStrLn stderr "usage: ghc-stg-multi-target [--ghc-libdir DIR] [--target T|all] [--entry FN]"
  hPutStrLn stderr "       [-o FILE | --out-dir DIR [--stem NAME]] [--emit-bmstg DIR]"
  hPutStrLn stderr "       (every long option also accepts --key=value)"
  hPutStrLn stderr "       [--opt-mstg] [--dmstg-lint | --no-dmstg-lint]"
  hPutStrLn stderr "       GHC-FLAGS... FILES..."
  hPutStrLn stderr "       T = jvm-jar|cil-dll|arm64-macho|arm64-elf|x86_64-elf|x86_64-pe|wasm-gc|llvm-bc|all"
  exitWith (ExitFailure 2)

-- | Flags whose effect on the hook path has not been measured. Mirrors the
-- @--jstg-only@ refusal set of @ghc-jvm-frontend@, always on.
refusedFlags :: DynFlags -> [String]
refusedFlags df =
  concat
    [ ["-fobject-determinism" | gopt Opt_ObjectDeterminism df]
    , ["-prof" | hasWay (targetWays_ df) WayProf]
    , ["-g" | debugLevel df > 0]
    , ["-fhpc" | gopt Opt_Hpc df]
    , ["-j (more than one job)" | parallel (parMakeCount df)]
    , ["stg-multi-target requires effective -no-link" | not (isNoLink (ghcLink df))]
    , ["-dcmm-lint is unsupported" | gopt Opt_DoCmmLinting df]
    , ["home-module Template Haskell/QuasiQuotes are unsupported"
      | xopt LangExt.TemplateHaskell df || xopt LangExt.QuasiQuotes df]
    , ["-fbyte-code-and-object-code is unsupported"
      | gopt Opt_ByteCodeAndObjectCode df]
    , ["stg-multi-target refuses byte-code interpreter backend (effective -fbyte-code)"
      | gopt Opt_ByteCode df]
    , ["-keep-s-files is unsupported (artifact isolation)"
      | gopt Opt_KeepSFiles df]
    , ["-keep-hc-files is unsupported (artifact isolation)"
      | gopt Opt_KeepHcFiles df]
    , ["-keep-hscpp-files is unsupported (artifact isolation)"
      | gopt Opt_KeepHscppFiles df]
    , ["-keep-llvm-files is unsupported (artifact isolation)"
      | gopt Opt_KeepLlvmFiles df]
    ]
  where
    parallel = \case
      Nothing -> False
      Just (ParMakeThisMany n) -> n > 1
      Just _ -> True

-- | Effective-backend boundary: the literal @-fno-code@ argv guard misses
-- pragma and effective settings, so any effective backend other than the
-- oracle default object backend captured before user flags is refused loudly.
refusedTargetBackend :: BackendName -> DynFlags -> [String]
refusedTargetBackend allowed df =
  case backendName (backend df) of
    name
      | name == allowed -> []
      | name == NoBackend ->
          ["stg-multi-target refuses effective no-code backend (effective -fno-code)"]
      | name == Interpreter ->
          ["stg-multi-target refuses byte-code interpreter backend (effective -fbyte-code)"]
      | otherwise ->
          [ "stg-multi-target refuses effective backend "
              ++ show name
              ++ " (expected "
              ++ show allowed
              ++ ")"
          ]

-- | Per-module output-path boundary: session dirs are forced to owned scratch
-- (see 'isolateArtifacts'); a module pragma that redirects any output path
-- outside owned scratch is refused loudly, naming the module.
refusedArtifactPaths :: FilePath -> DynFlags -> [String]
refusedArtifactPaths outDir df =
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

-- | Force all GHC file outputs to owned scratch dirs under the output dir,
-- never the source tree or shared build dirs. Explicit @-outputdir@/@-odir@/
-- @-hidir@/@-stubdir@/@-dumpdir@/@-tmpdir@/@-hpcdir@/@-o@/@-ohi@/
-- @-ddump-file-prefix@ are overridden, not honored.
isolateArtifacts :: FilePath -> DynFlags -> IO DynFlags
isolateArtifacts outDir df = do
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

-- | Pre-depanal enforcement via @runPhaseHook@. Wraps @T_FileArgs@:
-- delegates to the prior captured hook (or 'runPhase' when none), inspects
-- the returned effective 'DynFlags', enforces the backend/path/keep boundary,
-- then returns the tuple unchanged. Installed before 'G.depanal' so pragma
-- tmpdir/keep/backend writes can never precede refusal. Downstream object
-- phases are neutralized (same pattern as @LlvmBitcodeDriver@: return the
-- input path unchanged): the hook already consumed STG into 'MstgModule's
-- in memory and empty Cmm never assembles to anything the driver reads,
-- so zero external @clang@\/@as@\/@ld@ (or LLVM @opt@\/@llc@) processes
-- spawn and a poisoned @PATH@ still links every target.
installArtifactPhaseHook :: BackendName -> FilePath -> G.Ghc ()
installArtifactPhaseHook allowed outDir = do
  env <- getSession
  let prior = runPhaseHook (hsc_hooks env)
      runPrior :: TPhase a -> IO a
      runPrior tp = case prior of
        Nothing -> runPhase tp
        Just (PhaseHook h) -> h tp
      hooked :: TPhase a -> IO a
      hooked tp = case tp of
        T_LlvmOpt _ _ f -> pure f
        T_LlvmLlc _ _ f -> pure f
        T_LlvmMangle _ _ f -> pure f
        T_LlvmAs _ _ _ _ f -> pure f
        T_As _ _ _ _ f -> pure f
        T_MergeForeign _ _ f _ -> pure f
        T_FileArgs hsc_env inp_path -> do
          r@(dflags', _, _) <- runPrior (T_FileArgs hsc_env inp_path)
          let refused =
                refusedFlags dflags'
                  ++ refusedTargetBackend allowed dflags'
                  ++ refusedArtifactPaths outDir dflags'
          unless (null refused) $
            usage (inp_path ++ ": refused file-args: " ++ unwords refused)
          pure r
        _ -> runPrior tp
  modifySession $ \e ->
    e {hsc_hooks = (hsc_hooks e) {runPhaseHook = Just (PhaseHook hooked)}}

fmtLint :: LintError -> String
fmtLint err = "[" ++ lintScope err ++ "] " ++ lintMessage err

installHook :: Opts -> String -> Map.Map Module [ModSummary] -> IORef [(String, Module, [Module], MstgModule)] -> IORef [(String, [String])] -> G.Ghc ()
installHook opts optArg summaryIndex pending failures =
  modifySession $ \e -> e {hsc_hooks = (hsc_hooks e) {stgToCmmHook = Just hook}}
  where
    hook cfg _ipm tycons _ccs binds = do
      let this = stgToCmmThisModule cfg
          name = moduleNameString (moduleName this)
      liftIO $ case Map.findWithDefault [] this summaryIndex of
        [ms] -> processModule name this (ms_hspp_opts ms) [mkModule (moduleUnit this) (unLoc n) | (_, _, n) <- ms_home_imps ms] tycons binds
        found ->
          modifyIORef' failures ((name, ["expected one module summary, found " ++ show (length found)]) :)
      pure $ if stgToCmmOmitIfPragmas cfg
        then mkNameEnv []
        else stgLFInfos (stgToCmmPlatform cfg) binds
    processModule name this df imports tcs cbs = do
      let flags = generalFlagsOn df
          sinput =
            StgInput
              { siModule = this
              , siOpt = optArg
              , siOptFlags = flags
              , siGhcVersion = cProjectVersion
              , siFrontendVersion = driverVersion
              , siTyCons = tcs
              , siBinds = cbs
              }
      case exportMstgModule jvm25Profile sinput of
        Left msgs -> modifyIORef' failures ((name, msgs) :)
        Right direct -> case checkLint direct of
          Left msgs -> modifyIORef' failures ((name, msgs) :)
          Right () -> modifyIORef' pending ((name, this, imports, direct) :)
    checkLint mm
      | optLint opts = case lintModule mm of
          Left errs -> Left (map (("lint: " ++) . fmtLint) errs)
          Right () -> Right ()
      | otherwise = Right ()

writeBytes :: FilePath -> BS.ByteString -> IO ()
writeBytes final bytes = do
  let tmp = final ++ ".tmp"
  BS.writeFile tmp bytes
  renameFile tmp final

-- | The batch progress messager 'G.load' uses: per-module @[n of m]@
-- Compiling lines stay identical to the frontend driver.
batchMessager :: G.Ghc Messager
batchMessager = do
  env <- getSession
  pure
    ( if Set.size (hsc_all_home_unit_ids env) > 1
        then batchMultiMsg
        else batchMsg
    )

main :: IO ()
main = do
  opts <- either usage pure . parseOpts =<< getArgs
  let nTargets = length (optTargets opts)
  case (optOutput opts, optOutDir opts) of
    (Just _, Just _) -> usage "at most one of -o FILE and --out-dir DIR"
    (Just _, _) | nTargets /= 1 -> usage "-o FILE needs exactly one --target"
    (Nothing, Nothing) -> usage "one of -o FILE (single --target) or --out-dir DIR is required"
    _ -> pure ()
  let linkFlags = filter (`elem` ["-link", "-no-link"]) (optRest opts)
  -- See Note [Total last-wins resolution]
  case reverse linkFlags of
    ("-no-link" : _) -> pure ()
    _ -> usage "stg-multi-target requires explicit -no-link"
  when ("-fno-code" `elem` optRest opts) $
    usage "stg-multi-target is incompatible with -fno-code"
  -- Development builds carry no installed libdir shim (the old
  -- @GhcJvm.Frontend.Paths@ committed value was @Nothing@), so the
  -- caller must pass @--ghc-libdir@ explicitly.
  libdir <- maybe (usage "--ghc-libdir is required for a development build") pure (optLibdir opts)
  let isoRoot = case (optOutDir opts, optOutput opts, optBmstgOut opts) of
        (Just dir, _, _) -> dir
        (_, Just file, _) -> file ++ "-artifacts"
        (_, _, Just dir) -> dir
        _ -> "stg-multi-target-artifacts"
      pipelineOpts =
        PipelineOpts
          { poEntry = optEntry opts
          , poTargets = optTargets opts
          , poOptMstg = optMstgOpt opts
          , poLint = optLint opts
          }
  pending <- newIORef []
  failures <- newIORef []
  (ok, _) <- G.runGhc (Just libdir) $ do
    env0 <- getSession
    df0 <- G.getSessionDynFlags
    let allowedBackend = backendName (backend df0)
    (df1, files, _warns) <- G.parseDynamicFlags (hsc_logger env0) df0 (map noLoc (optRest opts))
    let refused = refusedFlags df1
    unless (null refused) $ liftIO (usage ("refused flags: " ++ unwords refused))
    let refusedBackend = refusedTargetBackend allowedBackend df1
    unless (null refusedBackend) $ liftIO (usage ("refused backend: " ++ unwords refusedBackend))
    -- As ghc/Main.hs does after parsing flags: without this, -dinitial-unique
    -- and -dunique-increment are silently ignored.
    liftIO $ initUniqSupply (initialUnique df1) (uniqueIncrement df1)
    dfIsolated <- liftIO (isolateArtifacts isoRoot df1)
    _ <- G.setSessionDynFlags (gopt_set dfIsolated Opt_ForceRecomp)
    let optArg = case reverse (filter isOptArg (optRest opts)) of
          (o : _) -> o
          [] -> "-O0"
    forM_ (maybeToList (optOutDir opts) ++ maybeToList (optBmstgOut opts)) $ \dir ->
      liftIO (createDirectoryIfMissing True dir)
    missing <- liftIO (filterM (fmap not . doesFileExist) (filter looksFileish (map unLoc files)))
    unless (null missing) $ liftIO (usage ("missing input files: " ++ unwords missing))
    targets <- mapM (\f -> G.guessTarget (unLoc f) Nothing Nothing) files
    G.setTargets targets
    -- Pre-depanal boundary: pragma flags are applied by T_FileArgs before
    -- CPP/HsPp, so refuse there, before any pragma-driven preprocessing write.
    installArtifactPhaseHook allowedBackend isoRoot
    -- An OPTIONS_GHC pragma sets a refused flag in its module's own flags,
    -- which the command line never shows. A module that does not parse is
    -- left to the 'load'' error path below, which reports it.
    --
    -- Single dependency-analysis pass: 'G.depanalE' with diagnostics enabled
    -- runs the downsweep once; 'Make.load'' below compiles that graph
    -- directly instead of 'G.load' re-running the whole downsweep.
    messager <- batchMessager
    (depErrs, graph) <- G.depanalE mkUnknownDiagnostic (Just messager) [] False
    let graph0 = if isEmptyMessages depErrs then Just graph else Nothing
        -- Home file summaries indexed by module for the codegen hook:
        -- one 'Map' lookup per compiled module instead of a linear graph scan.
        summaryIndex =
          groupSummaries [ms | ms <- mgModSummaries graph, ms_hsc_src ms == HsSrcFile]
    forM_ (maybe [] mgModSummaries graph0) $ \ms -> do
      let refusedHere = refusedFlags (ms_hspp_opts ms)
      unless (null refusedHere) $
        liftIO (usage (moduleNameString (ms_mod_name ms) ++ ": refused flags: " ++ unwords refusedHere))
      let refusedBackendHere = refusedTargetBackend allowedBackend (ms_hspp_opts ms)
      unless (null refusedBackendHere) $
        liftIO (usage (moduleNameString (ms_mod_name ms) ++ ": refused backend: " ++ unwords refusedBackendHere))
      let refusedPathsHere = refusedArtifactPaths isoRoot (ms_hspp_opts ms)
      unless (null refusedPathsHere) $
        liftIO (usage (moduleNameString (ms_mod_name ms) ++ ": refused paths: " ++ unwords refusedPathsHere))
    -- The codegen hook reads the same graph 'load'' compiles, so it
    -- is installed after dependency analysis with the summary index.
    installHook opts optArg summaryIndex pending failures
    res <- Make.load' Make.noIfaceCache G.LoadAllTargets mkUnknownDiagnostic (Just messager) graph
    unless (isEmptyMessages depErrs) (throwErrors (GhcDriverMessage <$> depErrs))
    -- The linked multi-target artifacts are completed and written here,
    -- after the whole batch compiled: one atomic write per artifact.
    when (G.succeeded res) $ do
      hug <- hsc_HUG <$> getSession
      held <- liftIO (readIORef pending)
      let mods = [mm | (_, _, _, mm) <- reverse held]
      case compileModulesToTargets pipelineOpts mods of
        Left err -> liftIO (modifyIORef' failures (("link", [err]) :))
        Right arts -> liftIO $ do
          let entryMod = findEntryModule (optEntry opts) (reverse held)
          ownHash <- case entryMod of
            Nothing -> pure Nothing
            Just m -> hashOf hug m
          depHashLists <- mapM (moduleDeps hug) (reverse held)
          let deps = nubSort (concat depHashLists)
          forM_ arts $ \art -> do
            let completed = case ownHash of
                  Nothing -> taModule art
                  Just h -> addIface (taModule art) h deps
                artCompleted = art {taModule = completed}
            writeArtifact opts artCompleted
            case optBmstgOut opts of
              Nothing -> pure ()
              Just dir ->
                writeBytes
                  (dir </> optStem opts ++ "." ++ targetName (taTarget art) ++ ".bmstg")
                  (freezeBinary completed)
    finalGraph <- G.getModuleGraph
    pure (res, map (moduleNameString . ms_mod_name) (mgModSummaries finalGraph))
  unless (G.succeeded ok) (exitWith (ExitFailure 1))
  fails <- readIORef failures
  forM_ (reverse fails) $ \(m, msgs) -> forM_ msgs $ \msg -> hPutStrLn stderr ("ghc-stg-multi-target: " ++ m ++ ": " ++ msg)
  when (not (null fails)) (exitWith (ExitFailure 3))
  hPutStrLn stderr ("ghc-stg-multi-target: wrote " ++ show (length (optTargets opts)) ++ " target(s): " ++ unwords (map targetName (optTargets opts)))

-- | The home module defining the entry binder (first one in batch order).
findEntryModule :: String -> [(String, Module, [Module], MstgModule)] -> Maybe Module
findEntryModule entry held =
  case [this | (_, this, _, mm) <- held, any ((== entry) . miName . binderIdent) (topBinders mm)] of
    (m : _) -> Just m
    [] -> Nothing
  where
    topBinders mm = [b | item <- mstgItems mm, MstgBind b _ <- bindsOf item]
    bindsOf (MBindGroup _ binds) = binds
    bindsOf (MStringItem _ _) = []

-- | Hashed home imports of one compiled module (for the @interface@ header).
moduleDeps :: HomeUnitGraph -> (String, Module, [Module], MstgModule) -> IO [(String, String)]
moduleDeps hug (_, _, imports, _) =
  concat <$> mapM (\m -> maybe [] (\h -> [(moduleNameString (moduleName m), h)]) <$> hashOf hug m) imports

-- | Write one artifact: single-target mode writes @-o FILE@; multi-target
-- mode writes @--out-dir\/<stem><suffix>@.
writeArtifact :: Opts -> TargetArtifact -> IO ()
writeArtifact opts art = case optOutput opts of
  Just file -> writeBytes file (taBytes art)
  Nothing -> case optOutDir opts of
    Just dir -> writeBytes (dir </> optStem opts ++ targetSuffix (taTarget art)) (taBytes art)
    Nothing -> hPutStrLn stderr "ghc-stg-multi-target: no output destination"

-- | A home module's ABI hash, as 32 lowercase hexadecimal digits; Nothing
-- for a module that is not in the home unit graph.
hashOf :: HomeUnitGraph -> Module -> IO (Maybe String)
hashOf hug m = fmap (show . mi_mod_hash . hm_iface) <$> lookupHugByModule m hug

-- | The post-load document completion (spec V2.7, mirroring
-- @ghc-jvm-frontend@): prepend the @interface@ header. 'render' sorts keys,
-- so the reader observes it between @format@ and @opt@.
addIface :: MstgModule -> String -> [(String, String)] -> MstgModule
addIface mm h deps = mm {mstgHeader = before ++ [("interface", ifaceVal)] ++ after}
  where
    ifaceVal =
      JObj
        [ ("hash", JStr h)
        , ("imports", JArr [JObj [("hash", JStr dh), ("module", JStr dm)] | (dm, dh) <- deps])
        ]
    (before, after) = span ((< "interface") . fst) (mstgHeader mm)

-- | @-O@, @-O0@, @-O1@, @-O2@: the arguments that select an optimisation level.
isOptArg :: String -> Bool
isOptArg a = a == "-O" || (take 2 a == "-O" && all (`elem` ['0' .. '9']) (drop 2 a) && length a > 2)

-- | A leftover target that names a file (rather than a module): it must exist.
looksFileish :: String -> Bool
looksFileish f = "/" `isInfixOf` f || any (`isSuffixOf` f) [".hs", ".lhs", ".hsig", ".hs-boot"]

nubSort :: Ord a => [a] -> [a]
nubSort = concatMap (take 1) . group . sort

-- | Group summaries by module in one strict left fold: per-module
-- cons plus a single 'reverse' reproduces @Map.fromListWith
-- (flip (++))@ output exactly in @O(N log N)@ total.
-- See Note [B3 PkgCas Slices Perf].
groupSummaries :: [ModSummary] -> Map.Map Module [ModSummary]
groupSummaries summaries =
  Map.map reverse (insertMany Map.empty summaries)
  where
    -- Explicit strict tail recursion (was a strict left fold):
    -- seq-forced accumulator, byte-identical grouping.
    insertMany acc [] = acc
    insertMany acc (ms : rest) =
      let acc' = insertOne acc ms
       in acc' `seq` insertMany acc' rest
    insertOne acc ms =
      Map.insert (ms_mod ms) (ms : Map.findWithDefault [] (ms_mod ms) acc) acc

-- | Every general flag that is on, by GHC's Show name, sorted.
-- GeneralFlag has Show and Enum but no Ord in the pinned GHC: sort by name.
generalFlagsOn :: DynFlags -> [String]
generalFlagsOn df = nubSort [show f | f <- [toEnum 0 ..], gopt f df]

-- | The module's LFInfo derived from the actual post-STG bindings using the
-- pinned pure STG-to-Cmm helpers, exactly like the @--jstg-only@ route. Cmm
-- lowering is still skipped, so CAF/SRT/IPE facts remain conservative.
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
