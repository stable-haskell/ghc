-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PackageImports #-}

-- | ghc-stg-to-mstg: the pinned-GHC STG to MSTG 3.0 export driver.
--
-- Usage:
--
-- > ghc-stg-to-mstg [--ghc-libdir DIR] [--mstg-out DIR] [--bmstg-out DIR]
-- >   [-ddump-mstg-core] [--opt-mstg] [--dmstg-lint | --no-dmstg-lint]
-- >   [--verify-commute] [--target jvm25|clr10|llvm-phaseB|wasmgc]
-- >   GHC-FLAGS... FILES...
--
-- It drives the pinned GHC 9.14 over the sources through the same
-- Parse->Rename->Typecheck->Desugar->SimplCore->CorePrep->CoreToStg->stg2stg
-- (unarise) pipeline as @ghc-jvm-frontend@, capturing the codegen-input STG
-- with an @stgToCmmHook@ that calls @StgToMstg.exportMstgModule@ directly in
-- memory on the hook's @(tycons, binds)@ plus module\/opt\/optFlags metadata
-- and returns empty Cmm (the @--jstg-only@ route: no @codeGen@, only
-- @stgLFInfos@-or-empty @ModuleLFInfos@). All GHC file artifacts are isolated
-- to scratch dirs under the output dir, exactly like the @--jstg-only@ route.
--
-- Per module: @-dmstg-lint@ (default on) runs @lintModule@ on the direct
-- output (fail-closed); @--opt-mstg@ runs @runMstgPipeline@ with the default
-- pipeline in memory; @-ddump-mstg-core@ prints the module's @MstgModule@
-- via @show@ to stderr; @--verify-commute@ additionally runs
-- @GhcJvm.Frontend.Export.exportModule@ on the same hook inputs and checks
-- the render->parse->normalize->read->lift bridge round trip equals the
-- direct @MstgModule@. It writes @DIR/<Module>.mstg@ (@freezeText@ bytes)
-- and @DIR/<Module>.bmstg@ (@freezeBinary@ bytes) atomically (tmp+rename).
--
-- Exit status: 0 success; 1 compilation failed; 2 usage error, refused flag
-- or missing input file; 3 a module failed to lint, optimize, commute or
-- serialize. Haskell+GHC API+file IO only: no subprocesses.
module Main (main) where

import Control.Monad (filterM, forM_, unless, when)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (intercalate, isInfixOf, isSuffixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing, maybeToList)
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
import GHC.Types.Var.Set (dVarSetElems)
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

import GhcJvm.Frontend.Export (ExportInput (..), exportModule)
import qualified GhcJvm.Frontend.Json as FJ
import qualified GhcJvm.Frontend.Paths as Paths
import Jstg.Ast (bootArchiveAstEnvelope, readAstDocWithEnvelope)
import Jstg.Json (JVal (..), parseJson)
import MstgAst
  ( MstgAlt (..)
  , MstgAltCon (..)
  , MstgArg (..)
  , MstgBind (..)
  , MstgBinder (..)
  , MstgExpr (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgModule (..)
  , MstgRhs (..)
  , TargetProfile
  , targetProfileFor
  )
import MstgBridge (fromJstgDoc)
import MstgCodec (freezeBinary, freezeText)
import MstgLint (LintError (..), lintModule)
import MstgOpt (MstgOptEnv (..), defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgTotal (lastMay, parseNatBounded, zipExactOrRemainder)
import StgToMstg (StgInput (..), demandInfoKey, exportMstgModule)

driverVersion :: String
driverVersion = "ghc-stg-to-mstg 0.1"

-- | Supported @--target@ ids (anything else is a usage error; 'MstgAst'
-- would silently fall back to the JVM profile, which must not happen here).
validTargets :: [String]
validTargets = ["jvm25", "clr10", "llvm-phaseB", "wasmgc"]

data Opts = Opts
  { optLibdir :: Maybe FilePath
  , optMstgOut :: Maybe FilePath
  , optBmstgOut :: Maybe FilePath
  , optDump :: Bool
  , optMstgOpt :: Bool
  , optLint :: Bool
  , optVerify :: Bool
  , optTarget :: String
  , optRest :: [String]
  }

parseOpts :: [String] -> Either String Opts
parseOpts = go (Opts Nothing Nothing Nothing False False True False "jvm25" [])
  where
    go o = \case
      [] -> Right o {optRest = reverse (optRest o)}
      "--ghc-libdir" : d : xs -> go o {optLibdir = Just d} xs
      "--mstg-out" : d : xs -> go o {optMstgOut = Just d} xs
      "--bmstg-out" : d : xs -> go o {optBmstgOut = Just d} xs
      "--target" : t : xs
        | t `elem` validTargets -> go o {optTarget = t} xs
        | otherwise -> Left ("unknown --target: " ++ t ++ " (want jvm25|clr10|llvm-phaseB|wasmgc)")
      "-ddump-mstg-core" : xs -> go o {optDump = True} xs
      "--opt-mstg" : xs -> go o {optMstgOpt = True} xs
      "--dmstg-lint" : xs -> go o {optLint = True} xs
      "--no-dmstg-lint" : xs -> go o {optLint = False} xs
      "--verify-commute" : xs -> go o {optVerify = True} xs
      [flag] | flag `elem` ["--ghc-libdir", "--mstg-out", "--bmstg-out", "--target"] -> Left (flag ++ " needs an argument")
      x : xs -> go o {optRest = x : optRest o} xs

usage :: String -> IO a
usage msg = do
  hPutStrLn stderr ("ghc-stg-to-mstg: " ++ msg)
  hPutStrLn stderr "usage: ghc-stg-to-mstg [--ghc-libdir DIR] [--mstg-out DIR] [--bmstg-out DIR]"
  hPutStrLn stderr "       [-ddump-mstg-core] [--opt-mstg] [--dmstg-lint | --no-dmstg-lint]"
  hPutStrLn stderr "       [--verify-commute] [--target jvm25|clr10|llvm-phaseB|wasmgc]"
  hPutStrLn stderr "       GHC-FLAGS... FILES..."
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
    , ["stg-to-mstg requires effective -no-link" | not (isNoLink (ghcLink df))]
    , ["-dcmm-lint is unsupported" | gopt Opt_DoCmmLinting df]
    , ["home-module Template Haskell/QuasiQuotes are unsupported"
      | xopt LangExt.TemplateHaskell df || xopt LangExt.QuasiQuotes df]
    , ["-fbyte-code-and-object-code is unsupported"
      | gopt Opt_ByteCodeAndObjectCode df]
    , ["stg-to-mstg refuses byte-code interpreter backend (effective -fbyte-code)"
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
      Just ParMakeNumProcessors -> True
      Just (ParMakeSemaphore _) -> True

-- | Effective-backend boundary: the literal @-fno-code@ argv guard misses
-- pragma and effective settings, so any effective backend other than the
-- oracle default object backend captured before user flags is refused loudly.
refusedTargetBackend :: BackendName -> DynFlags -> [String]
refusedTargetBackend allowed df =
  case backendName (backend df) of
    name
      | name == allowed -> []
      | name == NoBackend ->
          ["stg-to-mstg refuses effective no-code backend (effective -fno-code)"]
      | name == Interpreter ->
          ["stg-to-mstg refuses byte-code interpreter backend (effective -fbyte-code)"]
      | otherwise ->
          [ "stg-to-mstg refuses effective backend "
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
-- tmpdir/keep/backend writes can never precede refusal.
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

-- | JSTG 2.3-draft to 2.2-draft normalization for the commute check: the
-- pinned reader only admits 2.2, so the top-level version, the profile ABI
-- and the per-@binds[]@ 2.3 advisory facts (@tag_sig@, @cpr@, @one_shot@,
-- @strictness@) are rewritten or dropped. Structurally fail-open: anything
-- that does not match is left alone for the decoder to judge.
normalizeCommuted :: JVal -> JVal
normalizeCommuted = walk
  where
    walk (JObj kvs) = dropAdvisory (JObj (map (fmap walk) kvs))
    walk (JArr vs) = JArr (map walk vs)
    walk v = v
    -- Any @binds[]@ entry (top-level or nested in a @let@) drops the 2.3
    -- advisory facts; the reader admits exactly @binder@+@rhs@ there, so
    -- they are unobservable through @fromJstgDoc@ at any depth.
    dropAdvisory (JObj bfs)
      | any ((== "binder") . fst) bfs && any ((== "rhs") . fst) bfs =
          JObj [normField kv | kv@(k, _) <- bfs, k `notElem` ["tag_sig", "cpr", "one_shot", "strictness"]]
      | otherwise = JObj (map normField bfs)
    dropAdvisory v = v
    normField ("version", JStr "2.3-draft") = ("version", JStr "2.2-draft")
    normField ("jstg_abi", JStr "jstg-2.3-draft") = ("jstg_abi", JStr "jstg-2.2-draft")
    normField (k, v) = (k, v)

-- | The commute check: @Export.exportModule@ on the same hook inputs, mapped
-- through render->parse->normalize->read->lift, must equal the direct module
-- modulo the documented local-identity canonicalization on both sides
-- (see Note [Module-wide local identities]).
-- Both sides carry the post-load @interface@ header (ABI hash plus sorted
-- home imports, exactly as @ghc-jvm-frontend@ completes its documents after
-- 'Make.load''): the reader requires the key, so the comparison would be
-- vacuous without it.
verifyCommute :: TargetProfile -> ExportInput -> MstgModule -> String -> [(String, String)] -> Either String ()
verifyCommute profile einput direct ownHash deps =
  case exportModule einput of
    Left msgs -> Left ("commute export failed: " ++ intercalate "; " msgs)
    Right doc -> case parseJson (FJ.render (withInterfaceF ownHash sortedDeps doc)) of
      Left err -> Left ("commute parse failed: " ++ err)
      Right val ->
        case readAstDocWithEnvelope bootArchiveAstEnvelope (normalizeCommuted val) of
          Left err -> Left ("commute read failed: " ++ err)
          Right ast -> case fromJstgDoc profile ast of
            Left err -> Left ("commute lift failed: " ++ err)
            Right back
              | renameLocalsModule back == renameLocalsModule (addIface (stripDemandFacts direct) ownHash sortedDeps) -> Right ()
              | otherwise ->
                  Left "commute mismatch: bridge module differs from direct module"
  where
    sortedDeps = nubSort deps

-- | Drop the MSTG-native @demandInfoKey@ advisory facts before the
-- commute comparison. The JSON path cannot carry them: the reader
-- admits exactly @binder@+@rhs@ per binding and @fromJstgDoc@
-- extracts only the four legacy header keys into @mstgAdvisory@, so
-- no bridge module can reproduce these facts. Everything the JSON
-- path can express is still compared exactly; the demand facts
-- themselves are verified by the codec round-trip (they ride in the
-- module's advisory section) and by
-- @tests\/foundation\/test_perf_w282_stg_to_mstg_demand_info_triad.py@.
-- See Note [Demand-Info Advisory Facts] in @StgToMstg@.
stripDemandFacts :: MstgModule -> MstgModule
stripDemandFacts mm = mm {mstgAdvisory = filter ((/= demandInfoKey) . fst) (mstgAdvisory mm)}

-- Note [Module-wide local identities]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'StgToMstg.allocLocal' (and the JSON oracle it ports) numbers local
-- binders with a counter that resets at every top-level binder, so a
-- local name reused across top-level binders with different
-- representations (the unarised unboxed-sum tag binders @cst_sum@:
-- @Word#@ in a constructor arm, @Int#@ in a consumer; case binders
-- named @wild@; CAF saturation thunks) mints module-identical local
-- identities carrying disagreeing reps, which '-dmstg-lint' rightly
-- refuses as binder rep drift. The identities themselves are only
-- ever scoped inside one top-level item, so this driver canonicalizes
-- them before linting, optimizing and writing: 'renameLocalsModule'
-- re-numbers every local binder with a counter that continues across
-- the whole module, in binder pre-order, rewriting uses through the
-- per-item binder map. Top-level and global identities (unit-qualified)
-- are untouched, so exports, constructors and advisory facts are
-- byte-identical. The function is idempotent, and 'verifyCommute'
-- applies it to the bridge module as well, so the commute check stays
-- exact modulo this documented local renaming -- every other field,
-- including every representation, is still compared literally.

-- | Rename state for 'renameLocalsModule': per-name counters plus the
-- current top-level item's old-to-new local identity map.
type RenState = (Map.Map (String, String, Maybe String) Int, Map.Map MstgIdent MstgIdent)

newtype Ren a = Ren {runRen :: RenState -> (a, RenState)}

instance Functor Ren where
  fmap f (Ren g) = Ren $ \s -> let (a, s') = g s in (f a, s')

instance Applicative Ren where
  pure a = Ren $ \s -> (a, s)
  Ren f <*> Ren g = Ren $ \s -> let (h, s1) = f s; (a, s2) = g s1 in (h a, s2)

instance Monad Ren where
  Ren g >>= k = Ren $ \s -> let (a, s') = g s in runRen (k a) s'

-- Note [Scoped renamer registrations]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The renamer's old-to-new map is lexically scoped: 'withSavedRenMap'
-- snapshots it around closure formals, a case binder with its
-- alternatives, each alternative's binders, each @let@ group with
-- its body, the @MTmcLoop@ hole (over its input, nil node and function
-- identities), and the @MSimdCountedLoop@ index (over its body only),
-- restoring it on exit (counters keep advancing, see
-- Note [Module-wide local identities]). Previously registrations
-- leaked into sibling scopes: harmless while 'StgToMstg.allocLocal'
-- keeps old identities unique within a top-level item, but a single
-- reused old identity -- a shadowing case binder @wild@, an
-- alternative binder re-registering the case binder's identity, a
-- join formal reused by a nested join -- would silently retarget
-- later uses in sibling scopes to the wrong fresh identity. Scoping
-- makes the invariant local: a use resolves only through binders
-- lexically enclosing it. Output is unchanged whenever the old
-- identities were already unique per item, which 'StgToMstg'
-- guarantees today.

-- | Canonicalize local identities to module-wide uniqueness (see
-- Note [Module-wide local identities]). Total: a use whose binder was
-- never registered (not producible by 'StgToMstg') is left unchanged
-- for the linter to refuse, never a partial escape.
renameLocalsModule :: MstgModule -> MstgModule
renameLocalsModule mm = mm {mstgItems = fst (runRen (mapM renItem (mstgItems mm)) (Map.empty, Map.empty))}
  where
    getsRen f = Ren $ \s -> (f s, s)
    modifyRen f = Ren $ \s -> ((), f s)
    isLocalIdent i = case (miUnit i, miModule i, miOrdinal i) of
      (Nothing, Nothing, Just _) -> True
      _ -> False
    registerIdent i
      | isLocalIdent i = do
          let k = (miNamespace i, miName i, miParent i)
          n <- getsRen (Map.findWithDefault 0 k . fst)
          let fresh = i {miOrdinal = Just (fromIntegral n)}
          modifyRen $ \(cs, m) -> (Map.insert k (n + 1) cs, Map.insert i fresh m)
          pure fresh
      | otherwise = pure i
    useIdent i
      | isLocalIdent i = do
          m <- getsRen snd
          pure (Map.findWithDefault i i m)
      | otherwise = pure i
    binderRenamed b = do
      i <- registerIdent (binderIdent b)
      pure b {binderIdent = i}
    -- See Note [Scoped renamer registrations]: run a lexically scoped
    -- renaming (closure formals, a case binder with its alternatives, a
    -- @let@ group with its body), restoring the old-to-new map on exit.
    -- The per-name counters are deliberately not restored: module-wide
    -- uniqueness is the whole point of the canonicalization.
    withSavedRenMap m = do
      saved <- getsRen snd
      a <- m
      modifyRen $ \(cs, _) -> (cs, saved)
      pure a
    renItem item = do
      modifyRen $ \(cs, _) -> (cs, Map.empty)
      case item of
        MBindGroup isRec binds -> MBindGroup isRec <$> bindsRenamed binds
        MStringItem binder hex -> do
          binder' <- binderRenamed binder
          pure (MStringItem binder' hex)
    bindsRenamed binds = do
      ids <- mapM (\(MstgBind b _) -> registerIdent (binderIdent b)) binds
      -- See Note [Non-truncating exact pairing] in "MstgTotal": 'ids'
      -- comes from mapping over 'binds' itself, so the lengths agree by
      -- construction and both remainders are empty on every reachable
      -- input. The pure renamer has no failure channel, so instead of
      -- the historical truncating 'zip' fallback, any unpaired bind
      -- (unreachable today) is renamed in its RHS and kept with its
      -- original binder: no binding is ever silently dropped, and the
      -- linter refuses the result downstream if it is malformed.
      let (pairs, leftBinds, _leftIds) = zipExactOrRemainder binds ids
      paired <-
        mapM
          (\(MstgBind b r, i) -> do
              r' <- rhsRenamed r
              pure (MstgBind b {binderIdent = i} r'))
          pairs
      leftovers <-
        mapM
          (\(MstgBind b r) -> do
              r' <- rhsRenamed r
              pure (MstgBind b r'))
          leftBinds
      pure (paired ++ leftovers)
    rhsRenamed = \case
      MClosure u c free args body reps dead -> do
        free' <- mapM useIdent free
        (args', body') <- withSavedRenMap $ do
          args' <- mapM binderRenamed args
          body' <- exprRenamed body
          pure (args', body')
        pure (MClosure u c free' args' body' reps dead)
      MConRhs c con as ticks -> do
        con' <- useIdent con
        as' <- mapM argRenamed as
        pure (MConRhs c con' as' ticks)
      MThunk e -> MThunk <$> exprRenamed e
      MSingleEntry e -> MSingleEntry <$> exprRenamed e
      MSelector n con a -> do
        con' <- useIdent con
        a' <- argRenamed a
        pure (MSelector n con' a')
    argRenamed = \case
      MVarArg v -> MVarArg <$> useIdent v
      MLitArg l -> pure (MLitArg l)
    altConRenamed = \case
      MDefaultAlt -> pure MDefaultAlt
      MDataAlt c -> MDataAlt <$> useIdent c
      MLitAlt l -> pure (MLitAlt l)
    altRenamed (MstgAlt con bs r) = do
      con' <- altConRenamed con
      (bs', r') <- withSavedRenMap $ do
        bs' <- mapM binderRenamed bs
        r' <- exprRenamed r
        pure (bs', r')
      pure (MstgAlt con' bs' r')
    exprRenamed = \case
      MApp f as -> do f' <- useIdent f; as' <- mapM argRenamed as; pure (MApp f' as')
      MVar v -> MVar <$> useIdent v
      MLit l -> pure (MLit l)
      MCon c as -> do c' <- useIdent c; as' <- mapM argRenamed as; pure (MCon c' as')
      MOp op as reps tc -> do
        as' <- mapM argRenamed as
        tc' <- traverse useIdent tc
        pure (MOp op as' reps tc')
      MCase scrut binder at alts -> do
        scrut' <- exprRenamed scrut
        (binder', alts') <- withSavedRenMap $ do
          binder' <- binderRenamed binder
          alts' <- mapM altRenamed alts
          pure (binder', alts')
        pure (MCase scrut' binder' at alts')
      MLet isRec binds body -> do
        (binds', body') <- withSavedRenMap $ do
          binds' <- bindsRenamed binds
          body' <- exprRenamed body
          pure (binds', body')
        pure (MLet isRec binds' body')
      MLetNoEscape isRec binds body -> do
        (binds', body') <- withSavedRenMap $ do
          binds' <- bindsRenamed binds
          body' <- exprRenamed body
          pure (binds', body')
        pure (MLetNoEscape isRec binds' body')
      MTick t e -> MTick t <$> exprRenamed e
      MDirectCall f as reps -> do f' <- useIdent f; as' <- mapM argRenamed as; pure (MDirectCall f' as' reps)
      MPureRecCall f as n reps -> do f' <- useIdent f; as' <- mapM argRenamed as; pure (MPureRecCall f' as' n reps)
      MUnboxedReturn f as -> do f' <- useIdent f; as' <- mapM argRenamed as; pure (MUnboxedReturn f' as')
      MAllocCon pm c as -> do c' <- useIdent c; as' <- mapM argRenamed as; pure (MAllocCon pm c' as')
      MAllocSelector n c a -> do c' <- useIdent c; a' <- argRenamed a; pure (MAllocSelector n c' a')
      MSpeculativeEval n f fb -> do f' <- exprRenamed f; fb' <- exprRenamed fb; pure (MSpeculativeEval n f' fb')
      MRegionVirtualCon c as -> do c' <- useIdent c; as' <- mapM argRenamed as; pure (MRegionVirtualCon c' as')
      -- See Note [Scoped renamer registrations]: the loop hole bounds
      -- 'input', 'nil' and the three function identities (the
      -- 'freeVarsExprSet' scope in "MstgAst"), so its registration is
      -- scoped to the loop node and restored on exit. Previously it
      -- leaked into sibling scopes, retargeting later uses of a reused
      -- old identity to the hole's fresh identity.
      MTmcLoop hole input nil a b c -> do
        (hole', input', nil', a', b', c') <- withSavedRenMap $ do
          hole' <- binderRenamed hole
          input' <- argRenamed input
          nil' <- exprRenamed nil
          a' <- useIdent a
          b' <- useIdent b
          c' <- useIdent c
          pure (hole', input', nil', a', b', c')
        pure (MTmcLoop hole' input' nil' a' b' c')
      MManagedSlice a b c -> do
        a' <- argRenamed a
        b' <- argRenamed b
        c' <- argRenamed c
        pure (MManagedSlice a' b' c')
      -- See Note [Scoped renamer registrations]: the counted-loop index
      -- bounds 'body' only ('bound' is renamed outside its scope), so
      -- its registration is scoped likewise and restored on exit.
      MSimdCountedLoop n idx bound body -> do
        bound' <- argRenamed bound
        (idx', body') <- withSavedRenMap $ do
          idx' <- binderRenamed idx
          body' <- exprRenamed body
          pure (idx', body')
        pure (MSimdCountedLoop n idx' bound' body')
      MMakeHaskellWeak k v fin -> do
        k' <- argRenamed k
        v' <- argRenamed v
        fin' <- traverse argRenamed fin
        pure (MMakeHaskellWeak k' v' fin')
      MChargeBytes n e -> MChargeBytes n <$> exprRenamed e

-- | The post-load document completion (spec V2.7, mirroring
-- @ghc-jvm-frontend@): prepend the @interface@ header. 'render' sorts keys,
-- so the reader observes it between @format@ and @opt@.
withInterfaceF :: String -> [(String, String)] -> FJ.J -> FJ.J
withInterfaceF h deps (FJ.JObj kvs) =
  FJ.JObj
    ( ( "interface"
      , FJ.obj
          [ ("hash", FJ.JStr h)
          , ("imports", FJ.JArr [FJ.obj [("hash", FJ.JStr dh), ("module", FJ.JStr dm)] | (dm, dh) <- deps])
          ]
      )
        : kvs
    )
withInterfaceF _ _ other = other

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
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Applies to the @-link@/@-no-link@ and @-O<n>@ flag resolution here:
-- the final element wins, an absent @-O@ defaults to @-O0@, and an
-- absent or trailing @-link@ is refused with the canonical diagnostic.
-- Partial list indexing is banned (INV-QUAL-004) because its
-- emptiness/bounds preconditions live in a distant guard that a later
-- edit can silently detach. Every site is resolved by pattern matching
-- on the reversed list (final element decides) with an explicit
-- empty/out-of-range arm, so the failure mode is the documented
-- diagnostic or default, never a Prelude empty-list error.
-- Behaviour is unchanged on every previously reachable input.
--
-- Note [B3 StgToMstgDriver Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 133 keeps driver-side aggregation linear:
--
-- * 'nubSort' builds a 'Set' once ('Set.toAscList . Set.fromList':
--   O(N log N), sorted and deduplicated in one construction)
--   instead of @sort@ plus @group@ plus @concatMap (take 1)@ over
--   intermediate group lists.
-- * 'addIface' inserts the @interface@ header in one traversal
--   ('insertIface') instead of a 'span' pass plus a @(++)@
--   re-copy of the leading segment. Insertion position (before the
--   first key @>= "interface"@) is unchanged.
-- * 'isOptArg' pattern-matches the @-O@ spelling and delegates the
--   digit suffix to the total bounded parser ("MstgTotal"), one pass.
-- * Fixed flag\/target tables stay direct comparisons (O(1)
--   constants); 'summaryIndex' keeps 'Map.fromListWith' (duplicate
--   module keys do not occur in one dependency graph, so each
--   insert is O(log N)).
--
-- No new flags, no benchmark-specific behavior: dependency order,
-- headers, and written artifacts are byte-identical to the pre-B3
-- implementation.

-- | The direct-side post-load completion: insert the @interface@ header
-- value (reader 'JVal' form) into the sorted header between @format@ and
-- @opt@, mirroring 'withInterfaceF' through render->parse. One
-- traversal, no segment re-copy.
addIface :: MstgModule -> String -> [(String, String)] -> MstgModule
addIface mm h deps = mm {mstgHeader = insertIface (mstgHeader mm)}
  where
    ifaceVal =
      JObj
        [ ("hash", JStr h)
        , ("imports", JArr [JObj [("hash", JStr dh), ("module", JStr dm)] | (dm, dh) <- deps])
        ]
    insertIface [] = [("interface", ifaceVal)]
    insertIface (kv@(k, _) : rest)
      | k < "interface" = kv : insertIface rest
      | otherwise = ("interface", ifaceVal) : kv : rest

-- | A home module's ABI hash, as 32 lowercase hexadecimal digits; Nothing
-- for a module that is not in the home unit graph.
hashOf :: HomeUnitGraph -> Module -> IO (Maybe String)
hashOf hug m = fmap (show . mi_mod_hash . hm_iface) <$> lookupHugByModule m hug

fmtLint :: LintError -> String
fmtLint err = "[" ++ lintScope err ++ "] " ++ lintMessage err

installHook :: TargetProfile -> Opts -> String -> Map.Map Module [ModSummary] -> IORef [(String, Module, [Module], ExportInput, MstgModule, MstgModule)] -> IORef [(String, [String])] -> G.Ghc ()
installHook profile opts optArg summaryIndex pending failures =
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
          einput =
            ExportInput
              { eiModule = this
              , eiOpt = optArg
              , eiOptFlags = flags
              , eiGhcVersion = cProjectVersion
              , eiFrontendVersion = driverVersion
              , eiTyCons = tcs
              , eiBinds = cbs
              }
      case exportMstgModule profile sinput of
        Left msgs -> modifyIORef' failures ((name, msgs) :)
        -- See Note [Module-wide local identities]: canonicalize local
        -- identities before lint, optimize, commute and write.
        Right exported ->
          let direct = renameLocalsModule exported
           in case checkLint direct of
                Left msgs -> modifyIORef' failures ((name, msgs) :)
                Right checked -> case runOpt checked of
                  Left msgs -> modifyIORef' failures ((name, msgs) :)
                  -- Commute verification is deferred to the post-load completion
                  -- below: the @interface@ header only exists after compilation.
                  Right final -> modifyIORef' pending ((name, this, imports, einput, direct, final) :)
    checkLint mm
      | optLint opts = case lintModule mm of
          Left errs -> Left (map (("lint: " ++) . fmtLint) errs)
          Right () -> Right mm
      | otherwise = Right mm
    runOpt mm
      | optMstgOpt opts =
          case runMstgPipeline ((defaultOptEnv profile) {envLint = optLint opts}) defaultPipeline mm of
            Left errs -> Left (map (("opt: " ++) . fmtLint) errs)
            Right mm2 -> Right mm2
      | otherwise = Right mm

writeModule :: FilePath -> String -> BS.ByteString -> IO ()
writeModule dir file bytes = do
  let final = dir </> file
      tmp = final ++ ".tmp"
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
  when (isNothing (optMstgOut opts) && isNothing (optBmstgOut opts) && not (optDump opts)) $
    usage "at least one of --mstg-out, --bmstg-out or -ddump-mstg-core is required"
  let linkFlags = filter (`elem` ["-link", "-no-link"]) (optRest opts)
  -- See Note [Total last-wins resolution]: 'lastMay' decides from the
  -- final element with explicit absent/other arms, never a partial
  -- reverse-index.
  case lastMay linkFlags of
    Just "-no-link" -> pure ()
    Just _ -> usage "stg-to-mstg requires explicit -no-link"
    Nothing -> usage "stg-to-mstg requires explicit -no-link"
  when ("-fno-code" `elem` optRest opts) $
    usage "stg-to-mstg is incompatible with -fno-code"
  libdir <- maybe (usage "--ghc-libdir is required for a development build") pure (maybe Paths.ghcLibdir Just (optLibdir opts))
  let profile = targetProfileFor (optTarget opts)
      isoRoot = case (optMstgOut opts, optBmstgOut opts) of
        (Just dir, _) -> dir
        (_, Just dir) -> dir
        _ -> "stg-to-mstg-artifacts"
  written <- newIORef []
  pending <- newIORef []
  failures <- newIORef []
  (ok, compiled) <- G.runGhc (Just libdir) $ do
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
    -- See Note [Total last-wins resolution]: 'lastMay' over the
    -- recorded @-O@ arguments, with the absent case defaulting to
    -- @-O0@ as an explicit arm.
    let optArg = case lastMay (filter isOptArg (optRest opts)) of
          Just o -> o
          Nothing -> "-O0"
    forM_ (maybeToList (optMstgOut opts) ++ maybeToList (optBmstgOut opts)) $ \dir ->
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
          Map.fromListWith (flip (++))
            [(ms_mod ms, [ms]) | ms <- mgModSummaries graph, ms_hsc_src ms == HsSrcFile]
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
    installHook profile opts optArg summaryIndex pending failures
    res <- Make.load' Make.noIfaceCache G.LoadAllTargets mkUnknownDiagnostic (Just messager) graph
    unless (isEmptyMessages depErrs) (throwErrors (GhcDriverMessage <$> depErrs))
    -- The final MSTG documents are completed and written here, after the
    -- whole batch compiled: one atomic write per requested projection.
    when (G.succeeded res) $ do
      hug <- hsc_HUG <$> getSession
      held <- liftIO (readIORef pending)
      forM_ (reverse held) $ \(name, this, imports, einput, direct, final) -> do
        own <- liftIO (hashOf hug this)
        deps <-
          liftIO $
            concat
              <$> mapM
                (\m -> maybe [] (\h -> [(moduleNameString (moduleName m), h)]) <$> hashOf hug m)
                imports
        case own of
          Nothing -> liftIO (modifyIORef' failures ((name, ["no interface after compilation"]) :))
          Just h -> do
            let sortedDeps = nubSort deps
                finalI = addIface final h sortedDeps
            case (if optVerify opts then verifyCommute profile einput direct h deps else Right ()) of
              Left msg -> liftIO (modifyIORef' failures ((name, [msg]) :))
              Right () -> liftIO $ do
                wroteMstg <- case optMstgOut opts of
                  Just dir -> writeModule dir (name ++ ".mstg") (freezeText finalI) >> pure True
                  Nothing -> pure False
                wroteBmstg <- case optBmstgOut opts of
                  Just dir -> writeModule dir (name ++ ".bmstg") (freezeBinary finalI) >> pure True
                  Nothing -> pure False
                when (optDump opts) (hPutStrLn stderr (show finalI))
                when (wroteMstg || wroteBmstg || optDump opts) (modifyIORef' written (name :))
    finalGraph <- G.getModuleGraph
    pure (res, map (moduleNameString . ms_mod_name) (mgModSummaries finalGraph))
  unless (G.succeeded ok) (exitWith (ExitFailure 1))
  fails <- readIORef failures
  forM_ (reverse fails) $ \(m, msgs) -> forM_ msgs $ \msg -> hPutStrLn stderr ("ghc-stg-to-mstg: " ++ m ++ ": " ++ msg)
  docs <- readIORef written
  let doneSet = Set.fromList docs `Set.union` Set.fromList (map fst fails)
      missing = filter (`Set.notMember` doneSet) compiled
  forM_ missing $ \m -> hPutStrLn stderr ("ghc-stg-to-mstg: " ++ m ++ ": no MSTG module was written")
  when (not (null fails) || not (null missing)) (exitWith (ExitFailure 3))
  hPutStrLn stderr ("ghc-stg-to-mstg: wrote " ++ show (length docs) ++ " modules: " ++ unwords (sort docs))

-- | @-O@, @-O0@, @-O1@, @-O2@: the arguments that select an optimisation level.
-- The @-O<n>@ spelling is decided by the total bounded decimal parser
-- ("MstgTotal.parseNatBounded", See Note [Total hex and decimal
-- decoding] there): a non-empty all-digit suffix whose value fits an
-- 'Int'. Absurd digit strings that overflow 'Int' fail closed here
-- (they are not recorded as the selected optimisation argument; GHC's
-- own flag parsing still judges them downstream). Pattern matching on
-- the spelling replaces the former @take 2@/@drop 2@/@length@ scan.
isOptArg :: String -> Bool
isOptArg "-O" = True
isOptArg ('-' : 'O' : digits) = isJust (parseNatBounded maxBound digits)
isOptArg _ = False

-- | A leftover target that names a file (rather than a module): it must exist.
looksFileish :: String -> Bool
looksFileish f = "/" `isInfixOf` f || any (`isSuffixOf` f) [".hs", ".lhs", ".hsig", ".hs-boot"]

-- | Sorted deduplication in one 'Set' construction (O(N log N)):
-- no intermediate sorted runs or group lists.
nubSort :: Ord a => [a] -> [a]
nubSort = Set.toAscList . Set.fromList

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
  -- See Note [Top-level dynamic closures and CAFs] below: the closure's
  -- captured free variables are passed through exactly as GHC's own
  -- @cmmTopRhs@ does, for thunks (CAFs) and functions alike.
  StgRhsClosure fvs _ update args _ _ ->
    if null args
      then mkLFThunk (idType binder) TopLevel (dVarSetElems fvs) update
      else mkLFReEntrant TopLevel (dVarSetElems fvs) args (mkArgDescr platform args)
  StgRhsCon _ con _ _ _ _ -> mkConLFInfo con

-- Note [Top-level dynamic closures and CAFs]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A top-level closure may capture free variables (a /dynamic/ closure:
-- a CAF thunk or function whose body refers to other top-level
-- binders of its recursive group), and GHC's own @cmmTopRhs@ passes
-- that capture list to 'mkLFReEntrant' / 'mkLFThunk'. This driver
-- previously asserted the list empty and passed @[]@, so any dynamic
-- top-level closure panicked the whole driver through 'assertPpr'
-- inside the codegen hook. The capture list is now threaded through
-- verbatim ('dVarSetElems' in deterministic set order); on the
-- capture-free shape every real module produced before, the list is
-- empty and the derived 'LambdaFormInfo' is unchanged.
