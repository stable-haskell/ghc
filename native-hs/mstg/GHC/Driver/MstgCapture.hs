-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GADTs #-}
-- | Pinned GHC frontend shared by the unified driver and in-tree pipeline.
-- Capture post-unarisation STG before GHC emits native code.
module GHC.Driver.MstgCapture
  ( captureDriverSources
  , captureExecutableSources
  , CaptureMode (..)
  , captureWith
  , runCapture
  ) where

import Control.Exception (SomeException, bracket, fromException, try)
import Control.Monad (filterM, forM_, unless)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (group, intercalate, nub, sort, sortOn, stripPrefix)
import qualified Data.Set as Set
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getTemporaryDirectory, removePathForcibly)
import System.Environment (getProgName)
import System.FilePath ((</>), splitExtension, takeDirectory)
import System.Posix.Temp (mkdtemp)
import MstgAst
  ( MstgAlt (..)
  , MstgArg (..)
  , MstgBinder (..)
  , MstgBind (..)
  , MstgExpr (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgModule (..)
  , MstgOp (..)
  , MstgRhs (..)
  , jvm25Profile
  )
import MstgBridge (renameShadowedLocals)
import MstgLint (LintError, enforceLintBoundary, lintMessage, lintScope)
import StgToMstg (StgInput (..), exportMstgModule)
import qualified GHC as G
import GHC.Data.OsPath (unsafeEncodeUtf)
import GHC.Driver.Config.Finder (initFinderOpts)
import GHC.Driver.Env
  ( hsc_HUE, hsc_all_home_unit_ids, hsc_dflags, hsc_home_unit_maybe, hsc_hooks, hsc_logger
  , hscSetActiveUnitId, mainModIs )
import qualified GHC.Driver.Make as Make
import GHC.Driver.Messager (Messager, batchMsg, batchMultiMsg)
import GHC.Iface.Recomp (CompileReason (MustCompile), RecompileRequired (NeedsRecompile))
import GHC.Driver.Hooks (Hooks (..))
import GHC.Driver.Monad (getSession, modifySession, pushLogHookM)
import GHC.Driver.Pipeline (runPhase)
import GHC.Driver.Pipeline.Phases (PhaseHook (..), TPhase (..))
import GHC.Driver.Session
  ( DynFlags (..)
  , GeneralFlag (..)
  , allNonDeprecatedFlags
  , flagSuggestions
  , gopt
  , gopt_set
  , pgm_L
  )
import GHC.Settings (ToolSettings (toolSettings_pgm_L))
import GHC.Platform (Platform)
import GHC.StgToCmm.Config (stgToCmmOmitIfPragmas, stgToCmmPlatform, stgToCmmThisModule)
import GHC.StgToCmm.Closure (mkConLFInfo, mkLFReEntrant, mkLFStringLit, mkLFThunk)
import GHC.StgToCmm.Layout (mkArgDescr)
import GHC.StgToCmm.Types (LambdaFormInfo (..), ModuleLFInfos)
import GHC.Builtin.Names (ptrTyConKey)
import GHC.Builtin.Types (unitTy)
import GHC.Core.TyCo.Compare (eqType)
import GHC.Core.TyCo.Rep (Type, scaledThing)
import GHC.Types.Basic (TopLevelFlag (TopLevel))
import GHC.Types.Id (Id, idName, idType)
import GHC.Types.ForeignCall (CCallConv (..), CCallTarget (..), CExportSpec (..), Safety (..))
import GHC.Types.Name (isExternalName, nameModule_maybe, nameOccName)
import GHC.Types.Name.Occurrence
  ( OccName
  , fieldOcc_maybe
  , isDataConNameSpace
  , isTcClsNameSpace
  , isTvNameSpace
  , isVarNameSpace
  , occNameSpace
  , occNameString
  )
import GHC.Types.Unique (getUnique, hasKey)
import GHC.Types.Name.Env (mkNameEnv)
import GHC.Types.Name.Reader (GlobalRdrElt)
import GHC.Types.SourceFile (HscSource (..))
import GHC.Types.SrcLoc (getLoc, noLoc, unLoc)
import GHC.Types.Unique.Supply (initUniqSupply)
import GHC.Types.Var.Set (isEmptyDVarSet)
import GHC.Unit.Module (HasModule (..), Module, mkModuleName, moduleName, moduleNameString, moduleUnit)
import GHC.Unit.Types (unitString)
import GHC.Unit.Finder (FinderOpts (..), mkHomeModLocation)
import GHC.Unit.Module.Graph
  ( ModuleGraph, ModuleGraphNode (..), ModuleNodeInfo (ModuleNodeCompile, ModuleNodeFixed)
  , NodeKey (NodeKey_Module)
  , mapMG, mgLookupModule, mgModSummaries, mgNodeUnitId, mgReachable, mgReachableLoop
  , mkNodeKey, moduleNodeInfoHscSource, moduleNodeInfoLocation, moduleNodeInfoModule, msKey )
import GHC.Unit.Module.Location (ModLocation (..), ml_hs_file)
import GHC.Unit.Module.ModSummary
  ( isTemplateHaskellOrQQNonBoot, ms_hsc_src, ms_hspp_opts, ms_location, ms_mod_name )
import GHC.Core.Reduction (Reduction (..))
import GHC.Core.Type (dropForAlls, splitFunTys, splitTyConApp_maybe)
import GHC.Data.Bag (Bag)
import GHC.Data.FastString (unpackFS)
import GHC.Hs.Binds (LHsBinds)
import GHC.Hs.Decls (CImportSpec (..), ForeignDecl (..), ForeignExport (..), ForeignImport (..), LForeignDecl)
import GHC.Hs.Extension (GhcRn, GhcTc)
import GHC.Stg.Syntax (CgStgRhs, CgStgTopBinding, GenStgBinding (..), GenStgRhs (..), GenStgTopBinding (..))
import GHC.Tc.Errors.Types (ArgOrResult (..), IllegalForeignTypeReason (..), TcRnMessage (..))
import GHC.Tc.Gen.Foreign (normaliseFfiType, tcForeignExports', tcForeignImports')
import GHC.Tc.Utils.Monad (TcM, addErrTc, setSrcSpanA)
import GHC.Tc.Utils.TcType (tcSplitIOType_maybe)
import GHC.Utils.Outputable (ppr, text, (<+>))
import GHC.Utils.TmpFs (TempDir (..))
import GHC.Utils.Misc (nubSort)
import GHC.Utils.Panic (GhcException (..), assertPpr, throwGhcExceptionIO)
import GHC.Version (cProjectVersion)
import GHC.Driver.Errors.Types (GhcMessage (GhcDriverMessage))
import GHC.Types.Error (MessageClass (MCDump), isEmptyMessages, mkUnknownDiagnostic)
import GHC.Utils.Logger (defaultLogActionWithHandles)
import System.IO (stderr)
import GHC.Types.SourceError (throwErrors)

-- Note [Capture driver sources]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Use GHC's module graph to check capture completeness. File names are
-- insufficient for nested modules, and imports can add more home modules.
-- Keep artifacts in a private directory even on a failed load. With -j,
-- several workers may publish results concurrently. Sort by module name
-- before returning so scheduling cannot affect link order.
captureDriverSources
  :: FilePath -> String -> [String] -> [FilePath] -> [FilePath] -> IO (Either String [MstgModule])
captureDriverSources = captureWith Library (const (pure ()))

-- Note [GHC owns IO startup]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Preserve the pinned frontend's root for executable builds. Its :Main.main
-- calls runMainIO around the user action. Libraries can declare a module
-- Main without an IO entry, so they suppress that demand. Neither mode links
-- native objects: the target backend consumes the captured STG.
captureExecutableSources
  :: FilePath -> String -> [String] -> [FilePath] -> [FilePath] -> IO (Either String [MstgModule])
captureExecutableSources = captureWith Executable (const (pure ()))

-- Note [No-link graph report]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'NoLinkWithGraph' is the production '--make -c' session. It keeps
-- the executable Main check ('mainModuleNameIs' from the parsed
-- flags, the same value 'Executable' uses) and still passes '-no-link'.
-- One 'GHC.depanalE' graph and one 'Make.load'' cover both an ordinary
-- chain and an hs-boot cycle; upsweep already linearises the cycle, so
-- there is no second load and no fabricated Linking step or total.
-- On success the callback runs once. Its first argument lists every
-- source path, including boot files, for output alias checks. Only
-- the second argument controls archive membership. Each 'HsSrcFile' is reported
-- from that graph, never its '.hs-boot' twin: the source path GHC
-- recorded, the module name (the name STG capture stores), and the
-- transitive 'HsSrcFile' dependencies. 'mgReachableLoop' is the loop
-- graph 'getLinkDeps' uses; 'allReachable' omits the root, so the
-- module name is added in front.
-- Object, interface and temp paths stay in the scratch session. Only
-- the batch messager sees locations rebuilt by 'mkHomeModLocation',
-- with the user object directory or with none (object beside the
-- source, '.o-boot' for a boot file).
data CaptureMode
  = Library
  | Executable
  | ExecutableWithGraph (Maybe FilePath -> [FilePath] -> [(FilePath, String, [String])] -> IO () -> IO ())
  | NoLinkWithGraph (Maybe FilePath) ([FilePath] -> [(FilePath, String, [String])] -> IO ())
  | AutoWithGraph (Maybe FilePath -> [FilePath] -> [(FilePath, String, [String])] -> IO () -> IO ())

-- Note [Auto-link graph report]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'AutoWithGraph' is the production bare @--make@ no-@-o@ session:
-- one depanal graph and one 'Make.load'' decide, from the pinned
-- graph alone, whether the build links. It keeps 'Executable''s
-- main check, projects object paths like 'NoLinkWithGraph' (no
-- user object directory: the driver refuses one on this lane), and
-- reserves the final link progress step exactly when a main module
-- is in the graph -- so a failed @Main@ compilation still prints
-- the upstream denominator including the link node, while the
-- driver runs the reported announce action only after a successful
-- publish (never a fabricated Linking line on failure). The
-- callback receives the main source (or 'Nothing'), every graph
-- source path, the no-link rows, and that announce action. With no
-- main, no link step is reserved and the driver publishes the
-- per-root no-link artifacts from the same single load.

-- Note [Flag-parse GhcExceptions are reported, not refused]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'GHC.Driver.Session.parseDynamicFlagsFull' reports flag errors
-- (including incompatible Safe Haskell modes combined from LANGUAGE
-- pragmas) by throwing a 'GhcException' -- 'UsageError' via
-- 'errorsToGhcException', 'CmdLineError' for unsupported way
-- combinations -- not a 'SourceError', so 'handleSourceError' in
-- 'runCaptureWith' cannot see them. Upstream @ghc@ renders exactly these
-- in its 'defaultErrorHandler' (@handleGhcException@ branch) as
-- @progName: show ge@ (resp. @<command line>: show ge@) on stderr and
-- exits 1; 'show' on 'UsageError' already appends GHC's short usage
-- line. Supply any unreported message to the CLI callback. Library
-- callers still receive the original exception through finishCapture.
--
-- Note [Already reported load failures]
-- The batch messager has printed GHC's diagnostics when load' returns
-- Failed. The command line should exit with failure at that point.
-- Library callers still need the structured outcome and must never
-- exit their process. Run the caller's failure action outside 'try'
-- so an ExitCode is not mistaken for an internal capture exception.
-- Neither preflight errors nor failures in the STG hook use this path.
captureWith
  :: CaptureMode -> (Maybe String -> IO ()) -> FilePath -> String -> [String] -> [FilePath] -> [FilePath]
  -> IO (Either String [MstgModule])
captureWith mode onLoadFailure libdir optArg flags includes sources
  | optArg `notElem` ["-O0", "-O1", "-O2"] =
      pure (Left ("capture: unsupported optimization flag " ++ optArg ++ " (want -O0, -O1 or -O2)"))
  | null libdir =
      pure (Left "capture: empty libdir (want the pinned GHC libdir)")
  | null sources =
      pure (Left "capture: no source files (want at least one .hs path)")
  | otherwise = do
      settingsThere <- doesFileExist (libdir </> "settings")
      if not settingsThere
        then pure (Left ("capture: no settings file at " ++ (libdir </> "settings")
          ++ " (libdir does not match the pinned GHC)"))
        else do
          missing <- filterM (fmap not . doesFileExist) (nub sources)
          case missing of
            (m : _) -> pure (Left ("capture: source not found: " ++ m))
            [] -> do
              badDir <- filterM (fmap not . doesDirectoryExist) includes
              case badDir of
                (d : _) -> pure (Left ("capture: include directory not found: " ++ d))
                [] -> do
                  tmp <- getTemporaryDirectory
                  bracket (mkdtemp (tmp </> "ghc-capture-")) removePathForcibly
                    (runCaptureWith mode onLoadFailure libdir optArg flags includes (nub sources))

-- | The shared capture core: one 'G.runGhc' session over actual target
-- paths with every artifact isolated under @scratch@. The caller owns
-- @scratch@ (the public door removes it; 'compileInTreeModules' keeps
-- it under its caller-owned @tmpRoot@).
runCapture
  :: FilePath -> String -> [String] -> [FilePath] -> [FilePath] -> FilePath
  -> IO (Either String [MstgModule])
runCapture = runCaptureWith Library (const (pure ()))

runCaptureWith
  :: CaptureMode -> (Maybe String -> IO ()) -> FilePath -> String -> [String] -> [FilePath] -> [FilePath] -> FilePath
  -> IO (Either String [MstgModule])
runCaptureWith mode onLoadFailure libdir optArg flags includes sources scratch = do
  let objDir = scratch </> "obj"
      hiDirS = scratch </> "hi"
      hieDirS = scratch </> "hie"
      stubDirS = scratch </> "stub"
      dumpDirS = scratch </> "dump"
      tmpDirS = scratch </> "tmp"
  forM_ [objDir, hiDirS, hieDirS, stubDirS, dumpDirS, tmpDirS]
    (createDirectoryIfMissing True)
  let allIncludes = nub (includes ++ map takeDirectory sources)
      dynFlags = [optArg, "-no-link", "-v0"] ++ flags
        ++ ["-i" ++ d | d <- allIncludes]
      -- Dependency analysis may throw a SourceError before the batch
      -- messager runs. Render it with the active session's language,
      -- colour and diagnostic flags, then use the normal failure path.
      reportSourceError err = do
        G.printException err
        pure (G.Failed, [], [], sources)
  outcome <- try (G.runGhc (Just libdir) $ G.handleSourceError reportSourceError $ do
    -- Note [Final STG and binary stdout]
    -- GHC's default dump action sends a titled dump to MCDump on
    -- stdout unless -ddump-to-file selected a file. This driver may
    -- already be streaming an artifact there. Keep the pinned renderer
    -- and file selection, changing only the handle for in-stream dumps
    -- in sessions that request Final STG. Progress and diagnostics keep
    -- their normal channels. The hook lives only in this runGhc session.
    if "-ddump-stg-final" `elem` dynFlags
      then pushLogHookM $ \previous opts cls -> case cls of
        MCDump -> defaultLogActionWithHandles stderr stderr opts cls
        _ -> previous opts cls
      else pure ()
    env0 <- getSession
    df0 <- G.getSessionDynFlags
    (df1, leftover, _warns) <- G.parseDynamicFlags (hsc_logger env0) df0 (map noLoc dynFlags)
    unless (null leftover) $ do
      let leftovers = map G.unLoc leftover
      -- See Note [rtsopt150 malformed joined -rtsopts mode diagnostic].
      if any isMalformedRtsoptsFlag leftovers
        then liftIO (throwGhcExceptionIO (UsageError (concatMap unknownFlagText leftovers)))
        else liftIO (ioError (userError ("unexpected GHC flags: " ++ show leftovers)))
    liftIO (initUniqSupply (initialUnique df1) (uniqueIncrement df1))
    -- See Note [Pinned executable unlit].
    literate <- liftIO (resolveCaptureUnlit libdir (pgm_L df0) df1)
    let df2 = literate
          -- See Note [GHC owns IO startup].
          { mainModuleNameIs = case mode of
              Library -> mkModuleName ":Main"
              Executable -> mainModuleNameIs df1
              ExecutableWithGraph _ -> mainModuleNameIs df1
              -- See Note [No-link graph report].
              NoLinkWithGraph _ _ -> mainModuleNameIs df1
              -- See Note [Auto-link graph report].
              AutoWithGraph _ -> mainModuleNameIs df1
          , objectDir = Just objDir
          , hiDir = Just hiDirS
          -- T23492: with ide info requested GHC writes the real
          -- .hie in-session (extract_renamed_stuff); honour its own
          -- placement (user -hiedir, else beside the source) instead
          -- of stranding it in the scratch dir this bracket removes.
          , hieDir = if gopt Opt_WriteHie df1
                       then hieDir df1 else Just hieDirS
          , stubDir = Just stubDirS
          , dumpDir = if gopt Opt_DumpToFile df1 then dumpDir df1 else Just dumpDirS
          , tmpDir = TempDir tmpDirS
          }
    -- See Note [Bytecode for home splice dependencies].
    _ <- G.setSessionDynFlags
      (gopt_set (gopt_set df2 Opt_ForceRecomp) Opt_UseBytecodeRatherThanObjects)
    targets <- mapM (\f -> G.guessTarget f Nothing Nothing) sources
    G.setTargets targets
    -- See Note [Same-module checked local ccall export binding].
    foreignRows <- liftIO (newIORef [])
    installForeignHooks foreignRows
    installNoAsmPhaseHook
    pending <- liftIO (newIORef [])
    failures <- liftIO (newIORef [])
    -- Recorded frontend options are exactly the tokens the driver
    -- forwarded for the GHC session (never -j/-package* plumbing);
    -- see Note [Upstream runner flags (flags43)] in GhcdMain.
    installCaptureHook optArg (filter isFrontendFlag flags) foreignRows pending failures
    messager <- batchMessager
    -- See Note [No-link graph report]. Depanal and the upsweep share
    -- this messager so a boot cycle is not printed from scratch paths.
    let logMessager = case mode of
          NoLinkWithGraph userOdir _ ->
            \env idx recomp node ->
              messager env idx recomp (projectObjectPath userOdir env node)
          -- See Note [Auto-link graph report]: projected like the
          -- no-link lane (no user object directory on this lane).
          AutoWithGraph _ ->
            \env idx recomp node ->
              messager env idx recomp (projectObjectPath Nothing env node)
          Library -> messager
          Executable -> messager
          ExecutableWithGraph _ -> messager
    (depErrs, graph0) <- G.depanalE mkUnknownDiagnostic (Just logMessager) [] False
    graph <- either (liftIO . ioError . userError) pure (spliceGraph graph0)
    -- Note [Implicit-output link progress in capture]
    -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    -- Capture always runs '-no-link', so the pinned downsweep adds
    -- no LinkNode and 'Make.load'' upsweep counts only module nodes:
    -- its messager would print '[1 of 3]' for a three-module link.
    -- Reserve the final progress step only when a main module was
    -- found. The driver receives the session's real messager action
    -- for that step. It runs only after successful JAR publication.
    -- No native linker action is requested.
    session0 <- getSession
    let mainSummary = do
          _ <- hsc_home_unit_maybe session0
          mgLookupModule graph (mainModIs (hsc_HUE session0))
    linkTotalRef <- liftIO (newIORef (0 :: Int))
    -- NoLinkWithGraph does not reserve a link step: '-c' prints the
    -- module total 'Make.load'' computed, including boot nodes.
    let loadMessager = case mode of
          ExecutableWithGraph _
            | Just _ <- mainSummary ->
                \env idx recomp node -> do
                  writeIORef linkTotalRef (snd idx + 1)
                  messager env (fst idx, snd idx + 1) recomp node
          -- See Note [Auto-link graph report]: reserve the link
          -- step iff the graph has a main, through the projected
          -- messager so module lines match the no-link lane.
          AutoWithGraph _
            | Just _ <- mainSummary ->
                \env idx recomp node -> do
                  writeIORef linkTotalRef (snd idx + 1)
                  logMessager env (fst idx, snd idx + 1) recomp node
          AutoWithGraph _ -> logMessager
          NoLinkWithGraph _ _ -> logMessager
          Library -> messager
          Executable -> messager
          ExecutableWithGraph _ -> messager
    res <- Make.load' Make.noIfaceCache G.LoadAllTargets mkUnknownDiagnostic (Just loadMessager) graph
    unless (isEmptyMessages depErrs) (throwErrors (GhcDriverMessage <$> depErrs))
    -- Note [Implicit output follows the pinned module graph]
    -- Match GHC.Driver.Make.guessOutputFile using the selected home
    -- unit, including -main-is. A file's basename need not name its
    -- module and the main source need not be an explicit root. Pass
    -- all source locations to the output guard, including dependencies
    -- and boot files. Keep paths out of serialized, replayable MSTG.
    held <- liftIO (readIORef pending)
    failed <- liftIO (readIORef failures)
    let required =
          [ moduleNameString (ms_mod_name ms)
          | ms <- mgModSummaries graph
          , ms_hsc_src ms == HsSrcFile
          ]
        payload = (res, held, failed, required)
    -- Shared by 'ExecutableWithGraph' and 'AutoWithGraph': report
    -- the graph-selected main, every graph source, the no-link
    -- rows, and the genuine link announce action. The driver runs
    -- announce only after a successful publish.
    let reportGraph report = do
          session <- getSession
          let mainPath = do
                _ <- hsc_home_unit_maybe session
                node <- mgLookupModule graph (mainModIs (hsc_HUE session))
                ml_hs_file (moduleNodeInfoLocation node)
              graphPaths = graphSourcePaths graph
          recordedTotal <- liftIO (readIORef linkTotalRef)
          -- Make.load' has applied guessOutputFile. The same messager
          -- formats the LinkNode with the selected main, unit, verbosity
          -- and output channel used for the preceding Compiling lines.
          active <- G.getSessionDynFlags
          let total = if recordedTotal > 0 then recordedTotal else length graphPaths + 1
              deps = map (NodeKey_Module . msKey) (mgModSummaries graph)
              announce = messager session (total, total) (NeedsRecompile MustCompile)
                           (LinkNode deps (homeUnitId_ active))
          liftIO (report mainPath graphPaths (sourceGraphReport graph) announce)
    case mode of
      Library -> pure ()
      Executable -> pure ()
      ExecutableWithGraph report -> reportGraph report
      AutoWithGraph report -> reportGraph report
      -- See Note [No-link graph report]. Same graph 'Make.load'' just
      -- used; skip the callback when capture will refuse.
      NoLinkWithGraph _ report
        | Right _ <- finishCapture (Right payload) ->
            liftIO (report (graphSourcePaths graph) (sourceGraphReport graph))
      NoLinkWithGraph _ _ -> pure ()
    pure payload
    ) :: IO (Either SomeException (G.SuccessFlag, [(String, MstgModule)], [(String, [String])], [String]))
  -- See Note [Flag-parse GhcExceptions are reported, not refused].
  case outcome of
    Left ex -> case fromException ex of
      Just ge@(UsageError _) -> do
        prog <- getProgName
        onLoadFailure (Just (prog ++ ": " ++ show ge))
      Just ge@(CmdLineError _) ->
        onLoadFailure (Just ("<command line>: " ++ show ge))
      _ -> pure ()
    -- See Note [Already reported load failures].
    Right (G.Failed, _, [], _) -> onLoadFailure Nothing
    Right _ -> pure ()
  pure (finishCapture outcome)

-- Note [Pinned executable unlit]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The split GHC 9.14 oracle puts unlit in e4-host-ghc/bin, while
-- settings names $topdir/../bin/unlit. The installed libdir can itself
-- be a symlink. Resolve the tool from the same canonical toolchain,
-- never from the source directory or a PATH search. Preserve a working
-- default, explicit GHC overrides and the normal missing-tool error.
resolveCaptureUnlit :: FilePath -> String -> DynFlags -> IO DynFlags
resolveCaptureUnlit libdir configured df
  | pgm_L df /= configured = pure df
  | otherwise = do
      present <- doesFileExist configured
      if present then pure df else do
        root <- takeDirectory <$> canonicalizePath libdir
        let sibling = root </> "e4-host-ghc" </> "bin" </> "unlit"
        available <- doesFileExist sibling
        pure $ if available
          then df {toolSettings = (toolSettings df) {toolSettings_pgm_L = sibling}}
          else df

-- | Neutralize downstream native object\/assembler phases since STG was
-- already captured in memory (zero external @clang@\/@as@\/@ld@ spawns).
-- Note [Bytecode for home splice dependencies]
-- Capture stops before assembly, so a linkable pointing at the pipeline's
-- nominal .s output cannot serve a splice. Ask GHC to use its interpreter
-- and produce bytecode alongside the ordinary STG path for dependencies
-- of splice modules. Downsweep can omit the extra bytecode on hosts where
-- it expects to be able to load ordinary objects. We never have those
-- objects. Retain the STG hook in the same load so that we neither run a
-- splice twice nor lose the target code for a provider.
spliceGraph :: ModuleGraph -> Either String ModuleGraph
spliceGraph graph
  | null consumers = Right graph
  | any (gopt Opt_ExternalInterpreter . ms_hspp_opts) summaries =
      Left "capture: Template Haskell requires the in-process interpreter"
  | otherwise = do
      providers <- Set.unions <$> mapM dependencies consumers
      let enable ms
            | ms_hsc_src ms == HsSrcFile && Set.member (key ms) providers =
                ms { ms_hspp_opts = gopt_set (gopt_set (ms_hspp_opts ms)
                       Opt_WriteIfSimplifiedCore) Opt_ByteCodeAndObjectCode }
            | otherwise = ms
      pure (mapMG enable graph)
  where
    summaries = mgModSummaries graph
    consumers = filter isTemplateHaskellOrQQNonBoot summaries
    key = NodeKey_Module . msKey
    dependencies ms = case mgReachable graph (key ms) of
      Just nodes -> Right (Set.delete (key ms) (Set.fromList (map mkNodeKey nodes)))
      Nothing -> Left "capture: missing splice module in dependency graph"

installNoAsmPhaseHook :: G.Ghc ()
installNoAsmPhaseHook = do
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
        _ -> runPrior tp
  modifySession (\e -> e {hsc_hooks = (hsc_hooks e) {runPhaseHook = Just (PhaseHook hooked)}})

-- Note [Effect-only RTS foreign imports must be IO]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC's 'checkForeignRes' admits a pure (non-IO) result for ordinary
-- @foreign import ccall@ declarations. That is wrong for the effect-only
-- RTS entries 'getProgArgv' and 'setNumCapabilities': both mutate or
-- observe RTS-global state through the running fiber, so their production
-- legs require the erased @State#@ token that only an @IO@ result carries
-- through desugaring. A pure declaration erases that token away and used
-- to be accepted here, reaching STG lowering tokenless. Refuse it at
-- typechecking, before STG erasure, via 'tcForeignImportsHook': delegate
-- to 'tcForeignImports'' unchanged, then inspect each GhcTc declaration's
-- normalized type (the same 'normaliseFfiType' + 'splitFunTys' pipeline
-- @tcFImport@ uses). Matching is on the C label of the static target, never
-- on source text or the Haskell binder, so alias declarations are refused
-- too. Genuine @IO@ results pass, including a newtype (or synonym) whose
-- normalized head is @IO@, and pure imports of every other label pass
-- untouched. The check is scoped to these two labels: it never disables
-- @realWorld#@ or pure FFI in general.
installForeignHooks :: IORef [ForeignRow] -> G.Ghc ()
installForeignHooks rows =
  modifySession (\e -> e {hsc_hooks = (hsc_hooks e)
    { tcForeignImportsHook = Just (checkedTcForeignImports rows)
    , tcForeignExportsHook = Just (checkedTcForeignExports rows)
    }})

-- | Delegate to GHC's own foreign-import typechecking unchanged, then
-- refuse pure declarations of the effect-only RTS labels in
-- 'effectOnlyForeignLabels'.
checkedTcForeignImports
  :: IORef [ForeignRow]
  -> [LForeignDecl GhcRn]
  -> TcM ([Id], [LForeignDecl GhcTc], Bag GlobalRdrElt)
checkedTcForeignImports rows decls = do
  (ids, tcDecls, gres) <- tcForeignImports' decls
  mapM_ checkEffectOnlyForeign tcDecls
  mapM_ (collectForeignImportRow rows) tcDecls
  pure (ids, tcDecls, gres)

-- | Delegate to GHC's own foreign-export typechecking unchanged
-- ('tcForeignExports'': the checked @ForeignExport.fd_name@ is the
-- true stable wrapper 'Id' minted by @mkStableIdFromName@, never a
-- name guessed from the C label), then record one typed export row
-- per static export in the per-capture store.
checkedTcForeignExports
  :: IORef [ForeignRow]
  -> [LForeignDecl GhcRn]
  -> TcM (LHsBinds GhcTc, [LForeignDecl GhcTc], Bag GlobalRdrElt)
checkedTcForeignExports rows decls = do
  (binds, tcDecls, gres) <- tcForeignExports' decls
  mapM_ (collectForeignExportRow rows) tcDecls
  pure (binds, tcDecls, gres)

-- | The effect-only RTS entries whose production legs consume the
-- running fiber through the erased @State#@ token.
effectOnlyForeignLabels :: [String]
effectOnlyForeignLabels = ["getProgArgv", "setNumCapabilities"]

-- | Refuse one GhcTc foreign import whose C label is effect-only and
-- whose normalized result type is not @IO@. Foreign exports and imports
-- of any other label (or target shape) are out of scope and pass.
checkEffectOnlyForeign :: LForeignDecl GhcTc -> TcM ()
checkEffectOnlyForeign decl = case unLoc decl of
  ForeignImport {fd_name = binder, fd_fi = CImport _ _ _ _ (CFunction (StaticTarget _ lbl _ _))}
    | unpackFS lbl `elem` effectOnlyForeignLabels ->
        setSrcSpanA (getLoc decl) $ do
          (Reduction _ normTy, _) <- normaliseFfiType (idType (unLoc binder))
          let (_, resTy) = splitFunTys (dropForAlls normTy)
          case tcSplitIOType_maybe resTy of
            Just _ -> pure ()
            Nothing -> addErrTc (TcRnIllegalForeignType (Just Result) IOResultExpected)
  _ -> pure ()

-- Note [Same-module checked local ccall export binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pure-JVM capture has no C symbol @fin@ for an ordinary
-- @foreign import ccall safe "fin"@ whose definition is the
-- same-module @foreign export ccall fin@ in this module: the old
-- pruned dump kept the @foreign-static "ccall" "safe" "fin"@ site
-- but lost the checked @$fstable@ wrapper binder, so nothing bound
-- the call to the Haskell definition. This lane now proves the
-- same-module link at the pinned frontend and rewrites the MSTG
-- site to the reserved internal convention
-- @MForeignStatic "ghcjvm-local-ccall" "safe" symbol True@ with the
-- stable export identity as an explicit leading 'MVarArg', before
-- any pruning, so the existing MSTG\/BMSTG codec retains the
-- dependency with no format change. Lint, lowering and the RTS
-- legs for the reserved convention are separate owners.
--
-- Rows are collected per capture (one 'IORef' created in
-- 'runCaptureWith', threaded through both hooks; no globals) and
-- keyed by the exact 'Module' including its unit. A row is an
-- import or export declaration already checked by GHC itself
-- ('tcForeignImports'' \/ 'tcForeignExports''), carrying the
-- 'normaliseFfiType' normal form of the signature type typed by
-- the checked @fd_name@ binder. For exports that binder is the
-- true stable wrapper 'Id' from @tcFExport@; linking never guesses
-- a binder name from the C label (no suffix aliasing).
--
-- At STG capture (after 'exportMstgModule', before lint\/pruning)
-- a label exported and imported in the same module must prove:
-- exactly one eligible export row and one eligible import row
-- (export: static @ccall@; import: static function @ccall safe@),
-- 'eqType' signatures of exactly @Ptr a -> Ptr b -> IO ()@, and a
-- unique exact top-level STG binder whose unique is the export
-- row's stable 'Id', with the name-derived external identity
-- 'StgToMstg' assigns it. Each matching MSTG
-- site must have the original payload @[addr, addr, void]@ with
-- empty physical result reps and no result tycon. Any conflict,
-- duplicate, unsupported shape or missing\/ambiguous binder fails
-- the whole capture closed; there is no native fallback. Labels
-- with no same-module export (ordinary C imports) and exports
-- with no same-module import (ordinary C exports) pass untouched.

-- | One convention used by the checked same-module binding.
localCcallConv :: String
localCcallConv = "ghcjvm-local-ccall"

data ForeignRowKind = ImportRow | ExportRow deriving (Eq, Show)

-- | A typed foreign row for the current capture, keyed by
-- @(unit, module name)@ of the exact declaring module.
data ForeignRow = ForeignRow
  { frModuleKey :: (String, String)
  , frKind :: ForeignRowKind
  , frLabel :: String
  , frNormTy :: Type
  , frEligible :: Bool
  , frStableId :: Maybe Id
  }

moduleKeyOf :: Module -> (String, String)
moduleKeyOf m = (unitString (moduleUnit m), moduleNameString (moduleName m))

-- | Record the normalised signature type of one checked foreign
-- binder. See Note [Same-module checked local ccall export binding].
normalisedBinderTy :: Id -> TcM Type
normalisedBinderTy binder = do
  (Reduction _ normTy, _) <- normaliseFfiType (idType binder)
  pure normTy

collectForeignImportRow :: IORef [ForeignRow] -> LForeignDecl GhcTc -> TcM ()
collectForeignImportRow rows decl = case unLoc decl of
  ForeignImport {fd_name = binder, fd_fi = spec}
    | Just (lbl, eligible) <- importLabel spec ->
        setSrcSpanA (getLoc decl) $ do
          normTy <- normalisedBinderTy (unLoc binder)
          key <- moduleKeyOf <$> getModule
          liftIO (record rows ForeignRow
            { frModuleKey = key
            , frKind = ImportRow
            , frLabel = lbl
            , frNormTy = normTy
            , frEligible = eligible
            , frStableId = Nothing
            })
  _ -> pure ()

-- | The C label and same-module eligibility of an import spec:
-- eligible only for a static function @ccall safe@ import. A
-- @CLabel@ import of the same label is recorded ineligible so a
-- same-module export of that label fails closed instead of
-- silently binding to the label address.
importLabel :: ForeignImport GhcTc -> Maybe (String, Bool)
importLabel (CImport _ conv safety _ spec) = case spec of
  CFunction (StaticTarget _ lbl _ isFun) ->
    Just (unpackFS lbl, unLoc conv == CCallConv && unLoc safety == PlaySafe && isFun)
  CFunction DynamicTarget -> Nothing
  CLabel lbl -> Just (unpackFS lbl, False)
  CWrapper -> Nothing

collectForeignExportRow :: IORef [ForeignRow] -> LForeignDecl GhcTc -> TcM ()
collectForeignExportRow rows decl = case unLoc decl of
  ForeignExport {fd_name = binder, fd_fe = CExport _ spec}
    | CExportStatic _ lbl conv <- unLoc spec ->
        setSrcSpanA (getLoc decl) $ do
          let stableId = unLoc binder
          normTy <- normalisedBinderTy stableId
          key <- moduleKeyOf <$> getModule
          liftIO (record rows ForeignRow
            { frModuleKey = key
            , frKind = ExportRow
            , frLabel = unpackFS lbl
            , frNormTy = normTy
            , frEligible = conv == CCallConv
            , frStableId = Just stableId
            })
  _ -> pure ()

-- | Interpret one 'G.runGhc' capture outcome fail-closed: load
-- failure, per-module lowering\/lint failures, duplicate captures and
-- graph modules never captured are all 'Left'; success returns the modules
-- sorted by module name.
finishCapture :: Either SomeException (G.SuccessFlag, [(String, MstgModule)], [(String, [String])], [String]) -> Either String [MstgModule]
finishCapture (Left ex) = Left ("capture: " ++ show ex)
finishCapture (Right (res, held, failed, required))
  | not (G.succeeded res) = Left ("capture: GHC load failed for " ++ unwords required)
  | not (null failed) =
      Left ("capture: module failures: "
        ++ intercalate "; " [n ++ ": " ++ intercalate "; " msgs | (n, msgs) <- failed]
       )
  | not (null dups) = Left ("capture: duplicate captured module: " ++ unwords dups)
  | not (null missing) =
      Left ("capture: no MSTG module captured for: " ++ unwords missing)
  | otherwise = Right (map snd sorted)
  where
    heldNameList = map fst held
    heldNames = Set.fromList heldNameList
    missing = filter (`Set.notMember` heldNames) required
    dups = [n | n : _ : _ <- group (sort heldNameList)]
    sorted = sortOn fst held

-- See Note [Capture driver sources].
record :: IORef [a] -> a -> IO ()
record ref val = atomicModifyIORef' ref (\xs -> (val : xs, ()))

-- | True exactly for @Ptr a@ (one argument, the wired-in @Ptr@
-- tycon by unique, never by printed name).
isPtrTy :: Type -> Bool
isPtrTy ty = case splitTyConApp_maybe ty of
  Just (tc, [_]) -> hasKey tc ptrTyConKey
  _ -> False

-- | True exactly for @Ptr a -> Ptr b -> IO ()@ over normalised
-- types. See Note [Same-module checked local ccall export binding].
validLocalCcallTy :: Type -> Bool
validLocalCcallTy ty =
  let (argTys, resTy) = splitFunTys (dropForAlls ty)
  in length argTys == 2
       && all isPtrTy (map scaledThing argTys)
       && case tcSplitIOType_maybe resTy of
            Just (_, payloadTy) -> eqType payloadTy unitTy
            Nothing -> False

-- | Top-level 'Id's of one STG top binding, in document order.
topBindingIds :: CgStgTopBinding -> [Id]
topBindingIds (StgTopStringLit binder _) = [binder]
topBindingIds (StgTopLifted (StgNonRec binder _)) = [binder]
topBindingIds (StgTopLifted (StgRec pairs)) = map fst pairs

-- | Namespace and field parent of an occurrence, mirroring the
-- assignment 'StgToMstg' performs for top-level binders.
-- 'Nothing' is an unknown namespace, refused fail-closed there too.
nsPairOf :: OccName -> Maybe (String, Maybe String)
nsPairOf occ = case fieldOcc_maybe occ of
  Just parent -> Just ("f", Just (unpackFS parent))
  Nothing
    | isDataConNameSpace sp -> Just ("d", Nothing)
    | isTcClsNameSpace sp -> Just ("t", Nothing)
    | isTvNameSpace sp -> Just ("tv", Nothing)
    | isVarNameSpace sp -> Just ("v", Nothing)
    | otherwise -> Nothing
  where
    sp = occNameSpace occ

-- | The name-derived MSTG identity of an external 'Id': exactly
-- the identity 'StgToMstg' assigns an external top-level binder
-- (declaring unit\/module, no ordinal). No ordinal system is
-- duplicated here; the stable export id from 'tcFExport' is
-- external, so this is its only possible top-level identity.
globalIdentOf :: Id -> Maybe MstgIdent
globalIdentOf i = case nameModule_maybe (idName i) of
  Nothing -> Nothing
  Just m -> case nsPairOf occ of
    Nothing -> Nothing
    Just (ns, parent) -> Just (MstgIdent (Just (unitString (moduleUnit m)))
      (Just (moduleNameString (moduleName m))) ns (occNameString occ) parent Nothing)
  where
    occ = nameOccName (idName i)

-- | Prove the symbol binding for one export row: the row's stable
-- 'Id' (from the checked @ForeignExport.fd_name@) must be
-- external, declared in this exact module (unit and name), its
-- name-derived identity must be the unique of exactly one exact
-- top-level STG binder of this module, and that identity must
-- occur exactly once as a top-level binder of the translated
-- module. Anything else refuses fail-closed.
-- See Note [Same-module checked local ccall export binding].
proofStableIdent :: Module -> [CgStgTopBinding] -> Id -> MstgModule -> Either String MstgIdent
proofStableIdent this binds stableId mm = case nameModule_maybe (idName stableId) of
  Nothing -> Left (msg "stable export id has no module")
  Just m
    | not (isExternalName (idName stableId)) ->
        Left (msg "stable export id is not an external name")
    | moduleKeyOf m /= moduleKeyOf this ->
        Left (msg "stable export id declared in another module")
    | otherwise -> case (matches, globalIdentOf stableId) of
        ([topId], Just ident)
          | getUnique topId == getUnique stableId
          , length (filter (== ident) topIdents) == 1 -> Right ident
        _ -> Left (msg "stable export id is not a unique exact top-level binder")
  where
    msg suffix = "capture: same-module ccall export in "
      ++ moduleNameString (moduleName this) ++ ": " ++ suffix
    tops = concatMap topBindingIds binds
    matches = filter (\i -> getUnique i == getUnique stableId) tops
    topIdents = concatMap itemBinders (mstgItems mm)
    itemBinders (MBindGroup _ bs) = [binderIdent b | MstgBind b _ <- bs]
    itemBinders (MStringItem b _) = [binderIdent b]

-- | Prove every same-module export\/import link of this module and
-- rewrite its MSTG sites. See Note [Same-module checked local
-- ccall export binding].
bindLocalCcallExports :: Module -> [CgStgTopBinding] -> [ForeignRow] -> MstgModule -> Either [String] MstgModule
bindLocalCcallExports this binds rows mm = case proveLinks of
    Left err -> Left [err]
    Right links -> case rewriteItems links exportLabels mm of
      Left err -> Left [err]
      Right mm' -> Right mm'
  where
    key = moduleKeyOf this
    modRows = filter (\r -> frModuleKey r == key) rows
    exportLabels = nub [frLabel r | r <- modRows, frKind r == ExportRow]
    proveLinks = foldl proveOne (Right []) exportLabels
    proveOne acc label = do
      links <- acc
      let imps = [r | r <- modRows, frKind r == ImportRow, frLabel r == label]
      case imps of
        [] -> Right links
        _ -> do
          ident <- proveLink label
          Right ((label, ident) : links)
    proveLink label = do
      let exps = [r | r <- modRows, frKind r == ExportRow, frLabel r == label]
          imps = [r | r <- modRows, frKind r == ImportRow, frLabel r == label]
      expRow <- exactlyOne label "export" exps
      impRow <- exactlyOne label "import" imps
      unless (eligible expRow) (Left (msg label "export is not a static ccall export"))
      unless (eligible impRow) (Left (msg label "import is not a ccall safe static function import"))
      unless (eqType (frNormTy impRow) (frNormTy expRow))
        (Left (msg label "import and export signatures differ"))
      unless (validLocalCcallTy (frNormTy expRow))
        (Left (msg label "signature is not Ptr a -> Ptr b -> IO ()"))
      stableId <- case frStableId expRow of
        Just sid -> Right sid
        Nothing -> Left (msg label "export row has no stable id")
      proofStableIdent this binds stableId mm
    eligible = frEligible
    exactlyOne label kind rs = case rs of
      [r] -> Right r
      _ -> Left (msg label ("expected exactly one " ++ kind ++ " row, found " ++ show (length rs)))
    msg label suffix = "capture: same-module ccall export " ++ label ++ " in "
      ++ moduleNameString (moduleName this) ++ ": " ++ suffix

-- | The original payload shape @[addr, addr, void]@: three var
-- args, fixed by the Tc proof above. Binder representations of
-- this well-formed payload are validated by lint after the
-- rewrite, so no duplicate representation walk is kept here.
validPayload :: [MstgArg] -> Bool
validPayload [MVarArg _, MVarArg _, MVarArg _] = True
validPayload _ = False

rewriteItems :: [(String, MstgIdent)] -> [String] -> MstgModule -> Either String MstgModule
rewriteItems links exportLabels mm = do
  items <- mapM rewriteItem (mstgItems mm)
  pure (mm {mstgItems = items})
  where
    rewriteItem item = case item of
      MStringItem _ _ -> Right item
      MBindGroup rec bs -> MBindGroup rec <$> mapM rewriteBind bs
    rewriteBind (MstgBind b rhs) = MstgBind b <$> rewriteRhs rhs
    rewriteRhs rhs = case rhs of
      MClosure upd ccs free args body ty dead ->
        (\body' -> MClosure upd ccs free args body' ty dead) <$> rewriteExpr body
      MConRhs _ _ _ _ -> Right rhs
      MThunk body -> MThunk <$> rewriteExpr body
      MSingleEntry body -> MSingleEntry <$> rewriteExpr body
      MSelector _ _ _ -> Right rhs
    rewriteAlt (MstgAlt con bs body) = (\body' -> MstgAlt con bs body') <$> rewriteExpr body
    rewriteExpr expr = case expr of
      MOp op@(MForeignStatic conv safety sym _) args reps tycon
        | sym `elem` exportLabels -> rewriteSite conv safety sym args reps tycon
        | otherwise -> Right (MOp op args reps tycon)
      MOp _ _ _ _ -> Right expr
      MCase scrut binder altTy alts -> do
        scrut' <- rewriteExpr scrut
        alts' <- mapM rewriteAlt alts
        pure (MCase scrut' binder altTy alts')
      MLet rec bs body -> do
        bs' <- mapM rewriteBind bs
        body' <- rewriteExpr body
        pure (MLet rec bs' body')
      MLetNoEscape rec bs body -> do
        bs' <- mapM rewriteBind bs
        body' <- rewriteExpr body
        pure (MLetNoEscape rec bs' body')
      MTick tick body -> MTick tick <$> rewriteExpr body
      MSpeculativeEval n a b -> do
        a' <- rewriteExpr a
        b' <- rewriteExpr b
        pure (MSpeculativeEval n a' b')
      MTmcLoop hole inp body cons elemFn tailFn ->
        (\body' -> MTmcLoop hole inp body' cons elemFn tailFn) <$> rewriteExpr body
      MSimdCountedLoop n idx bound body ->
        (\body' -> MSimdCountedLoop n idx bound body') <$> rewriteExpr body
      MChargeBytes n body -> MChargeBytes n <$> rewriteExpr body
      MApp _ _ -> Right expr
      MVar _ -> Right expr
      MLit _ -> Right expr
      MCon _ _ -> Right expr
      MDirectCall _ _ _ -> Right expr
      MPureRecCall _ _ _ _ -> Right expr
      MUnboxedReturn _ _ -> Right expr
      MAllocCon _ _ _ -> Right expr
      MAllocSelector _ _ _ -> Right expr
      MRegionVirtualCon _ _ -> Right expr
      MManagedSlice _ _ _ -> Right expr
      MMakeHaskellWeak _ _ _ -> Right expr
    rewriteSite conv safety sym args reps tycon = case lookup sym links of
      Nothing -> Left (siteMsg sym "exported label has no proven same-module import link")
      Just stable
        | conv /= "ccall" || safety /= "safe" ->
            Left (siteMsg sym "site is not a ccall safe foreign-static call")
        | not (null reps) || tycon /= Nothing ->
            Left (siteMsg sym "site physical result is not empty")
        | not (validPayload args) ->
            Left (siteMsg sym "site payload is not [addr, addr, void]")
        | otherwise -> Right (MOp (MForeignStatic localCcallConv "safe" sym True)
            (MVarArg stable : args) reps tycon)
    siteMsg sym suffix = "capture: same-module ccall export " ++ sym ++ ": " ++ suffix

installCaptureHook :: String -> [String] -> IORef [ForeignRow] -> IORef [(String, MstgModule)] -> IORef [(String, [String])] -> G.Ghc ()
installCaptureHook optArg opts foreignRows pending failures =
  modifySession (\e -> e {hsc_hooks = (hsc_hooks e) {stgToCmmHook = Just hook}})
  where
    hook cfg _ipm tycons _ccs binds = do
      let this = stgToCmmThisModule cfg
          name = moduleNameString (moduleName this)
          sinput = StgInput
            { siModule = this
            , siOpt = optArg
            , siOptFlags = opts
            , siGhcVersion = cProjectVersion
            , siFrontendVersion = "unified-intree-wo"
            , siTyCons = tycons
            , siBinds = binds
            }
      liftIO $ do
        rows <- readIORef foreignRows
        case exportMstgModule jvm25Profile sinput of
          Left msgs -> record failures (name, msgs)
          -- See Note [Same-module checked local ccall export binding]:
          -- prove and rewrite after STG translation, before lint.
          Right mm -> case bindLocalCcallExports this binds rows mm of
            Left msgs -> record failures (name, msgs)
            Right bound ->
              -- Direct STG export uses the same per-binding ordinal supply
              -- as JSTG. See Note [Shadowed Local Ordinals (w297-g01)].
              case enforceLintBoundary "capture" True (renameShadowedLocals bound) of
                Left errs -> record failures (name, map lintText errs)
                Right checked -> record pending (name, checked)
      pure (if stgToCmmOmitIfPragmas cfg then mkNameEnv [] else stgLFInfos (stgToCmmPlatform cfg) binds)

-- | Include boot sources even though they contribute no archive member.
graphSourcePaths :: ModuleGraph -> [FilePath]
graphSourcePaths graph =
  [ path
  | ms <- mgModSummaries graph
  , Just path <- [ml_hs_file (ms_location ms)]
  ]

-- | HsSrcFile rows of one depanal graph. See Note [No-link graph report].
sourceGraphReport :: ModuleGraph -> [(FilePath, String, [String])]
sourceGraphReport graph =
  [ (path, name, name : filter (/= name) (hsSrcNames below))
  | ms <- mgModSummaries graph
  , ms_hsc_src ms == HsSrcFile
  , Just path <- [ml_hs_file (ms_location ms)]
  , let name = moduleNameString (ms_mod_name ms)
        below = mgReachableLoop graph [NodeKey_Module (msKey ms)]
  ]
  where
    hsSrcNames nodes =
      [ moduleNameString (moduleName (moduleNodeInfoModule info))
      | ModuleNode _ info <- nodes
      , moduleNodeInfoHscSource info == Just HsSrcFile
      ]

-- | Object paths for the batch messager only. The 'ModSummary' stored
-- in the graph (and therefore the files GHC writes) is not updated.
-- 'mkHomeModLocation' is the downsweep helper: no object directory
-- keeps the source basename, and a user directory uses the module
-- name. A boot summary gains the '-boot' suffix there.
projectObjectPath :: Maybe FilePath -> G.HscEnv -> ModuleGraphNode -> ModuleGraphNode
projectObjectPath userOdir env node@(ModuleNode edges (ModuleNodeCompile ms))
  | Just src <- ml_hs_file (ms_location ms) =
      let env' = hscSetActiveUnitId (mgNodeUnitId node) env
          dflags = hsc_dflags env'
          (basename, extension) = splitExtension src
          fopts = (initFinderOpts dflags) { finder_objectDir = fmap unsafeEncodeUtf userOdir }
          projected = mkHomeModLocation fopts (ms_mod_name ms)
                        (unsafeEncodeUtf basename) (unsafeEncodeUtf extension)
                        (ms_hsc_src ms)
          loc = (ms_location ms)
            { ml_obj_file_ospath = ml_obj_file_ospath projected
            , ml_dyn_obj_file_ospath = ml_dyn_obj_file_ospath projected
            }
      in ModuleNode edges (ModuleNodeCompile (ms { ms_location = loc }))
  | otherwise = node
projectObjectPath _ _ node@(ModuleNode _ ModuleNodeFixed{}) = node
projectObjectPath _ _ node@(InstantiationNode _ _) = node
projectObjectPath _ _ node@(LinkNode _ _) = node
projectObjectPath _ _ node@(UnitNode _ _) = node

-- | The batch progress messager 'G.load' uses.
batchMessager :: G.Ghc Messager
batchMessager = do
  env <- getSession
  pure (if Set.size (hsc_all_home_unit_ids env) > 1 then batchMultiMsg else batchMsg)

-- | The module's LFInfo from the actual post-STG bindings.
stgLFInfos :: Platform -> [CgStgTopBinding] -> ModuleLFInfos
stgLFInfos platform = mkNameEnv . concatMap lfInfos
  where
    lfInfos (StgTopLifted (StgNonRec binder rhs)) = [(idName binder, stgRhsLFInfo platform binder rhs)]
    lfInfos (StgTopLifted (StgRec pairs)) =
      [(idName binder, stgRhsLFInfo platform binder rhs) | (binder, rhs) <- pairs]
    lfInfos (StgTopStringLit binder _) = [(idName binder, mkLFStringLit)]

-- | LFInfo for one right-hand side.
stgRhsLFInfo :: Platform -> Id -> CgStgRhs -> LambdaFormInfo
stgRhsLFInfo platform binder rhs = case rhs of
  StgRhsClosure fvs _ update args _ _ ->
    assertPpr (isEmptyDVarSet fvs) (text "fvs:" <+> ppr fvs) $
      if null args
        then mkLFThunk (idType binder) TopLevel [] update
        else mkLFReEntrant TopLevel [] args (mkArgDescr platform args)
  StgRhsCon _ con _ _ _ _ -> mkConLFInfo con

-- Note [rtsopt150 malformed joined -rtsopts mode diagnostic]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A misspelt joined mode (@-rtsopts=somw@, driver:T11789b) is not in
-- GHC's flag table, so @parseDynamicFlags@ leaves it in @leftover@
-- beside any other unrecognised tokens. Upstream @ghc@ then renders
-- GHC's own unrecognised-flag diagnostic for the leftover set
-- (@GHC.Driver.Session.Lint.unknownFlagsErr@ in ghc-bin, reached
-- from @Main.checkOptions@): per flag, the flag itself plus the
-- fuzzy suggestions computed by the pinned library's
-- 'flagSuggestions' over 'allNonDeprecatedFlags', thrown as a
-- 'UsageError' whose 'show' appends GHC's short usage line (see
-- Note [Flag-parse GhcExceptions are reported, not refused] above).
-- Lint lives in ghc-bin and is not linkable here, so this mirrors
-- its one-flag assembly exactly while every suggestion is computed
-- by the pinned GHC API -- no diagnostic text is invented locally.
-- Gated to leftovers carrying a malformed @-rtsopts=@ mode (same
-- grammar as GhcdMain @malformedRtsoptsFlag@): every other leftover
-- keeps the existing fail-closed refusal above.
isMalformedRtsoptsFlag :: String -> Bool
isMalformedRtsoptsFlag a = case stripPrefix "-rtsopts=" a of
  Just p -> not (null p)
         && p `notElem` ["all", "some", "none", "ignore", "ignoreAll"]
         && all (\c -> ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z')) p
  Nothing -> False

unknownFlagText :: String -> String
unknownFlagText f =
    "unrecognised flag: " ++ f ++ "\n" ++
    (case flagSuggestions (nubSort allNonDeprecatedFlags) f of
       [] -> ""
       suggs -> "did you mean one of:\n" ++ unlines (map ("  " ++) suggs))

-- | Frontend tokens forwarded to the GHC session, as opposed to the
-- driver plumbing (@-j@, @-package@, @-package-db@,
-- @-hide-all-packages@) 'captureSources' adds around them. The driver
-- gatekeeps the exact spellings (GhcdMain @frontendFlag@); this only
-- classifies what already reached @flags@ for the recorded
-- @siOptFlags@.
isFrontendFlag :: String -> Bool
isFrontendFlag f
  -- Safe Haskell trust spellings (GhcdMain Note [Safe Haskell trust
  -- flags on the compile doors]): exact pair starts, =-joined forms
  -- and the two NoArg toggles record in siOptFlags like every other
  -- forwarded token; the bare operand token itself drops exactly
  -- like other pair operands. Without these, -trust/-trust= forms
  -- (neither -X/-f/-d/-W-led) vanished from the recorded options.
  | f `elem` ["-trust", "-distrust", "-fpackage-trust"
             , "-distrust-all-packages"] = True
  | take 7 f == "-trust=" || take 10 f == "-distrust=" = True
  | take 2 f `elem` ["-X", "-f", "-d", "-W"] = True
  | otherwise = f `elem` ["-no-user-package-db", "-rtsopts"]

lintText :: LintError -> String
lintText err = "[" ++ lintScope err ++ "] " ++ lintMessage err
