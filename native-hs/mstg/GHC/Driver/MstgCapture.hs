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
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (group, intercalate, nub, sort, sortOn, stripPrefix)
import qualified Data.Set as Set
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getTemporaryDirectory, removePathForcibly)
import System.Environment (getProgName)
import System.FilePath ((</>), takeDirectory)
import System.Posix.Temp (mkdtemp)
import MstgAst (MstgModule, jvm25Profile)
import MstgBridge (renameShadowedLocals)
import MstgLint (LintError, enforceLintBoundary, lintMessage, lintScope)
import StgToMstg (StgInput (..), exportMstgModule)
import qualified GHC as G
import GHC.Driver.Env (hsc_all_home_unit_ids, hsc_hooks, hsc_logger)
import qualified GHC.Driver.Make as Make
import GHC.Driver.Messager (Messager, batchMsg, batchMultiMsg)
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
import GHC.Types.Basic (TopLevelFlag (TopLevel))
import GHC.Types.Id (Id, idName, idType)
import GHC.Types.ForeignCall (CCallTarget (..))
import GHC.Types.Name.Env (mkNameEnv)
import GHC.Types.Name.Reader (GlobalRdrElt)
import GHC.Types.SourceFile (HscSource (..))
import GHC.Types.SrcLoc (getLoc, noLoc, unLoc)
import GHC.Types.Unique.Supply (initUniqSupply)
import GHC.Types.Var.Set (isEmptyDVarSet)
import GHC.Unit.Module (mkModuleName, moduleName, moduleNameString)
import GHC.Unit.Module.Graph
  ( ModuleGraph, NodeKey (NodeKey_Module), mapMG, mgModSummaries, mgReachable
  , mkNodeKey, msKey )
import GHC.Unit.Module.ModSummary
  ( isTemplateHaskellOrQQNonBoot, ms_hsc_src, ms_hspp_opts, ms_mod_name )
import GHC.Core.Reduction (Reduction (..))
import GHC.Core.Type (dropForAlls, splitFunTys)
import GHC.Data.Bag (Bag)
import GHC.Data.FastString (unpackFS)
import GHC.Hs.Decls (CImportSpec (..), ForeignDecl (..), ForeignImport (..), LForeignDecl)
import GHC.Hs.Extension (GhcRn, GhcTc)
import GHC.Stg.Syntax (CgStgRhs, CgStgTopBinding, GenStgBinding (..), GenStgRhs (..), GenStgTopBinding (..))
import GHC.Tc.Errors.Types (ArgOrResult (..), IllegalForeignTypeReason (..), TcRnMessage (..))
import GHC.Tc.Gen.Foreign (normaliseFfiType, tcForeignImports')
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

data CaptureMode = Library | Executable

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
    installForeignImportHook
    installNoAsmPhaseHook
    pending <- liftIO (newIORef [])
    failures <- liftIO (newIORef [])
    -- Recorded frontend options are exactly the tokens the driver
    -- forwarded for the GHC session (never -j/-package* plumbing);
    -- see Note [Upstream runner flags (flags43)] in GhcdMain.
    installCaptureHook optArg (filter isFrontendFlag flags) pending failures
    messager <- batchMessager
    (depErrs, graph0) <- G.depanalE mkUnknownDiagnostic (Just messager) [] False
    graph <- either (liftIO . ioError . userError) pure (spliceGraph graph0)
    res <- Make.load' Make.noIfaceCache G.LoadAllTargets mkUnknownDiagnostic (Just messager) graph
    unless (isEmptyMessages depErrs) (throwErrors (GhcDriverMessage <$> depErrs))
    held <- liftIO (readIORef pending)
    failed <- liftIO (readIORef failures)
    let required =
          [ moduleNameString (ms_mod_name ms)
          | ms <- mgModSummaries graph
          , ms_hsc_src ms == HsSrcFile
          ]
    pure (res, held, failed, required)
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
installForeignImportHook :: G.Ghc ()
installForeignImportHook =
  modifySession (\e -> e {hsc_hooks = (hsc_hooks e) {tcForeignImportsHook = Just checkedTcForeignImports}})

-- | Delegate to GHC's own foreign-import typechecking unchanged, then
-- refuse pure declarations of the effect-only RTS labels in
-- 'effectOnlyForeignLabels'.
checkedTcForeignImports
  :: [LForeignDecl GhcRn]
  -> TcM ([Id], [LForeignDecl GhcTc], Bag GlobalRdrElt)
checkedTcForeignImports decls = do
  (ids, tcDecls, gres) <- tcForeignImports' decls
  mapM_ checkEffectOnlyForeign tcDecls
  pure (ids, tcDecls, gres)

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

installCaptureHook :: String -> [String] -> IORef [(String, MstgModule)] -> IORef [(String, [String])] -> G.Ghc ()
installCaptureHook optArg opts pending failures =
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
      liftIO (case exportMstgModule jvm25Profile sinput of
        Left msgs -> record failures (name, msgs)
        -- Direct STG export uses the same per-binding ordinal supply
        -- as JSTG. See Note [Shadowed Local Ordinals (w297-g01)].
        Right mm -> case enforceLintBoundary "capture" True (renameShadowedLocals mm) of
          Left errs -> record failures (name, map lintText errs)
          Right checked -> record pending (name, checked))
      pure (if stgToCmmOmitIfPragmas cfg then mkNameEnv [] else stgLFInfos (stgToCmmPlatform cfg) binds)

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
