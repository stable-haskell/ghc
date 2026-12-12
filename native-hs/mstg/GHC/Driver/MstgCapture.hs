-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GADTs #-}
-- | Pinned GHC frontend shared by the unified driver and in-tree pipeline.
-- Capture post-unarisation STG before GHC emits native code.
module GHC.Driver.MstgCapture
  ( captureDriverSources
  , captureExecutableSources
  , runCapture
  ) where

import Control.Exception (SomeException, bracket, try)
import Control.Monad (filterM, forM_, unless)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (group, intercalate, nub, sort, sortOn)
import qualified Data.Set as Set
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getTemporaryDirectory, removePathForcibly)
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
import GHC.Driver.Monad (getSession, modifySession)
import GHC.Driver.Pipeline (runPhase)
import GHC.Driver.Pipeline.Phases (PhaseHook (..), TPhase (..))
import GHC.Driver.Session
  ( DynFlags (..)
  , GeneralFlag (..)
  , gopt_set
  )
import GHC.Platform (Platform)
import GHC.StgToCmm.Config (stgToCmmOmitIfPragmas, stgToCmmPlatform, stgToCmmThisModule)
import GHC.StgToCmm.Closure (mkConLFInfo, mkLFReEntrant, mkLFStringLit, mkLFThunk)
import GHC.StgToCmm.Layout (mkArgDescr)
import GHC.StgToCmm.Types (LambdaFormInfo (..), ModuleLFInfos)
import GHC.Types.Basic (TopLevelFlag (TopLevel))
import GHC.Types.Id (Id, idName, idType)
import GHC.Types.Name.Env (mkNameEnv)
import GHC.Types.SourceFile (HscSource (..))
import GHC.Types.SrcLoc (noLoc)
import GHC.Types.Unique.Supply (initUniqSupply)
import GHC.Types.Var.Set (isEmptyDVarSet)
import GHC.Unit.Module (mkModuleName, moduleName, moduleNameString)
import GHC.Unit.Module.Graph (mgModSummaries)
import GHC.Unit.Module.ModSummary (ms_hsc_src, ms_mod_name)
import GHC.Stg.Syntax (CgStgRhs, CgStgTopBinding, GenStgBinding (..), GenStgRhs (..), GenStgTopBinding (..))
import GHC.Utils.Outputable (ppr, text, (<+>))
import GHC.Utils.TmpFs (TempDir (..))
import GHC.Utils.Panic (assertPpr)
import GHC.Version (cProjectVersion)
import GHC.Driver.Errors.Types (GhcMessage (GhcDriverMessage))
import GHC.Types.Error (isEmptyMessages, mkUnknownDiagnostic)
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
captureDriverSources = captureWith Library

-- Note [GHC owns IO startup]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Preserve the pinned frontend's root for executable builds. Its :Main.main
-- calls runMainIO around the user action. Libraries can declare a module
-- Main without an IO entry, so they suppress that demand. Neither mode links
-- native objects: the target backend consumes the captured STG.
captureExecutableSources
  :: FilePath -> String -> [String] -> [FilePath] -> [FilePath] -> IO (Either String [MstgModule])
captureExecutableSources = captureWith Executable

data CaptureMode = Library | Executable

captureWith
  :: CaptureMode -> FilePath -> String -> [String] -> [FilePath] -> [FilePath]
  -> IO (Either String [MstgModule])
captureWith mode libdir optArg flags includes sources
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
                    (runCaptureWith mode libdir optArg flags includes (nub sources))

-- | The shared capture core: one 'G.runGhc' session over actual target
-- paths with every artifact isolated under @scratch@. The caller owns
-- @scratch@ (the public door removes it; 'compileInTreeModules' keeps
-- it under its caller-owned @tmpRoot@).
runCapture
  :: FilePath -> String -> [String] -> [FilePath] -> [FilePath] -> FilePath
  -> IO (Either String [MstgModule])
runCapture = runCaptureWith Library

runCaptureWith
  :: CaptureMode -> FilePath -> String -> [String] -> [FilePath] -> [FilePath] -> FilePath
  -> IO (Either String [MstgModule])
runCaptureWith mode libdir optArg flags includes sources scratch = do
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
  outcome <- try (G.runGhc (Just libdir) $ do
    env0 <- getSession
    df0 <- G.getSessionDynFlags
    (df1, leftover, _warns) <- G.parseDynamicFlags (hsc_logger env0) df0 (map noLoc dynFlags)
    unless (null leftover) (liftIO (ioError (userError ("unexpected GHC flags: " ++ show (map G.unLoc leftover)))))
    liftIO (initUniqSupply (initialUnique df1) (uniqueIncrement df1))
    let df2 = df1
          -- See Note [GHC owns IO startup].
          { mainModuleNameIs = case mode of
              Library -> mkModuleName ":Main"
              Executable -> mainModuleNameIs df1
          , objectDir = Just objDir
          , hiDir = Just hiDirS
          , hieDir = Just hieDirS
          , stubDir = Just stubDirS
          , dumpDir = Just dumpDirS
          , tmpDir = TempDir tmpDirS
          }
    _ <- G.setSessionDynFlags (gopt_set df2 Opt_ForceRecomp)
    targets <- mapM (\f -> G.guessTarget f Nothing Nothing) sources
    G.setTargets targets
    installNoAsmPhaseHook
    pending <- liftIO (newIORef [])
    failures <- liftIO (newIORef [])
    installCaptureHook optArg (filter (\f -> take 2 f `elem` ["-X", "-f"]) flags) pending failures
    messager <- batchMessager
    (depErrs, graph) <- G.depanalE mkUnknownDiagnostic (Just messager) [] False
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
  pure (finishCapture outcome)

-- | Neutralize downstream native object\/assembler phases since STG was
-- already captured in memory (zero external @clang@\/@as@\/@ld@ spawns).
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

lintText :: LintError -> String
lintText err = "[" ++ lintScope err ++ "] " ++ lintMessage err
