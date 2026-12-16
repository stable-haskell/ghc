-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE GADTs #-}
-- | STG capture hook for pinned @doBackpack@ concrete-unit sessions.
--
-- Note [Backpack concrete STG capture]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pinned 'GHC.Driver.Backpack.doBackpack' runs three session kinds:
-- @TcSession@ (indefinite unit, @noBackend@, interfaces only),
-- @CompSession@ (concrete or instantiated unit) and @ExeSession@
-- (main unit), the latter two inheriting the outer backend. The
-- production capture door (@GHC.Driver.MstgCapture@) already proves
-- the hook shape: install a @stgToCmmHook@ that converts post-
-- unarisation STG through 'exportMstgModule', lints it, returns real
-- LFInfos, and stub the assembler/merge phases so no native tool
-- ever runs. This module is that hook for Backpack's own nested
-- sessions: the hook lives in the outer 'HscEnv', which
-- @withBkpSession@ derives every sub-session from, so concrete
-- units elaborated by the pinned graph are captured here while
-- @TcSession@ units (never reaching STG) contribute interfaces
-- only, exactly as upstream intends. No object file is written by
-- this hook; the caller lowers the captured modules through the
-- production JVM codegen and fails closed on any hook failure,
-- duplicate @(unit, module)@, or empty capture -- unless the run
-- was genuinely indefinite-only (Note [Backpack indefinite-only
-- capture]).
--
-- Note [Backpack capture failure aborts elaboration]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- An export or lint refusal is recorded and then thrown from this
-- hook, aborting the pinned @load'@ for that unit and therefore
-- the whole @doBackpack@ run: dependent units never elaborate
-- against a module whose STG was not captured, and no progress
-- past the failure is manufactured. (The failed module's own
-- interface may already exist in the ephemeral outputdir -- the
-- pinned pipeline writes interfaces before codegen -- but the
-- concrete session forces recompilation and publication refuses
-- before any jar is built, so it is never trusted or published.)
-- 'finishBackpackCapture' reports every recorded failure, sorted
-- by @(unit, module)@, never only the last-recorded head.
--
-- Note [Backpack inner pragmas and inline modules]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Validated against pinned @GHC.Driver.Backpack@: every module a
-- @.bkp@ recipe elaborates is an inline @DeclD@ carried pre-parsed
-- in the recipe. @hsModuleToModSummary@ synthesises its
-- 'GHC.Driver.Env.ModSummary' with @ms_hspp_opts = dflags@ (the
-- gated session flags), a fake location, and
-- @ms_parsed_mod = Just@ the already-parsed module; no per-module
-- header is re-read and no external @.hs@ file is opened for a
-- @DeclD@. An inner @LANGUAGE@/@OPTIONS_GHC@ pragma in an inline
-- module body therefore cannot enable @TemplateHaskell@, run a
-- splice, or invoke a preprocessor on this lane: parsing and
-- renaming already ran under the recipe-header gate plus the
-- effective-session gate. See Note [Backpack recipe pragma
-- allowlist] in @GHC.Driver.NativeSession@.
--
-- Note [Backpack indefinite-only capture]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A recipe whose every unit carries signature holes (pinned
-- @computeUnitId@ insts non-empty) elaborates entirely through
-- @TcSession@s: @noBackend@, interfaces only, no STG -- exactly
-- upstream (@bkp07@, @bkp31@). Pinned @doBackpack@ succeeds and
-- this capture is legitimately empty; refusing it would invent a
-- stricter language than upstream. The caller therefore records,
-- from pinned session state only (never recipe text), the
-- 'unitIsIndefinite' flag of every unit @doBackpack@'s @addUnit@
-- registered during the run ('recordBackpackUnitKinds').
-- 'finishBackpackCapture' accepts an empty capture only when that
-- record is non-empty and every registered unit is indefinite:
-- any definite unit registered means a concrete compilation was
-- omitted and stays fail-closed, and a run registering nothing
-- (no elaboration at all) fails closed too. No source scanning,
-- regex or filename guessing is involved at any point.
module GHC.Driver.BackpackCapture
  ( BackpackCapture
  , newBackpackCapture
  , installBackpackCapture
  , finishBackpackCapture
  , recordBackpackUnitKinds
  , formatBackpackCaptureFailures
  ) where

import Control.Exception (throwIO)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (group, intercalate, sort, sortOn)
import MstgAst (MstgModule (..), jvm25Profile)
import MstgBridge (renameShadowedLocals)
import MstgLint (enforceLintBoundary, lintMessage)
import StgToMstg (StgInput (..), exportMstgModule)
import qualified GHC as G
import GHC.Driver.Env (hsc_hooks)
import GHC.Driver.Hooks (Hooks (..))
import GHC.Driver.Monad (modifySession, getSession)
import GHC.Driver.Pipeline (runPhase)
import GHC.Driver.Pipeline.Phases (PhaseHook (..), TPhase (..))
import GHC.StgToCmm.Config (stgToCmmOmitIfPragmas, stgToCmmPlatform, stgToCmmThisModule)
import GHC.StgToCmm.Closure (mkConLFInfo, mkLFReEntrant, mkLFStringLit, mkLFThunk)
import GHC.StgToCmm.Layout (mkArgDescr)
import GHC.StgToCmm.Types (LambdaFormInfo (..), ModuleLFInfos)
import GHC.Platform (Platform)
import GHC.Stg.Syntax (CgStgRhs, CgStgTopBinding, GenStgBinding (..), GenStgRhs (..), GenStgTopBinding (..))
import GHC.Types.Basic (TopLevelFlag (TopLevel))
import GHC.Types.Id (Id, idName, idType)
import GHC.Types.Name.Env (mkNameEnv)
import GHC.Types.Var.Set (isEmptyDVarSet)
import GHC.Unit.Module (moduleName, moduleNameString, moduleUnit)
import GHC.Unit.Types (unitString)
import GHC.Utils.Outputable (ppr, text, (<+>))
import GHC.Utils.Panic (assertPpr)
import GHC.Version (cProjectVersion)

-- | Per-Backpack-run capture store, keyed by
-- @(unit, module name)@ so same-named modules from different
-- Backpack units (a signature's elaborated copy and its concrete
-- provider) never collide silently.
data BackpackCapture = BackpackCapture
  { bcHeld :: IORef [((String, String), MstgModule)]
  , bcFailures :: IORef [((String, String), [String])]
  , bcUnitKinds :: IORef [Bool]
  }

newBackpackCapture :: IO BackpackCapture
newBackpackCapture = BackpackCapture <$> newIORef [] <*> newIORef []
                                     <*> newIORef []

-- | Record the 'unitIsIndefinite' flags of the units pinned
-- @doBackpack@ registered during this run, in registration order.
-- See Note [Backpack indefinite-only capture].
recordBackpackUnitKinds :: BackpackCapture -> [Bool] -> IO ()
recordBackpackUnitKinds store kinds =
  writeBC (bcUnitKinds store) kinds

writeBC :: IORef a -> a -> IO ()
writeBC ref val = atomicModifyIORef' ref (\_ -> (val, ()))

recordBC :: IORef [a] -> a -> IO ()
recordBC ref val = atomicModifyIORef' ref (\xs -> (val : xs, ()))

-- | Install the STG capture hook and the no-assembler phase hook
-- into the current session. See Note [Backpack concrete STG capture].
installBackpackCapture :: String -> BackpackCapture -> G.Ghc ()
installBackpackCapture optArg store = do
  installNoAsmBkpHook
  modifySession (\e -> e {hsc_hooks = (hsc_hooks e) {stgToCmmHook = Just hook}})
  where
    hook cfg _ipm tycons _ccs binds = do
      let this = stgToCmmThisModule cfg
          key = (unitString (moduleUnit this), moduleNameString (moduleName this))
          sinput = StgInput
            { siModule = this
            , siOpt = optArg
            , siOptFlags = []
            , siGhcVersion = cProjectVersion
            , siFrontendVersion = "unified-intree-wo"
            , siTyCons = tycons
            , siBinds = binds
            }
      liftIO $ do
        case exportMstgModule jvm25Profile sinput of
          Left msgs -> recordFailureAndAbort store key msgs
          Right mm ->
            case enforceLintBoundary "backpack-capture" True (renameShadowedLocals mm) of
              Left errs -> recordFailureAndAbort store key (map lintText errs)
              Right checked -> recordBC (bcHeld store) (key, checked)
      pure (if stgToCmmOmitIfPragmas cfg then mkNameEnv [] else stgLFInfosBkp (stgToCmmPlatform cfg) binds)
    lintText = lintMessage

-- | Record a capture failure, then abort elaboration by throwing
-- the full sorted failure report. See Note [Backpack capture
-- failure aborts elaboration].
recordFailureAndAbort :: BackpackCapture -> (String, String) -> [String] -> IO a
recordFailureAndAbort store key msgs = do
  recordBC (bcFailures store) (key, msgs)
  allFailed <- readIORef (bcFailures store)
  throwIO (userError (formatBackpackCaptureFailures allFailed))

-- | Every recorded failure, sorted by @(unit, module)@:
-- @backpack capture: module failures: u1/m1: msgs; u2/m2: msgs@.
formatBackpackCaptureFailures :: [((String, String), [String])] -> String
formatBackpackCaptureFailures failed =
  "backpack capture: module failures: "
  ++ intercalate "; " [keyText k ++ ": " ++ intercalate "; " msgs
                      | (k, msgs) <- sortOn fst failed]
  where
    keyText (u, m) = u ++ "/" ++ m

-- | Neutralize downstream native phases, mirroring the production
-- capture door: STG is already captured in memory, so assembler,
-- LLVM and merge phases must never spawn a native tool.
installNoAsmBkpHook :: G.Ghc ()
installNoAsmBkpHook = do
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

-- | Finish a capture fail-closed: hook failures, duplicate
-- @(unit, module)@ captures and an empty capture are all 'Left',
-- except a genuinely indefinite-only run (Note [Backpack
-- indefinite-only capture]), which finishes 'Right' with an empty
-- capture and therefore publishes no jar and no executable.
finishBackpackCapture :: BackpackCapture -> IO (Either String [((String, String), MstgModule)])
finishBackpackCapture store = do
  held <- readIORef (bcHeld store)
  failed <- readIORef (bcFailures store)
  kinds <- readIORef (bcUnitKinds store)
  let names = map fst held
      dups = [n | n : _ : _ <- group (sort names)]
      sorted = sortOn fst held
      keyText (u, m) = u ++ "/" ++ m
      indefiniteOnly = not (null kinds) && all id kinds
  pure $ case failed of
    _ : _ -> Left (formatBackpackCaptureFailures failed)
    [] | not (null dups) -> Left ("backpack capture: duplicate captured module: "
                                  ++ unwords (map keyText dups))
       | null held && indefiniteOnly -> Right []
       | null held -> Left "backpack capture: no STG module captured (fail closed)"
       | otherwise ->
             Right [(k, mm) | (k, mm) <- sorted]

-- | LFInfos from the actual post-STG bindings (mirrors the
-- production capture door's @stgLFInfos@).
stgLFInfosBkp :: Platform -> [CgStgTopBinding] -> ModuleLFInfos
stgLFInfosBkp platform = mkNameEnv . concatMap lfInfos
  where
    lfInfos (StgTopLifted (StgNonRec binder rhs)) = [(idName binder, stgRhsLFInfoBkp platform binder rhs)]
    lfInfos (StgTopLifted (StgRec pairs)) = [(idName binder, stgRhsLFInfoBkp platform binder rhs) | (binder, rhs) <- pairs]
    lfInfos (StgTopStringLit binder _) = [(idName binder, mkLFStringLit)]

stgRhsLFInfoBkp :: Platform -> Id -> CgStgRhs -> LambdaFormInfo
stgRhsLFInfoBkp platform binder rhs = case rhs of
  StgRhsClosure fvs _ update args _ _ ->
    assertPpr (isEmptyDVarSet fvs) (text "fvs:" <+> ppr fvs) $
      if null args
        then mkLFThunk (idType binder) TopLevel [] update
        else mkLFReEntrant TopLevel [] args (mkArgDescr platform args)
  StgRhsCon _ con _ _ _ _ -> mkConLFInfo con
