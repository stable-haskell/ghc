-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE LambdaCase #-}

-- | Single-responsibility GHC 9.14 version-compat adapter (INV-COMP-001).
--
-- This module is the sole owner of the volatile codegen-input surface the
-- frontend names directly: @GHC.Stg.Syntax@, @GHC.StgToCmm.Config@,
-- @GHC.StgToCmm.Closure@, @GHC.StgToCmm.Layout@ and @GHC.StgToCmm.Types@.
-- Every other in-scope frontend module reaches that surface through the
-- re-exports and @compat*@ helpers here, so the 9.14 -> 9.16 rebase only
-- has to review this one file plus the tier audit.
--
-- Note [GHC 9.14 Adapter Boundary]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pinned toolchain is stable-ghc-9.14. 'supportedGhcVersion' names that
-- source profile (INV-COMP-003); 'checkGhcCompatVersion' fails closed on
-- anything else so a 9.16 (or other) toolchain can never slip through with
-- stale LF-derivation semantics. The @compatStgLFInfos@ derivation is
-- byte-identical to the historical in-hook implementation: CAF/SRT/IPE
-- facts stay conservative and @--jstg-only@ still returns only the pinned
-- pure LF infos, never native codegen.
module GhcJvm.Frontend.GhcCompatAdapter
  ( -- * Version guard
    supportedGhcVersion
  , ghcCompatVersion
  , isSupportedGhcVersion
  , checkGhcCompatVersion
    -- * Re-exported codegen-input STG surface
  , module GHC.Stg.Syntax
  , module GHC.StgToCmm.Types
    -- * Pinned codegen-config accessors
  , compatStgToCmmThisModule
  , compatStgToCmmPlatform
  , compatStgToCmmOmitIfPragmas
    -- * Lambda-form derivation
  , compatEmptyLFInfos
  , compatStgLFInfos
  , compatStgRhsLFInfo
  ) where

import Data.List (isPrefixOf)

import GHC.Platform (Platform)
import GHC.Stg.Syntax
import GHC.StgToCmm.Closure (mkConLFInfo, mkLFReEntrant, mkLFStringLit, mkLFThunk)
import GHC.StgToCmm.Config
  ( StgToCmmConfig
  , stgToCmmOmitIfPragmas
  , stgToCmmPlatform
  , stgToCmmThisModule
  )
import GHC.StgToCmm.Layout (mkArgDescr)
import GHC.StgToCmm.Types
import GHC.Types.Basic (TopLevelFlag (..))
import GHC.Types.Id (Id, idName, idType)
import GHC.Types.Name.Env (mkNameEnv)
import GHC.Types.Var.Set (isEmptyDVarSet)
import GHC.Unit.Module (Module)
import GHC.Utils.Outputable (ppr, text, (<+>))
import GHC.Utils.Panic (assertPpr)
import GHC.Version (cProjectVersion)

-- ---------------------------------------------------------------------------
-- Version guard (see Note [GHC 9.14 Adapter Boundary])
-- ---------------------------------------------------------------------------

-- | The pinned GHC source profile this adapter normalizes (INV-COMP-003).
supportedGhcVersion :: String
supportedGhcVersion = "9.14"

-- | The running compiler's own version string.
ghcCompatVersion :: String
ghcCompatVersion = cProjectVersion

-- | Accept @9.14@ and @9.14.x@ patch releases; refuse everything else so a
-- future 9.16 toolchain fails closed instead of reusing stale derivations.
isSupportedGhcVersion :: String -> Bool
isSupportedGhcVersion v =
  v == supportedGhcVersion || (supportedGhcVersion ++ ".") `isPrefixOf` v

-- | Fail-closed version gate for the adapter boundary.
checkGhcCompatVersion :: String -> Either String ()
checkGhcCompatVersion v
  | isSupportedGhcVersion v = Right ()
  | otherwise =
      Left
        ( "unsupported GHC version for GhcCompatAdapter (want 9.14.x, got "
            ++ v
            ++ "); review the adapter before rebasing past 9.14"
        )

-- ---------------------------------------------------------------------------
-- Pinned codegen-config accessors
-- ---------------------------------------------------------------------------

-- | The module codegen is running for (hook-site @stgToCmmThisModule@).
compatStgToCmmThisModule :: StgToCmmConfig -> Module
compatStgToCmmThisModule = stgToCmmThisModule

-- | The target platform of the codegen config (hook-site @stgToCmmPlatform@).
compatStgToCmmPlatform :: StgToCmmConfig -> Platform
compatStgToCmmPlatform = stgToCmmPlatform

-- | Whether pragma-driven omission applies (@stgToCmmOmitIfPragmas@).
compatStgToCmmOmitIfPragmas :: StgToCmmConfig -> Bool
compatStgToCmmOmitIfPragmas = stgToCmmOmitIfPragmas

-- ---------------------------------------------------------------------------
-- Lambda-form derivation (byte-identical to the historical hook logic)
-- ---------------------------------------------------------------------------

-- | The empty LF environment (hook-site @mkNameEnv []@ for the
-- omit-if-pragmas path).
compatEmptyLFInfos :: ModuleLFInfos
compatEmptyLFInfos = mkNameEnv []

-- | Derive LFInfos from post-unarise bindings using only the pinned pure
-- helpers (the @--jstg-only@ route; CAF/SRT/IPE facts stay conservative).
compatStgLFInfos :: Platform -> [CgStgTopBinding] -> ModuleLFInfos
compatStgLFInfos platform = mkNameEnv . concatMap lfInfos
  where
    lfInfos = \case
      StgTopLifted (StgNonRec binder rhs) ->
        [(idName binder, compatStgRhsLFInfo platform binder rhs)]
      StgTopLifted (StgRec bindings) ->
        [(idName binder, compatStgRhsLFInfo platform binder rhs) | (binder, rhs) <- bindings]
      StgTopStringLit binder _ -> [(idName binder, mkLFStringLit)]

-- | Lambda form of one right-hand side (covers the two 'CgStgRhs'
-- shapes; a future constructor shape fails to compile here first, which
-- is the version boundary working as intended).
compatStgRhsLFInfo :: Platform -> Id -> CgStgRhs -> LambdaFormInfo
compatStgRhsLFInfo platform binder = \case
  StgRhsClosure fvs _ update args _ _ ->
    assertPpr (isEmptyDVarSet fvs) (text "fvs:" <+> ppr fvs) $
      if null args
        then mkLFThunk (idType binder) TopLevel [] update
        else mkLFReEntrant TopLevel [] args (mkArgDescr platform args)
  StgRhsCon _ con _ _ _ _ -> mkConLFInfo con
