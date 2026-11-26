-- SPDX-License-Identifier: Apache-2.0
-- | Opt-in @Core@ semantic-cache hook ('GhcJvm.Frontend.CoreSemCasHook').
--
-- This module is the Haskell companion of the Java @CasPhaseHookAdapter@:
-- it plugs a content-addressed semantic cache into the
-- 'GhcJvm.Frontend.PhaseHooks.fphCoreSemCas' seam without editing the
-- driver. The table is pure and total: a hook answers every lookup,
-- never throws, and never performs I\/O.
--
-- Cache semantics mirror the Java gate exactly. A @(module, Core)@ pair
-- present with an artefact is a deterministic hit on unchanged SCCs
-- ('GhcJvm.Frontend.PhaseHooks.CasHit'); an absent pair is a miss that
-- compiles normally ('GhcJvm.Frontend.PhaseHooks.CasMiss'), so a
-- semantic edit invalidates selectively: only edited pairs miss. A pair
-- recorded corrupt refuses fail-closed with an attributed
-- 'GhcJvm.Frontend.PhaseHooks.PhaseHookRefusal'.
--
-- The hook is opt-in: 'disabledCoreSemCasHook' is the miss-only
-- identity, and 'mkCoreSemCasHook' enables lookup against one snapshot
-- table. Table construction is deterministic: later entries for the
-- same key shadow earlier ones, exactly like 'Data.Map.Strict.fromList'.
--
-- See Note [Frontend PhaseHooks Seam] in "GhcJvm.Frontend.PhaseHooks".
-- See Note [Cas PhaseHook Wiring] in @CasPhaseHookAdapter@.
module GhcJvm.Frontend.CoreSemCasHook
  ( CasTableEntry (..)
  , CoreSemCasTable
  , emptyCoreSemCasTable
  , mkCoreSemCasTable
  , mkCoreSemCasHook
  , disabledCoreSemCasHook
  , frontendPhaseHooksWithCas
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import GhcJvm.Frontend.PhaseHooks
  ( CasLookup (..)
  , CoreSemCasHook
  , FrontendPhaseHooks (..)
  , PhaseHookRefusal (..)
  , noopFrontendPhaseHooks
  )

-- | One cached verdict for a @(module, Core)@ pair: either the cached
-- artefact to reuse, or a recorded-corrupt marker that must refuse
-- fail-closed with its reason.
data CasTableEntry
  = CasEntry String
  | CasCorrupt String
  deriving (Eq, Show)

-- | An immutable snapshot table from @(module, Core)@ pairs to cached
-- verdicts. The snapshot is fixed at construction: later mutation by
-- the caller is impossible, so the same table always yields the same
-- verdict.
newtype CoreSemCasTable = CoreSemCasTable (Map (String, String) CasTableEntry)
  deriving (Eq, Show)

-- | The empty snapshot: every lookup misses, so compilation proceeds
-- normally. The identity table for hook composition.
emptyCoreSemCasTable :: CoreSemCasTable
emptyCoreSemCasTable = CoreSemCasTable Map.empty

-- | Builds a snapshot table from @(key, entry)@ pairs. Later pairs for
-- the same key shadow earlier ones deterministically.
mkCoreSemCasTable :: [((String, String), CasTableEntry)] -> CoreSemCasTable
mkCoreSemCasTable pairs = CoreSemCasTable (Map.fromList pairs)

-- | The miss-only identity hook: every lookup misses, so the driver
-- behaves exactly as if no hook existed.
disabledCoreSemCasHook :: CoreSemCasHook
disabledCoreSemCasHook = \_moduleName _core -> Right CasMiss

-- | Builds the lookup hook for one snapshot table: an exact @(module,
-- Core)@ match hits deterministically, a corrupt marker refuses
-- fail-closed with attribution, and anything else misses.
mkCoreSemCasHook :: CoreSemCasTable -> CoreSemCasHook
mkCoreSemCasHook (CoreSemCasTable table) = \moduleName core ->
  case Map.lookup (moduleName, core) table of
    Nothing -> Right CasMiss
    Just (CasEntry artefact) -> Right (CasHit artefact)
    Just (CasCorrupt reason) -> Left (PhaseHookRefusal "fphCoreSemCas" reason)

-- | The 'GhcJvm.Frontend.PhaseHooks.noopFrontendPhaseHooks' record with
-- only the @Core@ semantic-cache field replaced by a lookup against
-- the given snapshot table. Every other field stays identity.
frontendPhaseHooksWithCas :: CoreSemCasTable -> FrontendPhaseHooks
frontendPhaseHooksWithCas table =
  noopFrontendPhaseHooks { fphCoreSemCas = mkCoreSemCasHook table }
