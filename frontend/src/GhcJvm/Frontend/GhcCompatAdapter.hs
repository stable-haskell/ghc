-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PatternSynonyms #-}
-- The patterns below carry no explicit signatures on purpose (see
-- Note [Stg Normalizer Compat Shim]), so this module alone opts out of
-- that documentary warning; every other warning stays at @-Wall -Werror@.
{-# OPTIONS_GHC -Wno-missing-pattern-synonym-signatures #-}

-- | Single-responsibility GHC 9.14 version-compat adapter (INV-COMP-001).
--
-- This module is the sole owner of the volatile codegen-input surface the
-- frontend names directly: @GHC.Stg.Syntax@, @GHC.Types.Literal@,
-- @GHC.StgToCmm.Config@, @GHC.StgToCmm.Closure@, @GHC.StgToCmm.Layout@ and
-- @GHC.StgToCmm.Types@.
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
    -- * Core compat shim (see Note [Core Bind Compat Shim])
  , CompatCoreBind
  , CompatTyCon
  , compatCoreBindBndrs
    -- * STG shape compat shim (see Note [Stg Shape Compat Shim])
  , CompatStgTopBinding
  , CompatStgRhs
  , compatStgTopBinders
    -- * STG normalizer compat shim (see Note [Stg Normalizer Compat Shim])
  , CompatStgExpr
  , CompatStgArg
  , CompatStgOp
  , CompatStgAlt
  , CompatAltType
  , CompatLiteral
  , CompatLitNumType
  , CompatUpdateFlag
  , pattern CompatStgTopLifted
  , pattern CompatStgTopStringLit
  , pattern CompatStgNonRec
  , pattern CompatStgRec
  , pattern CompatStgRhsClosure
  , pattern CompatStgRhsCon
  , pattern CompatStgApp
  , pattern CompatStgLit
  , pattern CompatStgConApp
  , pattern CompatStgOpApp
  , pattern CompatStgCase
  , pattern CompatStgLet
  , pattern CompatStgLetNoEscape
  , pattern CompatStgTick
  , pattern CompatStgVarArg
  , pattern CompatStgLitArg
  , pattern CompatStgPrimOp
  , pattern CompatStgPrimCallOp
  , pattern CompatStgFCallOp
  , pattern CompatStgAlt
  , pattern CompatPolyAlt
  , pattern CompatMultiValAlt
  , pattern CompatAlgAlt
  , pattern CompatPrimAlt
  , pattern CompatReEntrant
  , pattern CompatUpdatable
  , pattern CompatSingleEntry
  , pattern CompatJumpedTo
  , pattern CompatLitChar
  , pattern CompatLitNumber
  , pattern CompatLitString
  , pattern CompatLitNullAddr
  , pattern CompatLitRubbish
  , pattern CompatLitFloat
  , pattern CompatLitDouble
  , pattern CompatLitLabel
  , compatLitNumTypeName
  , compatLitNumIsBigNat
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

import GHC.Core (Bind (..))
import GHC.Core.TyCon (TyCon)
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
import GHC.Types.Literal (LitNumType (..), Literal (..))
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
-- Core compat shim
-- ---------------------------------------------------------------------------
--
-- Note [Core Bind Compat Shim]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The hook installer ('GhcJvm.Frontend.MstgPlugin', see Note [Core Bind
-- Compat Shim] in that module) consumes two Core-syntax facts: the binders
-- of a 'Bind' and the 'TyCon' type. Both spellings are version-sensitive
-- GHC internals ('Bind' constructor shape, 'TyCon' representation), so this
-- adapter owns the only direct imports and exposes stable signatures:
-- 'CompatCoreBind' / 'CompatTyCon' aliases plus 'compatCoreBindBndrs',
-- the single case analysis over the 'NonRec' / 'Rec' shape. A future GHC
-- pin that reshapes 'Bind' fails to compile here first, never silently in
-- a consumer. 'Export.hs' keeps its own direct Core imports for the
-- normalizer (a later slot migrates that family); only the hook-installer
-- pair moves behind this shim now.
type CompatCoreBind = Bind Id

type CompatTyCon = TyCon

-- | The binders of one Core binding (hook-site @flattenBind@: @NonRec@
-- holds one binder, @Rec@ holds the pair firsts).
compatCoreBindBndrs :: CompatCoreBind -> [Id]
compatCoreBindBndrs (NonRec b _) = [b]
compatCoreBindBndrs (Rec pairs) = map fst pairs

-- ---------------------------------------------------------------------------
-- STG shape compat shim
-- ---------------------------------------------------------------------------
--
-- Note [Stg Shape Compat Shim]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Codegen-input STG top bindings arrive in exactly three shapes: a lifted
-- 'StgNonRec' pair, a lifted 'StgRec' list, or a 'StgTopStringLit' literal
-- with no right-hand side. Both the constructor spelling and the payload
-- of these shapes are version-sensitive GHC internals, so this adapter
-- owns the single case analysis over them: 'CompatStgTopBinding' /
-- 'CompatStgRhs' pin the 9.14 names behind stable aliases, and
-- 'compatStgTopBinders' is the only place that matches the top-level
-- shape (a string literal yields 'Nothing' for the missing RHS).
-- 'compatStgLFInfos' below is defined in terms of it, so a future GHC pin
-- that reshapes STG fails to compile here first, never silently in a
-- consumer. The blanket @GHC.Stg.Syntax@ re-export stays for the
-- normalizing JSTG serializer ('Export.hs', the Tier-2 owner that still
-- matches RHS/expression shapes directly); a later slot migrates that
-- family onto named helpers the same way Slot 5B did for Core 'Bind'.
type CompatStgTopBinding = CgStgTopBinding

type CompatStgRhs = CgStgRhs

-- | The binders of one codegen-input STG top binding: lifted bindings
-- carry their right-hand sides, a string literal carries none.
compatStgTopBinders :: CompatStgTopBinding -> [(Id, Maybe CompatStgRhs)]
compatStgTopBinders (StgTopLifted (StgNonRec binder rhs)) = [(binder, Just rhs)]
compatStgTopBinders (StgTopLifted (StgRec bindings)) =
  [(binder, Just rhs) | (binder, rhs) <- bindings]
compatStgTopBinders (StgTopStringLit binder _) = [(binder, Nothing)]

-- ---------------------------------------------------------------------------
-- STG normalizer compat shim
-- ---------------------------------------------------------------------------
--
-- Note [Stg Normalizer Compat Shim]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The normalizing JSTG serializer ('GhcJvm.Frontend.Export', the Tier-2
-- owner that reaches codegen-input STG only through this adapter) matches
-- the codegen-input STG top-level, binding, right-hand-side, expression,
-- argument, operation, alternative, and literal families directly. Every
-- constructor spelling and field payload below is version-sensitive GHC
-- 9.14 internal surface ('GHC.Stg.Syntax' for the STG families,
-- 'GHC.Types.Literal' for literals), so this adapter owns the only
-- spelling of that surface: the 'Compat*' aliases pin the 9.14 type
-- names, and the bidirectional 'Compat*' pattern synonyms below are the
-- only case analyses the serializer performs. A future GHC pin that
-- reshapes STG or 'Literal' fails to compile here first, never silently
-- in the serializer. Each pattern erases to the underlying match (zero
-- runtime overhead; the accompanying 'COMPLETE' sets keep the
-- serializer's matches total under @-Wall -Werror@), and the two
-- 'LitNumType' helpers are 'INLINE', so normalization output is
-- byte-identical to the historical direct matches. The patterns carry no
-- explicit signatures on purpose: naming every field type would force
-- this adapter to import 'DataCon', 'PrimOp', 'CostCentreStack' and
-- friends, widening the Tier-2 import statements the tier audit pins;
-- inference keeps that surface minimal, and the module header scopes a
-- single @-Wno-missing-pattern-synonym-signatures@ opt-out to this
-- adapter for exactly that reason (the accompanying 'COMPLETE' sets,
-- not signatures, are what keep the serializer's matches total).
-- Deliberately out of scope:
-- 'AltCon' (a 'GHC.Core' family the serializer already imports
-- explicitly as a sanctioned Tier-2 owner) and the LF family (a later
-- slot migrates that family the same way).
type CompatStgExpr = CgStgExpr

type CompatStgArg = StgArg

type CompatStgOp = StgOp

type CompatStgAlt = CgStgAlt

type CompatAltType = AltType

type CompatLiteral = Literal

type CompatLitNumType = LitNumType

type CompatUpdateFlag = UpdateFlag

-- | Top-level bindings, as matched by the serializer.
pattern CompatStgTopLifted b = StgTopLifted b

pattern CompatStgTopStringLit i bs = StgTopStringLit i bs

-- | Bindings ('groupPairs' in the serializer).
pattern CompatStgNonRec i r = StgNonRec i r

pattern CompatStgRec ps = StgRec ps

-- | Right-hand sides, as matched by the serializer.
pattern CompatStgRhsClosure fvs ccs upd args body ty =
  StgRhsClosure fvs ccs upd args body ty

pattern CompatStgRhsCon ccs dc n ticks args ty =
  StgRhsCon ccs dc n ticks args ty

-- | Expressions, as matched by the serializer.
pattern CompatStgApp f as = StgApp f as

pattern CompatStgLit l = StgLit l

pattern CompatStgConApp dc n as reps = StgConApp dc n as reps

pattern CompatStgOpApp op as ty = StgOpApp op as ty

pattern CompatStgCase scrut b at alts = StgCase scrut b at alts

pattern CompatStgLet ccs b body = StgLet ccs b body

pattern CompatStgLetNoEscape ccs b body = StgLetNoEscape ccs b body

pattern CompatStgTick t body = StgTick t body

-- | Arguments, as matched by the serializer.
pattern CompatStgVarArg i = StgVarArg i

pattern CompatStgLitArg l = StgLitArg l

-- | Operations, as matched by the serializer.
pattern CompatStgPrimOp p = StgPrimOp p

pattern CompatStgPrimCallOp c = StgPrimCallOp c

pattern CompatStgFCallOp c ty = StgFCallOp c ty

-- | Alternatives, as matched by the serializer.
pattern CompatStgAlt con bs r = GenStgAlt con bs r

pattern CompatPolyAlt = PolyAlt

pattern CompatMultiValAlt n = MultiValAlt n

pattern CompatAlgAlt tc = AlgAlt tc

pattern CompatPrimAlt r = PrimAlt r

-- | Update flags, as matched by the serializer.
pattern CompatReEntrant = ReEntrant

pattern CompatUpdatable = Updatable

pattern CompatSingleEntry = SingleEntry

pattern CompatJumpedTo = JumpedTo

-- | Literals, as matched by the serializer.
pattern CompatLitChar c = LitChar c

pattern CompatLitNumber nt n = LitNumber nt n

pattern CompatLitString bs = LitString bs

pattern CompatLitNullAddr = LitNullAddr

pattern CompatLitRubbish a rr = LitRubbish a rr

pattern CompatLitFloat r = LitFloat r

pattern CompatLitDouble r = LitDouble r

pattern CompatLitLabel fs fod = LitLabel fs fod

{-# COMPLETE CompatStgTopLifted, CompatStgTopStringLit #-}
{-# COMPLETE CompatStgNonRec, CompatStgRec #-}
{-# COMPLETE CompatStgRhsClosure, CompatStgRhsCon #-}
{-# COMPLETE CompatStgApp, CompatStgLit, CompatStgConApp, CompatStgOpApp, CompatStgCase, CompatStgLet, CompatStgLetNoEscape, CompatStgTick #-}
{-# COMPLETE CompatStgVarArg, CompatStgLitArg #-}
{-# COMPLETE CompatStgPrimOp, CompatStgPrimCallOp, CompatStgFCallOp #-}
{-# COMPLETE CompatStgAlt #-}
{-# COMPLETE CompatPolyAlt, CompatMultiValAlt, CompatAlgAlt, CompatPrimAlt #-}
{-# COMPLETE CompatReEntrant, CompatUpdatable, CompatSingleEntry, CompatJumpedTo #-}
{-# COMPLETE CompatLitChar, CompatLitNumber, CompatLitString, CompatLitNullAddr, CompatLitRubbish, CompatLitFloat, CompatLitDouble, CompatLitLabel #-}

-- | The serializer's @number@ @type@ vocabulary for one 'LitNumType':
-- total over all nine 9.14 constructors.
compatLitNumTypeName :: CompatLitNumType -> String
compatLitNumTypeName LitNumBigNat = "bignat"
compatLitNumTypeName LitNumInt = "int"
compatLitNumTypeName LitNumInt8 = "int8"
compatLitNumTypeName LitNumInt16 = "int16"
compatLitNumTypeName LitNumInt32 = "int32"
compatLitNumTypeName LitNumInt64 = "int64"
compatLitNumTypeName LitNumWord = "word"
compatLitNumTypeName LitNumWord8 = "word8"
compatLitNumTypeName LitNumWord16 = "word16"
compatLitNumTypeName LitNumWord32 = "word32"
compatLitNumTypeName LitNumWord64 = "word64"
{-# INLINE compatLitNumTypeName #-}

-- | Whether a 'LitNumType' is the arbitrary-precision natural (the
-- serializer's @"bignat"@ feature probe).
compatLitNumIsBigNat :: CompatLitNumType -> Bool
compatLitNumIsBigNat LitNumBigNat = True
compatLitNumIsBigNat _ = False
{-# INLINE compatLitNumIsBigNat #-}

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
-- Defined in terms of 'compatStgTopBinders' (see
-- Note [Stg Shape Compat Shim]), so the top-level shape analysis lives in
-- exactly one place; the mapping is byte-identical to the historical
-- in-hook logic.
compatStgLFInfos :: Platform -> [CompatStgTopBinding] -> ModuleLFInfos
compatStgLFInfos platform = mkNameEnv . concatMap lfInfos
  where
    lfInfos top =
      [(idName binder, rhsLFInfo binder rhs) | (binder, rhs) <- compatStgTopBinders top]
    rhsLFInfo binder (Just rhs) = compatStgRhsLFInfo platform binder rhs
    rhsLFInfo _ Nothing = mkLFStringLit

-- | Lambda form of one right-hand side (covers the two 'CompatStgRhs'
-- shapes; a future constructor shape fails to compile here first, which
-- is the version boundary working as intended).
compatStgRhsLFInfo :: Platform -> Id -> CompatStgRhs -> LambdaFormInfo
compatStgRhsLFInfo platform binder = \case
  StgRhsClosure fvs _ update args _ _ ->
    assertPpr (isEmptyDVarSet fvs) (text "fvs:" <+> ppr fvs) $
      if null args
        then mkLFThunk (idType binder) TopLevel [] update
        else mkLFReEntrant TopLevel [] args (mkArgDescr platform args)
  StgRhsCon _ con _ _ _ _ -> mkConLFInfo con

