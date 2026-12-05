-- SPDX-License-Identifier: Apache-2.0
-- | WasmGC representation normalization: pure MSTG 3.0 preprocessing
-- shared by every 'MstgToWasmGc' entry point.
--
-- 'StgToMstg' emits one spelling per GHC 'PrimRep': every boxed heap
-- value -- function arguments, case binders, constructor fields and
-- operation results of lifted type -- carries @"lifted"@ (see
-- @StgToMstg.repJ@: @BoxedRep (Just Lifted)@; @BoxedRep Nothing@ yields
-- @"boxed"@). The WasmGC lowering resolves those spellings to its
-- generic lifted-heap sort (See Note [Lifted heap references in
-- WasmGC] in MstgToWasmGc); this module owns the spelling vocabulary
-- and the module-level completion the lowering relies on.
module WasmGcRepNorm
  ( heapRepSpellings
  , isHeapRep
  , declareMissingConstructors
  , normalizeModuleForWasmGc
  , canonHeapRep
  , foldBinderHeapReps
  , foldModuleHeapReps
  ) where

import qualified Data.Set as Set
import MstgAst
  ( MstgAlt (..)
  , MstgBind (..)
  , MstgBinder (..)
  , MstgConLayout (..)
  , MstgDataCon (..)
  , MstgExpr (..)
  , MstgItem (..)
  , MstgModule (..)
  , MstgRep (..)
  , MstgRhs (..)
  , MstgTyCon (..)
  )

-- | Heap-pointer representation spellings: the 'StgToMstg' renderings of
-- boxed heap values. @"lifted"@ is @BoxedRep (Just Lifted)@,
-- @"boxed"@ is @BoxedRep Nothing@, and @"unboxed"@ is the spelling the
-- JVM production lowerer already classifies into its generic reference
-- lane ('JvmProductionLower.repLane'). All three denote a heap
-- reference whose statically-known tycon (if any) is carried elsewhere;
-- the WasmGC lowering maps them to its generic closure sort
-- (See Note [Lifted heap references in WasmGC] in MstgToWasmGc).
heapRepSpellings :: [String]
heapRepSpellings = ["lifted", "boxed", "unboxed"]

-- | Whether a representation spelling denotes a generic heap pointer.
isHeapRep :: MstgRep -> Bool
isHeapRep (MstgRep spelling) = spelling `elem` heapRepSpellings

-- | Declare every tycon-listed constructor missing from
-- 'mstgDataCons'. 'StgToMstg' records all constructors of a referenced
-- tycon on the 'MstgTyCon' ('tyConRef') but only materializes
-- descriptors for constructors the module uses ('conRef'), so tycons
-- such as @ghc-internal:[]@ or @Bool@ routinely list constructors
-- with no descriptor. The lowering indexes constructors through their
-- tycon pairs and refuses tycons naming undeclared constructors, so
-- the missing descriptors are completed here with placeholder
-- nullary layouts. Placeholders are inert: no emitted expression
-- references them (every used constructor has a real descriptor from
-- 'conRef'), and any unexpected use still fails closed in the
-- lowering -- constructor argument, binder-count and selector-range
-- checks disagree with the empty layout.
declareMissingConstructors :: MstgModule -> MstgModule
declareMissingConstructors mod_ =
  mod_ {mstgDataCons = mstgDataCons mod_ ++ placeholders}
  where
    declared = Set.fromList [con | MstgDataCon con _ _ _ _ <- mstgDataCons mod_]
    placeholders =
      [ MstgDataCon con ty tag 0 (FieldReps [])
      | MstgTyCon ty pairs <- mstgTyCons mod_
      , (con, tag) <- pairs
      , Set.notMember con declared
      ]

-- | Module-level normalization for the WasmGC lowering: constructor
-- declaration completion. Representation spellings pass through
-- unchanged (the lowering resolves 'isHeapRep' spellings itself, so
-- binding structure, sharing and evaluation order are untouched).
normalizeModuleForWasmGc :: MstgModule -> MstgModule
normalizeModuleForWasmGc = declareMissingConstructors

-- Note [B3 representation folding across WasmGC lowering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'parseRep' in 'MstgToWasmGc' maps every 'isHeapRep' spelling to the
-- same 'RLifted' sort, and constructor field layouts flow through
-- that same parser, so @"boxed"@ and @"unboxed"@ binders and fields
-- already lower exactly like @"lifted"@ ones. 'canonHeapRep' makes
-- that identity explicit up front: binder lanes
-- ('foldBinderHeapReps') and constructor field layouts are rewritten
-- to @"lifted"@, which can only shrink descriptor variance downstream
-- (fewer distinct spellings, identical sorts). Result-rep lanes are
-- deliberately untouched: 'MOp'\/call result reps, 'MPrimAlt'
-- discriminators, closure 'rhsTypeReps', and 'RubbishLit' payloads
-- observe exact spellings elsewhere (the cell-value lane matches
-- @"lifted"@ exactly and refuses anything else), so folding them
-- would flip refusals into accepts instead of preserving behavior.
-- 'foldModuleHeapReps' is total and idempotent, rewrites no binding
-- structure, and composes with 'normalizeModuleForWasmGc' in either
-- order (pinned by the Tier-8 B3 goldens).
--
-- | Canonical heap spelling: @"boxed"@ and @"unboxed"@ denote the
-- same generic heap reference as @"lifted"@, so they fold to it;
-- every other spelling is returned unchanged
-- (See Note [B3 representation folding across WasmGC lowering]).
canonHeapRep :: MstgRep -> MstgRep
canonHeapRep (MstgRep spelling)
  | spelling == "boxed" = MstgRep "lifted"
  | spelling == "unboxed" = MstgRep "lifted"
  | otherwise = MstgRep spelling
--
-- | Fold one binder's representation lanes to canonical heap
-- spellings (See Note [B3 representation folding across WasmGC
-- lowering]).
foldBinderHeapReps :: MstgBinder -> MstgBinder
foldBinderHeapReps binder =
  binder {binderReps = map canonHeapRep (binderReps binder)}
--
-- | Fold one constructor layout's field spellings; unboxed layouts
-- carry no heap fields and pass through
-- (See Note [B3 representation folding across WasmGC lowering]).
foldLayoutHeapReps :: MstgConLayout -> MstgConLayout
foldLayoutHeapReps layout = case layout of
  FieldReps reps -> FieldReps (map canonHeapRep reps)
  UnboxedLayout kind -> UnboxedLayout kind
--
-- | Fold one constructor descriptor's field spellings
-- (See Note [B3 representation folding across WasmGC lowering]).
foldDataConHeapReps :: MstgDataCon -> MstgDataCon
foldDataConHeapReps (MstgDataCon con ty tag arity layout) =
  MstgDataCon con ty tag arity (foldLayoutHeapReps layout)
--
-- | Fold every binder lane and constructor field layout in a module
-- to canonical heap spellings; result-rep lanes pass through
-- untouched (See Note [B3 representation folding across WasmGC
-- lowering]).
foldModuleHeapReps :: MstgModule -> MstgModule
foldModuleHeapReps mod_ =
  mod_
    { mstgDataCons = map foldDataConHeapReps (mstgDataCons mod_)
    , mstgItems = map foldItemHeapReps (mstgItems mod_)
    }
  where
    foldItemHeapReps :: MstgItem -> MstgItem
    foldItemHeapReps item = case item of
      MBindGroup rec binds -> MBindGroup rec (map foldBindHeapReps binds)
      MStringItem binder str -> MStringItem (foldBinderHeapReps binder) str
    foldBindHeapReps :: MstgBind -> MstgBind
    foldBindHeapReps (MstgBind binder rhs) =
      MstgBind (foldBinderHeapReps binder) (foldRhsHeapReps rhs)
    foldRhsHeapReps :: MstgRhs -> MstgRhs
    foldRhsHeapReps rhs = case rhs of
      MClosure upd ccs free args body treps dead ->
        MClosure upd ccs free (map foldBinderHeapReps args)
          (foldExprHeapReps body) treps dead
      MConRhs tag con args reps -> MConRhs tag con args reps
      MThunk sub -> MThunk (foldExprHeapReps sub)
      MSingleEntry sub -> MSingleEntry (foldExprHeapReps sub)
      MSelector field con scrut -> MSelector field con scrut
    foldAltHeapReps :: MstgAlt -> MstgAlt
    foldAltHeapReps (MstgAlt con binders body) =
      MstgAlt con (map foldBinderHeapReps binders) (foldExprHeapReps body)
    foldExprHeapReps :: MstgExpr -> MstgExpr
    foldExprHeapReps expr = case expr of
      MApp fun args -> MApp fun args
      MVar ident -> MVar ident
      MLit lit -> MLit lit
      MCon con args -> MCon con args
      MOp op args resReps ty -> MOp op args resReps ty
      MDirectCall fun args resReps -> MDirectCall fun args resReps
      MPureRecCall fun args depth resReps ->
        MPureRecCall fun args depth resReps
      MUnboxedReturn con args -> MUnboxedReturn con args
      MAllocCon pub con args -> MAllocCon pub con args
      MAllocSelector field con scrut -> MAllocSelector field con scrut
      MRegionVirtualCon con args -> MRegionVirtualCon con args
      MManagedSlice first second third ->
        MManagedSlice first second third
      MMakeHaskellWeak first second third ->
        MMakeHaskellWeak first second third
      MSpeculativeEval arity fast slow ->
        MSpeculativeEval arity (foldExprHeapReps fast) (foldExprHeapReps slow)
      MTick tag sub -> MTick tag (foldExprHeapReps sub)
      MChargeBytes count sub -> MChargeBytes count (foldExprHeapReps sub)
      MSimdCountedLoop width binder arg body ->
        MSimdCountedLoop width (foldBinderHeapReps binder) arg
          (foldExprHeapReps body)
      MTmcLoop binder arg body first second third ->
        MTmcLoop (foldBinderHeapReps binder) arg (foldExprHeapReps body)
          first second third
      MCase scrut binder altType alts ->
        MCase (foldExprHeapReps scrut) (foldBinderHeapReps binder) altType
          (map foldAltHeapReps alts)
      MLet rec binds body ->
        MLet rec (map foldBindHeapReps binds) (foldExprHeapReps body)
      MLetNoEscape rec binds body ->
        MLetNoEscape rec (map foldBindHeapReps binds) (foldExprHeapReps body)
