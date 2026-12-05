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
  , heapRepSetB3
  , isHeapRepB3
  , declareMissingConstructors
  , normalizeModuleForWasmGc
  , canonHeapRep
  , foldBinderHeapReps
  , foldModuleHeapReps
  , normalizeModuleB10
  , compactDeadBindingsB10
  , compactTypeTableB10
  , squeezeDeadTopsB10
  ) where

import qualified Data.Set as Set
import MstgAst
  ( MstgAlt (..)
  , MstgAltCon (..)
  , MstgAltType (..)
  , MstgBind (..)
  , MstgBinder (..)
  , MstgConLayout (..)
  , MstgDataCon (..)
  , MstgExpr (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgRep (..)
  , MstgRhs (..)
  , MstgTyCon (..)
  , freeVarsRhsSet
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
-- B10 tightens the stock membership test over 'heapRepSpellings' to
-- three direct equality comparisons: same verdict on every spelling
-- with no list traversal or allocation on this hot lowering predicate
-- (See Note [B10 single-pass rep normalization and dead-table compaction]).
isHeapRep :: MstgRep -> Bool
isHeapRep (MstgRep spelling) =
  spelling == "lifted" || spelling == "boxed" || spelling == "unboxed"

-- Note [B3 WasmGC Emit Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'isHeapRep' hard-codes the three heap spellings as direct
-- equality comparisons. The B3 twin below indexes the same
-- vocabulary from 'heapRepSpellings' once into a strict 'Set'
-- and probes it per spelling: the verdict agrees with 'isHeapRep'
-- on every spelling (including spellings added to the vocabulary
-- later, which the hard-coded disjunction would silently miss),
-- and each probe costs one set lookup instead of a chain of
-- comparisons.

-- | The heap-pointer spelling vocabulary as a strict set, indexed
-- once from 'heapRepSpellings'
-- (See Note [B3 WasmGC Emit Perf]).
heapRepSetB3 :: Set.Set String
heapRepSetB3 = Set.fromList heapRepSpellings

-- | Whether a representation spelling denotes a generic heap
-- pointer, decided with one set probe: agrees with 'isHeapRep'
-- on every spelling (See Note [B3 WasmGC Emit Perf]).
isHeapRepB3 :: MstgRep -> Bool
isHeapRepB3 (MstgRep spelling) = Set.member spelling heapRepSetB3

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

-- Note [B10 single-pass rep normalization and dead-table compaction]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Tier-8 B3 chain ran two full module traversals before lowering:
-- 'normalizeModuleForWasmGc' (one pass to collect the declared
-- constructor set, one list append for the placeholders) followed by
-- 'foldModuleHeapReps' (a second pass over the grown descriptor and
-- item lists). B10 fuses completion and folding into one constructor
-- pass: 'normalizeModuleB10' threads the declared set and the folded
-- descriptors through a single right fold, derives the placeholders
-- from that same set, and folds the items once, so the lowering
-- observes byte-identical input with one fewer descriptor traversal
-- and no intermediate module value (pinned by the Tier-10 B3
-- goldens: the fused output equals the two-pass composition on every
-- corpus module). Result-rep lanes stay untouched exactly as in
-- Tier-8 (See Note [B3 representation folding across WasmGC
-- lowering]).
--
-- 'compactDeadBindingsB10' then drops top-level bindings unreachable
-- from the entry closure through the shared 'freeVarsRhsSet'
-- backbone (the scope-correctness caveat in MstgAst -- closure
-- parameters reading as free -- only over-keeps, so the fixpoint can
-- never drop a live binding). 'compactTypeTableB10' drops tycons no
-- live binding can name -- no used constructor parented under them,
-- no 'MAlgAlt' scrutinee, and no @ref:@ spelling -- together with
-- the descriptors they parent; tycons that survive keep their full
-- pair lists, so the lowering never meets a tycon naming an
-- undeclared constructor. 'squeezeDeadTopsB10' composes the two, so
-- dead test scaffolding shrinks before inference while live corpus
-- modules pass through unchanged. All three are total and
-- idempotent.
--
-- | Fused single-pass completion plus heap-rep folding: byte-identical
-- to @foldModuleHeapReps . normalizeModuleForWasmGc@ with one
-- descriptor traversal instead of two
-- (See Note [B10 single-pass rep normalization and dead-table compaction]).
normalizeModuleB10 :: MstgModule -> MstgModule
normalizeModuleB10 mod_ =
  mod_
    { mstgDataCons = foldedCons ++ placeholders
    , mstgItems = map foldItemB10 (mstgItems mod_)
    }
  where
    (declared, foldedCons) = foldr step (Set.empty, []) (mstgDataCons mod_)
    step (MstgDataCon con ty tag arity layout) (seen, acc) =
      ( Set.insert con seen
      , MstgDataCon con ty tag arity (foldLayoutB10 layout) : acc
      )
    foldLayoutB10 layout = case layout of
      FieldReps reps -> FieldReps (map canonHeapRep reps)
      UnboxedLayout kind -> UnboxedLayout kind
    placeholders =
      [ MstgDataCon con ty tag 0 (FieldReps [])
      | MstgTyCon ty pairs <- mstgTyCons mod_
      , (con, tag) <- pairs
      , Set.notMember con declared
      ]
    -- The item, binding, and expression folders below repeat the
    -- Tier-8 traversal shape so the fused pass cannot drift from the
    -- pinned traversal; only the descriptor loop is fused.
    foldItemB10 :: MstgItem -> MstgItem
    foldItemB10 item = case item of
      MBindGroup rec binds -> MBindGroup rec (map foldBindB10 binds)
      MStringItem binder str -> MStringItem (foldBinderHeapReps binder) str
    foldBindB10 :: MstgBind -> MstgBind
    foldBindB10 (MstgBind binder rhs) =
      MstgBind (foldBinderHeapReps binder) (foldRhsB10 rhs)
    foldRhsB10 :: MstgRhs -> MstgRhs
    foldRhsB10 rhs = case rhs of
      MClosure upd ccs free args body treps dead ->
        MClosure upd ccs free (map foldBinderHeapReps args)
          (foldExprB10 body) treps dead
      MConRhs tag con args reps -> MConRhs tag con args reps
      MThunk sub -> MThunk (foldExprB10 sub)
      MSingleEntry sub -> MSingleEntry (foldExprB10 sub)
      MSelector field con scrut -> MSelector field con scrut
    foldAltB10 :: MstgAlt -> MstgAlt
    foldAltB10 (MstgAlt con binders body) =
      MstgAlt con (map foldBinderHeapReps binders) (foldExprB10 body)
    foldExprB10 :: MstgExpr -> MstgExpr
    foldExprB10 expr = case expr of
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
        MSpeculativeEval arity (foldExprB10 fast) (foldExprB10 slow)
      MTick tag sub -> MTick tag (foldExprB10 sub)
      MChargeBytes count sub -> MChargeBytes count (foldExprB10 sub)
      MSimdCountedLoop width binder arg body ->
        MSimdCountedLoop width (foldBinderHeapReps binder) arg
          (foldExprB10 body)
      MTmcLoop binder arg body first second third ->
        MTmcLoop (foldBinderHeapReps binder) arg (foldExprB10 body)
          first second third
      MCase scrut binder altType alts ->
        MCase (foldExprB10 scrut) (foldBinderHeapReps binder) altType
          (map foldAltB10 alts)
      MLet rec binds body ->
        MLet rec (map foldBindB10 binds) (foldExprB10 body)
      MLetNoEscape rec binds body ->
        MLetNoEscape rec (map foldBindB10 binds) (foldExprB10 body)

-- | Drop top-level bindings unreachable from the entry closure. The
-- live set is the least fixpoint of 'freeVarsRhsSet' over top-level
-- binders starting at the entry; groups left empty are dropped and
-- string items (which the lowering ignores) pass through
-- (See Note [B10 single-pass rep normalization and dead-table compaction]).
compactDeadBindingsB10 :: MstgIdent -> MstgModule -> MstgModule
compactDeadBindingsB10 entry mod_ =
  mod_ {mstgItems = concatMap keepItem (mstgItems mod_)}
  where
    binds :: [(MstgIdent, MstgRhs)]
    binds =
      [ (binderIdent binder, rhs)
      | MBindGroup _ group <- mstgItems mod_
      , MstgBind binder rhs <- group
      ]
    live :: Set.Set MstgIdent
    live = closeLive (Set.singleton entry)
    closeLive seen =
      let seenNext =
            Set.union seen
              (Set.unions
                [ freeVarsRhsSet rhs
                | (ident, rhs) <- binds
                , Set.member ident seen
                ])
      in if seenNext == seen then seen else closeLive seenNext
    keepItem :: MstgItem -> [MstgItem]
    keepItem item = case item of
      MStringItem _ _ -> [item]
      MBindGroup rec group ->
        case [ MstgBind binder rhs
             | MstgBind binder rhs <- group
             , Set.member (binderIdent binder) live
             ] of
          [] -> []
          kept -> [MBindGroup rec kept]

-- | Drop tycons no live binding can name, with the descriptors they
-- parent. A tycon survives when a syntactically used constructor is
-- parented under it, an 'MAlgAlt' scrutinizes it, or a @ref:@ spelling
-- names it; surviving tycons keep their full pair lists
-- (See Note [B10 single-pass rep normalization and dead-table compaction]).
compactTypeTableB10 :: MstgModule -> MstgModule
compactTypeTableB10 mod_ =
  mod_ {mstgTyCons = keptTyCons, mstgDataCons = keptDataCons}
  where
    (usedCons, usedTyCons, usedRefNames) = collectTypeUses mod_
    usedParents =
      Set.fromList
        [ ty
        | MstgDataCon con ty _ _ _ <- mstgDataCons mod_
        , Set.member con usedCons
        ]
    keepTy (MstgTyCon ty _) =
      Set.member ty usedTyCons
        || Set.member (miName ty) usedRefNames
        || Set.member ty usedParents
    keptTyCons = filter keepTy (mstgTyCons mod_)
    keptTySet =
      Set.fromList [ty | MstgTyCon ty _ <- keptTyCons]
    keptDataCons =
      [ dc
      | dc@(MstgDataCon _ ty _ _ _) <- mstgDataCons mod_
      , Set.member ty keptTySet
      ]

-- | Dead top-level and dead table compaction in one pass order:
-- bindings first (so constructors used only by dead bindings release
-- their tycons), then the table
-- (See Note [B10 single-pass rep normalization and dead-table compaction]).
squeezeDeadTopsB10 :: MstgIdent -> MstgModule -> MstgModule
squeezeDeadTopsB10 entry = compactTypeTableB10 . compactDeadBindingsB10 entry

-- | The constructor, tycon, and @ref:@-name uses of one module: every
-- syntactic constructor occurrence, every 'MAlgAlt' scrutinee tycon,
-- and every @ref:@ spelling name across binders, result lanes,
-- layouts, and literals (conservative: an occurrence keeps, never a
-- proof of deadness).
collectTypeUses :: MstgModule -> (Set.Set MstgIdent, Set.Set MstgIdent, Set.Set String)
collectTypeUses mod_ =
  ( Set.unions (map itemConsOf (mstgItems mod_))
  , Set.unions (map itemTysOf (mstgItems mod_))
  , Set.fromList
      [ drop 4 spelling
      | MstgRep spelling <- allRepsOf mod_
      , take 4 spelling == "ref:"
      ]
  )
  where
    itemConsOf = collectItemCons
    itemTysOf = collectItemTys

-- | Every representation spelling in a module: top binders, closure
-- arguments, result lanes, case binders and alternatives, loop
-- binders, layout fields, call and primop result lanes, and literal
-- payloads.
allRepsOf :: MstgModule -> [MstgRep]
allRepsOf mod_ =
  concatMap layoutRepsOf (mstgDataCons mod_)
    ++ concatMap itemRepsOf (mstgItems mod_)
  where
    layoutRepsOf (MstgDataCon _ _ _ _ layout) = case layout of
      FieldReps reps -> reps
      UnboxedLayout _ -> []
    itemRepsOf item = case item of
      MBindGroup _ binds -> concatMap bindRepsOf binds
      MStringItem binder _ -> binderReps binder
    bindRepsOf (MstgBind binder rhs) = binderReps binder ++ rhsRepsOf rhs
    rhsRepsOf rhs = case rhs of
      MClosure _ _ _ args _ treps _ ->
        concatMap binderReps args ++ maybe [] id treps
      MConRhs _ _ _ _ -> []
      MThunk sub -> exprRepsOf sub
      MSingleEntry sub -> exprRepsOf sub
      MSelector _ _ _ -> []
    altRepsOf (MstgAlt _ binders body) =
      concatMap binderReps binders ++ exprRepsOf body
    exprRepsOf expr = case expr of
      MApp _ _ -> []
      MVar _ -> []
      MLit lit -> litRepsOf lit
      MCon _ _ -> []
      MOp _ _ resReps _ -> resReps
      MDirectCall _ _ resReps -> resReps
      MPureRecCall _ _ _ resReps -> resReps
      MUnboxedReturn _ _ -> []
      MAllocCon _ _ _ -> []
      MAllocSelector _ _ _ -> []
      MRegionVirtualCon _ _ -> []
      MManagedSlice _ _ _ -> []
      MMakeHaskellWeak _ _ _ -> []
      MSpeculativeEval _ fast slow -> exprRepsOf fast ++ exprRepsOf slow
      MTick _ sub -> exprRepsOf sub
      MChargeBytes _ sub -> exprRepsOf sub
      MSimdCountedLoop _ binder _ body ->
        binderReps binder ++ exprRepsOf body
      MTmcLoop binder _ nil _ _ _ ->
        binderReps binder ++ exprRepsOf nil
      MCase scrut binder _ alts ->
        exprRepsOf scrut ++ binderReps binder
          ++ concatMap altRepsOf alts
      MLet _ binds body ->
        concatMap bindRepsOf binds ++ exprRepsOf body
      MLetNoEscape _ binds body ->
        concatMap bindRepsOf binds ++ exprRepsOf body
    litRepsOf lit = case lit of
      NumberLit _ _ -> []
      CharLit _ -> []
      StringLit _ -> []
      NullAddrLit -> []
      FloatBits _ -> []
      DoubleBits _ -> []
      LabelLit _ _ -> []
      RubbishLit reps -> reps

-- | Every syntactic constructor occurrence in one item.
collectItemCons :: MstgItem -> Set.Set MstgIdent
collectItemCons item = case item of
  MBindGroup _ binds -> Set.unions (map collectBindCons binds)
  MStringItem _ _ -> Set.empty
  where
    collectBindCons (MstgBind _ rhs) = collectRhsCons rhs
    collectRhsCons rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> collectExprCons body
      MConRhs _ con _ _ -> Set.singleton con
      MThunk sub -> collectExprCons sub
      MSingleEntry sub -> collectExprCons sub
      MSelector _ con _ -> Set.singleton con
    collectAltCons (MstgAlt con _ body) =
      altConCons con
        `Set.union` collectExprCons body
      where
        altConCons MDefaultAlt = Set.empty
        altConCons (MDataAlt ident) = Set.singleton ident
        altConCons (MLitAlt _) = Set.empty
    collectExprCons expr = case expr of
      MApp _ _ -> Set.empty
      MVar _ -> Set.empty
      MLit _ -> Set.empty
      MCon con _ -> Set.singleton con
      MOp _ _ _ _ -> Set.empty
      MCase scrut _ _ alts ->
        collectExprCons scrut
          `Set.union` Set.unions (map collectAltCons alts)
      MLet _ binds body ->
        Set.unions (map collectBindCons binds)
          `Set.union` collectExprCons body
      MLetNoEscape _ binds body ->
        Set.unions (map collectBindCons binds)
          `Set.union` collectExprCons body
      MTick _ sub -> collectExprCons sub
      MChargeBytes _ sub -> collectExprCons sub
      MDirectCall _ _ _ -> Set.empty
      MPureRecCall _ _ _ _ -> Set.empty
      MUnboxedReturn con _ -> Set.singleton con
      MAllocCon _ con _ -> Set.singleton con
      MAllocSelector _ con _ -> Set.singleton con
      MSpeculativeEval _ fast slow ->
        collectExprCons fast `Set.union` collectExprCons slow
      MRegionVirtualCon con _ -> Set.singleton con
      MTmcLoop _ _ nil _ _ _ -> collectExprCons nil
      MManagedSlice _ _ _ -> Set.empty
      MSimdCountedLoop _ _ _ body -> collectExprCons body
      MMakeHaskellWeak _ _ _ -> Set.empty

-- | Every 'MAlgAlt' scrutinee tycon in one item.
collectItemTys :: MstgItem -> Set.Set MstgIdent
collectItemTys item = case item of
  MBindGroup _ binds -> Set.unions (map collectBindTys binds)
  MStringItem _ _ -> Set.empty
  where
    collectBindTys (MstgBind _ rhs) = collectRhsTys rhs
    collectRhsTys rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> collectExprTys body
      MConRhs _ _ _ _ -> Set.empty
      MThunk sub -> collectExprTys sub
      MSingleEntry sub -> collectExprTys sub
      MSelector _ _ _ -> Set.empty
    collectAltTys (MstgAlt _ _ body) = collectExprTys body
    collectExprTys expr = case expr of
      MApp _ _ -> Set.empty
      MVar _ -> Set.empty
      MLit _ -> Set.empty
      MCon _ _ -> Set.empty
      MOp _ _ _ _ -> Set.empty
      MCase scrut _ altType alts ->
        altTyCons altType
          `Set.union` collectExprTys scrut
          `Set.union` Set.unions (map collectAltTys alts)
      MLet _ binds body ->
        Set.unions (map collectBindTys binds)
          `Set.union` collectExprTys body
      MLetNoEscape _ binds body ->
        Set.unions (map collectBindTys binds)
          `Set.union` collectExprTys body
      MTick _ sub -> collectExprTys sub
      MChargeBytes _ sub -> collectExprTys sub
      MDirectCall _ _ _ -> Set.empty
      MPureRecCall _ _ _ _ -> Set.empty
      MUnboxedReturn _ _ -> Set.empty
      MAllocCon _ _ _ -> Set.empty
      MAllocSelector _ _ _ -> Set.empty
      MSpeculativeEval _ fast slow ->
        collectExprTys fast `Set.union` collectExprTys slow
      MRegionVirtualCon _ _ -> Set.empty
      MTmcLoop _ _ nil _ _ _ -> collectExprTys nil
      MManagedSlice _ _ _ -> Set.empty
      MSimdCountedLoop _ _ _ body -> collectExprTys body
      MMakeHaskellWeak _ _ _ -> Set.empty
    altTyCons MPolyAlt = Set.empty
    altTyCons (MMultiAlt _) = Set.empty
    altTyCons (MAlgAlt ty) = Set.singleton ty
    altTyCons (MPrimAlt _) = Set.empty
