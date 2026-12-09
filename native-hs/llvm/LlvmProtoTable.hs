-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE BangPatterns #-}
-- | Whole-module + external-interface generalized prototype resolver.
--
-- Upstream @GHC.CmmToLlvm@ lowers @Cmm@ proc-by-proc in a single
-- streaming pass with no whole-module view, so forward and external
-- calls are emitted through placeholder declarations (@void@ returns,
-- @varargs@, @i64@-instead-of-@ptr@ lanes). A @CallInst@ whose
-- @FunctionType@ disagrees with the callee blocks LLVM's @Inliner@,
-- @IPSCCP@, @DeadArgElim@ and @TailCallElim@. This module scans every
-- 'LlvmFunc' definition, external declaration and 'ICall' site of a
-- module (plus an imported-interface signature manifest) and computes
-- one authoritative 'CanonicalFuncProto' per symbol, then rewrites
-- every declaration and call site to it ('canonicalizeModule').
--
-- Unification discipline:
--
-- * A defined 'LlvmFunc' is always authoritative and is never
--   rewritten (except for duplicate-symbol merging).
-- * Without a definition, an 'InterfaceProtoMap' entry wins over
--   inferred call-site shapes.
-- * Without either, call sites and placeholder declarations are
--   merged to the most general common prototype: any lane where one
--   side carries an address ('TyPtr'/'TyPtrAddr') generalizes to the
--   pointer (pointer provenance is never laundered into 'i64');
--   genuinely distinct integer\/float register widths generalize to
--   the wider width.
-- * Calling-convention clashes with no authoritative definition are
--   reported as 'ProtoConflict'; the first-seen convention is kept so
--   the output stays serializable.
-- * Parameter-count (arity) disagreement is irreconcilable (see
--   Note [Arity-Conflict Canonicalization]): it is reported as an
--   @"arity"@ 'ProtoConflict' (the first-seen parameter list is kept,
--   mirroring the callconv rule) and call sites whose argument count
--   is incompatible with the canonical prototype are left
--   unrewritten, so canonicalization never manufactures a call whose
--   argument count disagrees with its function type (which
--   @opt -passes=verify@ rejects).
module LlvmProtoTable
  ( CanonicalFuncProto (..)
  , ProtoTable
  , InterfaceProtoMap
  , ProtoConflict (..)
  , emptyInterface
  , funcProtoOf
  , protoFuncType
  , buildProtoTable
  , canonicalizeModule
  , pruneDeadProtos
  ) where

import LlvmBitcodeAst

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set

-- ---------------------------------------------------------------------------
-- * Prototypes and conflicts
-- ---------------------------------------------------------------------------

-- | One authoritative generalized prototype for a symbol: return type,
-- parameter types, varargs flag and calling convention. Parameter and
-- return attributes are intentionally excluded: they are optimization
-- hints, never part of prototype agreement.
data CanonicalFuncProto = CanonicalFuncProto
  { cfpRet     :: !LlvmType
  , cfpParams  :: ![LlvmType]
  , cfpVarArgs :: !Bool
  , cfpCC      :: !CallConv
  } deriving (Eq, Ord, Show)

-- | Authoritative prototype per symbol name.
type ProtoTable = Map String CanonicalFuncProto

-- | Imported-interface signature manifest (@.hi@\/ABI summary): entries
-- here outrank anything inferred from local call sites, but never
-- outrank a local definition.
type InterfaceProtoMap = Map String CanonicalFuncProto

-- | An irreconcilable clash found while resolving a symbol.
data ProtoConflict = ProtoConflict
  { pcSymbol :: !String   -- ^ clashing symbol
  , pcKinds  :: ![String] -- ^ machine-readable tags, e.g. "callconv"
  , pcDetail :: !String   -- ^ human-readable explanation
  } deriving (Eq, Show)

-- | Empty interface manifest (closed-world: resolve from the module).
emptyInterface :: InterfaceProtoMap
emptyInterface = Map.empty

-- | Prototype carried by a function declaration or definition
-- (attributes excluded).
funcProtoOf :: LlvmFunc -> CanonicalFuncProto
funcProtoOf f = CanonicalFuncProto
  { cfpRet     = funRetType f
  , cfpParams  = map fst (funParams f)
  , cfpVarArgs = case funBody f of
      -- Declarations cannot spell varargs except through their type.
      -- The writer records varargs on the callee 'TyFun'; a bare
      -- 'LlvmFunc' has no varargs slot, so declarations are
      -- non-varargs here and varargs-ness flows from call sites.
      Nothing -> False
      Just _  -> False
  , cfpCC      = funCallConv f
  }

-- | 'TyFun' spelling of a canonical prototype.
protoFuncType :: CanonicalFuncProto -> LlvmType
protoFuncType p = TyFun (cfpRet p) (cfpParams p) (cfpVarArgs p)

-- ---------------------------------------------------------------------------
-- * Generalization
-- ---------------------------------------------------------------------------

-- | Most general common lane type. Pointer provenance always wins over
-- an integer lane; genuinely distinct scalar register widths widen.
generalizeLane :: LlvmType -> LlvmType -> LlvmType
generalizeLane a b
  | a == b = a
  | otherwise = case (a, b) of
      (TyPtr, TyInt _) -> TyPtr
      (TyInt _, TyPtr) -> TyPtr
      (TyPtrAddr x, TyInt _) -> TyPtrAddr x
      (TyInt _, TyPtrAddr x) -> TyPtrAddr x
      (TyPtr, TyPtrAddr x) -> TyPtrAddr x
      (TyPtrAddr x, TyPtr) -> TyPtrAddr x
      (TyInt x, TyInt y) -> TyInt (max x y)
      (TyFloat, TyDouble) -> TyDouble
      (TyDouble, TyFloat) -> TyDouble
      _ -> a

-- | Most general common return type (same lane discipline).
generalizeRet :: LlvmType -> LlvmType -> LlvmType
generalizeRet TyVoid TyVoid = TyVoid
generalizeRet TyVoid r = r
generalizeRet r TyVoid = r
generalizeRet a b = generalizeLane a b

-- Note [Arity-Conflict Canonicalization]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Parameter-count (arity) disagreement across one symbol's candidate
-- prototypes is irreconcilable: no single function type can serve
-- both a 1-argument and a 2-argument call site (vararg-compatible
-- shapes aside, see 'rewriteCall'). The pre-fix merger silently
-- padded to the longest parameter list and 'rewriteCall' then
-- truncated every shorter call to that type via 'zipWith', emitting
-- calls whose argument count disagrees with their function type.
-- That bitcode sails through 'lintModule' and 'auditModuleQuality'
-- (both compare only the call's type field, which trivially agrees
-- after the rewrite) and is rejected only by the external oracles
-- (@opt -passes=verify@: "Insufficient operands to call"). The fix
-- reports the clash as an @"arity"@ 'ProtoConflict' (the first-seen
-- parameter list is kept, mirroring the callconv rule, so the table
-- stays total and serializable), fails closed in the lowering and
-- linking gates that refuse on any conflict, and leaves incompatible
-- call sites unrewritten (see 'rewriteCall') so no consumer can
-- manufacture the mismatch. Same-arity width\/callconv merging is
-- unchanged.
--
-- | Merge two observed prototypes. Returns the merged prototype plus
-- the irreconcilable clash kinds (@"callconv"@ and\/or @"arity"@;
-- empty when the merge is clean). See Note [Arity-Conflict
-- Canonicalization].
mergeProto :: CanonicalFuncProto -> CanonicalFuncProto
           -> (CanonicalFuncProto, [String])
mergeProto p q =
  let ccClash = cfpCC p /= cfpCC q
      arityClash = length (cfpParams p) /= length (cfpParams q)
      n = max (length (cfpParams p)) (length (cfpParams q))
      pad xs = xs ++ repeat (TyInt 64)
      ps = zipWith generalizeLane (take n (pad (cfpParams p)))
                                    (take n (pad (cfpParams q)))
  in ( CanonicalFuncProto
         { cfpRet     = generalizeRet (cfpRet p) (cfpRet q)
         -- On arity clash no parameter list is authoritative: keep
         -- the first-seen shape (mirroring the callconv rule) and let
         -- the reported conflict fail the lowering\/linking gates.
         , cfpParams  = if arityClash then cfpParams p else ps
         , cfpVarArgs = cfpVarArgs p || cfpVarArgs q
         , cfpCC      = cfpCC p
         }
     , [k | (k, bad) <- [("callconv", ccClash), ("arity", arityClash)]
          , bad]
     )

-- | First-seen-ordered union of clash-kind tags (tiny lists only).
unionKinds :: [String] -> [String] -> [String]
unionKinds xs ys = xs ++ [y | y <- ys, not (y `elem` xs)]

-- ---------------------------------------------------------------------------
-- * Table construction
-- ---------------------------------------------------------------------------

-- | Split an 'ICall' function type into its components, if well-formed.
splitCallTy :: LlvmType -> Maybe (LlvmType, [LlvmType], Bool)
splitCallTy (TyFun r ps va) = Just (r, ps, va)
splitCallTy _ = Nothing

-- | Every direct-call observation @(symbol, convention, prototype)@.
callObservations :: LlvmModule -> [(String, CallConv, CanonicalFuncProto)]
callObservations m =
  [ (name, cc, CanonicalFuncProto r ps va cc)
  | f <- modFuncs m, Just blocks <- [funBody f]
  , blk <- blocks
  , ICall _ cc ty (ValGlobal name) _ _ <- blockInsts blk
  , Just (r, ps, va) <- [splitCallTy ty]
  ]

-- | Scan definitions, declarations, call sites and the interface
-- manifest into one authoritative table plus conflicts.
buildProtoTable :: InterfaceProtoMap -> LlvmModule
                -> (ProtoTable, [ProtoConflict])
buildProtoTable iface m = (table, conflicts)
  where
    funcs = modFuncs m
    defs  = Map.fromList [(funName f, funcProtoOf f)
                         | f <- funcs, isDef f]
    decls = [(funName f, funcProtoOf f)
            | f <- funcs, not (isDef f)]
    obs   = [(n, p) | (n, _, p) <- callObservations m]
    -- Filed once in scan order (see Note [B3 LLVM Emit Perf] in
    -- 'MstgToLlvmBitcode'): resolving a symbol is one map lookup
    -- instead of a scan over every declaration and call site.
    grouped :: Map String [CanonicalFuncProto]
    grouped = Map.fromListWith (flip (++))
      [(n, [p]) | (n, p) <- decls ++ obs]
    names :: Set String
    names = Set.unions
      [ Map.keysSet defs
      , Map.keysSet grouped
      , Map.keysSet iface
      ]
    resolve name =
      case Map.lookup name defs of
        -- A definition is authoritative, full stop.
        Just d  -> (d, [])
        Nothing -> case Map.lookup name iface of
          Just e  -> (e, [])
          Nothing ->
            let cands = Map.findWithDefault [] name grouped
            in case cands of
              []     -> (CanonicalFuncProto TyVoid [] False CCC, [])
              (p:ps) ->
                let (merged, kinds) = mergeAll (p, []) ps
                    step (acc, ks) q =
                      let (mrg, k) = mergeProto acc q
                      in (mrg, unionKinds ks k)
                    -- Total: explicit strict recursion over candidates (no bare 'foldl'').
                    mergeAll acc [] = acc
                    mergeAll acc (q : rest) =
                      let acc' = step acc q in acc' `seq` mergeAll acc' rest
                    ccList = map cfpCC cands
                    arities = map (length . cfpParams) cands
                    -- See Note [Arity-Conflict Canonicalization]: the
                    -- pure-callconv shape below is byte-identical to
                    -- the pre-fix message; arity clashes spell out
                    -- both dimensions.
                    conf = case kinds of
                      [] -> []
                      ["callconv"] ->
                        [ ProtoConflict name ["callconv"]
                            ("call-site calling conventions disagree: "
                              ++ show ccList ++ "; keeping "
                              ++ show (cfpCC merged)) ]
                      _ ->
                        [ ProtoConflict name kinds
                            ("call-site prototypes disagree: conventions "
                              ++ show ccList ++ ", arities "
                              ++ show arities ++ "; keeping "
                              ++ show (cfpCC merged) ++ "/"
                              ++ show (length (cfpParams merged))) ]
                in (merged, conf)
    resolved = Map.fromSet resolve names
    table = Map.map fst resolved
    conflicts = concatMap snd (Map.elems resolved)

    isDef f = case funBody f of
      Just _  -> True
      Nothing -> False

-- ---------------------------------------------------------------------------
-- * Canonicalization
-- ---------------------------------------------------------------------------

-- | Adapt a call argument constant to a canonical parameter type.
-- Only constants carry types in this AST (operand types are otherwise
-- inferred by the writer), so only constants can be re-typed;
-- non-constant values pass through untouched.
adaptArg :: LlvmType -> LlvmValue -> LlvmValue
adaptArg (TyInt w) (ValConst (ConstInt _ n)) =
  ValConst (ConstInt (TyInt w) n)
adaptArg (TyInt w) (ValConstTy _ (ConstInt _ n)) =
  ValConst (ConstInt (TyInt w) n)
adaptArg _ v = v

-- | Rewrite one call site to the canonical prototype. A call site is
-- rewritten only when its argument count is compatible with the
-- canonical parameter list (exact match, or at least as many
-- arguments as fixed parameters for vararg prototypes, whose extras
-- ride the 'repeat' tail of 'ps' below). Anything else is left
-- untouched: rewriting it would manufacture a call whose argument
-- count disagrees with its function type (see Note [Arity-Conflict
-- Canonicalization]).
rewriteCall :: ProtoTable -> LlvmInst -> LlvmInst
rewriteCall table inst = case inst of
  ICall tk _ _ (ValGlobal name) args attrs ->
    case Map.lookup name table of
      Just p
        | callArityOk p args ->
            let ft = protoFuncType p
                ps = cfpParams p ++ repeat (TyInt 64)
                args' = zipWith adaptArg ps args
            in ICall tk (cfpCC p) ft (ValGlobal name) args' attrs
        | otherwise -> inst
      Nothing -> inst
  _ -> inst
  where
    callArityOk p as
      | cfpVarArgs p = length as >= length (cfpParams p)
      | otherwise = length as == length (cfpParams p)

-- | Rewrite one function: merge duplicate symbols (definition beats
-- declaration, otherwise first wins) and reset placeholder
-- declarations to the canonical prototype.
canonFunc :: ProtoTable -> LlvmFunc -> LlvmFunc -> LlvmFunc
canonFunc _ keep dropped
  | isDef keep = keep
  | isDef dropped = dropped
  | otherwise = keep
  where
    isDef f = case funBody f of
      Just _  -> True
      Nothing -> False

-- | Rewrite the whole module to canonical prototypes:
-- every declaration and every direct 'ICall' uses the single
-- authoritative generalized prototype; duplicate symbols merge.
canonicalizeModule :: InterfaceProtoMap -> LlvmModule
                   -> (LlvmModule, [ProtoConflict])
canonicalizeModule iface m = (m', tableConflicts ++ dupConflicts)
  where
    (table, tableConflicts) = buildProtoTable iface m
    deduped = dedup (modFuncs m)
    (kept, dupConflicts) = deduped
    rewriteFunc f = case funBody f of
      Just blocks ->
        f { funBody = Just (map rewriteBlock blocks) }
      Nothing -> case Map.lookup (funName f) table of
        Just p -> f
          { funCallConv = cfpCC p
          , funRetType  = cfpRet p
          , funParams   = map (, []) (cfpParams p)
          }
        Nothing -> f
    rewriteBlock blk =
      blk { blockInsts = map (rewriteCall table) (blockInsts blk) }
    m' = m { modFuncs = map rewriteFunc kept }

    -- Merge by name: definition beats declaration; duplicate
    -- definitions keep the first and report a conflict. Linear: one
    -- map lookup per function plus first-occurrence order tracked on
    -- a reversed list (reversed once at the end), instead of the
    -- quadratic 'break' scan plus @acc ++ [f]@ snoc per function.
    dedup :: [LlvmFunc] -> ([LlvmFunc], [ProtoConflict])
    dedup funcs = (ordered, confs)
      where
        (byName, ordRev, confsRev) = insertAll (Map.empty, [], []) funcs
        -- Total: explicit strict recursion over functions (no bare 'foldl'').
        insertAll acc [] = acc
        insertAll acc (g : rest) =
          let acc' = insert acc g in acc' `seq` insertAll acc' rest
        insert (mp, namesRev, errsRev) f =
          case Map.lookup (funName f) mp of
            Nothing ->
              (Map.insert (funName f) f mp, funName f : namesRev, errsRev)
            Just old ->
              let winner = canonFunc table old f
                  conf = case (funBody old, funBody f) of
                    (Just _, Just _) ->
                      [ ProtoConflict (funName f) ["duplicate-definition"]
                        "two definitions share one symbol; keeping the first" ]
                    _ -> []
              in (Map.insert (funName f) winner mp, namesRev, conf ++ errsRev)
        ordered =
          [ f | name <- reverse ordRev, Just f <- [Map.lookup name byName] ]
        confs = reverse confsRev

-- ---------------------------------------------------------------------------
-- * Dead prototype pruning (B3 Tier-5)
-- ---------------------------------------------------------------------------

-- | Drop unreferenced external declarations (prototypes with no body
-- and no use anywhere in the module). Definitions are always kept,
-- as is every declaration with at least one call-site, global
-- initializer, prefix-data or alias use. Unused @declare@s carry no
-- code and resolve nothing, so dropping them only shrinks the symbol
-- table; the rewrite keeps declaration order and renumbers nothing.
pruneDeadProtos :: LlvmModule -> (LlvmModule, Int)
pruneDeadProtos m = (m { modFuncs = kept }, length (modFuncs m) - length kept)
  where
    used :: Set String
    used = Set.unions
      (map usesInFunc (modFuncs m)
        ++ map usesInGlobal (modGlobals m)
        ++ map usesInAlias (modAliases m))
    kept :: [LlvmFunc]
    kept = [f | f <- modFuncs m, keepFunc f]
    keepFunc f = case funBody f of
      Just _ -> True
      Nothing -> Set.member (funName f) used
    usesInFunc f = case funBody f of
      Nothing -> Set.empty
      Just blocks -> Set.unions
        (map usesInBlock blocks ++ [usesInPrefix (funPrefixData f)])
    usesInPrefix Nothing = Set.empty
    usesInPrefix (Just (_, c)) = usesInConst c
    usesInBlock blk = Set.unions (map usesInInst (blockInsts blk))
    usesInGlobal g = case globInit g of
      Nothing -> Set.empty
      Just c -> usesInConst c
    usesInAlias a = Set.singleton (aliasTarget a)
    usesInInst i = case i of
      ICall _ _ _ c args _ ->
        Set.unions (usesInVal c : map usesInVal args)
      IRet Nothing -> Set.empty
      IRet (Just (_, v)) -> usesInVal v
      IBr _ -> Set.empty
      ICondBr c _ _ -> usesInVal c
      ISwitch _ c _ cases ->
        Set.unions (usesInVal c : map (usesInConst . fst) cases)
      IUnreachable -> Set.empty
      IBinop _ _ _ a b -> Set.union (usesInVal a) (usesInVal b)
      IFNeg _ a -> usesInVal a
      ICast _ a _ -> usesInVal a
      ICmp _ _ a b -> Set.union (usesInVal a) (usesInVal b)
      FCmp _ _ a b -> Set.union (usesInVal a) (usesInVal b)
      ISelect _ c t e ->
        Set.unions [usesInVal c, usesInVal t, usesInVal e]
      IAlloca _ n _ -> usesInVal n
      IGetElementPtr _ _ b idxs ->
        Set.unions (usesInVal b : map usesInVal idxs)
      ILoad _ p _ _ -> usesInVal p
      IStore v p _ _ -> Set.union (usesInVal v) (usesInVal p)
      ILoadAtomic _ p _ _ _ -> usesInVal p
      IStoreAtomic v p _ _ _ -> Set.union (usesInVal v) (usesInVal p)
      IFence _ _ -> Set.empty
      ICmpXchg _ p c n _ _ _ _ ->
        Set.unions [usesInVal p, usesInVal c, usesInVal n]
      IAtomicRMW _ p v _ _ _ _ -> Set.union (usesInVal p) (usesInVal v)
      IPhi _ arms -> Set.unions (map (usesInVal . fst) arms)
      IExtractValue a _ -> usesInVal a
      IInsertValue a v _ -> Set.union (usesInVal a) (usesInVal v)
      IExtractElement v ix -> Set.union (usesInVal v) (usesInVal ix)
      IInsertElement v e ix ->
        Set.unions [usesInVal v, usesInVal e, usesInVal ix]
      IShuffleVector a b ms ->
        Set.unions [usesInVal a, usesInVal b, usesInVal ms]
    usesInVal v = case v of
      ValGlobal g -> Set.singleton g
      ValConst c -> usesInConst c
      ValConstTy _ c -> usesInConst c
      ValArg _ -> Set.empty
      ValTmp _ -> Set.empty
    usesInConst c = case c of
      ConstGlobalAddr g -> Set.singleton g
      ConstArray cs -> Set.unions (map usesInConst cs)
      ConstVector cs -> Set.unions (map usesInConst cs)
      ConstStruct cs -> Set.unions (map usesInConst cs)
      ConstBitCast _ x -> usesInConst x
      ConstPtrToInt _ x -> usesInConst x
      ConstIntToPtr _ x -> usesInConst x
      ConstTrunc _ x -> usesInConst x
      ConstGep _ _ b idxs ->
        Set.unions (usesInConst b : map usesInConst idxs)
      ConstAdd a b -> Set.union (usesInConst a) (usesInConst b)
      ConstSub a b -> Set.union (usesInConst a) (usesInConst b)
      ConstInt _ _ -> Set.empty
      ConstFloat _ -> Set.empty
      ConstDouble _ -> Set.empty
      ConstNull -> Set.empty
      ConstUndef -> Set.empty
      ConstPoison -> Set.empty
      ConstZeroInit -> Set.empty
      ConstCString _ -> Set.empty
      ConstDataArray _ _ -> Set.empty
