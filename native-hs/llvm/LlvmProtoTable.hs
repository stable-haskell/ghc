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

-- | Merge two observed prototypes. Returns the merged prototype plus
-- 'True' when the calling conventions clashed irreconcilably.
mergeProto :: CanonicalFuncProto -> CanonicalFuncProto
           -> (CanonicalFuncProto, Bool)
mergeProto p q =
  let n = max (length (cfpParams p)) (length (cfpParams q))
      pad xs = xs ++ repeat (TyInt 64)
      ps = zipWith generalizeLane (take n (pad (cfpParams p)))
                                    (take n (pad (cfpParams q)))
  in ( CanonicalFuncProto
         { cfpRet     = generalizeRet (cfpRet p) (cfpRet q)
         , cfpParams  = ps
         , cfpVarArgs = cfpVarArgs p || cfpVarArgs q
         , cfpCC      = cfpCC p
         }
     , cfpCC p /= cfpCC q
     )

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
    names :: Set String
    names = Set.unions
      [ Map.keysSet defs
      , Map.keysSet (Map.fromList decls)
      , Map.keysSet (Map.fromList obs)
      , Map.keysSet iface
      ]
    resolve name =
      case Map.lookup name defs of
        -- A definition is authoritative, full stop.
        Just d  -> (d, [])
        Nothing -> case Map.lookup name iface of
          Just e  -> (e, [])
          Nothing ->
            let cands = [p | (n, p) <- decls ++ obs, n == name]
            in case cands of
              []     -> (CanonicalFuncProto TyVoid [] False CCC, [])
              (p:ps) ->
                let (merged, clashed) =
                      foldl step (p, False) ps
                    step (acc, c) q =
                      let (mrg, clash) = mergeProto acc q
                      in (mrg, c || clash)
                    ccList = map cfpCC cands
                    conf = if clashed
                      then [ ProtoConflict name ["callconv"]
                             ("call-site calling conventions disagree: "
                               ++ show ccList ++ "; keeping "
                               ++ show (cfpCC merged)) ]
                      else []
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

-- | Rewrite one call site to the canonical prototype.
rewriteCall :: ProtoTable -> LlvmInst -> LlvmInst
rewriteCall table inst = case inst of
  ICall tk _ _ (ValGlobal name) args attrs ->
    case Map.lookup name table of
      Just p ->
        let ft = protoFuncType p
            ps = cfpParams p ++ repeat (TyInt 64)
            args' = zipWith adaptArg ps args
        in ICall tk (cfpCC p) ft (ValGlobal name) args' attrs
      Nothing -> inst
  _ -> inst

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
    -- definitions keep the first and report a conflict.
    dedup :: [LlvmFunc] -> ([LlvmFunc], [ProtoConflict])
    dedup = foldl insert ([], [])
      where
        insert (acc, confs) f = case break ((== funName f) . funName) acc of
          (_, []) -> (acc ++ [f], confs)
          (pre, old : post) ->
            let winner = canonFunc table old f
                conf = case (funBody old, funBody f) of
                  (Just _, Just _) ->
                    [ ProtoConflict (funName f) ["duplicate-definition"]
                      "two definitions share one symbol; keeping the first" ]
                  _ -> []
            in (pre ++ (winner : post), confs ++ conf)
