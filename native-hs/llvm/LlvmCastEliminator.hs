-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE BangPatterns #-}
-- | 'ptrtoint'\/'inttoptr'\/'bitcast' cast-soup elimination with pointer
-- provenance recovery ('LlvmModule -> LlvmModule').
--
-- Upstream @GHC.CmmToLlvm@ launders heap\/code pointers through @i64@
-- (@ptrtoint@, @[N x i64]@ tables, 'ConstPtrToInt', 'inttoptr'), which
-- destroys LLVM @BasicAA@ provenance and blinds @SROA@\/@GVN@. This
-- pass restores it:
--
-- * folds @inttoptr (ptrtoint p)@ to @p@ and @ptrtoint (inttoptr x)@
--   to @x@, including across @phi@ nodes and inter-block SSA edges
--   (a @phi i64@ whose every incoming arm is @ptrtoint ptr_i@, or a
--   redundant pointer-to-pointer @bitcast@ of @ptr_i@, is rewritten to
--   @phi ptr@ first, so downstream @inttoptr@s fold). The folds are
--   width-guarded (B3-W183): the launder must be pointer-sized
--   (@i64@ on the 64-bit machine model, so no address bit is
--   truncated), the destination must preserve the payload type, and
--   the source must be a pointer reference (never an integer);
-- * collapses multi-hop pointer-to-pointer @bitcast@ chains to their
--   already-correctly-typed target in one sweep ('chainTarget'),
--   folds @bitcast (ptrtoint p)@ to @p@ (pointer-sized launder only),
--   folds width-matched @ptrtoint (bitcast (inttoptr x))@ to @x@, and
--   rewrites @ptrtoint (bitcast p)@ to @ptrtoint p@ (same-typed
--   no-op hops only);
-- * folds same-width identity casts (@trunc@\/@zext@\/@sext@\/
--   @fptrunc@\/@fpext@ to their operand's own type, W290) and, in
--   'pruneNarrowingCasts', @trunc (trunc x)@ chains whose outer
--   destination is no wider than the inner truncation;
-- * rewrites @inttoptr (add (ptrtoint p, off))@ pointer arithmetic to
--   @getelementptr i8, ptr p, off@ (pointer-sized add and base, and an
--   integer-typed offset, only);
-- * drops @inttoptr@ applied to an already-@ptr@-typed value at the
--   same destination type, identity @T -> T@, opaque
--   @TyPtr -> TyPtr@ and global-address-to-@TyPtr@ 'CBitCast's
--   (W282), and null-constant @bitcast@s to a pointer type;
-- * folds constant casts ('ConstIntToPtr'\/'ConstPtrToInt' round-trips,
--   @bitcast (global -> ptr)@), each guarded by the same
--   pointer-sized-launder and result-type-preservation checks;
-- * re-types static closure\/info-table globals (@[N x i64]@ holding
--   'ConstPtrToInt' entries) into typed heterogenous
--   @TyStruct [i64, TyPtr, ...]@ globals holding direct
--   'ConstGlobalAddr' entries, and rewrites @getelementptr@+@load@+
--   @inttoptr@ consumers into direct typed @TyPtr@ struct-field loads.
--
-- The rewrite renumbers positional 'ValTmp' references, so dropped
-- instructions never leave dangling indices. Processing iterates to a
-- fixpoint (bounded) so cross-block forward references resolve.
-- Every sweep runs in emission order (or sorted map order); the pass
-- never iterates a hash structure for an output decision, so repeated
-- runs agree structurally (see the determinism leg of the w183 triad).
module LlvmCastEliminator
  ( eliminateCastSoup
  , eliminateCastSoupCounted
  , pruneNarrowingCasts
  , retypeStaticTables
  , TableMap
  , castCount
  , constTypeOf
  , instResultTypeOf
  , producesResult
  ) where

import LlvmBitcodeAst

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set

-- ---------------------------------------------------------------------------
-- * Static table re-typing
-- ---------------------------------------------------------------------------

-- | Retyped globals: name to (struct type, element types).
type TableMap = Map String (LlvmType, [LlvmType])

-- | True when a constant entry is a laundered pointer.
isLaunderedPtr :: LlvmConst -> Bool
isLaunderedPtr (ConstPtrToInt _ (ConstGlobalAddr _)) = True
isLaunderedPtr (ConstBitCast _ (ConstGlobalAddr _)) = True
isLaunderedPtr _ = False

-- | Direct pointer payload of a laundered entry.
unlaunder :: LlvmConst -> LlvmConst
unlaunder (ConstPtrToInt _ c) = c
unlaunder (ConstBitCast _ c) = c
unlaunder c = c

-- | True when a constant is a plain integer tag entry.
isTagEntry :: LlvmConst -> Bool
isTagEntry (ConstInt (TyInt 64) _) = True
isTagEntry _ = False

-- | Re-type @[N x i64]@ globals whose every element is an @i64@ tag
-- or a laundered pointer (with at least one of the latter) into typed
-- heterogenous @TyStruct@ globals holding direct pointer entries.
-- Returns the rewritten module plus the retype map for consumer
-- rewriting.
retypeStaticTables :: LlvmModule -> (LlvmModule, TableMap)
retypeStaticTables m = (m { modGlobals = map retype (modGlobals m) }, tbl)
  where
    tbl = Map.fromList (mapMaybe entry (modGlobals m))
    entry g = case globInit g of
      Just (ConstArray cs)
        | TyArray _ (TyInt 64) <- globType g
        , all (\c -> isTagEntry c || isLaunderedPtr c) cs
        , any isLaunderedPtr cs ->
            let tys = map elemTy cs
            in Just (globName g, (TyStruct False tys, tys))
      _ -> Nothing
    elemTy c
      | isLaunderedPtr c = TyPtr
      | otherwise = TyInt 64
    retype g = case Map.lookup (globName g) tbl of
      Just (sty, tys) -> case globInit g of
        Just (ConstArray cs) -> g
          { globType = sty
          , globInit = Just (ConstStruct (zipWith fixElem tys cs))
          }
        _ -> g
      Nothing -> g
    fixElem ty c
      | ty == TyPtr = unlaunder c
      | otherwise = c

-- ---------------------------------------------------------------------------
-- * Constant folding
-- ---------------------------------------------------------------------------

-- | Best-known type of a constant, when it carries one.
constTypeOf :: LlvmConst -> Maybe LlvmType
constTypeOf (ConstInt t _) = Just t
constTypeOf (ConstFloat _) = Just TyFloat
constTypeOf (ConstDouble _) = Just TyDouble
constTypeOf (ConstGlobalAddr _) = Just TyPtr
constTypeOf (ConstArray (c : _)) = case constTypeOf c of
  Just t -> Just t
  Nothing -> Nothing
constTypeOf (ConstArray []) = Nothing
constTypeOf (ConstVector (c : _)) = constTypeOf c
constTypeOf (ConstVector []) = Nothing
constTypeOf (ConstStruct _) = Nothing
constTypeOf (ConstDataArray t _) = Just t
constTypeOf _ = Nothing

-- | Fold constant casts; 'TableMap' repairs 'ConstGep' source element
-- types over retyped globals.
--
-- Note [B3-W183 constant round-trip guards]: a constant round-trip
-- folds only when the launder is exact. The intermediate integer
-- must be pointer-sized ('TyInt 64': a narrower launder truncates
-- the address, so folding would invent bits), and the surviving
-- payload must already carry the outer destination type (otherwise
-- the fold would change the constant's type). Anything else falls
-- through to the structural cases below, which keep the casts.
constFold :: TableMap -> LlvmConst -> LlvmConst
constFold tbl c = case c of
  ConstIntToPtr t (ConstPtrToInt it inner)
    | it == TyInt 64
    , constTypeOf (constFold tbl inner) == Just t -> constFold tbl inner
  ConstPtrToInt t (ConstIntToPtr _ inner)
    | constTypeOf (constFold tbl inner) == Just t -> constFold tbl inner
  ConstBitCast t inner ->
    let inner' = constFold tbl inner
    in case inner' of
      ConstGlobalAddr g | isPtrTy t -> ConstGlobalAddr g
      -- W282: a null @bitcast@ to a pointer type is the null itself
      -- (the constant takes its type from context under opaque @ptr@).
      ConstNull | isPtrTy t -> ConstNull
      ConstZeroInit | isPtrTy t -> ConstZeroInit
      -- W287: @bitcast (ptrtoint @64 @g)@ to a pointer is @g itself
      -- (pointer-sized launder only, mirroring the instruction fold
      -- in 'foldInst'); to @i64@ it is the @ptrtoint@ itself, an
      -- identity bitcast. Symmetrically @bitcast (inttoptr @64 @x)@
      -- to @i64@ over an @i64@ payload is @x@.
      ConstPtrToInt (TyInt 64) innerC
        | isPtrTy t, isGlobalAddrConst innerC -> innerC
      ConstPtrToInt (TyInt 64) _
        | t == TyInt 64 -> inner'
      ConstIntToPtr (TyInt 64) innerC
        | t == TyInt 64, constTypeOf innerC == Just (TyInt 64) -> innerC
      _ | constTypeOf inner' == Just t -> inner'
        | otherwise -> ConstBitCast t inner'
  ConstGep inb st base idxs
    | ConstGlobalAddr g <- base
    , Just (sty, _) <- Map.lookup g tbl ->
        ConstGep inb sty (constFold tbl base) (map (constFold tbl) idxs)
    | otherwise ->
        ConstGep inb st (constFold tbl base) (map (constFold tbl) idxs)
  ConstArray cs -> ConstArray (map (constFold tbl) cs)
  ConstVector cs -> ConstVector (map (constFold tbl) cs)
  ConstStruct cs -> ConstStruct (map (constFold tbl) cs)
  -- W290: a constant @trunc@ to the payload's own type is the
  -- payload itself (same-width truncation discards no bits).
  ConstTrunc t inner ->
    let inner' = constFold tbl inner
    in if constTypeOf inner' == Just t then inner' else ConstTrunc t inner'
  ConstAdd a b -> ConstAdd (constFold tbl a) (constFold tbl b)
  ConstSub a b -> ConstSub (constFold tbl a) (constFold tbl b)
  ConstIntToPtr t inner -> ConstIntToPtr t (constFold tbl inner)
  ConstPtrToInt t inner -> ConstPtrToInt t (constFold tbl inner)
  _ -> c
  where
    isPtrTy TyPtr = True
    isPtrTy (TyPtrAddr _) = True
    isPtrTy _ = False
    isGlobalAddrConst (ConstGlobalAddr _) = True
    isGlobalAddrConst _ = False

-- ---------------------------------------------------------------------------
-- * Per-function SSA rewrite
-- ---------------------------------------------------------------------------

-- | Resolve a value through a fold map (transitively, cycle-safe).
--
-- Note [B3 resolve fuel]: the fuel counts down on every hop, so a
-- resolution cycle in malformed input terminates instead of looping:
-- the old step re-armed the full budget on every hop, which both
-- stacked an unbounded chain of suspensions and never expired on a
-- cycle.
resolveFold :: Map Int LlvmValue -> LlvmValue -> LlvmValue
resolveFold fm = go (1000000 :: Int)
  where
    go 0 v = v
    go fuel v@(ValTmp k) = case Map.lookup k fm of
      Just v' | v' /= v -> go (fuel - 1) v'
      _ -> v
    go _ v = v

-- | Best-known type of a value given argument types, known function
-- names and already-assigned instruction types.
valTypeOf :: [LlvmType] -> Map String () -> Map Int (Maybe LlvmType)
          -> LlvmValue -> Maybe LlvmType
valTypeOf argTys funcNames instTys v = case v of
  ValArg i -> indexList argTys i
  ValTmp k -> case Map.lookup k instTys of
    Just t -> t
    Nothing -> Nothing
  ValGlobal g
    | Map.member g funcNames -> Just TyPtr
    | otherwise -> Nothing
  ValConst c -> constTypeOf c
  ValConstTy t _ -> Just t

-- | True when a value statically carries an opaque pointer.
isPtrVal :: [LlvmType] -> Map String () -> Map Int (Maybe LlvmType)
         -> LlvmValue -> Bool
isPtrVal argTys funcNames instTys v =
  case valTypeOf argTys funcNames instTys v of
    Just TyPtr -> True
    Just (TyPtrAddr _) -> True
    _ -> case v of
      ValConst (ConstGlobalAddr _) -> True
      _ -> False

-- | True when a value is statically a pointer reference: a known
-- opaque pointer ('isPtrVal'), or any module-global address.
-- 'valTypeOf' only recovers function addresses, but a global
-- variable name is a pointer in LLVM IR just the same, so guards
-- that must accept real emitter output over globals (basic-block
-- address-taken tables, closure-table bases) use this instead of
-- refusing every non-function global. Integers are never accepted.
isPtrRef :: [LlvmType] -> Map String () -> Map Int (Maybe LlvmType)
         -> LlvmValue -> Bool
isPtrRef argTys funcNames instTys v =
  isPtrVal argTys funcNames instTys v || case v of
    ValGlobal _ -> True
    _ -> False

-- | True for opaque pointer types. Every other type is explicitly
-- not a pointer (no wildcard) so a future 'LlvmType' constructor
-- fails the '-Wall -Werror' gate until it is classified here. Named
-- apart from the local width classifier inside 'constFold'.
isPtrType :: LlvmType -> Bool
isPtrType TyPtr = True
isPtrType (TyPtrAddr _) = True
isPtrType TyVoid = False
isPtrType (TyInt _) = False
isPtrType TyFloat = False
isPtrType TyDouble = False
isPtrType (TyArray _ _) = False
isPtrType (TyVector _ _) = False
isPtrType (TyStruct _ _) = False
isPtrType (TyFun _ _ _) = False
isPtrType TyLabel = False
isPtrType TyMetadata = False

-- | Mirror of the writer's result-type assignment, total: unknown
-- resolutions yield 'Nothing' instead of failing. Shared with the
-- quality audit so both passes classify redundant casts identically.
instResultTypeOf :: (LlvmValue -> Maybe LlvmType) -> LlvmInst
                 -> Maybe LlvmType
instResultTypeOf r i = case i of
  IBinop _ _ ty _ _ -> Just ty
  IFNeg ty _ -> Just ty
  ICast _ _ dt -> Just dt
  ICmp _ _ _ _ -> Just (TyInt 1)
  FCmp _ _ _ _ -> Just (TyInt 1)
  ISelect ty _ _ _ -> Just ty
  IAlloca _ _ _ -> Just TyPtr
  IGetElementPtr _ _ _ _ -> Just TyPtr
  ILoad ty _ _ _ -> Just ty
  ILoadAtomic ty _ _ _ _ -> Just ty
  ICmpXchg _ _ c _ _ _ _ _ -> case r c of
    Just ct -> Just (TyStruct False [ct, TyInt 1])
    Nothing -> Nothing
  IAtomicRMW _ _ v _ _ _ _ -> r v
  IPhi ty _ -> Just ty
  IExtractValue a idxs -> case r a of
    Just t -> Just (descend idxs t)
    Nothing -> Nothing
  IInsertValue a _ _ -> r a
  IExtractElement v _ -> case r v of
    Just (TyVector _ et) -> Just et
    _ -> Nothing
  IInsertElement v _ _ -> r v
  IShuffleVector v1 _ msk -> case (r v1, maskLen msk) of
    (Just (TyVector _ et), Just n) -> Just (TyVector n et)
    _ -> Nothing
  ICall _ _ ft _ _ _ -> case ft of
    TyFun TyVoid _ _ -> Nothing
    TyFun rt _ _ -> Just rt
    _ -> Nothing
  _ -> Nothing
  where
    descend [] t = t
    descend (k : ks) (TyStruct b ts) = case indexList ts k of
      Just t -> descend ks t
      Nothing -> TyStruct b ts
    descend _ t = t
    maskLen (ValConst (ConstVector cs)) = Just (fromIntegral (length cs))
    maskLen _ = Nothing

-- | Substitute constants inside a value.
substConst :: TableMap -> LlvmValue -> LlvmValue
substConst tbl (ValConst c) = ValConst (constFold tbl c)
substConst tbl (ValConstTy t c) = ValConstTy t (constFold tbl c)
substConst _ v = v

-- | Substitute all value operands of an instruction.
substInst :: (LlvmValue -> LlvmValue) -> LlvmInst -> LlvmInst
substInst s i = case i of
  IBinop op fl ty a b -> IBinop op fl ty (s a) (s b)
  IFNeg ty a -> IFNeg ty (s a)
  ICast op a dt -> ICast op (s a) dt
  ICmp pr ty a b -> ICmp pr ty (s a) (s b)
  FCmp pr ty a b -> FCmp pr ty (s a) (s b)
  ISelect ty c t e -> ISelect ty (s c) (s t) (s e)
  IAlloca ty n al -> IAlloca ty (s n) al
  IGetElementPtr inb st b idxs -> IGetElementPtr inb st (s b) (map s idxs)
  ILoad ty p al vo -> ILoad ty (s p) al vo
  IStore v p al vo -> IStore (s v) (s p) al vo
  ILoadAtomic ty p al ord sc -> ILoadAtomic ty (s p) al ord sc
  IStoreAtomic v p al ord sc -> IStoreAtomic (s v) (s p) al ord sc
  IFence ord sc -> IFence ord sc
  ICmpXchg wk p c n s1 s2 sc al ->
    ICmpXchg wk (s p) (s c) (s n) s1 s2 sc al
  IAtomicRMW op p v ord sc vo al -> IAtomicRMW op (s p) (s v) ord sc vo al
  IPhi ty arms -> IPhi ty [(s v, bb) | (v, bb) <- arms]
  IExtractValue a idxs -> IExtractValue (s a) idxs
  IInsertValue a v idxs -> IInsertValue (s a) (s v) idxs
  IExtractElement v ix -> IExtractElement (s v) (s ix)
  IInsertElement v e ix -> IInsertElement (s v) (s e) (s ix)
  IShuffleVector a b msk -> IShuffleVector (s a) (s b) (s msk)
  ICall tk cc ft callee args attrs ->
    ICall tk cc ft (s callee) (map s args) attrs
  IRet Nothing -> IRet Nothing
  IRet (Just (ty, v)) -> IRet (Just (ty, s v))
  IBr d -> IBr d
  ICondBr c t e -> ICondBr (s c) t e
  ISwitch ty c d cases -> ISwitch ty (s c) d cases
  IUnreachable -> IUnreachable

-- | Analysis context for one function.
data Ctx = Ctx
  { ctxArgs  :: ![LlvmType]
  , ctxFuncs :: !(Map String ())
  , ctxTbl   :: !TableMap
  }

-- | True when an instruction produces a positional 'ValTmp' result.
-- This mirrors the writer's numbering exactly: 'ValTmp' counts
-- result-producing instructions function-wide in emission order, never
-- raw instruction positions (stores, branches and @void@ calls consume
-- no index).
producesResult :: LlvmInst -> Bool
producesResult i = case i of
  IStore _ _ _ _ -> False
  IStoreAtomic _ _ _ _ _ -> False
  IFence _ _ -> False
  IRet _ -> False
  IBr _ -> False
  ICondBr _ _ _ -> False
  ISwitch _ _ _ _ -> False
  IUnreachable -> False
  ICall _ _ ft _ _ _ -> case ft of
    TyFun TyVoid _ _ -> False
    _ -> True
  _ -> True

-- | Function layout: flat instruction list, flat-index to result-index
-- assignment for producers, and per-block lengths.
layout :: [LlvmBlock] -> ([LlvmInst], Map Int Int, [Int])
layout blocks = (flat, Map.fromList rids, lens)
  where
    flats = map blockInsts blocks
    flat = concat flats
    lens = map length flats
    rids = goRid 0 0 flat
    goRid _ _ [] = []
    goRid fi rid (inst : rest)
      | producesResult inst = (fi, rid) : goRid (fi + 1) (rid + 1) rest
      | otherwise = goRid (fi + 1) rid rest

-- | All 'ValTmp' result indices referenced by an instruction's
-- operands (for use-counting in dead-code sweeping).
usesOf :: LlvmInst -> [Int]
usesOf i = [k | ValTmp k <- operandsOf i]
  where
    operandsOf j = case j of
      IBinop _ _ _ a b -> [a, b]
      IFNeg _ a -> [a]
      ICast _ a _ -> [a]
      ICmp _ _ a b -> [a, b]
      FCmp _ _ a b -> [a, b]
      ISelect _ c t e -> [c, t, e]
      IAlloca _ n _ -> [n]
      IGetElementPtr _ _ b idxs -> b : idxs
      ILoad _ p _ _ -> [p]
      IStore v p _ _ -> [v, p]
      ILoadAtomic _ p _ _ _ -> [p]
      IStoreAtomic v p _ _ _ -> [v, p]
      IFence _ _ -> []
      ICmpXchg _ p c n _ _ _ _ -> [p, c, n]
      IAtomicRMW _ p v _ _ _ _ -> [p, v]
      IPhi _ arms -> map fst arms
      IExtractValue a _ -> [a]
      IInsertValue a v _ -> [a, v]
      IExtractElement v ix -> [v, ix]
      IInsertElement v e ix -> [v, e, ix]
      IShuffleVector a b ms -> [a, b, ms]
      ICall _ _ _ c args _ -> c : args
      IRet Nothing -> []
      IRet (Just (_, v)) -> [v]
      IBr _ -> []
      ICondBr c _ _ -> [c]
      ISwitch _ c _ _ -> [c]
      IUnreachable -> []

-- | Look up the (already substituted) instruction behind a value.
instBehind :: Map Int LlvmInst -> LlvmValue -> Maybe LlvmInst
instBehind im (ValTmp k) = Map.lookup k im
instBehind _ _ = Nothing

-- Note [B3 linear inst map]: the old builder iterated the
-- flat-index-to-result map and resolved every position with
-- 'indexList' (an O(i) scan), costing O(n^2) per function body. The
-- builder below walks the flat list once with its positions and
-- files each instruction under its result index directly: one pass,
-- O(n log n) total.
linearInstMap :: [LlvmInst] -> Map Int Int -> Map Int LlvmInst
linearInstMap flat ridOf = Map.fromList
  [ (rid, inst)
  | (fi, inst) <- zip [0 ..] flat
  , Just rid <- [Map.lookup fi ridOf]
  ]

-- | Phase A: compute the fold map (keyed by result index) and
-- index-preserving rewrites (keyed by flat index) for the current
-- instruction list. Operands resolve through the in-progress fold map,
-- so forward (cross-block) references settle at the fixpoint.
-- Fuel-bounded: at most one new map entry per round can stick, so
-- @2 * n + 8@ rounds always suffice.
phaseA :: Ctx -> [LlvmInst] -> Map Int Int -> Map Int (Maybe LlvmType)
       -> (Map Int LlvmValue, Map Int LlvmInst)
phaseA ctx flat ridOf tys = go (2 * length flat + 8) Map.empty Map.empty
  where
    -- See Note [B3 linear inst map]: one pass, no per-position scan.
    im = linearInstMap flat ridOf
    go 0 fm rw = (fm, rw)
    go fuel fm rw =
      let step (fmAcc, rwAcc, chg) (fi, inst) =
            -- Resolve once and share the result: the old form
            -- resolved twice on the 'ValTmp' path (once to
            -- discriminate, once to rewrite).
            let subst v = substConst (ctxTbl ctx) (resolveFold fmAcc v)
                sub = substInst subst inst
            in case Map.lookup fi ridOf of
              Just rid -> case foldInst ctx tys im fmAcc sub of
                Just v
                  | Map.lookup rid fmAcc /= Just v ->
                      (Map.insert rid v fmAcc, rwAcc, True)
                  | otherwise -> (fmAcc, rwAcc, chg)
                Nothing -> case rewriteInst ctx im tys fmAcc sub of
                  Just inst'
                    | Map.lookup fi rwAcc /= Just inst' ->
                        (fmAcc, Map.insert fi inst' rwAcc, True)
                    | otherwise -> (fmAcc, rwAcc, chg)
                  Nothing -> (fmAcc, rwAcc, chg)
              Nothing -> (fmAcc, rwAcc, chg)
          -- Strict left fold: the accumulator triple is forced every
          -- instruction, so a long body cannot stack (insert, insert,
          -- ...) suspensions behind a lazy 'foldl' (total explicit
          -- recursion replacing 'Data.List.foldl'').
          (fm', rw', changed) = foldStep (fm, rw, False) (zip [0 ..] flat)
          foldStep :: (Map Int LlvmValue, Map Int LlvmInst, Bool)
                   -> [(Int, LlvmInst)]
                   -> (Map Int LlvmValue, Map Int LlvmInst, Bool)
          foldStep acc [] = acc
          foldStep acc (x : xs) =
            let !accNext = step acc x in foldStep accNext xs
      in if changed then go (fuel - 1) fm' rw' else (fm', rw')

-- | Follow a same-typed @bitcast@ chain to its target: from @v0@,
-- walk through consecutive @CBitCast@ producers while each hop is a
-- provable no-op (the operand already carries the hop's destination
-- type), and return the end value when it differs from @v0@ and
-- already carries the outer destination type @dt@. Fuel-bounded, so
-- resolution cycles in malformed input terminate instead of hanging.
chainTarget :: Ctx -> Map Int LlvmInst -> Map Int (Maybe LlvmType)
            -> Map Int LlvmValue -> LlvmType -> LlvmValue
            -> Maybe LlvmValue
chainTarget ctx im tys fm dt v0 =
  let start = resolveFold fm v0
      end = walk (Map.size im + 1) start
  in if end /= start
        && valTypeOf (ctxArgs ctx) (ctxFuncs ctx) tys end == Just dt
       then Just end
       else Nothing
  where
    walk :: Int -> LlvmValue -> LlvmValue
    walk fuel cur = case cur of
      ValTmp j
        | fuel > 0 -> case Map.lookup j im of
            -- The hop operand is resolved once and shared between the
            -- type check and the recursive step (the old form
            -- resolved it twice per hop).
            Just (ICast CBitCast p hdt)
              | valTypeOf (ctxArgs ctx) (ctxFuncs ctx) tys rp
                  == Just hdt ->
                  walk (fuel - 1) rp
              where rp = resolveFold fm p
            _ -> cur
      _ -> cur

-- | Integer constant payload of an operand, with its type.
constIntVal :: LlvmValue -> Maybe (LlvmType, Integer)
constIntVal v = case v of
  ValConst c -> case c of
    ConstInt t n -> Just (t, n)
    _ -> Nothing
  ValConstTy t c -> case c of
    ConstInt _ n -> Just (t, n)
    _ -> Nothing
  ValArg _ -> Nothing
  ValTmp _ -> Nothing
  ValGlobal _ -> Nothing

-- | Commutative operators, every constructor classified explicitly
-- so a future 'Binop' constructor fails '-Wall -Werror' here.
commutativeOp :: Binop -> Bool
commutativeOp BAdd = True
commutativeOp BMul = True
commutativeOp BAnd = True
commutativeOp BOr = True
commutativeOp BXor = True
commutativeOp BSub = False
commutativeOp BUDiv = False
commutativeOp BSDiv = False
commutativeOp BURem = False
commutativeOp BSRem = False
commutativeOp BShl = False
commutativeOp BLShr = False
commutativeOp BAShr = False
commutativeOp BFAdd = True
commutativeOp BFSub = False
commutativeOp BFMul = True
commutativeOp BFDiv = False
commutativeOp BFRem = False

-- | Note [W287 identity arithmetic folds]: @add x, 0@, @mul x, 1@,
-- @and x, -1@, @or x, 0@, @xor x, 0@ (either operand order),
-- @sub x, 0@ and shifts by 0 (constant second) forward @x@. The
-- constant must carry the result width exactly. Forwarding the
-- non-constant operand is poison-exact (the identity operation
-- propagates poison\/undef from @x@ unchanged), unlike absorbing
-- folds such as @mul x, 0@, which are deliberately not made.
identityFold :: LlvmType -> Binop -> LlvmValue -> LlvmValue -> Bool
             -> Maybe LlvmValue
identityFold ty op x c cSecond = case constIntVal c of
  Just (ct, n) | ct == ty -> go n
  _ -> Nothing
  where
    go n = case op of
      BAdd | n == 0 -> Just x
      BMul | n == 1 -> Just x
      BAnd | n == -1 -> Just x
      BOr | n == 0 -> Just x
      BXor | n == 0 -> Just x
      BSub | cSecond && n == 0 -> Just x
      BShl | cSecond && n == 0 -> Just x
      BLShr | cSecond && n == 0 -> Just x
      BAShr | cSecond && n == 0 -> Just x
      BSub -> Nothing
      BShl -> Nothing
      BLShr -> Nothing
      BAShr -> Nothing
      BUDiv -> Nothing
      BSDiv -> Nothing
      BURem -> Nothing
      BSRem -> Nothing
      BAdd -> Nothing
      BMul -> Nothing
      BAnd -> Nothing
      BOr -> Nothing
      BXor -> Nothing
      BFAdd -> Nothing
      BFSub -> Nothing
      BFMul -> Nothing
      BFDiv -> Nothing
      BFRem -> Nothing

-- | Decide whether an instruction (operands already resolved) folds
-- to a forwarded value. Returns the replacement value. The
-- @inttoptr (add ...)@ arithmetic case is handled by 'rewriteInst'
-- (it needs a fresh 'IGetElementPtr', not a forward), so this
-- function returns 'Nothing' for it.
foldInst :: Ctx -> Map Int (Maybe LlvmType) -> Map Int LlvmInst
         -> Map Int LlvmValue -> LlvmInst -> Maybe LlvmValue
foldInst ctx tys im fm inst = case inst of
  ICast CIntToPtr v dt
    -- B3-W183: the round-trip fold needs every fact below. The
    -- launder must be pointer-sized ('TyInt 64': a narrower
    -- intermediate truncates the address, so the round-trip is not
    -- the identity); the destination must be a pointer (an integer
    -- destination is malformed input, never folded away); and the
    -- source must be a pointer reference (never an integer).
    | Just (ICast CPtrToInt p it) <- instBehind im rv
    , it == TyInt 64
    , isPtrType dt
    , isPtrRef (ctxArgs ctx) (ctxFuncs ctx) tys (resolveFold fm p) ->
        Just (resolveFold fm p)
    -- B3-W183: dropping @inttoptr@ over an already-pointer value is
    -- exact only at the same destination type (an address-space
    -- change is a real conversion, never dropped).
    | isPtrVal (ctxArgs ctx) (ctxFuncs ctx) tys rv
    , valTypeOf (ctxArgs ctx) (ctxFuncs ctx) tys rv == Just dt ->
        Just rv
    | otherwise -> Nothing
    where rv = resolveFold fm v
  ICast CPtrToInt v dt ->
    let rv = resolveFold fm v
    in case instBehind im rv of
      -- B3-W183: the reverse round-trip folds only when the outer
      -- destination preserves the payload width exactly (a narrower
      -- destination truncates, a wider one zero-extends: both change
      -- the value, so the fold must refuse).
      Just (ICast CIntToPtr p _)
        | valTypeOf (ctxArgs ctx) (ctxFuncs ctx) tys (resolveFold fm p)
            == Just dt ->
            Just (resolveFold fm p)
      -- B3: @ptrtoint (bitcast (inttoptr x))@ is @x@ when the outer
      -- destination matches @x@'s integer type exactly: the inner
      -- round-trip restores the address bits and the intermediate
      -- pointer @bitcast@ is a same-typed no-op. The width check
      -- keeps the fold exact (no truncation\/extension hiding behind
      -- the casts).
      Just (ICast CBitCast b _)
        | isPtrVal (ctxArgs ctx) (ctxFuncs ctx) tys (resolveFold fm b) ->
            case instBehind im (resolveFold fm b) of
              Just (ICast CIntToPtr x _)
                | valTypeOf (ctxArgs ctx) (ctxFuncs ctx) tys
                    (resolveFold fm x) == Just dt ->
                    Just (resolveFold fm x)
              _ -> Nothing
      _ -> Nothing
  ICast CBitCast v dt ->
    let rv = resolveFold fm v
    in case valTypeOf (ctxArgs ctx) (ctxFuncs ctx) tys rv of
      Just t | t == dt -> Just rv
      _ -> case rv of
        ValConst c
          | constTypeOf (constFold (ctxTbl ctx) c) == Just dt -> Just rv
        -- W282: a global address is an opaque @ptr@, so @bitcast@ to
        -- 'TyPtr' is the identity. ('valTypeOf' only recovers function
        -- globals, so non-function globals reach this arm.) Any other
        -- destination (e.g. an address-space change) survives.
        ValGlobal _
          | dt == TyPtr -> Just rv
        ValTmp j -> case instBehind im (ValTmp j) of
          -- B3-W183: @bitcast (ptrtoint p)@ to a pointer type is @p@
          -- only over a pointer-sized launder: the integer
          -- round-trips the address bits and the outer cast
          -- reinterprets them, so forwarding @p@ is exact. A
          -- narrower launder truncates the address and must survive.
          Just (ICast CPtrToInt p (TyInt 64))
            | isPtrType dt
            , isPtrRef (ctxArgs ctx) (ctxFuncs ctx) tys
                (resolveFold fm p) ->
                Just (resolveFold fm p)
          -- B3: collapse a redundant pointer-to-pointer cast chain:
          -- @bitcast (... (bitcast x))@ where the chain target
          -- already carries the outer destination type forwards to
          -- that target (fewer hops, same no-op semantics on opaque
          -- pointers). Single-hop inputs behave exactly as before.
          _ -> case chainTarget ctx im tys fm dt rv of
            Just target -> Just target
            Nothing -> Nothing
        _ -> Nothing
  -- W290: a same-width @trunc@\/@zext@\/@sext@ (integer) or
  -- @fptrunc@\/@fpext@ (float) cast discards and invents no bits, so
  -- it forwards its operand exactly, mirroring the @CBitCast@ arm
  -- above. Genuinely narrowing or widening casts carry a different
  -- destination type and survive untouched.
  ICast op v dt
    | op `elem` [CTrunc, CZExt, CSExt, CFPTrunc, CFPExt]
    , valTypeOf (ctxArgs ctx) (ctxFuncs ctx) tys (resolveFold fm v)
        == Just dt ->
        Just (resolveFold fm v)
  -- W287: @fneg (fneg x)@ is @x@: 'IFNeg' flips the sign bit, so
  -- the double negation restores every bit pattern exactly,
  -- including NaN payloads and signed zeros.
  IFNeg _ v
    | Just (IFNeg _ x) <- instBehind im (resolveFold fm v) ->
        Just (resolveFold fm x)
  -- W287: identity arithmetic forwards its non-constant operand
  -- (see Note [W287 identity arithmetic folds]).
  IBinop op _ ty a b -> case ty of
    TyInt _ ->
      case identityFold ty op a b True of
        Just v -> Just v
        Nothing
          | commutativeOp op -> identityFold ty op b a False
          | otherwise -> Nothing
    _ -> Nothing
  -- B3: a @select@ with identical arms is the arm itself (LLVM
  -- @instsimplify@ parity). Operands are already resolved above, and
  -- both arms dominate this same-block instruction in lint-clean
  -- input, so forwarding is semantics-preserving.
  ISelect _ _ t e
    | t == e -> Just t
  -- B3: a @phi@ whose every incoming arm is the same always-available
  -- value (constant, argument or global) is that value. The
  -- restriction to non-SSA values keeps the forward valid on every
  -- incoming edge without a dominance query; SSA-carried joins keep
  -- their phi.
  IPhi _ ((v0, _) : rest)
    | all (\(v, _) -> v == v0) rest
    , not (isTmp v0) -> Just v0
    where
      isTmp (ValTmp _) = True
      isTmp _ = False
  _ -> Nothing

-- | Index-preserving rewrites: phi re-typing, GEP source-type repair
-- over retyped globals, typed struct-field loads, and
-- @inttoptr(add)@ to @getelementptr@ lowering.
rewriteInst :: Ctx -> Map Int LlvmInst -> Map Int (Maybe LlvmType)
            -> Map Int LlvmValue -> LlvmInst -> Maybe LlvmInst
rewriteInst ctx im tys fm inst = case inst of
  IPhi (TyInt _) arms ->
    let armsR = [(resolveFold fm v, bb) | (v, bb) <- arms]
        unwrap (ValTmp j) = case Map.lookup j im of
          -- B3-W183: a @ptrtoint@ arm retypes the @phi@ only over a
          -- pointer reference. Laundering an integer (malformed
          -- input) must not promote the @phi@ to @ptr@.
          Just (ICast CPtrToInt p _)
            | isPtrRef (ctxArgs ctx) (ctxFuncs ctx) tys
                       (resolveFold fm p) ->
                Just (resolveFold fm p)
          -- A redundant pointer-to-pointer @bitcast@ launders the same
          -- way: only same-typed no-op hops over a pointer reference
          -- qualify, so the retyped @phi ptr@ is exact.
          Just (ICast CBitCast p hdt)
            | valTypeOf (ctxArgs ctx) (ctxFuncs ctx) tys
                (resolveFold fm p) == Just hdt
            , isPtrRef (ctxArgs ctx) (ctxFuncs ctx) tys
                       (resolveFold fm p) ->
                Just (resolveFold fm p)
          _ -> Nothing
        unwrap _ = Nothing
    in case mapM (\(v, bb) -> fmap (, bb) (unwrap v)) armsR of
      Just ptrArms -> Just (IPhi TyPtr ptrArms)
      Nothing -> Nothing
  IGetElementPtr inb st b idxs
    | ValGlobal g <- resolveFold fm b
    , Just (sty, _) <- Map.lookup g (ctxTbl ctx) ->
        let idxs' = normStructIdxs sty idxs
        in if sty /= st || idxs' /= idxs
           then Just (IGetElementPtr inb sty b idxs')
           else Nothing
    -- See Note [Nested Struct Index Normalization]: every remaining
    -- shape normalizes in place, descending through array- and
    -- vector-rooted sources into nested structs (which used to pass
    -- through with invalid @i64@ struct-step indices).
    | otherwise ->
        let idxs' = normStructIdxs st idxs
        in if idxs' /= idxs
           then Just (IGetElementPtr inb st b idxs')
           else Nothing
  ILoad (TyInt _) p al vo ->
    case fieldTy (resolveFold fm p) of
      Just TyPtr -> Just (ILoad TyPtr p al vo)
      _ -> Nothing
  -- B3-W183: @inttoptr (add ...)@ lowers to a @getelementptr@ only
  -- over a pointer-sized add feeding a pointer destination, with a
  -- pointer-sized base and an integer-typed offset. Anything else
  -- (narrow arithmetic, a pointer-typed offset, an integer
  -- destination) is malformed input and survives untouched.
  ICast CIntToPtr v dt
    | isPtrType dt ->
    let rv = resolveFold fm v
    in case instBehind im rv of
      Just (IBinop BAdd _ (TyInt 64) a b) -> gepFor a b
      _ -> Nothing
  -- B3-W183: @ptrtoint (bitcast p)@ over a same-typed no-op pointer
  -- @bitcast@ is @ptrtoint p@: the address bits are unchanged, so
  -- the integer result is identical. An address-space-changing hop
  -- is a real conversion and survives. Index-preserving (one fewer
  -- cast); the next fixpoint round folds any exposed round-trip.
  ICast CPtrToInt v dt ->
    let rv = resolveFold fm v
    in case instBehind im rv of
      Just (ICast CBitCast p hdt)
        | valTypeOf (ctxArgs ctx) (ctxFuncs ctx) tys (resolveFold fm p)
            == Just hdt
        , isPtrRef (ctxArgs ctx) (ctxFuncs ctx) tys
            (resolveFold fm p) ->
            Just (ICast CPtrToInt (resolveFold fm p) dt)
      _ -> Nothing
  _ -> Nothing
  where
    -- Field type of a GEP into a retyped struct global with a
    -- constant final index.
    fieldTy (ValTmp j) = case Map.lookup j im of
      Just (IGetElementPtr _ _ (ValGlobal g) idxs) ->
        case (Map.lookup g (ctxTbl ctx), lastMay idxs) of
          (Just (_, tys'), Just (ValConst (ConstInt _ k))) ->
            indexList tys' (fromIntegral k)
          _ -> Nothing
      _ -> Nothing
    fieldTy _ = Nothing
    ptrBase x = case instBehind im (resolveFold fm x) of
      Just (ICast CPtrToInt p (TyInt 64))
        | isPtrRef (ctxArgs ctx) (ctxFuncs ctx) tys (resolveFold fm p) ->
            Just (resolveFold fm p)
      _ -> Nothing
    -- An offset is usable only when it is statically integer-typed;
    -- a pointer-typed offset would build an ill-typed @getelementptr@.
    isIntOff x = case valTypeOf (ctxArgs ctx) (ctxFuncs ctx) tys
                              (resolveFold fm x) of
      Just (TyInt _) -> True
      _ -> False
    gepFor a b = case (ptrBase a, ptrBase b) of
      (Just p, _) | isIntOff b ->
        Just (IGetElementPtr False (TyInt 8) p [b])
      (_, Just p) | isIntOff a ->
        Just (IGetElementPtr False (TyInt 8) p [a])
      _ -> Nothing

-- Note [Nested Struct Index Normalization]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- LLVM 21 rejects instruction @getelementptr@s whose struct-step index
-- is not a constant @i32@ (an @i64@ struct index fails verification;
-- a non-constant struct index crashes @opt@ outright), while pointer,
-- array and vector steps accept any integer width, and any index past
-- a scalar step is rejected as well. The walker below mirrors that
-- rule exactly: the first index is the pointer step (kept verbatim),
-- each struct-step constant becomes @i32@, and array\/vector steps
-- keep their width while descending into the element type. The old
-- struct-rooted clause rewrote every trailing constant (including
-- array steps below the struct); the precise walk keeps array steps
-- untouched, which LLVM accepts. Only struct-step constants change,
-- so the rewrite is semantics-preserving. Steps no normalization can
-- repair (non-constant struct steps, indices past a scalar) are kept
-- as-is, and the writer refuses them loudly instead.
normStructIdxs :: LlvmType -> [LlvmValue] -> [LlvmValue]
normStructIdxs _ [] = []
normStructIdxs st (i0 : rest) = i0 : goWalk st rest
  where
    -- An ascribed null-like struct-step index narrows to i32 exactly
    -- like a plain constant: the writer's GEP struct-index rule
    -- blesses only the i32-ascribed null-like spellings (plus plain
    -- i32 constants), so leaving an i64-ascribed null in place would
    -- trip the writer's loud refusal after an otherwise successful
    -- elimination. Non-integer ascriptions and every other shape pass
    -- through untouched to that same refusal.
    toI32 (ValConst (ConstInt _ k)) = ValConst (ConstInt (TyInt 32) k)
    toI32 (ValConstTy (TyInt _) ConstNull) =
      ValConstTy (TyInt 32) ConstNull
    toI32 (ValConstTy (TyInt _) ConstZeroInit) =
      ValConstTy (TyInt 32) ConstZeroInit
    toI32 v = v
    goWalk _ [] = []
    goWalk (TyStruct _ ets) (v : vs) = toI32 v : case v of
      ValConst (ConstInt _ k) -> case indexList ets (fromIntegral k) of
        Just t -> goWalk t vs
        Nothing -> vs
      _other -> vs
    goWalk (TyArray _ e) (v : vs) = v : goWalk e vs
    goWalk (TyVector _ e) (v : vs) = v : goWalk e vs
    goWalk _other vs = vs

-- | Rebuild: renumber and re-emit block by block. Folded result
-- indices forward through @fm@, dead result indices in @drops@
-- vanish, rewritten flat indices emit their replacement, and
-- everything kept is re-emitted with substituted operands.
rebuild :: Ctx -> [LlvmBlock] -> [Int] -> Map Int LlvmValue -> Set Int
        -> Map Int LlvmInst -> ([LlvmBlock], Bool)
rebuild ctx blocks _lens fm drops rw = (newBlocks, changed)
  where
    (_, ridOf, _) = layout blocks
    kept fi = case Map.lookup fi ridOf of
      Just rid -> not (Map.member rid fm || Set.member rid drops)
      Nothing -> True
    keptRids = [rid | (fi, rid) <- Map.toAscList ridOf, kept fi]
    newRid = Map.fromList (zip keptRids [0 ..])
    resolve v = case resolveFold fm v of
      ValTmp k -> case Map.lookup k newRid of
        -- Fold targets always resolve to kept values (folds only
        -- point at existing values, never at dropped ones).
        Just nk -> ValTmp nk
        -- Unreachable without a resolution cycle; keep the stale
        -- reference defensively rather than inventing one.
        Nothing -> ValTmp k
      x -> substConst (ctxTbl ctx) x
    build fi inst = substInst resolve base
      where
        base = case Map.lookup fi rw of
          Just inst' -> inst'
          Nothing -> inst
    buildBlocks _ [] = []
    buildBlocks start (blk : rest) =
      let len = length (blockInsts blk)
          fis = [start .. start + len - 1]
          blk' = blk { blockInsts =
            [build fi inst
            | (fi, inst) <- zip fis (blockInsts blk)
            , kept fi
            ] }
      in blk' : buildBlocks (start + len) rest
    newBlocks = buildBlocks 0 blocks
    changed = not (Map.null fm && Set.null drops && Map.null rw)

-- | Drop unused side-effect-free instructions (casts, arithmetic,
-- comparisons, selects, GEPs, negation, phis and aggregate
-- build\/take-apart forms): the cleanup leftovers that feed nothing.
-- Loads, stores and control flow are never dropped.
deadPure :: Ctx -> [LlvmBlock] -> ([LlvmBlock], Bool)
deadPure ctx blocks
  | Set.null drops = (blocks, False)
  | otherwise =
      let (_, _, lens) = layout blocks
      in rebuild ctx blocks lens Map.empty drops Map.empty
  where
    flat = concatMap blockInsts blocks
    -- One layout shared by the use count and the drop set (the old
    -- form laid out twice), and one zipped pass pairing positions
    -- with result indices (the old form resolved every position with
    -- an O(i) 'indexList' scan for O(n^2) total; see Note [B3 linear
    -- inst map]).
    (_, ridOf, _) = layout blocks
    used = Map.fromListWith (+)
      [(k, 1 :: Int) | i <- flat, k <- usesOf i]
    drops = Set.fromList
      [ rid | (fi, inst) <- zip [0 ..] flat
            , Just rid <- [Map.lookup fi ridOf]
            , Map.findWithDefault 0 rid used == 0
            , pureInst inst ]
    -- Every pure constructor is an explicit 'True' and every other
    -- constructor an explicit 'False' (no wildcard) so a future
    -- 'LlvmInst' constructor fails the '-Wall -Werror' gate until it
    -- is classified here; misclassifying an effectful constructor
    -- would let the sweeper drop it.
    pureInst (IBinop _ _ _ _ _) = True
    pureInst (IFNeg _ _) = True
    pureInst (ICast _ _ _) = True
    pureInst (ICmp _ _ _ _) = True
    pureInst (FCmp _ _ _ _) = True
    pureInst (ISelect _ _ _ _) = True
    pureInst (IGetElementPtr _ _ _ _) = True
    pureInst (IPhi _ _) = True
    pureInst (IExtractValue _ _) = True
    pureInst (IInsertValue _ _ _) = True
    pureInst (IExtractElement _ _) = True
    pureInst (IInsertElement _ _ _) = True
    pureInst (IShuffleVector _ _ _) = True
    pureInst (IAlloca _ _ _) = False
    pureInst (ILoad _ _ _ _) = False
    pureInst (IStore _ _ _ _) = False
    pureInst (ILoadAtomic _ _ _ _ _) = False
    pureInst (IStoreAtomic _ _ _ _ _) = False
    pureInst (IFence _ _) = False
    pureInst (ICmpXchg _ _ _ _ _ _ _ _) = False
    pureInst (IAtomicRMW _ _ _ _ _ _ _) = False
    pureInst (ICall _ _ _ _ _ _) = False
    pureInst (IRet _) = False
    pureInst (IBr _) = False
    pureInst (ICondBr _ _ _) = False
    pureInst (ISwitch _ _ _ _) = False
    pureInst IUnreachable = False

-- | Rewrite one function's blocks to the fixpoint (bounded).
elimBlocks :: Ctx -> [LlvmBlock] -> [LlvmBlock]
elimBlocks ctx = go (10 :: Int)
  where
    go 0 blocks = blocks
    go n blocks =
      let (flat, ridOf, lens) = layout blocks
          tys = blockTypes ctx flat ridOf
          (fm, rw) = phaseA ctx flat ridOf tys
          (b1, c1) = rebuild ctx blocks lens fm Set.empty rw
          (b2, c2) = deadPure ctx b1
      in if c1 || c2 then go (n - 1) b2 else b2

-- | Declared result types per result index. Types resolve against
-- earlier indices only; forward references yield 'Nothing'
-- (conservative, never wrong).
blockTypes :: Ctx -> [LlvmInst] -> Map Int Int
           -> Map Int (Maybe LlvmType)
blockTypes ctx flat ridOf = Map.fromList (go Map.empty (zip [0 ..] flat))
  where
    argTys = ctxArgs ctx
    go :: Map Int (Maybe LlvmType) -> [(Int, LlvmInst)]
       -> [(Int, Maybe LlvmType)]
    go _ [] = []
    go env ((fi, i) : rest) =
      let r (ValArg n) = indexList argTys n
          r (ValTmp k) = case Map.lookup k env of
            Just mt -> mt
            Nothing -> Nothing
          r (ValConst c) = constTypeOf c
          r (ValConstTy t0 _) = Just t0
          r (ValGlobal g)
            | Map.member g (ctxFuncs ctx) = Just TyPtr
            | otherwise = Nothing
          t = instResultTypeOf r i
      in case Map.lookup fi ridOf of
        Just rid -> (rid, t) : go (Map.insert rid t env) rest
        Nothing -> go env rest

-- | Rewrite one function body.
elimFunc :: Map String () -> TableMap -> LlvmFunc -> LlvmFunc
elimFunc funcNames tbl f = case funBody f of
  Nothing -> f
  Just blocks ->
    let ctx = Ctx (map fst (funParams f)) funcNames tbl
    in f { funBody = Just (elimBlocks ctx blocks) }

-- | Top-level pass: re-type static tables, then eliminate cast soup
-- function by function to a fixpoint.
eliminateCastSoup :: LlvmModule -> LlvmModule
eliminateCastSoup m = m
  { modGlobals = map foldGlobal (modGlobals m')
  , modFuncs = map (elimFunc funcNames tbl) (modFuncs m')
  }
  where
    (m', tbl) = retypeStaticTables m
    funcNames = Map.fromList [(funName f, ()) | f <- modFuncs m']
    foldGlobal g = g { globInit = fmap (constFold tbl) (globInit g) }

-- | 'eliminateCastSoup' with a progress counter: laundering casts
-- before minus laundering casts after ('castCount').
eliminateCastSoupCounted :: LlvmModule -> (LlvmModule, Int)
eliminateCastSoupCounted m =
  let m' = eliminateCastSoup m
  in (m', castCount m - castCount m')

-- ---------------------------------------------------------------------------
-- * Sext/trunc narrowing (B3 Tier-5)
-- ---------------------------------------------------------------------------

-- | Fold @trunc (sext x)@ chains: the integer-cast gap Tier-3 leaves
-- behind (Tier-3 narrows @trunc (zext ...)@ and same-kind chains but
-- never looks through @sext@). At the boundary (@width(x)@ equals the
-- destination width) the round-trip is @x@ itself, mirroring Tier-3's
-- @trunc (zext x)@ forward; strictly below it the outer cast narrows
-- in place to @trunc x@, mirroring Tier-3's @zext@ narrowing
-- argument. Wider destinations are left alone (invalid IR is the
-- writer's refusal, never this pass's rewrite). Runs to a fixpoint
-- (bounded) and renumbers densely, so one round can expose the next.
pruneNarrowingCasts :: LlvmModule -> (LlvmModule, Int)
pruneNarrowingCasts m = (m { modFuncs = fns }, total)
  where
    funcNames = Map.fromList [(funName f, ()) | f <- modFuncs m]
    results = map (narrowFunc funcNames) (modFuncs m)
    fns = map fst results
    total = sum (map snd results)

-- | Narrow one function's @trunc (sext x)@ chains to a fixpoint.
narrowFunc :: Map String () -> LlvmFunc -> (LlvmFunc, Int)
narrowFunc funcNames f = case funBody f of
  Nothing -> (f, 0)
  Just blocks ->
    let ctx = Ctx (map fst (funParams f)) funcNames Map.empty
        (blocksNext, n) = goNarrow 10 ctx blocks 0
    in (f { funBody = Just blocksNext }, n)
  where
    goNarrow :: Int -> Ctx -> [LlvmBlock] -> Int -> ([LlvmBlock], Int)
    goNarrow 0 _ blks acc = (blks, acc)
    goNarrow fuel ctx blks acc =
      let (flat, ridOf, lens) = layout blks
          tys = blockTypes ctx flat ridOf
          -- See Note [B3 linear inst map]: one pass, no per-position
          -- scan.
          im = linearInstMap flat ridOf
          -- Strict left fold so the map pair cannot stack suspensions
          -- over a long body (total explicit recursion replacing
          -- 'Data.List.foldl'').
          stepped = foldNarrow (Map.empty, Map.empty) (zip [0 ..] flat)
          foldNarrow :: (Map Int LlvmValue, Map Int LlvmInst)
                     -> [(Int, LlvmInst)]
                     -> (Map Int LlvmValue, Map Int LlvmInst)
          foldNarrow st [] = st
          foldNarrow st (x : xs) =
            let !stNext = narrowStep ctx tys im ridOf st x
            in foldNarrow stNext xs
          (fm, rw) = stepped
      in if Map.null fm && Map.null rw
           then (blks, acc)
           else let (blksNext, _) = rebuild ctx blks lens fm Set.empty rw
                in goNarrow (fuel - 1) ctx blksNext
                     (acc + Map.size fm + Map.size rw)

-- | Classify one instruction: a boundary round-trip folds to the
-- inner operand ('Left'), a narrowing chain rewrites in place
-- ('Right'), anything else is untouched ('Nothing').
narrowStep :: Ctx -> Map Int (Maybe LlvmType) -> Map Int LlvmInst
           -> Map Int Int
           -> (Map Int LlvmValue, Map Int LlvmInst)
           -> (Int, LlvmInst)
           -> (Map Int LlvmValue, Map Int LlvmInst)
narrowStep ctx tys im ridOf (fm, rw) (fi, inst) =
  case Map.lookup fi ridOf of
    Just rid -> case narrowRule ctx tys im rid inst of
      Just (Left v)
        | Map.lookup rid fm /= Just v -> (Map.insert rid v fm, rw)
        | otherwise -> (fm, rw)
      Just (Right inst')
        | Map.lookup fi rw /= Just inst' -> (fm, Map.insert fi inst' rw)
        | otherwise -> (fm, rw)
      Nothing -> (fm, rw)
    Nothing -> (fm, rw)

-- | The @trunc (sext x)@ \/ @trunc (zext x)@ rule (W287): boundary
-- widths forward, narrower
-- destinations rewrite in place. The @x /= ValTmp rid@ guard rejects
-- resolution cycles in malformed input (mirroring Tier-3's boundary
-- guards), and wider destinations are refused.
narrowRule :: Ctx -> Map Int (Maybe LlvmType) -> Map Int LlvmInst
           -> Int -> LlvmInst -> Maybe (Either LlvmValue LlvmInst)
narrowRule ctx tys im rid inst = case inst of
  ICast CTrunc v (TyInt m) -> case instBehind im v of
    Just (ICast CSExt x _) -> narrowWith x
    -- W287: @trunc (zext x)@ is the same dead cast as the 'CSExt'
    -- case: the low @m@ bits survive both compositions unchanged.
    Just (ICast CZExt x _) -> narrowWith x
    -- W290: @trunc (trunc x)@ narrows in place only when the outer
    -- destination is no wider than the inner truncation: the low
    -- bits then agree. A wider outer destination would invent the
    -- discarded middle bits, so that chain survives untouched.
    Just (ICast CTrunc x (TyInt wi)) -> narrowTruncWith x wi
    _ -> Nothing
    where
      narrowWith x
        | x == ValTmp rid = Nothing
        | otherwise = case widthOf x of
            Just w
              | w == m -> Just (Left x)
              | m < w -> Just (Right (ICast CTrunc x (TyInt m)))
            _ -> Nothing
      -- See the @CTrunc@ arm above: only an outer destination no
      -- wider than the inner truncation (@m <= wi@) may narrow in
      -- place; equality of source and destination widths forwards.
      narrowTruncWith x wi
        | x == ValTmp rid = Nothing
        | otherwise = case widthOf x of
            Just w
              | w == m && m <= wi -> Just (Left x)
              | m < w && m <= wi -> Just (Right (ICast CTrunc x (TyInt m)))
            _ -> Nothing
  _ -> Nothing
  where
    widthOf :: LlvmValue -> Maybe Int
    widthOf v = case tyOf v of
      Just (TyInt w) -> Just w
      _ -> Nothing
    tyOf :: LlvmValue -> Maybe LlvmType
    tyOf v = case v of
      ValArg n -> indexList (ctxArgs ctx) n
      ValTmp k -> case Map.lookup k tys of
        Just mt -> mt
        Nothing -> Nothing
      ValConst c -> constTypeOf c
      ValConstTy t _ -> Just t
      ValGlobal g
        | Map.member g (ctxFuncs ctx) -> Just TyPtr
        | otherwise -> Nothing

-- | Count remaining pointer\/integer laundering casts (instructions
-- and constants alike): 'CPtrToInt', 'CIntToPtr', 'ConstPtrToInt',
-- 'ConstIntToPtr' and redundant 'TyPtr -> TyPtr' 'CBitCast's.
castCount :: LlvmModule -> Int
castCount m =
  sum (map countFunc (modFuncs m)) + sum (map countGlob (modGlobals m))
  where
    countGlob g = case globInit g of
      Just c -> countConst c
      Nothing -> 0
    countFunc f = case funBody f of
      Just blocks -> sum (map countInst (concatMap blockInsts blocks))
      Nothing -> 0
    countInst i = case i of
      ICast CPtrToInt _ _ -> 1
      ICast CIntToPtr _ _ -> 1
      ICast CBitCast (ValConst (ConstGlobalAddr _)) TyPtr -> 1
      ICast CBitCast _ _ -> 0
      ICall _ _ _ c args _ ->
        countVal c + sum (map countVal args)
      _ -> sum (map countVal (operands i))
    operands i = case i of
      IBinop _ _ _ a b -> [a, b]
      IFNeg _ a -> [a]
      ICast _ a _ -> [a]
      ICmp _ _ a b -> [a, b]
      FCmp _ _ a b -> [a, b]
      ISelect _ c t e -> [c, t, e]
      IAlloca _ n _ -> [n]
      IGetElementPtr _ _ b idxs -> b : idxs
      ILoad _ p _ _ -> [p]
      IStore v p _ _ -> [v, p]
      ILoadAtomic _ p _ _ _ -> [p]
      IStoreAtomic v p _ _ _ -> [v, p]
      ICmpXchg _ p c n _ _ _ _ -> [p, c, n]
      IAtomicRMW _ p v _ _ _ _ -> [p, v]
      IPhi _ arms -> map fst arms
      IExtractValue a _ -> [a]
      IInsertValue a v _ -> [a, v]
      IExtractElement v ix -> [v, ix]
      IInsertElement v e ix -> [v, e, ix]
      IShuffleVector a b ms -> [a, b, ms]
      IRet (Just (_, v)) -> [v]
      IRet Nothing -> []
      ICondBr c _ _ -> [c]
      ISwitch _ c _ _ -> [c]
      _ -> []
    countVal (ValConst c) = countConst c
    countVal (ValConstTy _ c) = countConst c
    countVal _ = 0
    countConst c = case c of
      ConstPtrToInt _ _ -> 1
      ConstIntToPtr _ _ -> 1
      ConstBitCast TyPtr (ConstGlobalAddr _) -> 1
      ConstBitCast _ inner -> countConst inner
      ConstArray cs -> sum (map countConst cs)
      ConstVector cs -> sum (map countConst cs)
      ConstStruct cs -> sum (map countConst cs)
      ConstGep _ _ b idxs -> countConst b + sum (map countConst idxs)
      ConstAdd a b -> countConst a + countConst b
      ConstSub a b -> countConst a + countConst b
      ConstTrunc _ x -> countConst x
      _ -> 0
