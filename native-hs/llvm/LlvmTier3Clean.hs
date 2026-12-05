-- SPDX-License-Identifier: Apache-2.0
-- | Tier-3 general-purpose LLVM peephole cleanup for the multibackend
-- LLVM lane (follows @mb-llvm-tier2-b3@ + @mb-llvm-bitstream-b3@).
--
-- 'tier3CleanModule' runs five index-preserving rewrites plus dead-store
-- elimination over lint-clean 'LlvmModule's, then sweeps orphaned pure
-- producers with 'bcTrivialDce':
--
-- * integer ext\/trunc narrowing: @trunc (zext x)@, @trunc (trunc x)@,
--   @zext (zext x)@ and @sext (sext x)@ collapse to a single cast over
--   the original operand (strict width checks keep every fold exact;
--   boundary cases where the fold would be a same-width cast forward
--   the operand instead, since no-op casts are invalid IR);
-- * load-after-store forwarding: a non-volatile @load@ of a location
--   written by an earlier non-volatile @store@ in the same block
--   forwards the stored value. Tracked locations are direct
--   function-local @alloca@s (plus constant-index @getelementptr@
--   derivations of them); any other use of the address (calls outside
--   @readonly@\/@readnone@, escaping operands, volatile or atomic
--   traffic, unknown pointers) kills the entry, so forwarding never
--   crosses an observable write;
-- * known-call tightening: a @tail@ direct call whose callee is defined
--   in the same module with an exactly matching @TyFun@ prototype and
--   @fastcc@ on both sides, carrying no call\/function\/parameter
--   attributes and sitting in tail position, upgrades to @musttail@;
-- * switch tightening: a non-empty @switch@ whose every case targets
--   the default label becomes an unconditional branch (successors only
--   shrink to the already-targeted default, so no @phi@ edge is lost);
-- * dead-allocation elimination: an @alloca@ whose only remaining uses
--   are non-volatile store pointers is dropped together with those
--   stores (no loads, no escaping uses), with dense 'ValTmp'
--   renumbering afterwards.
--
-- Every rewrite preserves lint-cleanliness ('BitcodeLinter'): folded
-- values keep their declared types, substitutions only replace uses by
-- dominating same-block values, terminator rewrites keep every
-- label, and removals are followed by renumbering. The pass is
-- opt-in (the @all@ expansion of 'runBitcodePipeline' is unchanged),
-- takes no flags, and special-cases no benchmark or symbol names.
module LlvmTier3Clean
  ( tier3CleanModule
  ) where

import LlvmBitcodeAst
import LlvmCastEliminator (constTypeOf, instResultTypeOf, producesResult)
import BitcodeOpt (bcTrivialDce)

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set

-- ---------------------------------------------------------------------------
-- * Top level
-- ---------------------------------------------------------------------------

-- | Run the Tier-3 cleanup over a module. Returns the rewritten module
-- plus the total fold\/drop count (including the final 'bcTrivialDce'
-- sweep, so a second run reports @0@).
tier3CleanModule :: LlvmModule -> (LlvmModule, Int)
tier3CleanModule m = (mClean, nRewrite + nSwept)
  where
    funcMap :: Map String LlvmFunc
    funcMap = Map.fromList [(funName f, f) | f <- modFuncs m]
    cleaned :: [(LlvmFunc, Int)]
    cleaned = map (cleanFunc funcMap) (modFuncs m)
    mRewritten :: LlvmModule
    mRewritten = m { modFuncs = map fst cleaned }
    nRewrite :: Int
    nRewrite = sum (map snd cleaned)
    swept :: (LlvmModule, Int)
    swept = bcTrivialDce mRewritten
    mClean :: LlvmModule
    mClean = fst swept
    nSwept :: Int
    nSwept = snd swept

-- | Clean one function: narrow casts, forward loads, tighten calls
-- and switches, drop dead allocations, then renumber.
cleanFunc :: Map String LlvmFunc -> LlvmFunc -> (LlvmFunc, Int)
cleanFunc funcMap f = case funBody f of
  Nothing -> (f, 0)
  Just blocks ->
    let tagged = tagBlocks blocks
        imap = Map.fromList
          [(k, i) | (_, insts) <- tagged, (Just k, i) <- insts]
        argTys = map fst (funParams f)
        tyMap = buildTyMap argTys funcMap imap
        tyOf v = resolveTy argTys funcMap tyMap v
        subLoad = forwardLoads tyOf imap tagged
        subEq = narrowForwards tyOf imap tagged
        sub = Map.union (fst subLoad) subEq
        nSub = Map.size sub
        blocks1 = applyBlock (resolveSub sub) blocks
        (blocks2, nNarrow) = narrowBlocks argTys funcMap blocks1
        (blocks3, nTail) = tailBlocks funcMap tyOf f blocks2
        (blocks4, nSwitch) = switchBlocks blocks3
        tagged4 = tagBlocks blocks4
        loadDrops = Map.keysSet (fst subLoad)
        deadA = findDeadAlloc (stripLoads loadDrops tagged4)
        (blocks5, nDrop) = rebuildDrops loadDrops deadA tagged4
        total = nSub + nNarrow + nTail + nSwitch + nDrop
    in (f { funBody = Just blocks5 }, total)

-- ---------------------------------------------------------------------------
-- * Layout and operand types
-- ---------------------------------------------------------------------------

-- | Tag every instruction with its function-wide 'ValTmp' index
-- ('Nothing' for non-result instructions), preserving block names.
tagBlocks :: [LlvmBlock] -> [(String, [(Maybe Int, LlvmInst)])]
tagBlocks = go 0
  where
    go :: Int -> [LlvmBlock] -> [(String, [(Maybe Int, LlvmInst)])]
    go _ [] = []
    go n (LlvmBlock name insts : rest) =
      let (tagged, n') = tagInsts n insts
      in (name, tagged) : go n' rest
    tagInsts :: Int -> [LlvmInst] -> ([(Maybe Int, LlvmInst)], Int)
    tagInsts n [] = ([], n)
    tagInsts n (i : is) =
      let (tagged, n') = tagInsts (if producesResult i then n + 1 else n) is
          key = if producesResult i then Just n else Nothing
      in ((key, i) : tagged, n')

-- | Function type of a same-module function (always non-vararg: the
-- AST carries no vararg flag on declarations).
funTyOf :: LlvmFunc -> LlvmType
funTyOf g = TyFun (funRetType g) (map fst (funParams g)) False

-- | Resolve an operand to its type using argument types, a same-module
-- function map, constant types, and a fixpoint result-type map.
resolveTy :: [LlvmType] -> Map String LlvmFunc -> Map Int LlvmType
          -> LlvmValue -> Maybe LlvmType
resolveTy argTys funcMap tyMap v = case v of
  ValTmp j -> Map.lookup j tyMap
  ValArg i -> indexList argTys i
  ValConst c -> constTypeOf c
  ValConstTy t _ -> Just t
  ValGlobal g -> fmap funTyOf (Map.lookup g funcMap)

-- | Fixpoint result-type map for every 'ValTmp' in the function.
buildTyMap :: [LlvmType] -> Map String LlvmFunc -> Map Int LlvmInst
           -> Map Int LlvmType
buildTyMap argTys funcMap imap = go (Map.size imap + 1) Map.empty
  where
    go :: Int -> Map Int LlvmType -> Map Int LlvmType
    go 0 acc = acc
    go n acc =
      let acc' = Map.mapMaybeWithKey
            (\_ i -> instResultTypeOf (resolveTy argTys funcMap acc) i) imap
      in if acc' == acc then acc else go (n - 1) acc'

-- | Transitively resolve a substitution map with a fuel bound.
resolveSub :: Map Int LlvmValue -> LlvmValue -> LlvmValue
resolveSub sub = go (Map.size sub + 1)
  where
    go :: Int -> LlvmValue -> LlvmValue
    go 0 v = v
    go n v = case v of
      ValTmp j -> case Map.lookup j sub of
        Just v' -> go (n - 1) v'
        Nothing -> v
      _ -> v

-- ---------------------------------------------------------------------------
-- * Operand plumbing (total over every constructor)
-- ---------------------------------------------------------------------------

-- | Every value operand of an instruction (result excluded).
operands :: LlvmInst -> [LlvmValue]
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
  IFence _ _ -> []
  ICmpXchg _ p c n _ _ _ _ -> [p, c, n]
  IAtomicRMW _ p v _ _ _ _ -> [p, v]
  IPhi _ arms -> map fst arms
  IExtractValue a _ -> [a]
  IInsertValue a v _ -> [a, v]
  IExtractElement v ix -> [v, ix]
  IInsertElement v e ix -> [v, e, ix]
  IShuffleVector a b msk -> [a, b, msk]
  ICall _ _ _ callee args _ -> callee : args
  IRet Nothing -> []
  IRet (Just (_, v)) -> [v]
  IBr _ -> []
  ICondBr c _ _ -> [c]
  ISwitch _ c _ _ -> [c]
  IUnreachable -> []

-- | Rebuild an instruction with one substitution applied to every
-- value operand (types and labels untouched).
substOperands :: (LlvmValue -> LlvmValue) -> LlvmInst -> LlvmInst
substOperands s i = case i of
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

-- | Apply a substitution map to every instruction of every block.
applyBlock :: (LlvmValue -> LlvmValue) -> [LlvmBlock] -> [LlvmBlock]
applyBlock s = map applyOne
  where
    applyOne (LlvmBlock name insts) =
      LlvmBlock name (map (substOperands s) insts)

-- ---------------------------------------------------------------------------
-- * Integer ext/trunc narrowing
-- ---------------------------------------------------------------------------

-- | Integer width of a value's type, if it is a plain integer.
intWidthOf :: (LlvmValue -> Maybe LlvmType) -> LlvmValue -> Maybe Int
intWidthOf tyOf v = case tyOf v of
  Just (TyInt w) -> Just w
  _ -> Nothing

-- | Instruction behind a 'ValTmp' operand, if any.
behind :: Map Int LlvmInst -> LlvmValue -> Maybe LlvmInst
behind imap v = case v of
  ValTmp j -> Map.lookup j imap
  _ -> Nothing

-- | Narrow one cast instruction in place (result index unchanged).
-- Each fold keeps the low bits exact (strict inequalities only: the
-- boundary case is a same-width cast, which is invalid IR and is
-- forwarded by 'narrowForwards' instead):
--
-- * @trunc (zext x to iN) to iM@ with @M < width(x)@ is @trunc x to iM@
--   (zero extension preserves the value, truncation keeps low bits);
-- * @trunc (trunc x to iN) to iM@ with @M < N@ is @trunc x to iM@;
-- * @zext (zext x to iN) to iM@ with @N < M@ is @zext x to iM@;
-- * @sext (sext x to iN) to iM@ with @N < M@ is @sext x to iM@.
narrowInst :: Map Int LlvmInst -> (LlvmValue -> Maybe LlvmType)
           -> LlvmInst -> Maybe LlvmInst
narrowInst imap tyOf inst = case inst of
  ICast CTrunc v (TyInt m) -> case behind imap v of
    Just (ICast CZExt x _) -> case intWidthOf tyOf x of
      Just w | m < w -> Just (ICast CTrunc x (TyInt m))
      _ -> Nothing
    Just (ICast CTrunc x (TyInt n)) | m < n ->
      Just (ICast CTrunc x (TyInt m))
    _ -> Nothing
  ICast CZExt v (TyInt m) -> case behind imap v of
    Just (ICast CZExt x (TyInt n)) | n < m ->
      Just (ICast CZExt x (TyInt m))
    _ -> Nothing
  ICast CSExt v (TyInt m) -> case behind imap v of
    Just (ICast CSExt x (TyInt n)) | n < m ->
      Just (ICast CSExt x (TyInt m))
    _ -> Nothing
  _ -> Nothing

-- | Boundary ext\/trunc folds that forward the original operand
-- instead of rewriting in place. @trunc (zext x) to iM@ with
-- @M == width(x)@ is @x@ itself (likewise for the other three
-- shapes); emitting the narrowed same-width cast would be invalid IR,
-- so the use sites take the operand directly.
narrowForwards :: (LlvmValue -> Maybe LlvmType) -> Map Int LlvmInst
               -> [(String, [(Maybe Int, LlvmInst)])]
               -> Map Int LlvmValue
narrowForwards tyOf imap tagged = Map.fromList
  [(k, x) | (_, insts) <- tagged, (Just k, i) <- insts, Just x <- [fwd i k]]
  where
    fwd :: LlvmInst -> Int -> Maybe LlvmValue
    fwd i k = case i of
      ICast CTrunc v (TyInt m) -> case behind imap v of
        Just (ICast CZExt x _) | intWidthOf tyOf x == Just m
          , x /= ValTmp k -> Just x
        Just (ICast CTrunc x (TyInt n)) | m == n, x /= ValTmp k -> Just x
        _ -> Nothing
      ICast CZExt v (TyInt m) -> case behind imap v of
        Just (ICast CZExt x (TyInt n)) | n == m, x /= ValTmp k -> Just x
        _ -> Nothing
      ICast CSExt v (TyInt m) -> case behind imap v of
        Just (ICast CSExt x (TyInt n)) | n == m, x /= ValTmp k -> Just x
        _ -> Nothing
      _ -> Nothing

-- | Narrow casts across every block to a fixpoint (one round can expose
-- the next: @trunc (trunc (zext x))@ needs two), counting rewrites.
-- Each round rebuilds its behind-map and type map from the current
-- blocks; the round bound (casts plus one) guarantees termination.
narrowBlocks :: [LlvmType] -> Map String LlvmFunc -> [LlvmBlock]
             -> ([LlvmBlock], Int)
narrowBlocks argTys funcMap blocks = goFix (countCasts blocks + 1) blocks 0
  where
    goFix 0 bs acc = (bs, acc)
    goFix n bs acc =
      let tagged = tagBlocks bs
          imap = Map.fromList
            [(j, i) | (_, insts) <- tagged, (Just j, i) <- insts]
          tyMap = buildTyMap argTys funcMap imap
          tyOf v = resolveTy argTys funcMap tyMap v
          (bs', k) = goBlocks tyOf imap bs
      in if k == 0 then (bs', acc) else goFix (n - 1) bs' (acc + k)
    countCasts = sum . map countOne
    countOne (LlvmBlock _ insts) = length (filter isCastInst insts)
    isCastInst i = case i of
      ICast _ _ _ -> True
      _ -> False
    goBlocks _ _ [] = ([], 0)
    goBlocks tyOf imap (LlvmBlock name insts : rest) =
      let (insts', n1) = goInsts insts
          (rest', n2) = goBlocks tyOf imap rest
      in (LlvmBlock name insts' : rest', n1 + n2)
      where
        goInsts [] = ([], 0)
        goInsts (i : is) =
          let (is', n) = goInsts is
          in case narrowInst imap tyOf i of
            Just i' -> (i' : is', n + 1)
            Nothing -> (i : is', n)

-- ---------------------------------------------------------------------------
-- * Load-after-store forwarding
-- ---------------------------------------------------------------------------

-- | A tracked location: a simple-alloca base plus constant indices.
type Loc = (Int, [Integer])

-- | Constant index key (plain and explicitly typed constants agree).
idxKey :: LlvmValue -> Maybe Integer
idxKey v = case v of
  ValConst (ConstInt _ k) -> Just k
  ValConstTy _ (ConstInt _ k) -> Just k
  _ -> Nothing

-- | True for a call that cannot write memory.
isReadMemo :: LlvmAttr -> Bool
isReadMemo AReadOnly = True
isReadMemo AReadNone = True
isReadMemo _ = False

-- | Forward same-block loads after dominating stores. Returns the
-- substitution map plus the fold count.
forwardLoads :: (LlvmValue -> Maybe LlvmType) -> Map Int LlvmInst
             -> [(String, [(Maybe Int, LlvmInst)])]
             -> (Map Int LlvmValue, Int)
forwardLoads tyOf imap tagged = (Map.fromList hits, length hits)
  where
    allInsts :: [LlvmInst]
    allInsts = [i | (_, insts) <- tagged, (_, i) <- insts]
    -- Candidate bases: allocas whose address never escapes a
    -- trackable position (loads, stores, constant-index GEP bases).
    simple :: Set Int
    simple = Set.fromList
      [a | (a, IAlloca _ _ _) <- Map.toList imap, not (escapes a)]
    escapes :: Int -> Bool
    escapes a = any (isBad a) allInsts
    isBad :: Int -> LlvmInst -> Bool
    isBad a i
      | ValTmp a `notElem` operands i = False
      | otherwise = case i of
          ILoad _ _ _ _ -> not (usedAsLoadPtr a i)
          IStore _ _ _ _ -> not (usedAsStorePtr a i)
          IGetElementPtr _ _ _ _ -> not (usedAsConstGepBase a i)
          _ -> True
    usedAsLoadPtr :: Int -> LlvmInst -> Bool
    usedAsLoadPtr a i = case i of
      ILoad _ p _ _ -> p == ValTmp a
      _ -> False
    usedAsStorePtr :: Int -> LlvmInst -> Bool
    usedAsStorePtr a i = case i of
      IStore _ p _ _ -> p == ValTmp a
      _ -> False
    usedAsConstGepBase :: Int -> LlvmInst -> Bool
    usedAsConstGepBase a i = case i of
      IGetElementPtr _ _ b idxs ->
        b == ValTmp a && all isConstIdx idxs
      _ -> False
    isConstIdx :: LlvmValue -> Bool
    isConstIdx v = case idxKey v of
      Just _ -> True
      Nothing -> False
    -- Resolve a pointer to a tracked location (fuel-bounded GEP
    -- chains over simple bases only).
    locOf :: LlvmValue -> Maybe Loc
    locOf = goLoc (Map.size imap + 1)
      where
        goLoc :: Int -> LlvmValue -> Maybe Loc
        goLoc 0 _ = Nothing
        goLoc n v = case v of
          ValTmp j -> case Map.lookup j imap of
            Just (IAlloca _ _ _) | Set.member j simple -> Just (j, [])
            Just (IGetElementPtr _ _ b idxs) -> case goLoc (n - 1) b of
              Just (base, pre) -> case mapM idxKey idxs of
                Just ks -> Just (base, pre ++ ks)
                Nothing -> Nothing
              Nothing -> Nothing
            _ -> Nothing
          _ -> Nothing
    -- Walk every block with a location map reset at block entry.
    hits :: [(Int, LlvmValue)]
    hits = concatMap (walkBlock Map.empty . snd) tagged
    walkBlock :: Map Loc (LlvmValue, LlvmType)
              -> [(Maybe Int, LlvmInst)] -> [(Int, LlvmValue)]
    walkBlock _ [] = []
    walkBlock active ((key, i) : rest) =
      let (found, active') = step active key i
      in found ++ walkBlock active' rest
    step :: Map Loc (LlvmValue, LlvmType) -> Maybe Int -> LlvmInst
         -> ([(Int, LlvmValue)], Map Loc (LlvmValue, LlvmType))
    step active key i = case i of
      ILoad ty p _ False -> case locOf p of
        Just loc -> case Map.lookup loc active of
          Just (sv, sty) | sty == ty -> case key of
            Just k -> ([(k, sv)], active)
            Nothing -> ([], active)
          _ -> ([], active)
        Nothing -> ([], active)
      IStore v p _ False -> case (locOf p, tyOf v) of
        (Just loc, Just sty) -> ([], Map.insert loc (v, sty) active)
        (Just loc, Nothing) -> ([], Map.delete loc active)
        (Nothing, _) -> ([], Map.empty)
      IStore _ p _ True -> case locOf p of
        Just loc -> ([], Map.delete loc active)
        Nothing -> ([], Map.empty)
      ICall _ _ _ _ _ attrs
        | any isReadMemo attrs -> ([], active)
        | otherwise -> ([], Map.empty)
      ILoadAtomic _ _ _ _ _ -> ([], Map.empty)
      IStoreAtomic _ _ _ _ _ -> ([], Map.empty)
      ICmpXchg _ _ _ _ _ _ _ _ -> ([], Map.empty)
      IAtomicRMW _ _ _ _ _ _ _ -> ([], Map.empty)
      IFence _ _ -> ([], Map.empty)
      _ -> ([], active)

-- ---------------------------------------------------------------------------
-- * Known-call tightening (@tail@ to @musttail@)
-- ---------------------------------------------------------------------------

-- | Upgrade direct @tail@ calls with an exactly matching same-module
-- @fastcc@ prototype, empty attributes, and tail position to
-- @musttail@. Returns the rewritten blocks plus the upgrade count.
tailBlocks :: Map String LlvmFunc -> (LlvmValue -> Maybe LlvmType)
           -> LlvmFunc -> [LlvmBlock] -> ([LlvmBlock], Int)
tailBlocks funcMap tyOf caller = goBlocks
  where
    goBlocks [] = ([], 0)
    goBlocks (LlvmBlock name insts : rest) =
      let (insts', n1) = goInsts (tagPlain insts)
          (rest', n2) = goBlocks rest
      in (LlvmBlock name insts' : rest', n1 + n2)
    tagPlain :: [LlvmInst] -> [(Maybe Int, LlvmInst)]
    tagPlain = goT 0
      where
        goT _ [] = []
        goT n (i : is) =
          let (n', key) = if producesResult i
                          then (n + 1, Just n)
                          else (n, Nothing)
          in (key, i) : goT n' is
    goInsts :: [(Maybe Int, LlvmInst)] -> ([LlvmInst], Int)
    goInsts [] = ([], 0)
    goInsts [( _, i)] = ([i], 0)
    goInsts ((key, i) : rest@((_, next) : _)) =
      let (rest', n) = goInsts rest
      in case upgradePair key i (Just next) of
        Just i' -> (i' : rest', n + 1)
        Nothing -> (i : rest', n)
    upgradePair :: Maybe Int -> LlvmInst -> Maybe LlvmInst -> Maybe LlvmInst
    upgradePair key i next = case (key, i, next) of
      (Just k, ICall TailCall cc ft (ValGlobal g) args attrs, Just nxt)
        | cc == CCFast
        , TyFun rt ps False <- ft
        , Just callee <- Map.lookup g funcMap
        , funCallConv callee == CCFast
        , funTyOf callee == ft
        , funRetType caller == rt
        , attrs == []
        , funAttrs callee == []
        , funRetAttrs callee == []
        , all (== []) (map snd (funParams callee))
        , length args == length ps
        , argsMatch args ps
        , returnsHere k rt nxt ->
            Just (ICall TailMustTail cc ft (ValGlobal g) args attrs)
      (Nothing, ICall TailCall cc ft (ValGlobal g) args attrs, Just nxt)
        | cc == CCFast
        , TyFun TyVoid ps False <- ft
        , Just callee <- Map.lookup g funcMap
        , funCallConv callee == CCFast
        , funTyOf callee == ft
        , attrs == []
        , funAttrs callee == []
        , funRetAttrs callee == []
        , all (== []) (map snd (funParams callee))
        , length args == length ps
        , argsMatch args ps
        , nxt == IRet Nothing ->
            Just (ICall TailMustTail cc ft (ValGlobal g) args attrs)
      _ -> Nothing
    argsMatch :: [LlvmValue] -> [LlvmType] -> Bool
    argsMatch args ps = case (args, ps) of
      ([], []) -> True
      (a : as, p : rest) -> tyOf a == Just p && argsMatch as rest
      _ -> False
    returnsHere :: Int -> LlvmType -> LlvmInst -> Bool
    returnsHere k rt nxt = case nxt of
      IRet (Just (rt', ValTmp k')) -> k == k' && rt' == rt
      _ -> False

-- ---------------------------------------------------------------------------
-- * Switch tightening
-- ---------------------------------------------------------------------------

-- | Rewrite a non-empty @switch@ whose every case targets the default
-- label into an unconditional branch. The successor set shrinks to the
-- already-targeted default, so no @phi@ edge is lost.
switchInst :: LlvmInst -> Maybe LlvmInst
switchInst i = case i of
  ISwitch _ _ d cases
    | not (null cases)
    , all (== d) (map snd cases) -> Just (IBr d)
  _ -> Nothing

-- | Tighten switches across every block, counting rewrites.
switchBlocks :: [LlvmBlock] -> ([LlvmBlock], Int)
switchBlocks [] = ([], 0)
switchBlocks (LlvmBlock name insts : rest) =
  let (insts', n1) = goInsts insts
      (rest', n2) = switchBlocks rest
  in (LlvmBlock name insts' : rest', n1 + n2)
  where
    goInsts [] = ([], 0)
    goInsts (i : is) =
      let (is', n) = goInsts is
      in case switchInst i of
        Just i' -> (i' : is', n + 1)
        Nothing -> (i : is', n)

-- ---------------------------------------------------------------------------
-- * Dead-allocation elimination
-- ---------------------------------------------------------------------------

-- | How a temporary is used: as a store pointer, or any other way.
data UseRole = UseStorePtr | UseOther deriving (Eq)

-- | Every temporary occurrence with its role. Volatile stores count
-- as 'UseOther' so volatile traffic is never eliminated.
instRoles :: LlvmInst -> [(Int, UseRole)]
instRoles i = case i of
  IStore v p _ False -> valOther v ++ valStorePtr p
  _ -> concatMap valOther (operands i)
  where
    valOther :: LlvmValue -> [(Int, UseRole)]
    valOther v = case v of
      ValTmp t -> [(t, UseOther)]
      _ -> []
    valStorePtr :: LlvmValue -> [(Int, UseRole)]
    valStorePtr v = case v of
      ValTmp t -> [(t, UseStorePtr)]
      _ -> []

-- | Allocas whose only uses are non-volatile store pointers: with
-- no loads, calls, or escaping uses left, the cell is unobservable
-- and its stores can go with it.
findDeadAlloc :: [(String, [(Maybe Int, LlvmInst)])] -> Set Int
findDeadAlloc tagged = Set.fromList
  [ a | (a, IAlloca _ _ _) <- Map.toList imap
      , let uses = usesOf a
      , not (null uses)
      , all (== UseStorePtr) uses
  ]
  where
    imap :: Map Int LlvmInst
    imap = Map.fromList
      [(k, i) | (_, insts) <- tagged, (Just k, i) <- insts]
    occs :: [(Int, UseRole)]
    occs = concatMap instRoles
      [i | (_, insts) <- tagged, (_, i) <- insts]
    usesOf :: Int -> [UseRole]
    usesOf t = [r | (t', r) <- occs, t' == t]

-- | Forget forwarded loads for dead-allocation detection: the load
-- instruction still mentions the cell as its pointer, but the
-- rebuild below removes it, so the cell must be judged without that
-- use. Indices are unchanged (no renumbering here).
stripLoads :: Set Int -> [(String, [(Maybe Int, LlvmInst)])]
           -> [(String, [(Maybe Int, LlvmInst)])]
stripLoads drops = map stripOne
  where
    stripOne (name, insts) = (name, filter keep insts)
    keep (Just k, ILoad _ _ _ False) = Set.notMember k drops
    keep _ = True

-- | Rebuild blocks without forwarded loads, dead allocas and their
-- stores, renumbering surviving 'ValTmp's densely. Load drops only
-- fire on non-volatile loads (the only kind the forwarder records),
-- so trapping reads are never silently removed. Returns the rebuilt
-- blocks plus the drop count (loads plus allocas plus stores).
rebuildDrops :: Set Int -> Set Int -> [(String, [(Maybe Int, LlvmInst)])]
             -> ([LlvmBlock], Int)
rebuildDrops loadDrops deadAlloc tagged =
  (map rebuildOne tagged, nDroppedLoads + Set.size deadDropped + nDroppedStores)
  where
    keepAlloc :: Maybe Int -> LlvmInst -> Bool
    keepAlloc key i = case (key, i) of
      (Just a, IAlloca _ _ _) -> Set.notMember a deadAlloc
      _ -> True
    keepStore :: LlvmInst -> Bool
    keepStore i = case i of
      IStore _ p _ False -> case p of
        ValTmp a | Set.member a deadAlloc -> False
        _ -> True
      _ -> True
    keepLoad :: Maybe Int -> LlvmInst -> Bool
    keepLoad key i = case (key, i) of
      (Just k, ILoad _ _ _ False) -> Set.notMember k loadDrops
      _ -> True
    survivors :: [Int]
    survivors =
      [k | (_, insts) <- tagged, (Just k, i) <- insts
         , keepAlloc (Just k) i, keepStore i, keepLoad (Just k) i
         , producesResult i]
    newOf :: Map Int Int
    newOf = Map.fromList (zip survivors [0 ..])
    isDroppedLoad :: Maybe Int -> LlvmInst -> Bool
    isDroppedLoad key i = case (key, i) of
      (Just k, ILoad _ _ _ False) -> Set.member k loadDrops
      _ -> False
    isDroppedAlloc :: Maybe Int -> LlvmInst -> Bool
    isDroppedAlloc key i = case (key, i) of
      (Just a, IAlloca _ _ _) -> Set.member a deadAlloc
      _ -> False
    isDroppedStore :: LlvmInst -> Bool
    isDroppedStore i = case i of
      IStore _ p _ False -> case p of
        ValTmp a | Set.member a deadAlloc -> True
        _ -> False
      _ -> False
    nDroppedLoads :: Int
    nDroppedLoads = length
      [() | (_, insts) <- tagged, (key, i) <- insts, isDroppedLoad key i]
    deadDropped :: Set Int
    deadDropped = Set.fromList
      [a | (_, insts) <- tagged, (key, i) <- insts
         , isDroppedAlloc key i, a <- keyList key]
    keyList :: Maybe Int -> [Int]
    keyList key = case key of
      Just k -> [k]
      Nothing -> []
    nDroppedStores :: Int
    nDroppedStores = length
      [() | (_, insts) <- tagged, (_, i) <- insts, isDroppedStore i]
    rename :: LlvmValue -> LlvmValue
    rename v = case v of
      ValTmp o -> case Map.lookup o newOf of
        Just n -> ValTmp n
        Nothing -> v
      _ -> v
    rebuildOne :: (String, [(Maybe Int, LlvmInst)]) -> LlvmBlock
    rebuildOne (name, insts) =
      LlvmBlock name
        [ substOperands rename i
        | (key, i) <- insts
        , keepAlloc key i
        , keepStore i
        , keepLoad key i
        ]
