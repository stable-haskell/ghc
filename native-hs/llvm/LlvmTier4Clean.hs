-- SPDX-License-Identifier: Apache-2.0
-- | Tier-4 general-purpose lowering cleanup for the multibackend LLVM
-- lane (follows @mb-llvm-tier2-b3@, @mb-llvm-bitstream-b3@ and
-- @mb-llvm-tier3-b3@).
--
-- 'tier4CleanModule' runs three index-preserving rewrites plus a
-- dead-code sweep over lint-clean 'LlvmModule's (see
-- Note [Tier-4 Linear Emission] for the builder half):
--
-- * duplicate pure-op elimination: a second same-block 'ICast' or
--   'IGetElementPtr' whose operands resolve to the exact values of an
--   earlier identical instruction forwards to that first result.
--   Lowering splices (one field-address 'getelementptr' per access,
--   one 'bitcast' per reinterpretation site) routinely recompute the
--   same address or conversion twice in a block; the second
--   computation is dead weight no earlier pass removes
--   ('eliminateCastSoup' folds same-typed casts, 'bcCanonicalClean'
--   folds all-zero-index 'getelementptr's, and neither performs
--   common-subexpression elimination);
-- * cross-block single-store forwarding: a non-volatile 'ILoad' of a
--   direct entry 'IAlloca' slot forwards the unique dominating
--   non-volatile stored value when the slot address never escapes
--   (every use is that store plus non-volatile loads), every load is
--   dominated by the store, the stored value is available at every
--   load, and no other write in the function may alias the slot
--   (writes through a different direct 'alloca' are provably
--   disjoint; anything else kills the slot). Calls are safe: an
--   address that never leaves cannot be observed by a callee.
--   Tier-3 forwards same-block stores only, so cross-block spills
--   survive it untouched;
-- * dead-cell elimination: an 'alloca' whose loads all forwarded away
--   (plus its now-unobserved store) drops with dense 'ValTmp'
--   renumbering, followed by a 'bcTrivialDce' sweep.
--
-- Every rewrite preserves lint-cleanliness ('BitcodeLinter'): folds
-- replace values by provably available ones, substitutions only
-- replace uses by dominating values, terminator shapes are untouched,
-- and every removal is followed by dense renumbering. The pass is
-- opt-in (the @all@ expansion of 'runBitcodePipeline' is unchanged),
-- takes no flags, and special-cases no benchmark or symbol names.
module LlvmTier4Clean
  ( tier4CleanModule
  , CbL
  , runCbL
  , runCbLFrom
  , emitRL
  , emit_L
  ) where

import LlvmBitcodeAst
import LlvmCastEliminator (producesResult)
import BitcodeOpt (bcTrivialDce)

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set

-- ---------------------------------------------------------------------------
-- * Top level
-- ---------------------------------------------------------------------------

-- | Run the Tier-4 cleanup over a module. Returns the rewritten module
-- plus the total fold\/drop count (including the final 'bcTrivialDce'
-- sweep, so a second run reports @0@).
tier4CleanModule :: LlvmModule -> (LlvmModule, Int)
tier4CleanModule m = (mClean, nRewrite + nSwept)
  where
    cleaned :: [(LlvmFunc, Int)]
    cleaned = map cleanFunc (modFuncs m)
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

-- | Clean one function: eliminate duplicate casts\/addresses, forward
-- cross-block stores, drop dead cells, then renumber.
cleanFunc :: LlvmFunc -> (LlvmFunc, Int)
cleanFunc f = case funBody f of
  Nothing -> (f, 0)
  Just blocks ->
    let csePair :: ([LlvmBlock], Int)
        csePair = cseFunc blocks
        fwdPair :: ([LlvmBlock], Int)
        fwdPair = fwdFunc (fst csePair)
    in (f { funBody = Just (fst fwdPair) }, snd csePair + snd fwdPair)

-- ---------------------------------------------------------------------------
-- * Layout and total value traversal
-- ---------------------------------------------------------------------------

-- | Function-wide flat instruction list plus flat-index to 'ValTmp'
-- result-number assignment (mirrors the writer numbering discipline
-- via 'producesResult': only result-producing instructions consume a
-- number).
layout :: [LlvmBlock] -> ([LlvmInst], Map Int Int)
layout blocks = (flat, ridOf)
  where
    flat :: [LlvmInst]
    flat = concatMap blockInsts blocks
    ridOf :: Map Int Int
    ridOf = Map.fromList
      [(fi, rid) | (fi, Just rid) <- zip [0 ..] rids]
    rids :: [Maybe Int]
    rids = go 0 flat
    go :: Int -> [LlvmInst] -> [Maybe Int]
    go _ [] = []
    go n (i : is) =
      (if producesResult i then Just n else Nothing)
        : go (if producesResult i then n + 1 else n) is

-- | Positional index over a flat instruction stream as a strict
-- ascending 'Map': O(N log N) construction, O(log N) lookup per
-- position. Replaces one 'indexList' scan per position in
-- 'collectInfo' and 'rebuildDrop'.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
flatAt :: [LlvmInst] -> Map Int LlvmInst
flatAt insts = Map.fromAscList (zip [0 ..] insts)

-- | Every 'LlvmValue' operand of an instruction, in field order.
-- Enumerates all constructors explicitly so a future 'LlvmInst'
-- constructor fails the '-Wall -Werror' gate until classified here.
valsOfInst :: LlvmInst -> [LlvmValue]
valsOfInst i = case i of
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
  IPhi _ arms -> [v | (v, _) <- arms]
  IExtractValue a _ -> [a]
  IInsertValue a b _ -> [a, b]
  IExtractElement a b -> [a, b]
  IInsertElement a b c -> [a, b, c]
  IShuffleVector a b c -> [a, b, c]
  ICall _ _ _ c args _ -> c : args
  IRet Nothing -> []
  IRet (Just (_, v)) -> [v]
  IBr _ -> []
  ICondBr c _ _ -> [c]
  ISwitch _ c _ _ -> [c]
  IUnreachable -> []

-- | Map a function over every 'LlvmValue' operand, preserving shape.
-- Enumerates all constructors explicitly (see 'valsOfInst').
mapValsInst :: (LlvmValue -> LlvmValue) -> LlvmInst -> LlvmInst
mapValsInst s i = case i of
  IBinop op fl ty a b -> IBinop op fl ty (s a) (s b)
  IFNeg ty a -> IFNeg ty (s a)
  ICast op a dt -> ICast op (s a) dt
  ICmp p ty a b -> ICmp p ty (s a) (s b)
  FCmp p ty a b -> FCmp p ty (s a) (s b)
  ISelect ty c t e -> ISelect ty (s c) (s t) (s e)
  IAlloca ty n al -> IAlloca ty (s n) al
  IGetElementPtr inb st b idxs -> IGetElementPtr inb st (s b) (map s idxs)
  ILoad ty p al vo -> ILoad ty (s p) al vo
  IStore v p al vo -> IStore (s v) (s p) al vo
  ILoadAtomic ty p al ord scope -> ILoadAtomic ty (s p) al ord scope
  IStoreAtomic v p al ord scope -> IStoreAtomic (s v) (s p) al ord scope
  IFence ord scope -> IFence ord scope
  ICmpXchg wk p c n o1 o2 sc al ->
    ICmpXchg wk (s p) (s c) (s n) o1 o2 sc al
  IAtomicRMW op p v ord scope vo al ->
    IAtomicRMW op (s p) (s v) ord scope vo al
  IPhi ty arms -> IPhi ty [(s v, bb) | (v, bb) <- arms]
  IExtractValue a idxs -> IExtractValue (s a) idxs
  IInsertValue a b idxs -> IInsertValue (s a) (s b) idxs
  IExtractElement a b -> IExtractElement (s a) (s b)
  IInsertElement a b c -> IInsertElement (s a) (s b) (s c)
  IShuffleVector a b c -> IShuffleVector (s a) (s b) (s c)
  ICall tk cc ft c args attrs -> ICall tk cc ft (s c) (map s args) attrs
  IRet Nothing -> IRet Nothing
  IRet (Just (ty, v)) -> IRet (Just (ty, s v))
  IBr l -> IBr l
  ICondBr c t e -> ICondBr (s c) t e
  ISwitch ty c d cs -> ISwitch ty (s c) d cs
  IUnreachable -> IUnreachable

-- | Follow a fold map transitively. Fuel-bounded so malformed cycles
-- terminate instead of hanging.
chase :: Map Int LlvmValue -> LlvmValue -> LlvmValue
chase fm = walk (Map.size fm + 1)
  where
    walk :: Int -> LlvmValue -> LlvmValue
    walk 0 v = v
    walk fuel v = case v of
      ValTmp k -> case Map.lookup k fm of
        Just v'
          | v' /= v -> walk (fuel - 1) v'
        _ -> v
      _ -> v

-- ---------------------------------------------------------------------------
-- * Duplicate pure-op elimination
-- ---------------------------------------------------------------------------

-- | Eliminate same-block duplicate 'ICast'\/'IGetElementPtr'
-- computations. Returns the rebuilt blocks plus the duplicate count.
cseFunc :: [LlvmBlock] -> ([LlvmBlock], Int)
cseFunc blocks =
  let fm :: Map Int LlvmValue
      fm = cseFold blocks
  in if Map.null fm
       then (blocks, 0)
       else (rebuildDrop blocks fm Set.empty, Map.size fm)

-- | One function-wide sweep: per block, the first 'ICast' or
-- 'IGetElementPtr' (operands resolved through folds so far) claims its
-- key; an identical later instruction in the same block folds to the
-- first result. Keys never cross blocks (no dominance query needed:
-- same-block earlier always dominates same-block later). Result
-- numbers follow 'layout' order exactly.
cseFold :: [LlvmBlock] -> Map Int LlvmValue
cseFold blocks = fst (foldBlocks (Map.empty, 0) blocks)
  where
    -- Total strict left folds (explicit recursion replacing lazy
    -- 'foldl', which would stack suspensions over long bodies).
    foldBlocks :: (Map Int LlvmValue, Int) -> [LlvmBlock]
               -> (Map Int LlvmValue, Int)
    foldBlocks acc [] = acc
    foldBlocks acc (b : bs) =
      let !accNext = goBlock acc b in foldBlocks accNext bs
    foldInsts :: (Map Int LlvmValue, Map String Int, Int) -> [LlvmInst]
              -> (Map Int LlvmValue, Map String Int, Int)
    foldInsts acc [] = acc
    foldInsts acc (i : is) =
      let !accNext = goInst acc i in foldInsts accNext is
    goBlock :: (Map Int LlvmValue, Int) -> LlvmBlock
            -> (Map Int LlvmValue, Int)
    goBlock (fm, cur) (LlvmBlock _ insts) =
      let triple :: (Map Int LlvmValue, Map String Int, Int)
          triple = foldInsts (fm, Map.empty, cur) insts
          (fmNext, _, curNext) = triple
      in (fmNext, curNext)
    goInst :: (Map Int LlvmValue, Map String Int, Int) -> LlvmInst
           -> (Map Int LlvmValue, Map String Int, Int)
    goInst (fm, seen, cur) inst
      | producesResult inst = cand (fm, seen) cur inst
      | otherwise = (fm, seen, cur)
    cand :: (Map Int LlvmValue, Map String Int) -> Int -> LlvmInst
         -> (Map Int LlvmValue, Map String Int, Int)
    cand (fm, seen) rid inst =
      let key :: LlvmInst
          key = mapValsInst (chase fm) inst
      in case inst of
        ICast _ _ _ -> dupOrClaim (fm, seen) rid key
        IGetElementPtr _ _ _ _ -> dupOrClaim (fm, seen) rid key
        _ -> (fm, seen, rid + 1)
    -- 'LlvmInst' carries no 'Ord' instance, so the per-block table is
    -- a strict 'Map' keyed by the derived 'Show' spelling (which is
    -- injective, hence coincides with '(==)').
    -- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
    dupOrClaim :: (Map Int LlvmValue, Map String Int) -> Int -> LlvmInst
               -> (Map Int LlvmValue, Map String Int, Int)
    dupOrClaim (fm, seen) rid key = case Map.lookup (show key) seen of
      Just first ->
        (Map.insert rid (chase fm (ValTmp first)) fm, seen, rid + 1)
      Nothing -> (fm, Map.insert (show key) rid seen, rid + 1)

-- ---------------------------------------------------------------------------
-- * Cross-block single-store forwarding
-- ---------------------------------------------------------------------------

-- | Position of an instruction: block name plus index inside the block.
type Pos = (String, Int)

-- | Forward loads of never-escaping single-store stack slots, then
-- drop the dead cells. Returns the rebuilt blocks plus the
-- forwarded-plus-dropped count.
fwdFunc :: [LlvmBlock] -> ([LlvmBlock], Int)
fwdFunc blocks =
  let info :: FuncInfo
      info = collectInfo blocks
      fm :: Map Int LlvmValue
      fm = fwdFold info
      drops :: Set Int
      drops = deadCells info
  in if Map.null fm && Set.null drops
       then (blocks, 0)
       else (rebuildDrop blocks fm drops, Map.size fm + Set.size drops)

-- | Per-function facts feeding the forwarding decision.
data FuncInfo = FuncInfo
  { fiEntry :: !(Maybe String)
  , fiAllocs :: !(Map Int Int)
  -- ^ flat index of each direct 'IAlloca' to its 'ValTmp' number.
  , fiStatic :: !(Set Int)
  -- ^ flat indices of static-count allocas (constant count).
  , fiStores :: ![(Int, LlvmValue, LlvmValue)]
  -- ^ non-volatile stores: flat index, stored value, pointer.
  , fiLoads :: ![(Int, Int, LlvmValue)]
  -- ^ non-volatile loads: flat index, result number, pointer.
  -- Volatile and atomic loads are not indexed: any mention of the
  -- slot outside the single store plus non-volatile loads kills it.
  , fiWrites :: ![(Int, LlvmValue)]
  -- ^ all remaining writes: flat index, pointer (non-volatile stores
  -- excluded; atomics, volatile stores and read-modify-writes land
  -- here as may-alias kills unless disjoint).
  , fiMentions :: !(Map Int (Set Int))
  -- ^ 'ValTmp' number to flat indices of instructions mentioning it.
  , fiAt :: !(Map Int Pos)
  -- ^ 'ValTmp' number to its definition position.
  , fiPos :: !(Map Int Pos)
  -- ^ flat index to its position.
  , fiReach :: !(Set String)
  -- ^ blocks reachable from the entry block.
  , fiDom :: !(Map String (Set String))
  -- ^ dominator sets over reachable blocks.
  }

-- | Gather per-function facts. Total: unknown branch targets and
-- malformed tails contribute no edges rather than failing.
collectInfo :: [LlvmBlock] -> FuncInfo
collectInfo blocks = FuncInfo
  { fiEntry = entry
  , fiAllocs = allocs
  , fiStatic = static
  , fiStores = stores
  , fiLoads = loads
  , fiWrites = writes
  , fiMentions = mentions
  , fiAt = at
  , fiPos = pos
  , fiReach = reach
  , fiDom = dom
  }
  where
    pair :: ([LlvmInst], Map Int Int)
    pair = layout blocks
    flat :: [LlvmInst]
    flat = fst pair
    ridOf :: Map Int Int
    ridOf = snd pair
    byIndex :: Map Int LlvmInst
    byIndex = flatAt flat
    names :: [String]
    names = [blockName b | b <- blocks]
    known :: Set String
    known = Set.fromList names
    entry :: Maybe String
    entry = case names of
      [] -> Nothing
      (n : _) -> Just n
    lens :: [Int]
    lens = [length (blockInsts b) | b <- blocks]
    starts :: [Int]
    starts = take (length lens) (scanl (+) 0 lens)
    pos :: Map Int Pos
    pos = Map.fromList
      [ (fi, (name, k))
      | (name, start, len) <- zip3 names starts lens
      , (k, fi) <- zip [0 ..] [start .. start + len - 1]
      ]
    at :: Map Int Pos
    at = Map.fromList
      [ (rid, p)
      | (fi, rid) <- Map.toAscList ridOf
      , Just p <- [Map.lookup fi pos]
      ]
    allocs :: Map Int Int
    allocs = Map.fromList
      [ (fi, rid)
      | (fi, rid) <- Map.toAscList ridOf
      , Just inst <- [Map.lookup fi byIndex]
      , IAlloca _ _ _ <- [inst]
      ]
    static :: Set Int
    static = Set.fromList
      [ fi
      | (fi, _) <- Map.toAscList allocs
      , Just (IAlloca _ (ValConst (ConstInt _ _)) _) <-
          [Map.lookup fi byIndex]
      ]
    stores :: [(Int, LlvmValue, LlvmValue)]
    stores =
      [ (fi, v, p)
      | (fi, _) <- zip [0 ..] flat
      , Just (IStore v p _ False) <- [Map.lookup fi byIndex]
      ]
    loads :: [(Int, Int, LlvmValue)]
    loads =
      [ (fi, rid, p)
      | (fi, rid) <- Map.toAscList ridOf
      , Just (ILoad _ p _ False) <- [Map.lookup fi byIndex]
      ]
    writes :: [(Int, LlvmValue)]
    writes =
      [ (fi, p)
      | (fi, _) <- zip [0 ..] flat
      , Just inst <- [Map.lookup fi byIndex]
      , Just p <- [writePtr inst]
      ]
    writePtr :: LlvmInst -> Maybe LlvmValue
    writePtr inst = case inst of
      IStore _ p _ True -> Just p
      IStoreAtomic _ p _ _ _ -> Just p
      ICmpXchg _ p _ _ _ _ _ _ -> Just p
      IAtomicRMW _ p _ _ _ _ _ -> Just p
      _ -> Nothing
    mentions :: Map Int (Set Int)
    mentions = Map.fromListWith Set.union
      [ (k, Set.singleton fi)
      | (fi, _) <- zip [0 ..] flat
      , Just inst <- [Map.lookup fi byIndex]
      , ValTmp k <- valsOfInst inst
      ]
    succs :: Map String [String]
    succs = Map.fromList [(blockName b, nexts b) | b <- blocks]
    nexts :: LlvmBlock -> [String]
    nexts b = case lastMay (blockInsts b) of
      Just (IBr t) -> knownOnly [t]
      Just (ICondBr _ t e) -> knownOnly [t, e]
      Just (ISwitch _ _ d cs) -> knownOnly (d : [l | (_, l) <- cs])
      _ -> []
    knownOnly :: [String] -> [String]
    knownOnly = filter (`Set.member` known)
    reach :: Set String
    reach = case entry of
      Nothing -> Set.empty
      Just e -> walkReach Set.empty [e]
    walkReach :: Set String -> [String] -> Set String
    walkReach seen [] = seen
    walkReach seen (n : ns)
      | Set.member n seen = walkReach seen ns
      | otherwise =
          walkReach (Set.insert n seen)
            (Map.findWithDefault [] n succs ++ ns)
    preds :: Map String [String]
    preds = Map.map ($ []) (Map.fromListWith (flip (.)) predFuns)
    -- Predecessor edges combine as composed @(s :)@ difference
    -- lists (each splice O(1)) and materialize once, preserving the
    -- ascending-source order of the naive @fromListWith (++)@.
    -- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
    predFuns :: [(String, [String] -> [String])]
    predFuns =
      [ (t, (s :))
      | (s, ts) <- Map.toAscList succs
      , t <- ts
      ]
    dom :: Map String (Set String)
    dom = case entry of
      Nothing -> Map.empty
      Just e ->
        let rlist :: [String]
            rlist = Set.toAscList reach
            initDom :: Map String (Set String)
            initDom = Map.fromList
              [(n, if n == e then Set.singleton e else reach)
              | n <- rlist]
        in iterateDom (length rlist + 1) initDom e
    iterateDom :: Int -> Map String (Set String) -> String
               -> Map String (Set String)
    iterateDom 0 dm _ = dm
    iterateDom fuel dm e = iterateDom (fuel - 1) (Map.mapWithKey step dm) e
      where
        step :: String -> Set String -> Set String
        step n _
          | n == e = Set.singleton e
          | otherwise =
              let ps :: [String]
                  ps = [ p
                       | p <- Map.findWithDefault [] n preds
                       , Set.member p reach
                       ]
                  above :: Set String
                  above = case ps of
                    [] -> Set.empty
                    (p : rest) ->
                      foldInter (Map.findWithDefault reach p dm)
                        [Map.findWithDefault reach q dm | q <- rest]
                  foldInter :: Set String -> [Set String] -> Set String
                  foldInter acc [] = acc
                  foldInter acc (s : ss) =
                    let !accNext = Set.intersection acc s
                    in foldInter accNext ss
              in Set.insert n above

-- | True when the first position always executes before the second:
-- same block means an earlier index, otherwise block dominance (both
-- ends reachable).
posDominates :: FuncInfo -> Pos -> Pos -> Bool
posDominates info (sb, si) (lb, li)
  | sb == lb = si < li
  | otherwise = dominates info sb lb

-- | True when every path from the entry to the second block passes
-- through the first (both reachable).
dominates :: FuncInfo -> String -> String -> Bool
dominates info a b
  | not (Set.member a (fiReach info)) = False
  | not (Set.member b (fiReach info)) = False
  | otherwise = case Map.lookup b (fiDom info) of
      Just ds -> Set.member a ds
      Nothing -> False

-- | Decide the load-forward map: result number to replacement value.
fwdFold :: FuncInfo -> Map Int LlvmValue
fwdFold info = Map.fromList
  [ (loadRid, stored)
  | (_, _, _, stored, _, loadsHere) <- eligibleSlots info
  , (_, loadRid) <- loadsHere
  ]

-- | Slots eligible for forwarding: static direct allocas with exactly
-- one non-volatile store, at least one dominated non-volatile load
-- with an available stored value, no escaping or aliasing uses.
-- Each entry carries the alloca flat index, the slot 'ValTmp'
-- number, the store flat index, the stored value, the store position
-- and the forwarded (flat index, result number) load list.
eligibleSlots :: FuncInfo
              -> [(Int, Int, Int, LlvmValue, Pos, [(Int, Int)])]
eligibleSlots info =
  [ (allocFi, tmp, storeFi, stored, storePos, loadsHere)
  | (allocFi, tmp) <- Map.toAscList (fiAllocs info)
  , Set.member allocFi (fiStatic info)
  , Just (storeFi, stored, storePos) <- [singleStore info tmp]
  , stored /= ValTmp tmp
  , Just loadsHere <- [slotLoadsOk info tmp storeFi stored storePos]
  , not (null loadsHere)
  , all (aliasOk info tmp storeFi) (fiWrites info)
  ]

-- | The single non-volatile store (flat index, value, position) to a
-- slot, when there is exactly one.
singleStore :: FuncInfo -> Int -> Maybe (Int, LlvmValue, Pos)
singleStore info tmp =
  case [ (fi, v) | (fi, v, p) <- fiStores info, p == ValTmp tmp ] of
    [(fi, v)] -> case Map.lookup fi (fiPos info) of
      Just storePos -> Just (fi, v, storePos)
      Nothing -> Nothing
    _ -> Nothing

-- | Loads eligible for one slot: the slot address must appear only
-- as the single store pointer or a non-volatile load pointer (any
-- volatile, atomic, escaping or address-carrying use kills the slot),
-- and every load through the slot must be dominated by the store
-- with an available stored value.
slotLoadsOk :: FuncInfo -> Int -> Int -> LlvmValue -> Pos
            -> Maybe [(Int, Int)]
slotLoadsOk info tmp storeFi stored storePos = do
  let mentioned :: Set Int
      mentioned = Map.findWithDefault Set.empty tmp (fiMentions info)
      slotLoads :: [(Int, Int, LlvmValue)]
      slotLoads =
        [(fi, rid, p) | (fi, rid, p) <- fiLoads info, p == ValTmp tmp]
      allowed :: Set Int
      allowed = Set.fromList (storeFi : [fi | (fi, _, _) <- slotLoads])
  if mentioned `Set.isSubsetOf` allowed
    then Just ()
    else Nothing
  mapM (checkLoad storePos) slotLoads
  where
    checkLoad :: Pos -> (Int, Int, LlvmValue) -> Maybe (Int, Int)
    checkLoad sPos (fi, rid, _) = case Map.lookup fi (fiPos info) of
      Just lPos
        | posDominates info sPos lPos
        , valueAvailable info stored sPos lPos ->
            Just (fi, rid)
      _ -> Nothing

-- | A stored value is available at a load when it is a constant,
-- argument or global (valid everywhere), or an instruction result
-- defined early enough to dominate both the store and the load.
valueAvailable :: FuncInfo -> LlvmValue -> Pos -> Pos -> Bool
valueAvailable info v sPos lPos = case v of
  ValConst _ -> True
  ValConstTy _ _ -> True
  ValArg _ -> True
  ValGlobal _ -> True
  ValTmp k -> case Map.lookup k (fiAt info) of
    Just dPos ->
      posDominates info dPos sPos && posDominates info dPos lPos
    Nothing -> False

-- | A foreign write is harmless only when it provably targets a
-- different direct alloca (disjoint stack cells never alias).
aliasOk :: FuncInfo -> Int -> Int -> (Int, LlvmValue) -> Bool
aliasOk info tmp storeFi (fi, p)
  | fi == storeFi = True
  | otherwise = case p of
      ValTmp k ->
        k /= tmp && Map.member k (tmpToAllocFi info)
      _ -> False

-- | 'ValTmp' number to defining flat index, restricted to allocas.
tmpToAllocFi :: FuncInfo -> Map Int Int
tmpToAllocFi info = Map.fromList
  [(tmp, fi) | (fi, tmp) <- Map.toAscList (fiAllocs info)]

-- | Dead cells for forwarded slots: the alloca plus its store have
-- no remaining observer (every load through the slot forwarded, no
-- escaping use by eligibility), so both drop. Flat indices, for
-- 'rebuildDrop'.
deadCells :: FuncInfo -> Set Int
deadCells info = Set.fromList
  [ fi
  | (allocFi, _, storeFi, _, _, _) <- eligibleSlots info
  , fi <- [allocFi, storeFi]
  ]

-- ---------------------------------------------------------------------------
-- * Rebuilding with dense renumbering
-- ---------------------------------------------------------------------------

-- | Rebuild blocks dropping every forwarded result index and every
-- dead flat index, substituting forwarded values (resolved
-- transitively) and renumbering survivors densely. Forward targets
-- always resolve to kept values (stored values dominate their loads
-- and CSE targets dominate their duplicates); the stale fallback
-- only fires on unreachable resolution cycles and keeps the
-- reference defensively rather than inventing one.
rebuildDrop :: [LlvmBlock] -> Map Int LlvmValue -> Set Int -> [LlvmBlock]
rebuildDrop blocks fm drops = buildBlocks 0 blocks
  where
    pair :: ([LlvmInst], Map Int Int)
    pair = layout blocks
    flat :: [LlvmInst]
    flat = fst pair
    ridOf :: Map Int Int
    ridOf = snd pair
    byIndex :: Map Int LlvmInst
    byIndex = flatAt flat
    dropRids :: Set Int
    dropRids = Set.fromList
      [rid | (fi, rid) <- Map.toAscList ridOf, Set.member fi drops]
    keptRids :: [Int]
    keptRids =
      [ rid
      | (_, rid) <- Map.toAscList ridOf
      , not (Map.member rid fm)
      , not (Set.member rid dropRids)
      ]
    newRid :: Map Int Int
    newRid = Map.fromList (zip keptRids [0 ..])
    resolve :: LlvmValue -> LlvmValue
    resolve = substKept . chase fm
    substKept :: LlvmValue -> LlvmValue
    substKept v = case v of
      ValTmp k -> case Map.lookup k newRid of
        Just nk -> ValTmp nk
        -- Unreachable without a resolution cycle: references to
        -- dropped indices cannot exist (only forwarded producers are
        -- dropped), so keep the stale reference defensively rather
        -- than inventing one.
        Nothing -> ValTmp k
      _ -> v
    build :: Int -> LlvmInst
    build fi = mapValsInst resolve
      (case Map.lookup fi byIndex of
        Just inst -> inst
        Nothing -> IUnreachable)
    -- See Note [Total Indexing] in 'LlvmBitcodeAst': @fi@ ranges over
    -- positions kept from this very @flat@ list, so the lookup above
    -- always succeeds on reachable paths; the fallback keeps the
    -- pass total instead of throwing.
    buildBlocks :: Int -> [LlvmBlock] -> [LlvmBlock]
    buildBlocks _ [] = []
    buildBlocks start (blk : rest) =
      let len :: Int
          len = length (blockInsts blk)
          fis :: [Int]
          fis = [start .. start + len - 1]
      in blk { blockInsts = [build fi | fi <- fis, kept fi] }
           : buildBlocks (start + len) rest
    kept :: Int -> Bool
    kept fi
      | Set.member fi drops = False
      | otherwise = case Map.lookup fi ridOf of
          Just rid -> not (Map.member rid fm)
          Nothing -> True

-- ---------------------------------------------------------------------------
-- * Linear builder emission
-- ---------------------------------------------------------------------------

-- Note [Tier-4 Linear Emission]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'LlvmTypedClosureBuilder.Cb' threads emitted instructions through
-- '(++)', so splicing @n@ fragments costs quadratic time in the
-- length of the stream. 'CbL' below is the same indexing monad over
-- Hughes lists (@[LlvmInst] -> [LlvmInst]@, composed with @(.)@):
-- every splice is constant time and the stream materializes once, so
-- lowering emission is linear while the observable instruction order
-- and 'ValTmp' numbering agree exactly with the naive builder.

-- | Linear-time lowering builder: same interface and numbering as
-- 'LlvmTypedClosureBuilder.Cb', but splices in O(1) via Hughes
-- lists. See Note [Tier-4 Linear Emission].
newtype CbL a = CbL (Int -> (a, Int, [LlvmInst] -> [LlvmInst]))

instance Functor CbL where
  fmap f (CbL g) = CbL (\n -> let (a, nNext, d) = g n in (f a, nNext, d))

instance Applicative CbL where
  pure a = CbL (\n -> (a, n, id))
  (CbL gf) <*> (CbL ga) = CbL (\n ->
    let (f, nNext, d1) = gf n
        (a, nFinal, d2) = ga nNext
    in (f a, nFinal, d1 . d2))

instance Monad CbL where
  (CbL g) >>= f = CbL (\n ->
    let (a, nNext, d1) = g n
        CbL h = f a
        (b, nFinal, d2) = h nNext
    in (b, nFinal, d1 . d2))

-- | Run a linear builder from index 0.
runCbL :: CbL a -> (a, [LlvmInst])
runCbL (CbL g) = let (a, _, d) = g 0 in (a, d [])

-- | Run a linear builder from an explicit starting index (for
-- appending to existing code with @n@ result-producing
-- instructions).
runCbLFrom :: Int -> CbL a -> (a, [LlvmInst])
runCbLFrom n (CbL g) = let (a, _, d) = g n in (a, d [])

-- | Emit a result-producing instruction, minting its 'ValTmp'.
emitRL :: LlvmInst -> CbL LlvmValue
emitRL i = CbL (\n -> (ValTmp n, n + 1, (i :)))

-- | Emit a non-result instruction (calls returning @void@, stores,
-- terminators); the index is untouched.
emit_L :: LlvmInst -> CbL ()
emit_L i = CbL (\n -> ((), n, (i :)))

