-- SPDX-License-Identifier: Apache-2.0
-- | @MSTG 3.0@ to @BCOv2@ register-bytecode compiler:
-- @compileMstgModule :: MstgModule -> BcoV2Artifact@.
--
-- This is the post-unarise lowering branch described in GIP @1.3@\/@2.2@:
-- it consumes 'MstgModule' (whose 'MLetNoEscape' groups come straight
-- from @StgToMstg@, i.e. before any @StgBcPrep@-style pass could convert
-- joins to ordinary closures) and lowers to the canonical 'BcoV2Module'
-- ('BcoV2Ast', GIP sections 2.3, 2.4, 3.2, 3.3): dual-bank @W@\/@R@
-- windows, local blocks lowered to PC-relative 'Jmp' plus absolute
-- 'Switch' sites, and parallel-copy argument transfers.
--
-- 'BcoV2Artifact' is an alias for the canonical 'BcoV2Module': the
-- artifact model lives in 'BcoV2Ast' (see its mirror notes), this module
-- owns only the lowering.
--
-- Implemented obligations:
--
-- * Join points ('MLetNoEscape', including mutually recursive join
--   blocks) become local blocks with fixed incoming slots; every join
--   jump is compiled to parallel-copy moves plus 'Jmp' with zero
--   closures allocated on the jump path.
-- * GIP @2.4@ with one reference-profile erasure: zero-width @void@
--   lanes such as @State#@ occupy no slots and are erased from every
--   runtime boundary (call, prim, constructor, closure-environment
--   and return operands) with @appArity = scalar + reference@
--   payload counts. The reference interpreter rejects 'OpVoid' at
--   those boundaries ('requireCallArg', 'evalPrimArg',
--   'requireConArg', 'requireEnvArg', 'requireValue'), so passing
--   'OpVoid' would fail closed at runtime; erasure keeps emission
--   valid by construction. Result shapes preserve lane order while
--   voids occupy no slots and never appear in 'ReturnSite'
--   operands.
-- * Unboxed multi-value values: 'MCon' over an @UnboxedLayout@
--   constructor and 'MUnboxedReturn' lower to ordered result operands
--   with the constructor identity preserved at the return site; boxed
--   constructors lower to 'ConSite'\/'AllocCon' with field-order
--   checking ('LoadFieldW'\/'LoadFieldR', 'Tag', and 'Switch' on tags).
-- * Thunks lower to 'AllocThunk' (self-tie via destination prebinding);
--   entering a lifted reference emits 'Enter' (checked with 'enter');
--   over-application creates an explicit continuation block and the
--   generic apply protocol handles exact, under- and over-application;
--   under-application PAPs form through 'Apply' with fewer operands.
-- * Mutable references: primops over @MutVar#@\/@ByteArray#@ and friends
--   lower to the 'PMutVar'\/'PByteArray' families with operands
--   classified 'RefUnlifted' (never 'RefLifted', never @W@). The
--   reference interpreter fails these closed (documented there); a
--   qualified RTS provides them.
-- * @catch#@ lowers to 'PCatch' @"pushHandler"@\/@"popHandler"@ frame
--   services around the guarded body application (the handler PC
--   travels as a pooled 'CWord'; the exception is delivered in @R0@);
--   @raise#@ and
--   friends lower to 'PRaise' @"throw"@ with no successor block.
-- * @tagToEnum#@ over a known enumeration lowers exactly to a tag
--   'Switch' over nullary constructor allocations.
-- * Argument\/result transfers with overlapping windows use
--   parallel-copy semantics resolved by
--   'MstgToBcoV2Moves.resolveSlotMoves' (single-temp cycle break).
--
-- Deliberate restrictions (documented, fail-closed downstream):
--
-- * Mutually recursive first-class function /values/ in one @let rec@
--   group cannot be built eagerly (the model rejects function-dst
--   capture in 'RecGroupSite', and sequential allocation would read
--   uninitialized slots); direct recursive /calls/ resolve symbolically
--   through the function table and are fully supported.
-- * Thunk bodies must produce a lifted reference (true for STG thunks;
--   unboxed lets are joins after unarise).
-- * Unknown primops, STM, and concurrency primops lower to 'POther'
--   services carrying the original name; the reference interpreter
--   rejects them loudly instead of miscompiling them.
module MstgToBcoV2
  ( BcoV2Artifact
  , compileMstgModule
  , isVoidRep
  , scalarRepOf
  , primArithOf
  , isMutRefPrimop
  , isCatchPrimop
  , isRaisePrimop
  -- * B3 O(N log N) lowering helpers (See Note [B3 BcoV2 Arm32 Perf]).
  , primArithOfB3
  , primArithTableB3
  , isMutRefPrimopB3
  , MutTrieB3 (..)
  , mutTrieB3
  , mutExactSetB3
  , trieMatchB3
  , resolveBodiesB3
  , dstSlotsForB3
  , captureIdentsB3
  , eraseTrModuleB3
  , closeSeedB3
  -- * Fused prim/branch contract and compact branch dispatch
  -- (See Note [Fused Prim Branch Threading]).
  , fusedPrimDesc
  , BlockId (..)
  , jumpThreadMap
  , threadJump
  ) where

import Control.Monad (forM, forM_, when)
import Data.Char (digitToInt, isHexDigit, ord)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Word (Word32, Word64)
import BcoV2Ast
import MstgAst
import MstgToBcoV2Moves (SlotMove (..), resolveSlotMoves)

-- | The compiler output: the canonical portable artifact.
type BcoV2Artifact = BcoV2Module

-- ---------------------------------------------------------------------------
-- Internal slots.

-- | Internal window slot: bank plus slot number. Slots are converted to
-- 'RegW'\/'RegR' at emission; banks are tracked separately throughout
-- so a scalar slot can never flow into a reference position.
data FunSlots = FunSlots
  { fsW :: [Int]
  , fsR :: [Int]
  } deriving (Eq, Show)

-- | No slots.
emptySlots :: FunSlots
emptySlots = FunSlots [] []

-- | Convert to canonical scalar registers.
_slotsW :: FunSlots -> [RegW]
_slotsW = map (RegW . fromIntegral) . fsW

-- | Convert to canonical reference registers.
_slotsR :: FunSlots -> [RegR]
_slotsR = map (RegR . fromIntegral) . fsR

-- ---------------------------------------------------------------------------
-- Compilation state: a minimal state monad (only @base@ and @containers@
-- are required besides the sibling AST modules).

-- | Per-function window: block counter, slot counters, the open block
-- under construction ('cwCurId' with reversed 'cwCur'), sealed block
-- buffers and ends, per-function descriptor tables and switch specs.
-- Reset for every function ('withFreshWindow'); module-level state
-- survives in 'CgShared'. Blocks are sealed explicitly via
-- 'sealBlock'; layout order is sealing order with the entry block
-- first.
data CgWin = CgWin
  { cwBlock :: Int
  , cwW :: Int
  , cwR :: Int
  , cwCurId :: BlockId
  , cwCur :: [Asm]
  , cwBufs :: Map.Map BlockId [Asm]
  , cwEnds :: Map.Map BlockId BlockEnd
  , cwOrder :: [BlockId]
  , cwPrimSites :: [PrimSite]
  , cwCallSites :: [CallSite]
  , cwForeignSites :: [ForeignSite]
  , cwConSites :: [ConSite]
  , cwClosureSites :: [ClosureSite]
  , cwRecGroups :: [RecGroupSite]
  , cwReturns :: [ReturnSite]
  }

-- | Module-level state: function index counter and bodies, constant
-- pool with deduplication, debug entries and liveness maps.
data CgShared = CgShared
  { csNextFun :: Word32
  , csFunBodies :: Map.Map Word32 BcoV2Fun
  , csPool :: [BcoV2Const]
  , csPoolMap :: Map.Map BcoV2Const Word32
  , csDebug :: [(Word32, [(Int, BreakInfo)])]
  , csLive :: [(Word32, LiveRefMap)]
  }

-- | Fresh window state.
freshWin :: CgWin
freshWin = CgWin 1 0 0 (BlockId 0) [] Map.empty Map.empty [] [] [] [] [] [] [] []

-- | Fresh shared state.
freshShared :: CgShared
freshShared = CgShared 0 Map.empty [] Map.empty [] []

-- | Compiler monad: window state threaded through, shared state
-- threaded through, pure otherwise.
newtype Cg a = Cg { unCg :: CgWin -> CgShared -> (a, CgWin, CgShared) }

instance Functor Cg where
  fmap f (Cg g) = Cg (\w s -> let (a, wNext, sNext) = g w s in (f a, wNext, sNext))

instance Applicative Cg where
  pure a = Cg (\w s -> (a, w, s))
  Cg f <*> Cg g = Cg (\w s -> let (h, w1, s1) = f w s; (a, w2, s2) = g w1 s1 in (h a, w2, s2))

instance Monad Cg where
  Cg g >>= k = Cg (\w s -> let (a, w1, s1) = g w s in unCg (k a) w1 s1)

-- | Run a sub-computation in a fresh per-function window, restoring the
-- parent window afterwards. Shared state (functions, pool, debug, live)
-- is kept: this is how lambda lifting nests without slot collisions.
withFreshWindow :: Cg a -> Cg a
withFreshWindow (Cg g) = Cg (\w s ->
  let (a, _subW, sNext) = g freshWin s
  in (a, w, sNext))

-- | Fresh block label.
freshBlockId :: Cg BlockId
freshBlockId = Cg (\w s -> (BlockId (cwBlock w), w {cwBlock = cwBlock w + 1}, s))

-- | Fresh @W@ slot.
freshW :: Cg Int
freshW = Cg (\w s -> (cwW w, w {cwW = cwW w + 1}, s))

-- | Fresh @R@ slot.
freshR :: Cg Int
freshR = Cg (\w s -> (cwR w, w {cwR = cwR w + 1}, s))

-- | Begin a fresh block buffer. The previous buffer must have been
-- sealed ('sealBlock'); layout order is sealing order with the entry
-- block first.
beginBlock :: BlockId -> Cg ()
beginBlock bid = Cg (\w s ->
  if null (cwCur w)
    then ((), w {cwCurId = bid, cwCur = []}, s)
    else error "MstgToBcoV2: beginBlock with unsealed block")

-- | Append one assembly instruction to the open block.
emitA :: Asm -> Cg ()
emitA a = Cg (\w s -> ((), w {cwCur = a : cwCur w}, s))

-- | Seal the open block with its exit. The buffer must belong to the
-- given block.
sealBlock :: BlockId -> BlockEnd -> Cg ()
sealBlock bid end = Cg (\w s ->
  if cwCurId w /= bid
    then error "MstgToBcoV2: sealBlock block mismatch"
    else ((), w { cwBufs = Map.insert bid (reverse (cwCur w)) (cwBufs w)
                , cwEnds = Map.insert bid end (cwEnds w)
                , cwOrder = cwOrder w ++ [bid]
                , cwCur = [] }, s))

-- | Reserve the next module-level function index.
reserveFunIdx :: Cg Word32
reserveFunIdx = Cg (\w s -> (csNextFun s, w, s {csNextFun = csNextFun s + 1}))

-- | Store a completed function body under its index.
storeFun :: Word32 -> BcoV2Fun -> Cg ()
storeFun idx f = Cg (\w s -> ((), w, s {csFunBodies = Map.insert idx f (csFunBodies s)}))

-- | Intern a constant-pool entry, returning its stable index.
poolConst :: BcoV2Const -> Cg Word32
poolConst c = Cg (\w s -> case Map.lookup c (csPoolMap s) of
  Just i -> (i, w, s)
  Nothing ->
    let i = fromIntegral (length (csPool s))
    in (i, w, s {csPool = csPool s ++ [c], csPoolMap = Map.insert c i (csPoolMap s)}))

-- | Record a debug entry list for one function.
recordDebug :: Word32 -> [(Int, BreakInfo)] -> Cg ()
recordDebug fi entries = Cg (\w s -> ((), w, s {csDebug = (fi, entries) : csDebug s}))

-- | Record a liveness map for one function.
recordLive :: Word32 -> LiveRefMap -> Cg ()
recordLive fi lm = Cg (\w s -> ((), w, s {csLive = (fi, lm) : csLive s}))

-- | Append a primitive site, returning its table index.
addPrimSite :: PrimSite -> Cg Word32
addPrimSite site = Cg (\w s ->
  let i = fromIntegral (length (cwPrimSites w))
  in (i, w {cwPrimSites = cwPrimSites w ++ [site]}, s))

-- | Append a call site, returning its table index.
addCallSite :: CallSite -> Cg Word32
addCallSite site = Cg (\w s ->
  let i = fromIntegral (length (cwCallSites w))
  in (i, w {cwCallSites = cwCallSites w ++ [site]}, s))

-- | Append a foreign site, returning its table index.
_addForeignSite :: ForeignSite -> Cg Word32
_addForeignSite site = Cg (\w s ->
  let i = fromIntegral (length (cwForeignSites w))
  in (i, w {cwForeignSites = cwForeignSites w ++ [site]}, s))

-- | Append a constructor site, returning its table index.
addConSite :: ConSite -> Cg Word32
addConSite site = Cg (\w s ->
  let i = fromIntegral (length (cwConSites w))
  in (i, w {cwConSites = cwConSites w ++ [site]}, s))

-- | Append a closure site, returning its table index.
addClosureSite :: ClosureSite -> Cg Word32
addClosureSite site = Cg (\w s ->
  let i = fromIntegral (length (cwClosureSites w))
  in (i, w {cwClosureSites = cwClosureSites w ++ [site]}, s))

-- | Append a recursive group, returning its table index.
_addRecGroup :: RecGroupSite -> Cg Word32
_addRecGroup grp = Cg (\w s ->
  let i = fromIntegral (length (cwRecGroups w))
  in (i, w {cwRecGroups = cwRecGroups w ++ [grp]}, s))

-- | Append a return site, returning its table index.
addReturnSite :: ReturnSite -> Cg Word32
addReturnSite site = Cg (\w s ->
  let i = fromIntegral (length (cwReturns w))
  in (i, w {cwReturns = cwReturns w ++ [site]}, s))

-- | Read the current per-function window (finalization input).
getWin :: Cg CgWin
getWin = Cg (\w s -> (w, w, s))

-- | Seal an unreachable end: a self-loop block that validates (its
-- target is in range) but never executes (control unwinds before
-- reaching it). Used after diverging prims in value position.
deadLoopBlock :: Cg BlockId
deadLoopBlock = do
  bid <- freshBlockId
  beginBlock bid
  emitA (AJmp bid)
  sealBlock bid (EndJmp bid)
  pure bid

-- | Emit a tail return of an operand vector to the caller.
emitTailReturn :: [Operand] -> Cg ()
emitTailReturn ops = do
  ret <- addReturnSite (ReturnSite ops)
  emitA (AI (Return ret))
  bid <- currentBlock
  sealBlock bid EndStop

-- | The block currently under construction.
currentBlock :: Cg BlockId
currentBlock = do
  w <- getWin
  pure (cwCurId w)

-- | Lay out one finished function: assign PCs in sealing order with
-- the entry block first, resolve symbolic jumps to displacements and
-- switch sites to absolute PCs, intern handler PCs into the constant
-- pool, build the liveness map, select the width, and store the
-- function. Every block must be sealed; every referenced block must
-- exist. 'EndFall' targets must be layout-adjacent (the compiler
-- begins them immediately after sealing); anything else is a
-- compile-time error rather than a silent extra jump.
finishFun :: Ctx -> String -> Word32 -> ArityInfo -> ResultShape -> EnvLayout -> Cg ()
finishFun _ctx funName funIdx arity shape env = do
  w <- getWin
  when (cwW w > 65536 || cwR w > 65536) $
    error "MstgToBcoV2: register overflow (exceeds 16-bit width)"
  let order = BlockId 0 : [ b | b <- cwOrder w, b /= BlockId 0 ]
      bodies = [ case (Map.lookup b (cwBufs w), Map.lookup b (cwEnds w)) of
                   (Just asm, Just end) -> (b, asm, end)
                   _ -> error "MstgToBcoV2: unsealed block in layout"
               | b <- order ]
      pcs = blockPcs bodies
      pcOf bid = case lookup bid pcs of
        Just pc -> pc
        Nothing -> error "MstgToBcoV2: jump to unknown block"
  when (null bodies) $ error "MstgToBcoV2: empty function"
  -- Phase 1 (pure): absolute switch sites and handler PCs, both in
  -- layout order, plus per-block switch positions. Positions count
  -- switch blocks only ('funSwitches' holds no other blocks): counting
  -- every block mis-indexes any switch preceded by a non-switch block
  -- (e.g. a join body compiled before the discriminating case).
  let switchBlocks = [ b | (b, _, EndSwitch _ _ _) <- bodies ]
      switchPos = Map.fromList (zip switchBlocks [0 ..])
      switchSites =
        [ SwitchSite scrut (mapSnd pcOf alts) (fmap pcOf def)
        | (_, _, EndSwitch scrut alts def) <- bodies ]
      handlerPCs = [ pcOf hbid | (_, asm, _) <- bodies, APushHandler hbid <- asm ]
  -- Phase 2 (monadic): intern handler PCs in layout order. Appending
  -- only: all existing pool indices stay stable.
  poolIdxs <- forM handlerPCs (\pc -> poolConst (CWord SWord64 (fromIntegral pc)))
  let handlerSites =
        [ PrimSite (PrimDesc PCatch "pushHandler" SWord64 1) [OpPool p] []
        | p <- poolIdxs ]
      primSites = cwPrimSites w ++ handlerSites
      nPrim = length (cwPrimSites w)
  -- Phase 3 (pure): resolve every body.
  let code = resolveBodies bodies pcOf switchPos nPrim
      fun0 = BcoV2Fun
        { funName = funName
        , funWidth = W32
        , funArity = arity
        , funResult = shape
        , funEnv = env
        , funCode = code
        , funPrimSites = primSites
        , funCallSites = cwCallSites w
        , funForeignSites = cwForeignSites w
        , funConSites = cwConSites w
        , funClosureSites = cwClosureSites w
        , funRecGroups = cwRecGroups w
        , funSwitches = switchSites
        , funReturns = cwReturns w
        }
      fun = ensureWidthFun fun0
      allR = [ RegR (fromIntegral i) | i <- [0 .. cwR w - 1] ]
      live = liveRefMap [ (pc, allR) | pc <- [0 .. length code - 1] ]
  storeFun funIdx fun
  recordLive funIdx live
  recordDebug funIdx []

-- | Map second components.
mapSnd :: (a -> b) -> [(c, a)] -> [(c, b)]
mapSnd f pairs = [ (c, f a) | (c, a) <- pairs ]

-- ---------------------------------------------------------------------------
-- Workers and thunks.

-- | Bump the window slot counters past the given occupied counts
-- (used after binding 0-based incoming registers).
bumpCounters :: Int -> Int -> Cg ()
bumpCounters nw nr = Cg (\w s ->
  ((), w {cwW = max (cwW w) nw, cwR = max (cwR w) nr}, s))

-- | Split ordered bank slots across identified lane lists.
splitLaneSlots :: [(MstgIdent, [MstgRep])] -> FunSlots
               -> [(MstgIdent, FunSlots)]
splitLaneSlots [] _ = []
splitLaneSlots ((ident, lanes) : rest) (FunSlots ws rs) =
  let (ws1, wsRest) = splitAt (countScalar lanes) ws
      (rs1, rsRest) = splitAt (countRef lanes) rs
  in (ident, FunSlots ws1 rs1)
     : splitLaneSlots rest (FunSlots wsRest rsRest)
  where
    countScalar ls = length [ () | r <- ls, not (isVoidRep r) && not (isRefRep r) ]
    countRef ls = length [ () | r <- ls, isRefRep r ]

-- | Bind identified slot vectors as plain values, extending all scope
-- maps with explicit lane knowledge.
bindValueTriples :: [(MstgIdent, FunSlots, [MstgRep])]
                 -> Env -> RepEnv -> ShapeEnv -> (Env, RepEnv, ShapeEnv)
bindValueTriples [] env repEnv shapeEnv = (env, repEnv, shapeEnv)
bindValueTriples ((ident, slots, lanes) : rest) env repEnv shapeEnv =
  bindValueTriples rest env1 rep1 shape1
  where
    shape = resultShapeOf lanes
    env1 = Map.insert ident (slots, VIValue slots shape) env
    rep1 = Map.insert ident lanes repEnv
    shape1 = Map.insert ident shape shapeEnv

-- | Reattach lane knowledge to split slot vectors (order-preserving).
zipTriples :: [(MstgIdent, [MstgRep])] -> [(MstgIdent, FunSlots)]
           -> [(MstgIdent, FunSlots, [MstgRep])]
zipTriples pairs bound =
  [ (ident, slots, lanes)
  | ((ident, lanes), (_, slots)) <- zip pairs bound ]

-- | Scalar/reference lane split of capture lanes for environment
-- layouts (voids erased).
laneEnv :: [MstgRep] -> ([ScalarRep], [RefClass])
laneEnv reps =
  ([ sr | r <- reps, Just sr <- [scalarRepOf r], sr /= SVoid ]
  , [ k | r <- reps, Just k <- [refClassOf r] ])

-- | Environment layout for one capture lane list.
captureLayout :: [MstgRep] -> EnvLayout
captureLayout reps = EnvLayout scalars refs
  where
    (scalars, refs) = laneEnv reps

-- | Count occupied scalar/reference lanes.
countLanes :: [MstgRep] -> (Int, Int)
countLanes reps =
  (length [ () | r <- reps, not (isVoidRep r) && not (isRefRep r) ]
  , length [ () | r <- reps, isRefRep r ])

-- | Load one capture lane vector from the closure environment into
-- fresh slots (layout order, voids erased).
emitLoadEnv :: [MstgRep] -> FunSlots -> Cg ()
emitLoadEnv lanes (FunSlots ws rs) = go lanes ws rs 0 0
  where
    go :: [MstgRep] -> [Int] -> [Int] -> Int -> Int -> Cg ()
    go [] _ _ _ _ = pure ()
    go (r : rest) wss rss si ri
      | isVoidRep r = go rest wss rss si ri
      | isRefRep r = case rss of
          (s : ss) -> do
            emitA (AI (LoadEnvR (RegR (fromIntegral s)) (fromIntegral ri)))
            go rest wss ss si (ri + 1)
          [] -> error "MstgToBcoV2: capture slot underflow"
      | otherwise = case wss of
          (s : ss) -> do
            emitA (AI (LoadEnvW (RegW (fromIntegral s)) (fromIntegral si)))
            go rest ss rss (si + 1) ri
          [] -> error "MstgToBcoV2: capture slot underflow"

-- | Compile a top-level (capture-free) function worker: parameters
-- arrive in 0-based registers, the environment is empty, and direct
-- calls use 'CallKnown' against the worker index.
compileFunBody :: Ctx -> RepEnv -> ShapeEnv -> MstgBinder -> [MstgBinder]
               -> MstgExpr -> ResultShape -> Cg ()
compileFunBody ctx rep0 shape0 b args body shape = do
  idx <- funIdxOf ctx b
  withFreshWindow (do
    beginBlock (BlockId 0)
    emitA (AI Poll)
    let paramLanes = concatMap paramLanesOf args
        (nW, nR) = countLanes paramLanes
    bumpCounters nW nR
    let argSlots = FunSlots [0 .. nW - 1] [0 .. nR - 1]
        pairs = [ (binderIdent a, paramLanesOf a) | a <- args ]
        triples = zipTriples pairs (splitLaneSlots pairs argSlots)
        (env1, rep1, shape1) =
          bindValueTriples triples Map.empty rep0 shape0
    compileExprTail ctx env1 rep1 shape1 body
    finishFun ctx (identLabel (binderIdent b)) idx
      (erasedArity paramLanes) shape emptyEnvLayout)

-- | Compile a nested function worker: captures arrive as leading
-- parameters in 0-based registers, ahead of the declared arguments
-- (direct sibling calls pass @capOps ++ argOps@ and the escaping
-- adapter forwards the same vector, so the worker binds both from
-- the parameter banks). The worker carries no closure environment:
-- every entry is a 'KnownTarget' call, which the interpreter only
-- resolves against environment-free functions. Returns the erased
-- arity.
compileLocalWorker :: Ctx -> RepEnv -> ShapeEnv -> Word32 -> MstgBinder
                   -> [MstgIdent] -> [MstgBinder] -> MstgExpr -> ResultShape
                   -> Cg ArityInfo
compileLocalWorker ctx rep0 shape0 widx b captures args body shape = do
  let capLanes = concatMap (repsOfVar ctx rep0) captures
      paramLanes = concatMap paramLanesOf args
      (nW, nR) = countLanes (capLanes ++ paramLanes)
      arity = erasedArity (capLanes ++ paramLanes)
  withFreshWindow (do
    beginBlock (BlockId 0)
    emitA (AI Poll)
    bumpCounters nW nR
    let allSlots = FunSlots [0 .. nW - 1] [0 .. nR - 1]
        pairsCaps = [ (i, repsOfVar ctx rep0 i) | i <- captures ]
        pairsArgs = [ (binderIdent a, paramLanesOf a) | a <- args ]
        pairs = pairsCaps ++ pairsArgs
        triples = zipTriples pairs (splitLaneSlots pairs allSlots)
        (env1, rep1, shape1) =
          bindValueTriples triples Map.empty rep0 shape0
    compileExprTail ctx env1 rep1 shape1 body
    finishFun ctx (cxLabel ctx ++ "." ++ identLabel (binderIdent b))
      widx arity shape emptyEnvLayout)
  pure arity

-- | Compile the first-class adapter for an escaping nested function:
-- parameters arrive in 0-based registers, captures load from the
-- closure environment, and control tail-calls the worker with the
-- shared (captures, arguments) convention.
compileAdapter :: Ctx -> RepEnv -> MstgBinder -> Word32 -> Word32 -> [MstgIdent]
               -> [MstgBinder] -> ArityInfo -> ResultShape -> EnvLayout
               -> Cg ()
compileAdapter ctx rep0 b aidx widx captures args arity shape envLayout = do
  let capLanes = concatMap (repsOfVar ctx rep0) captures
      paramLanes = concatMap paramLanesOf args
      (nW, nR) = countLanes paramLanes
  withFreshWindow (do
    beginBlock (BlockId 0)
    emitA (AI Poll)
    bumpCounters nW nR
    capSlots <- allocForLanes capLanes
    emitLoadEnv capLanes capSlots
    let argSlots = FunSlots [0 .. nW - 1] [0 .. nR - 1]
        ops = operandsOf capLanes capSlots ++ operandsOf paramLanes argSlots
    site <- addCallSite
      (CallSite (KnownTarget (LocalFun widx)) ops [] arity shape)
    emitA (AI (TailCallKnown site))
    bid <- currentBlock
    sealBlock bid EndStop
    finishFun ctx (cxLabel ctx ++ "." ++ identLabel (binderIdent b) ++ ".adapt")
      aidx (erasedArity paramLanes) shape envLayout)

-- | Compile a suspension worker: captures arrive through the closure
-- environment and the body produces one value. The update mode lives
-- in the allocating 'ClosureSite', not the worker: entering the
-- suspension memoizes ('Updatable'), traps re-entry ('SingleEntry'),
-- or rejects suspension ('Reentrant'). Thunk bodies must produce a
-- single value (true for STG thunks; unboxed lets are joins after
-- unarise).
compileThunkBody :: Ctx -> String -> RepEnv -> ShapeEnv -> Word32 -> MstgBinder
                 -> [MstgIdent] -> MstgExpr -> ResultShape
                 -> Cg ()
compileThunkBody ctx funLabel rep0 shape0 idx _b captures body shape = do
  let capLanes = concatMap (repsOfVar ctx rep0) captures
      envLayout = captureLayout capLanes
  withFreshWindow (do
    beginBlock (BlockId 0)
    emitA (AI Poll)
    capSlots <- allocForLanes capLanes
    emitLoadEnv capLanes capSlots
    let boundCaps =
          splitLaneSlots [ (i, repsOfVar ctx rep0 i) | i <- captures ] capSlots
        triples = [ (ident, slots, lanesFor ident)
                  | (ident, slots) <- boundCaps ]
        (env1, rep1, shape1) =
          bindValueTriples triples Map.empty rep0 shape0
    (dstSlots, dstRes) <- dstSlotsFor shape
    case dstRes of
      [_] -> pure ()
      _ -> error "MstgToBcoV2: thunk body must produce a single value"
    compileExprInto ctx env1 rep1 shape1 body dstSlots
    emitTailReturn (map slotOperand dstRes)
    finishFun ctx funLabel
      idx (mkArity 0 0 0) shape envLayout)
  where
    lanesFor ident = repsOfVar ctx rep0 ident

-- ---------------------------------------------------------------------------
-- Expressions.

-- | Fixed-slot result vector for a lane list: scalars consume @W@
-- slots in order, references @R@ slots, voids vanish.
_resSlotsFor :: [MstgRep] -> FunSlots -> [ResultSlot]
_resSlotsFor reps (FunSlots ws rs) = go reps ws rs
  where
    go [] _ _ = []
    go (r : rest) wss rss
      | isVoidRep r = go rest wss rss
      | isRefRep r = case rss of
          (s : ss) -> ResR (RegR (fromIntegral s)) : go rest wss ss
          [] -> error "MstgToBcoV2: reference slot underflow"
      | otherwise = case wss of
          (s : ss) -> ResW (RegW (fromIntegral s)) : go rest ss rss
          [] -> error "MstgToBcoV2: scalar slot underflow"

-- | Operand reading one result slot.
slotOperand :: ResultSlot -> Operand
slotOperand (ResW r) = OpW r
slotOperand (ResR r) = OpR r

-- | Global resolution of an unbound-local identifier: top-level
-- function, top-level suspension, or symbolic import.
data GlobalRef
  = GTopFun TopEntry
  | GTopThunk TopEntry
  | GImport Word32
  deriving (Eq, Show)

-- | Resolve an identifier not bound in the local environment.
resolveGlobal :: Ctx -> MstgIdent -> GlobalRef
resolveGlobal ctx ident = case Map.lookup ident (cxTops ctx) of
  Just te -> case teKind te of
    TopFun -> GTopFun te
    TopThunk _ -> GTopThunk te
  Nothing -> case Map.lookup ident (cxImports ctx) of
    Just i -> GImport i
    Nothing -> error ("MstgToBcoV2: unbound variable: " ++ miName ident)

-- | Unboxed-tuple constructor in 'MCon' position: a @"(#"@ prefix
-- or an 'UnboxedLayout' entry means the value is already an ordered
-- multi-lane operand vector, so it lowers exactly like
-- 'MUnboxedReturn'.
isUnboxedCon :: Ctx -> MstgIdent -> Bool
isUnboxedCon ctx con =
  "(#" `isPrefixOf` miName con
    || (case Map.lookup con (cxLayouts ctx) of
          Just (UnboxedLayout _) -> True
          _ -> False)

-- | Compile an expression in tail position. Every path seals the
-- current block with control: returns, tail calls, diverging prims,
-- or jumps through case and join structure.
compileExprTail :: Ctx -> Env -> RepEnv -> ShapeEnv -> MstgExpr -> Cg ()
compileExprTail ctx env repEnv shapeEnv expr = case expr of
  MVar ident -> compileVarTail ctx env repEnv ident
  MLit lit -> do
    ops <- materializeLit lit
    emitTailReturn ops
  MCon con args
    | isUnboxedCon ctx con -> do
        ops <- materializeArgs ctx env repEnv args
        emitTailReturn ops
    | otherwise -> do
        ops <- materializeArgs ctx env repEnv args
        (_dst, site) <- conSiteOf ctx con ops
        siteIdx <- addConSite site
        emitA (AI (AllocCon siteIdx))
        emitTailReturn [OpR (csDst site)]
  MUnboxedReturn _con args -> do
    ops <- materializeArgs ctx env repEnv args
    emitTailReturn ops
  MApp f args -> compileCall ctx env repEnv shapeEnv f args Nothing RCCaller
  MDirectCall f args reps ->
    compileCall ctx env repEnv shapeEnv f args (Just reps) RCCaller
  MPureRecCall f args _tier reps ->
    compileCall ctx env repEnv shapeEnv f args (Just reps) RCCaller
  MOp op args reps mTy -> compilePrimTail ctx env repEnv shapeEnv op args reps mTy
  MCase scrut bndr _altType alts -> compileCase ctx env repEnv shapeEnv scrut bndr alts RCCaller
  MLet _rec binds body -> compileLet ctx env repEnv shapeEnv binds body RCCaller
  MLetNoEscape _rec binds body ->
    compileJoins ctx env repEnv shapeEnv binds body RCCaller
  MTick _ body -> compileExprTail ctx env repEnv shapeEnv body
  MChargeBytes _ body -> compileExprTail ctx env repEnv shapeEnv body
  MSpeculativeEval _ fast _fallback ->
    compileExprTail ctx env repEnv shapeEnv fast
  MAllocCon _ con args -> do
    ops <- materializeArgs ctx env repEnv args
    (_dst, site) <- conSiteOf ctx con ops
    siteIdx <- addConSite site
    emitA (AI (AllocCon siteIdx))
    emitTailReturn [OpR (csDst site)]
  MRegionVirtualCon con args -> do
    ops <- materializeArgs ctx env repEnv args
    (_dst, site) <- conSiteOf ctx con ops
    siteIdx <- addConSite site
    emitA (AI (AllocCon siteIdx))
    emitTailReturn [OpR (csDst site)]
  MAllocSelector n con scrut -> do
    ops <- materializeArgs ctx env repEnv [scrut]
    case ops of
      [OpR src] -> do
        (dstIsW, idx) <- selectorField ctx con n
        if dstIsW
          then do
            dst <- freshW
            let r = RegW (fromIntegral dst)
            emitA (AI (LoadFieldW r src (fromIntegral idx)))
            emitTailReturn [OpW r]
          else do
            dst <- freshR
            let r = RegR (fromIntegral dst)
            emitA (AI (LoadFieldR r src (fromIntegral idx)))
            emitTailReturn [OpR r]
      _ -> error "MstgToBcoV2: selector scrutinee must be a reference"
  MSimdCountedLoop {} ->
    error "MstgToBcoV2: SIMD loops need lowering before codegen"
  MTmcLoop {} ->
    error "MstgToBcoV2: TMC loops need lowering before codegen"
  MManagedSlice {} ->
    error "MstgToBcoV2: managed slices need lowering before codegen"
  MMakeHaskellWeak {} ->
    error "MstgToBcoV2: weak references are outside the reference profile"

-- | Field bank of a selector projection: 'True' for scalar fields.
selectorField :: Ctx -> MstgIdent -> Int -> Cg (Bool, Int)
selectorField ctx con n = case Map.lookup con (cxLayouts ctx) of
  Just (FieldReps reps)
    | n >= 0 -> case drop n reps of
        (r : _) -> pure (not (isRefRep r), n)
        [] -> error ("MstgToBcoV2: unknown selector layout: " ++ miName con)
  Just (UnboxedLayout _) -> pure (True, n)
  _ -> error ("MstgToBcoV2: unknown selector layout: " ++ miName con)

-- ---------------------------------------------------------------------------
-- Variables and calls.

-- | Allocate a first-class closure for a top-level function.
allocTopClosure :: Ctx -> TopEntry -> Cg RegR
allocTopClosure _ctx te = do
  dst <- freshR
  let dstR = RegR (fromIntegral dst)
  site <- addClosureSite (ClosureSite
    (ClosureDesc (LocalFun (teIdx te)) emptyEnvLayout (teArity te) Reentrant)
    dstR [])
  emitA (AI (AllocFun site))
  pure dstR

-- | Allocate a fresh suspension for a top-level thunk. Each use
-- allocates: top-level suspensions do not share across uses (the
-- worker is pure, so values agree; only evaluation count differs).
allocTopThunk :: Ctx -> TopEntry -> Cg RegR
allocTopThunk _ctx te = do
  mode <- case teKind te of
    TopThunk m -> pure m
    TopFun -> error "MstgToBcoV2: function used as a suspension"
  dst <- freshR
  let dstR = RegR (fromIntegral dst)
  site <- addClosureSite (ClosureSite
    (ClosureDesc (LocalFun (teIdx te)) emptyEnvLayout (mkArity 0 0 0) mode)
    dstR [])
  emitA (AI (AllocThunk site))
  pure dstR

-- | Allocate a first-class closure for a symbolic import.
allocImportClosure :: Ctx -> MstgIdent -> Word32 -> Cg RegR
allocImportClosure ctx ident i = do
  let reps = Map.findWithDefault [] ident (cxArgReps ctx)
      arity = erasedArity reps
  dst <- freshR
  let dstR = RegR (fromIntegral dst)
  site <- addClosureSite (ClosureSite
    (ClosureDesc (ImportFun i) emptyEnvLayout arity Reentrant) dstR [])
  emitA (AI (AllocFun site))
  pure dstR

-- | Compile a variable in tail position.
compileVarTail :: Ctx -> Env -> RepEnv -> MstgIdent -> Cg ()
compileVarTail ctx env repEnv ident = case Map.lookup ident env of
  Just (_, VIThunk slot _ _) -> do
    emitA (AI (Enter slot))
    emitTailReturn [OpR slot]
  Just _ -> emitTailReturn (varOperands env repEnv ident)
  Nothing -> case nullaryConOf ctx ident of
    Just con -> allocNullaryCon ctx con >>= \op -> emitTailReturn [op]
    Nothing -> case resolveGlobal ctx ident of
      GTopFun te -> do
        slot <- allocTopClosure ctx te
        emitTailReturn [OpR slot]
      GTopThunk te -> do
        slot <- allocTopThunk ctx te
        emitA (AI (Enter slot))
        emitTailReturn [OpR slot]
      GImport i -> do
        slot <- allocImportClosure ctx ident i
        emitTailReturn [OpR slot]

-- | Compile a variable into fixed slots.
compileVarInto :: Ctx -> Env -> RepEnv -> MstgIdent -> FunSlots -> Cg ()
compileVarInto ctx env repEnv ident dst = case Map.lookup ident env of
  Just (_, VIThunk slot _ _) -> do
    emitA (AI (Enter slot))
    case dst of
      FunSlots [] [s] ->
        emitA (AI (MovR (RegR (fromIntegral s)) slot))
      _ -> error "MstgToBcoV2: thunk destination must be one reference"
  Just _ -> case (varOperands env repEnv ident, dst) of
    ([OpR src], FunSlots [] [d]) ->
      emitA (AI (MovR (RegR (fromIntegral d)) src))
    (ops, _) -> emitOpsToSlots ops dst
  Nothing -> case nullaryConOf ctx ident of
    Just con -> do
      op <- allocNullaryCon ctx con
      case (op, dst) of
        (OpR src, FunSlots [] [d]) ->
          emitA (AI (MovR (RegR (fromIntegral d)) src))
        _ -> error "MstgToBcoV2: constructor destination must be one reference"
    Nothing -> case resolveGlobal ctx ident of
      GTopFun te -> do
        slot <- allocTopClosure ctx te
        case dst of
          FunSlots [] [d] ->
            emitA (AI (MovR (RegR (fromIntegral d)) slot))
          _ -> error "MstgToBcoV2: closure destination must be one reference"
      GTopThunk te -> do
        slot <- allocTopThunk ctx te
        emitA (AI (Enter slot))
        case dst of
          FunSlots [] [d] ->
            emitA (AI (MovR (RegR (fromIntegral d)) slot))
          _ -> error "MstgToBcoV2: thunk destination must be one reference"
      GImport i -> do
        slot <- allocImportClosure ctx ident i
        case dst of
          FunSlots [] [d] ->
            emitA (AI (MovR (RegR (fromIntegral d)) slot))
          _ -> error "MstgToBcoV2: closure destination must be one reference"

-- | The single lifted reference shape (partial-application values).
papShape :: ResultShape
papShape = ResultShape [ResCompR RefLifted]

-- | Application result shape: exact applications use the head shape,
-- under-applications deliver a PAP, over-applications need declared
-- 'MDirectCall' result reps.
appResultShape :: ResultShape -> Int -> Int -> Maybe [MstgRep] -> ResultShape
appResultShape headShape nOps appAr mReps
  | nOps == appAr = headShape
  | nOps < appAr = papShape
  | otherwise = case mReps of
      Just reps -> resultShapeOf reps
      Nothing -> error "MstgToBcoV2: over-application needs MDirectCall result reps"

-- | Direct call to a known worker: tail calls reuse the continuation,
-- non-tail calls write fixed result slots and fall through.
directCall :: FunRef -> ArityInfo -> ResultShape -> [Operand] -> RetCont -> Cg ()
directCall target arity shape ops ret = case ret of
  RCCaller -> do
    site <- addCallSite (CallSite (KnownTarget target) ops [] arity shape)
    emitA (AI (TailCallKnown site))
    bid <- currentBlock
    sealBlock bid EndStop
  RCSlots dst mJoin -> do
    res <- resSlotsShape shape dst
    site <- addCallSite (CallSite (KnownTarget target) ops res arity shape)
    emitA (AI (CallKnown site))
    case mJoin of
      Nothing -> pure ()
      Just jbid -> do
        emitA (AJmp jbid)
        bid <- currentBlock
        sealBlock bid (EndJmp jbid)

-- | Result slots for fixed destinations in shape order.
resSlotsShape :: ResultShape -> FunSlots -> Cg [ResultSlot]
resSlotsShape (ResultShape comps) (FunSlots ws rs) = go comps ws rs
  where
    go [] _ _ = pure []
    go (c : rest) wss rss = case c of
      ResCompW _ -> case wss of
        (s : ss) -> fmap (ResW (RegW (fromIntegral s)) :) (go rest ss rss)
        [] -> error "MstgToBcoV2: scalar slot underflow"
      ResCompR _ -> case rss of
        (s : ss) -> fmap (ResR (RegR (fromIntegral s)) :) (go rest wss ss)
        [] -> error "MstgToBcoV2: reference slot underflow"

-- | Generic application of a closure value: saturation is decided by
-- the interpreter (exact calls enter, under-applications allocate a
-- PAP, over-applications push an 'ApContFrame').
genericApply :: RegR -> [Operand] -> ResultShape -> RetCont -> Cg ()
genericApply closReg ops shape ret = do
  let (sCount, rCount) = countOps ops
      arity = mkArity (sCount + rCount) sCount rCount
  case ret of
    RCCaller -> do
      site <- addCallSite (CallSite (UnknownTarget closReg) ops [] arity shape)
      emitA (AI (TailApply site))
      bid <- currentBlock
      sealBlock bid EndStop
    RCSlots dst mJoin -> do
      res <- resSlotsShape shape dst
      site <- addCallSite (CallSite (UnknownTarget closReg) ops res arity shape)
      emitA (AI (Apply site))
      case mJoin of
        Nothing -> pure ()
        Just jbid -> do
          emitA (AJmp jbid)
          bid <- currentBlock
          sealBlock bid (EndJmp jbid)
  where
    countOps os = (length [ () | OpW _ <- os ], length [ () | OpR _ <- os ])

-- | Compile an application head with arguments. 'Nothing' reps means
-- a plain 'MApp' (exact or under-application); 'Just' reps is an
-- annotated direct call (over-application allowed with the declared
-- result shape).
compileCall :: Ctx -> Env -> RepEnv -> ShapeEnv -> MstgIdent -> [MstgArg]
            -> Maybe [MstgRep] -> RetCont -> Cg ()
compileCall ctx env repEnv shapeEnv f args mReps ret = do
  argOps <- materializeArgs ctx env repEnv args
  case Map.lookup f env of
    Just (_, VIFun widx captures _cslot arity shape) -> do
      capOps <- fmap concat (forM captures (\c -> pure (varOperands env repEnv c)))
      let ops = capOps ++ argOps
      if length ops == appArity arity
        then directCall (LocalFun widx) arity shape ops ret
        else do
          closReg <- closureRegOf env f
          genericApply closReg ops
            (appResultShape shape (length ops) (appArity arity) mReps) ret
    Just (_, VIThunk slot vshape mapp) ->
      if null argOps
        then case ret of
          RCCaller -> do
            emitA (AI (Enter slot))
            emitTailReturn [OpR slot]
          RCSlots dst _ -> do
            emitA (AI (Enter slot))
            case dst of
              FunSlots [] [d] ->
                emitA (AI (MovR (RegR (fromIntegral d)) slot))
              _ -> error "MstgToBcoV2: thunk destination must be one reference"
        else do
          emitA (AI (Enter slot))
          genericApply slot argOps
            (case mReps of
              Just reps -> resultShapeOf reps
              Nothing -> case mapp of
                Just s -> s
                Nothing -> vshape) ret
    Just (slots, VIValue {}) -> case slotsToReg slots of
      Just closReg ->
        genericApply closReg argOps (valueShapeOf ctx shapeEnv f) ret
      Nothing -> error "MstgToBcoV2: cannot apply a scalar value"
    Just (_, VIJoin jbid jslots) -> case ret of
      RCCaller -> do
        emitMovesChecked jslots (slotsFromOps argOps)
        emitA (AJmp jbid)
        bid <- currentBlock
        sealBlock bid (EndJmp jbid)
      _ -> error "MstgToBcoV2: join jump in non-tail position"
    Nothing -> case resolveGlobal ctx f of
      GTopFun te -> do
        let ops = argOps
            arity = teArity te
        if length ops == appArity arity
          then directCall (LocalFun (teIdx te)) arity (teResult te) ops ret
          else do
            closReg <- allocTopClosure ctx te
            genericApply closReg ops
              (appResultShape (teResult te) (length ops) (appArity arity) mReps) ret
      GTopThunk te -> do
        slot <- allocTopThunk ctx te
        emitA (AI (Enter slot))
        genericApply slot argOps
          (case mReps of
            Just reps -> resultShapeOf reps
            Nothing -> teResult te) ret
      GImport i -> do
        let reps = Map.findWithDefault [] f (cxArgReps ctx)
            arity = erasedArity reps
            shape = valueShapeOf ctx shapeEnv f
            ops = argOps
        if length ops == appArity arity
          then directCall (ImportFun i) arity shape ops ret
          else do
            closReg <- allocImportClosure ctx f i
            genericApply closReg ops
              (appResultShape shape (length ops) (appArity arity) mReps) ret
  where
    closureRegOf e i = case Map.lookup i e of
      Just (_, VIFun _ _ cslot _ _) -> pure cslot
      _ -> error "MstgToBcoV2: function closure lost"
    slotsToReg (FunSlots [] [s]) = Just (RegR (fromIntegral s))
    slotsToReg _ = Nothing

-- | Slot vector rebuilt from an operand vector (registers only).
slotsFromOps :: [Operand] -> FunSlots
slotsFromOps ops = FunSlots
  [ fromIntegral (regW r) | OpW r <- ops ]
  [ fromIntegral (regR r) | OpR r <- ops ]

-- | Checked parallel-copy move: bank counts must agree exactly
-- (silent truncation would miscompile join jumps).
emitMovesChecked :: FunSlots -> FunSlots -> Cg ()
emitMovesChecked (FunSlots dstW dstR) (FunSlots srcW srcR) = do
  when (length dstW /= length srcW || length dstR /= length srcR) $
    error "MstgToBcoV2: join arity mismatch"
  emitMoves (FunSlots dstW dstR) (FunSlots srcW srcR)

-- | Compile an expression into fixed slots, falling through to the
-- current continuation.
compileExprInto :: Ctx -> Env -> RepEnv -> ShapeEnv -> MstgExpr -> FunSlots -> Cg ()
compileExprInto ctx env repEnv shapeEnv expr dst = case expr of
  MVar ident -> compileVarInto ctx env repEnv ident dst
  MLit lit -> do
    ops <- materializeLit lit
    emitOpsToSlots ops dst
  MCon con args
    | isUnboxedCon ctx con -> do
        ops <- materializeArgs ctx env repEnv args
        emitOpsToSlots ops dst
    | otherwise -> do
        ops <- materializeArgs ctx env repEnv args
        (_fresh, site) <- conSiteOf ctx con ops
        siteIdx <- addConSite site
        emitA (AI (AllocCon siteIdx))
        case dst of
          FunSlots [] [s] ->
            emitA (AI (MovR (RegR (fromIntegral s)) (csDst site)))
          _ -> error "MstgToBcoV2: constructor destination must be one reference"
  MUnboxedReturn _con args -> do
    ops <- materializeArgs ctx env repEnv args
    emitOpsToSlots ops dst
  MApp f args -> compileCall ctx env repEnv shapeEnv f args Nothing (RCSlots dst Nothing)
  MDirectCall f args reps ->
    compileCall ctx env repEnv shapeEnv f args (Just reps) (RCSlots dst Nothing)
  MPureRecCall f args _tier reps ->
    compileCall ctx env repEnv shapeEnv f args (Just reps) (RCSlots dst Nothing)
  MOp op args reps mTy -> compilePrimInto ctx env repEnv shapeEnv op args reps mTy dst
  MCase scrut bndr _altType alts ->
    compileCase ctx env repEnv shapeEnv scrut bndr alts (RCSlots dst Nothing)
  MLet _rec binds body -> compileLet ctx env repEnv shapeEnv binds body (RCSlots dst Nothing)
  MLetNoEscape _rec binds body ->
    compileJoins ctx env repEnv shapeEnv binds body (RCSlots dst Nothing)
  MTick _ body -> compileExprInto ctx env repEnv shapeEnv body dst
  MChargeBytes _ body -> compileExprInto ctx env repEnv shapeEnv body dst
  MSpeculativeEval _ fast _fallback ->
    compileExprInto ctx env repEnv shapeEnv fast dst
  MAllocCon _ con args -> do
    ops <- materializeArgs ctx env repEnv args
    (_fresh, site) <- conSiteOf ctx con ops
    siteIdx <- addConSite site
    emitA (AI (AllocCon siteIdx))
    case dst of
      FunSlots [] [s] ->
        emitA (AI (MovR (RegR (fromIntegral s)) (csDst site)))
      _ -> error "MstgToBcoV2: constructor destination must be one reference"
  MRegionVirtualCon con args -> do
    ops <- materializeArgs ctx env repEnv args
    (_fresh, site) <- conSiteOf ctx con ops
    siteIdx <- addConSite site
    emitA (AI (AllocCon siteIdx))
    case dst of
      FunSlots [] [s] ->
        emitA (AI (MovR (RegR (fromIntegral s)) (csDst site)))
      _ -> error "MstgToBcoV2: constructor destination must be one reference"
  MAllocSelector n con scrut -> do
    ops <- materializeArgs ctx env repEnv [scrut]
    case (ops, dst) of
      ([OpR src], FunSlots [d] []) -> do
        (isW, idx) <- selectorField ctx con n
        if isW
          then emitA (AI (LoadFieldW (RegW (fromIntegral d)) src (fromIntegral idx)))
          else error "MstgToBcoV2: selector bank mismatch"
      ([OpR src], FunSlots [] [d]) -> do
        (isW, idx) <- selectorField ctx con n
        if not isW
          then emitA (AI (LoadFieldR (RegR (fromIntegral d)) src (fromIntegral idx)))
          else error "MstgToBcoV2: selector bank mismatch"
      _ -> error "MstgToBcoV2: selector needs a single destination"
  MSimdCountedLoop {} ->
    error "MstgToBcoV2: SIMD loops need lowering before codegen"
  MTmcLoop {} ->
    error "MstgToBcoV2: TMC loops need lowering before codegen"
  MManagedSlice {} ->
    error "MstgToBcoV2: managed slices need lowering before codegen"
  MMakeHaskellWeak {} ->
    error "MstgToBcoV2: weak references are outside the reference profile"

-- | PC assigned to each block start. Every 'Asm' node is one
-- instruction; 'EndJmp' contributes one more. 'EndFall' contributes
-- none (adjacency is asserted at resolve time).
blockPcs :: [(BlockId, [Asm], BlockEnd)] -> [(BlockId, Int)]
blockPcs bodies = go bodies 0
  where
    go [] _ = []
    go ((b, asm, end) : rest) pc =
      (b, pc) : go rest (pc + length asm + endSize end)
    endSize (EndJmp _) = 1
    endSize _ = 0

-- | Resolve all bodies to one instruction stream, threading the PC
-- and the handler-site counter.
resolveBodies :: [(BlockId, [Asm], BlockEnd)] -> (BlockId -> Int)
              -> Map.Map BlockId Int -> Int -> [Instr]
resolveBodies bodies pcOf switchPos nPrim = go bodies 0 0
  where
    jm = jumpThreadMap bodies
    go [] _ _ = []
    go ((bid, asm, end) : rest) pc hk =
      let (instrs, hkAfter) = resolveAsms bid asm pc hk
          pcAfter = pc + length instrs
          tailInstrs = resolveEnd asm end pcAfter
      in instrs ++ tailInstrs ++ go rest (pcAfter + length tailInstrs) hkAfter
    resolveAsms bid asm pc hk = goAsm asm pc hk
      where
        goAsm [] _ hkAcc = ([], hkAcc)
        goAsm (a : rest) pcCur hkAcc =
          let (instr, hkNext) = resolveAsm1 bid a pcCur hkAcc
              (restInstrs, hkFinal) = goAsm rest (pcCur + 1) hkNext
          in (instr : restInstrs, hkFinal)
    resolveAsm1 bid a pcCur hkAcc = case a of
      AI i -> (i, hkAcc)
      ABreak _ -> (Break, hkAcc)
      AJmp t -> (Jmp (pcOf (threadJump jm t) - (pcCur + 1)), hkAcc)
      ABrCond test r t -> (BrCond test r (pcOf (threadJump jm t) - (pcCur + 1)), hkAcc)
      ASwitch _scrut -> case Map.lookup bid switchPos of
        Just k -> (Switch (fromIntegral k), hkAcc)
        Nothing -> error "MstgToBcoV2: switch node outside switch block"
      APushHandler _ -> (Prim (fromIntegral (nPrim + hkAcc)), hkAcc + 1)
    resolveEnd asm end pcAfter = case end of
      EndFall next
        | pcOf next == pcAfter -> []
        | otherwise -> error "MstgToBcoV2: non-adjacent fallthrough"
      EndJmp t -> [Jmp (pcOf (threadJump jm t) - (pcAfter + 1))]
      EndSwitch scrut _ _ -> case reverse asm of
        (ASwitch scrutLast : _) | scrutLast == scrut -> []
        _ -> error "MstgToBcoV2: switch block must end with ASwitch"
      EndStop -> []
      EndDead -> []

-- Note [Fused Prim Branch Threading]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Compact branch dispatch on the compiler side: a block whose whole
-- body is one 'AJmp' (or empty) ending in 'EndJmp' to the same target
-- is a pure trampoline, so jumps\/branches to it are threaded to the
-- ultimate non-trampoline target at resolve time ('threadJump'),
-- removing one interpreted hop per trampoline from TH splice loops.
-- Cycles (self-loop dead blocks, mutual trampolines) stop at the
-- first repeated block, preserving the loop. Fallthrough ('EndFall')
-- is never threaded: adjacency is a layout contract. The interpreter
-- counterpart is Note [Fused Prim Branch] in "BcoV2Interp":
-- 'fusedPrimDesc' classifies exactly the descriptors its
-- @Prim@+@BrCond@ superinstruction accepts, so compiler emission and
-- interpreter fusion cannot drift apart.

-- | Pure-jump trampoline edges: block to its sole jump target.
jumpThreadMap :: [(BlockId, [Asm], BlockEnd)] -> Map.Map BlockId BlockId
jumpThreadMap bodies =
  Map.fromList [(b, t) | (b, asm, EndJmp t) <- bodies, pureJump asm t]
  where
    pureJump [] _ = True
    pureJump [AJmp t'] t = t' == t
    pureJump _ _ = False

-- | Follow trampoline edges to the first non-trampoline (or first
-- repeated, cycle-preserving) block.
threadJump :: Map.Map BlockId BlockId -> BlockId -> BlockId
threadJump jm t = go [t] t
  where
    go seen cur = case Map.lookup cur jm of
      Just nxt | nxt `notElem` seen -> go (nxt : seen) nxt
      _ -> cur

-- | Whether the interpreter's fused @Prim@ fast path (and, with a
-- following @BrCond@, its superinstruction) accepts this descriptor.
-- Signed compares and signed quot\/rem\/shr decline fusion in the
-- interpreter and must decline here too.
fusedPrimDesc :: PrimDesc -> Bool
fusedPrimDesc (PrimDesc fam op _ _) = case fam of
  PInt -> op `elem` ["add", "sub", "mul", "and", "or", "xor", "shl", "neg", "not"]
  PWord -> op `elem` wordOps
  PNarrow -> op `elem` wordOps
  PPopCnt -> op == "popCount"
  PClz -> op == "clz"
  PCtz -> op == "ctz"
  PChar -> op `elem` ["eq", "ne", "lt", "le", "gt", "ge", "ord", "chr"]
  _ -> False
  where
    wordOps = ["add", "sub", "mul", "and", "or", "xor", "shl", "shr"
              , "quot", "rem", "neg", "not"
              , "eq", "ne", "lt", "le", "gt", "ge"]

-- ---------------------------------------------------------------------------
-- Internal blocks and assembly.

-- | Local basic-block label. Block ids are per-function.
newtype BlockId = BlockId Int deriving (Eq, Ord, Show)

-- | Internal assembly: canonical instructions plus symbolic markers
-- resolved at linearization. 'AJmp' and 'ABrCond' carry block labels
-- (relative displacements need PCs); 'ASwitch' carries symbolic
-- alternatives (absolute PCs need layout); 'APushHandler' carries the
-- handler block (its PC is pooled); breakpoint occurrences need PCs.
data Asm
  = AI Instr
  | ABreak String
  | APushHandler BlockId
  | AJmp BlockId
  | ABrCond CondTest RegW BlockId
  | ASwitch RegW
  deriving (Eq, Show)

-- | Block exit: how control leaves a block. 'EndFall' continues into the
-- block that must be laid out immediately after (call\/prim\/enter
-- continuations resume at the following PC); 'EndJmp' and 'EndSwitch'
-- target arbitrary blocks; 'EndStop' ends with return\/tail call;
-- 'EndDead' follows a diverging primitive.
data BlockEnd
  = EndFall BlockId
  | EndJmp BlockId
  | EndSwitch RegW [(Word64, BlockId)] (Maybe BlockId)
  | EndStop
  | EndDead
  deriving (Eq, Show)

-- | Internal basic block: body plus exit. Bodies end with the control
-- instruction itself for calls, prims, enters, allocs and returns; only
-- jumps and switches are appended at linearization.
data Block = Block
  { blkId :: BlockId
  , blkBody :: [Asm]
  , blkEnd :: BlockEnd
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Compilation context.

-- | How a bound identifier materializes. Plain values carry their
-- window slots and result shape. Local functions carry their lifted
-- worker index, ordered capture idents, allocated closure slot,
-- erased arity and result shape: exact applications compile to
-- direct 'CallKnown' jumps, under/over-applications to generic
-- 'Apply' on the closure slot. Thunks carry their slot, value shape
-- and (when the body is itself an application) the shape of applying
-- the thunk's value further. Join points carry their block label and
-- fixed argument slots: tail jumps, never allocate.
data ValInfo
  = VIValue FunSlots ResultShape
  | VIFun Word32 [MstgIdent] RegR ArityInfo ResultShape
  | VIThunk RegR ResultShape (Maybe ResultShape)
  | VIJoin BlockId FunSlots
  deriving (Eq, Show)

-- | Compile-time environment: identifier to window slots and value kind.
-- Multi-lane (unboxed) binders map to several slots; void-only binders
-- map to none.
type Env = Map.Map MstgIdent (FunSlots, ValInfo)

-- | Lane knowledge per identifier: the representation lanes of every
-- bound value, in order. Seeded from top-level binders; extended by
-- closure arguments, case binders and let binders. Used to place
-- literals, to split call payloads, and to skip zero-width lanes.
type RepEnv = Map.Map MstgIdent [MstgRep]

-- | Shape knowledge per local identifier: the result shape of every
-- bound value. Seeded from top-level shapes; extended alongside 'Env'.
type ShapeEnv = Map.Map MstgIdent ResultShape

-- | Top-level entry point information: module-level function index,
-- call arity, argument lanes, result shape, and binding kind. Thunks
-- (including nullary updatable closures, constructor CAFs and string
-- items) suspend; functions (including reentrant nullary closures)
-- are directly callable.
data TopKind
  = TopFun
  | TopThunk UpdateMode
  deriving (Eq, Show)

data TopEntry = TopEntry
  { teIdx :: Word32
  , teArity :: ArityInfo
  , teArgs :: [MstgRep]
  , teResult :: ResultShape
  , teKind :: TopKind
  } deriving (Eq, Show)

-- | Module context: top-level entries, function and import indices,
-- result shapes, argument lanes, constructor tags\/layouts\/type
-- names, box constructor names, and the enclosing function name (for
-- deterministic lifted names). Join labels are tracked per-function
-- in 'Env' ('VIJoin'), not here: nested functions must not see the
-- join points of their enclosing function.
data Ctx = Ctx
  { cxFunIdx :: Map.Map MstgIdent Word32
  , cxTops :: Map.Map MstgIdent TopEntry
  , cxImports :: Map.Map MstgIdent Word32
  , cxShapes :: Map.Map MstgIdent ResultShape
  , cxArgReps :: Map.Map MstgIdent [MstgRep]
  , cxTags :: Map.Map MstgIdent Word32
  , cxLayouts :: Map.Map MstgIdent MstgConLayout
  , cxConTypes :: Map.Map MstgIdent String
  , cxTyConCons :: Map.Map MstgIdent [(MstgIdent, Word32)]
  , cxLabel :: String
  }

-- | Deterministic label for an identifier: name plus ordinal suffix for
-- locals (globals carry unit\/module instead and have no ordinal).
identLabel :: MstgIdent -> String
identLabel ident = case miOrdinal ident of
  Nothing -> miName ident
  Just o -> miName ident ++ "$" ++ show o

-- | Where produced values go. 'RCCaller' returns (or tail-calls)
-- to the caller. 'RCSlots' places the value into fixed slots and,
-- when given a block, jumps there (case alternatives converging on a
-- join, handler paths rejoining).
data RetCont
  = RCCaller
  | RCSlots FunSlots (Maybe BlockId)
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Representation classification.

-- | True for zero-width lanes (@State#@\/@VoidRep@): counted in
-- application arity, occupying no @W@\/@R@ slot and passed as 'OpVoid'.
isVoidRep :: MstgRep -> Bool
isVoidRep r = repSpelling r == "void"

-- | Scalar lane for a representation spelling. Pointer-like lanes have
-- no scalar form ('Nothing'); unknown future scalar spellings default
-- to 'SWord' (documented; the verifier checks bank correspondence, and
-- only the listed spellings are produced by @StgToMstg@).
scalarRepOf :: MstgRep -> Maybe ScalarRep
scalarRepOf r = case repSpelling r of
  "void" -> Just SVoid
  "int" -> Just SInt
  "int8" -> Just SInt8
  "int16" -> Just SInt16
  "int32" -> Just SInt32
  "int64" -> Just SInt64
  "word" -> Just SWord
  "word8" -> Just SWord8
  "word16" -> Just SWord16
  "word32" -> Just SWord32
  "word64" -> Just SWord64
  "addr" -> Just (SAddr AddrBorrowed)
  "float" -> Just SFloat
  "double" -> Just SDouble
  "char" -> Just SChar
  "lifted" -> Nothing
  "boxed" -> Nothing
  "unlifted" -> Nothing
  _ -> Just SWord

-- | Reference class of a representation lane, if reference-like.
refClassOf :: MstgRep -> Maybe RefClass
refClassOf r = case repSpelling r of
  "lifted" -> Just RefLifted
  "boxed" -> Just RefLifted
  "unlifted" -> Just RefUnlifted
  _ -> Nothing

-- | Is this a reference lane at all (either class)?
isRefRep :: MstgRep -> Bool
isRefRep r = case refClassOf r of
  Just _ -> True
  Nothing -> False

-- | Result shape preserving lane order. Voids are dropped: they occupy
-- no slot and 'ReturnSite' rejects void operands.
resultShapeOf :: [MstgRep] -> ResultShape
resultShapeOf reps = ResultShape (concatMap compOf reps)
  where
    compOf r = case (scalarRepOf r, refClassOf r) of
      (_, Just k) -> [ResCompR k]
      (Just SVoid, _) -> []
      (Just sr, _) -> [ResCompW sr]
      (Nothing, _) -> []

-- | Canonical result slots for a shape: 'ResW' per scalar lane and
-- 'ResR' per reference lane, in order.
_shapeSlots :: ResultShape -> [ResultSlot]
_shapeSlots (ResultShape comps) = go comps 0 0
  where
    go :: [ResultComp] -> Int -> Int -> [ResultSlot]
    go [] _ _ = []
    go (c : cs) w r = case c of
      ResCompW _ -> ResW (RegW (fromIntegral w)) : go cs (w + 1) r
      ResCompR _ -> ResR (RegR (fromIntegral r)) : go cs w (r + 1)

-- | Logical application arity of a binder list: one per lane, so
-- zero-width and multi-lane (unboxed) binders count their lanes. This
-- matches the call-site operand count rule (one 'Operand' per lane,
-- 'OpVoid' for voids).
_appArityOf :: [MstgBinder] -> Int
_appArityOf = sum . map (\b -> max 1 (length (binderReps b)))

-- | Default single lifted result for unknowable shapes.
defaultResult :: ResultShape
defaultResult = ResultShape [ResCompR RefLifted]

-- | Arity descriptor with a total fallback (payload never exceeds the
-- application arity here by construction; the fallback guards
-- inconsistent external metadata).
mkArity :: Int -> Int -> Int -> ArityInfo
mkArity app s r = case mkArityInfo app s r of
  Right a -> a
  Left _ -> ArityInfo app 0 0

-- | Update mode for a closure update flag spelling. @Reentrant@
-- closures become direct entries; anything else suspends. The
-- @jumped-to@ flag never reaches codegen position (join points are
-- blocks, not closures).
updateModeOf :: String -> UpdateMode
updateModeOf upd = case upd of
  "reentrant" -> Reentrant
  "single-entry" -> SingleEntry
  _ -> Updatable

-- | Primops over mutable cells or arrays. Their @R@ operands and results
-- carry 'RefUnlifted', routing them to the 'PMutVar'\/'PByteArray'
-- families. The reference interpreter fails these closed (its profile
-- excludes the backing store); a qualified RTS provides them.
isMutRefPrimop :: String -> Bool
isMutRefPrimop name = any (`isPrefixOf` name) mutPrefixes || name `elem` mutExact
  where
    mutPrefixes =
      [ "newMutVar", "readMutVar", "writeMutVar", "sameMutVar"
      , "casMutVar", "atomicModifyMutVar"
      , "newMVar", "readMVar", "writeMVar", "sameMVar", "takeMVar", "putMVar", "tryTakeMVar", "tryPutMVar"
      , "newTVar", "readTVar", "writeTVar", "sameTVar", "readTVarIO"
      , "newByteArray", "readByteArray", "writeByteArray", "indexByteArray"
      , "sizeofByteArray", "getSizeofMutableByteArray", "sameMutableByteArray"
      , "newMutableByteArray", "readMutableByteArray", "writeMutableByteArray"
      , "indexMutableByteArray", "sizeofMutableByteArray"
      , "freezeByteArray", "unsafeFreezeByteArray", "thawByteArray", "unsafeThawByteArray"
      , "cloneArray", "cloneSmallArray", "cloneMutableArray", "cloneSmallMutableArray"
      , "newArray", "readArray", "writeArray", "indexArray", "sizeofArray"
      , "newSmallArray", "readSmallArray", "writeSmallArray", "indexSmallArray", "sizeofSmallArray"
      , "newMutBox", "readMutBox", "writeMutBox", "sameMutBox"
      , "newWeak", "mkWeak", "deRefWeak", "addCFinalizerToWeak"
      , "newStablePtr", "deRefStablePtr", "freeStablePtr"
      , "makeStableName", "eqStableName", "stableNameToInt"
      , "newPinnedByteArray", "newAlignedPinnedByteArray", "isPinnedByteArray"
      , "byteArrayContents", "isMutableByteArrayPinned"
      , "copyByteArray", "copyMutableByteArray", "setByteArray", "fillByteArray"
      , "copyAddrToByteArray", "copyByteArrayToAddr"
      ]
    mutExact =
      [ "sameArray", "sameSmallArray", "sameMutableArray", "sameSmallMutableArray"
      , "sizeofMutableArray", "sizeofMutableSmallArray"
      , "unsafeFreezeArray", "unsafeFreezeSmallArray", "unsafeThawArray", "unsafeThawSmallArray"
      ]

-- | Primops raising an explicit exception frame.
isCatchPrimop :: String -> Bool
isCatchPrimop name = name == "catch#" || name == "catchSTM#" || name == "catchRetry#"

-- | The never-returning raise primops (matches the @StgToMstg@
-- @neverReturningRaisePrimops@ set).
isRaisePrimop :: String -> Bool
isRaisePrimop name =
  name == "raise#"
    || name == "raiseIO#"
    || name == "raiseUnderflow#"
    || name == "raiseOverflow#"
    || name == "raiseDivZero#"

-- | Masking primops with executable reference semantics.
isMaskPrimop :: String -> Bool
isMaskPrimop name = name == "maskAsyncExceptions#" || name == "unmaskAsyncExceptions#"

-- | GHC primop to canonical (family, op) mapping for the executable
-- reference profile. Identity casts are 'Nothing' (reuse the register);
-- unlisted primops lower to 'POther' carrying the original name and
-- fail closed in the reference interpreter.
primArithOf :: String -> Maybe (PrimFamily, String)
primArithOf name
  | name `elem` intBin = Just (PInt, intOp name)
  | name `elem` wordBin = Just (PWord, wordOp name)
  | name `elem` int64Bin = Just (PInt, intOp (strip64 name))
  | name `elem` word64Bin = Just (PWord, wordOp (strip64 name))
  | name `elem` narrowWord = Just (PWord, "and")
  | name `elem` intUn = Just (PInt, intUnOp name)
  | name `elem` wordUn = Just (PWord, wordUnOp name)
  | name `elem` intCmp = Just (PInt, cmpOp (stripHash name))
  | name `elem` wordCmp = Just (PWord, cmpOp (stripWordCmp name))
  | name `elem` int64Cmp = Just (PInt, cmpOp (stripHash (strip64 name)))
  | name `elem` word64Cmp = Just (PWord, cmpOp (stripWordCmp (strip64 name)))
  | name == "quotRemInt#" = Just (PQuotRem, "quotRem")
  | name == "quotRemWord#" = Just (PQuotRem, "quotRem")
  | name == "popCnt#" = Just (PPopCnt, "popCount")
  | name `elem` ["clz#", "clzWord#"] = Just (PClz, "clz")
  | name `elem` ["ctz#", "ctzWord#"] = Just (PCtz, "ctz")
  | name `elem` dblBin = Just (PDouble, dblOp name)
  | name == "negateDouble##" = Just (PDouble, "neg")
  | name `elem` fltBin = Just (PFloat, fltOp name)
  | name == "negateFloat#" = Just (PFloat, "neg")
  | name `elem` charCmp = Just (PChar, cmpOp (stripCharCmp name))
  | name == "ord#" = Just (PChar, "ord")
  | name == "chr#" = Just (PChar, "chr")
  | name `elem` addrArith = Just (PWord, addrOp name)
  | otherwise = Nothing
  where
    intBin = ["+#", "-#", "*#", "quotInt#", "remInt#", "and#", "or#", "xor#", "uncheckedShiftL#", "uncheckedShiftRL#", "uncheckedShiftRA#"]
    wordBin = ["plusWord#", "subWord#", "mulWord#", "quotWord#", "remWord#", "and#", "or#", "xor#", "uncheckedShiftL#", "uncheckedShiftRL#", "uncheckedShiftRA#"]
    int64Bin = ["plusInt64#", "subInt64#", "mulInt64#", "quotInt64#", "remInt64#", "and64#", "or64#", "xor64#"]
    word64Bin = ["plusWord64#", "subWord64#", "mulWord64#", "quotWord64#", "remWord64#", "and64#", "or64#", "xor64#"]
    narrowWord = ["narrow8Word#", "narrow16Word#", "narrow32Word#", "wordToWord8#", "wordToWord16#", "wordToWord32#", "wordToWord64#"]
    intUn = ["negateInt#", "not#"]
    wordUn = ["not#"]
    intCmp = ["==#", "/=#", "<#", "<=#", ">#", ">=#"]
    wordCmp = ["eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#"]
    int64Cmp = ["eqInt64#", "neInt64#", "ltInt64#", "leInt64#", "gtInt64#", "geInt64#"]
    word64Cmp = ["eqWord64#", "neWord64#", "ltWord64#", "leWord64#", "gtWord64#", "geWord64#"]
    dblBin = ["+##", "-##", "*##", "/##", "==##", "/=##", "<##", "<=##", ">##", ">=##"]
    fltBin = ["plusFloat#", "minusFloat#", "timesFloat#", "divideFloat#", "eqFloat#", "neFloat#", "ltFloat#", "leFloat#", "gtFloat#", "geFloat#"]
    charCmp = ["eqChar#", "neChar#", "ltChar#", "leChar#", "gtChar#", "geChar#"]
    addrArith = ["plusAddr#", "minusAddr#", "remAddr#", "diffAddr#"]
    intOp n = case n of
      "+#" -> "add"
      "-#" -> "sub"
      "*#" -> "mul"
      "quotInt#" -> "quot"
      "remInt#" -> "rem"
      "and#" -> "and"
      "or#" -> "or"
      "xor#" -> "xor"
      _ -> shiftOp n
    wordOp n = case n of
      "plusWord#" -> "add"
      "subWord#" -> "sub"
      "mulWord#" -> "mul"
      "quotWord#" -> "quot"
      "remWord#" -> "rem"
      "and#" -> "and"
      "or#" -> "or"
      "xor#" -> "xor"
      _ -> shiftOp n
    shiftOp n
      | "ShiftL" `isInfixOf'` n = "shl"
      | otherwise = "shr"
    intUnOp "negateInt#" = "neg"
    intUnOp _ = "not"
    wordUnOp _ = "not"
    cmpOp n = case n of
      "==" -> "eq"
      "/=" -> "ne"
      "<" -> "lt"
      "<=" -> "le"
      ">" -> "gt"
      _ -> "ge"
    dblOp n = case n of
      "+##" -> "add"
      "-##" -> "sub"
      "*##" -> "mul"
      "/##" -> "div"
      _ -> cmpOp (stripHash (filter (/= '#') n))
    fltOp n
      | "plus" `isPrefixOf` n = "add"
      | "minus" `isPrefixOf` n = "sub"
      | "times" `isPrefixOf` n = "mul"
      | "divide" `isPrefixOf` n = "div"
      | otherwise = cmpOp (stripFloatCmp n)
    addrOp n = case n of
      "plusAddr#" -> "add"
      "minusAddr#" -> "sub"
      "remAddr#" -> "rem"
      _ -> "sub"
    strip64 n = take (length n - 4) n
    stripHash n = filter (/= '#') n
    stripWordCmp n = stripHash (dropWordAffix n)
    dropWordAffix n
      | "eqWord" `isPrefixOf` n = "==" ++ drop 6 n
      | "neWord" `isPrefixOf` n = "/=" ++ drop 6 n
      | "ltWord" `isPrefixOf` n = "<" ++ drop 6 n
      | "leWord" `isPrefixOf` n = "<=" ++ drop 6 n
      | "gtWord" `isPrefixOf` n = ">" ++ drop 6 n
      | "geWord" `isPrefixOf` n = ">=" ++ drop 6 n
      | otherwise = n
    stripCharCmp n
      | "eqChar" `isPrefixOf` n = "=="
      | "neChar" `isPrefixOf` n = "/="
      | "ltChar" `isPrefixOf` n = "<"
      | "leChar" `isPrefixOf` n = "<="
      | "gtChar" `isPrefixOf` n = ">"
      | otherwise = ">="
    stripFloatCmp n
      | "eqFloat" `isPrefixOf` n = "=="
      | "neFloat" `isPrefixOf` n = "/="
      | "ltFloat" `isPrefixOf` n = "<"
      | "leFloat" `isPrefixOf` n = "<="
      | "gtFloat" `isPrefixOf` n = ">"
      | otherwise = ">="
    isInfixOf' needle hay = any (needle `isPrefixOf`) (tails hay)
    tails [] = [[]]
    tails xs@(_ : rest) = xs : tails rest

-- ---------------------------------------------------------------------------
-- Module assembly.

-- | Lower one managed module to a canonical artifact. Total: every
-- 'MstgExpr'\/'MstgRhs' constructor is covered; approximations (runtime
-- services behind 'POther', default shapes for unknown callees) are
-- documented at their sites. The result passes 'validateModule'
-- structurally (widths fit by construction via 'ensureWidthFun',
-- indices are positional, branch targets are resolved).
compileMstgModule :: MstgModule -> BcoV2Artifact
compileMstgModule m0 =
  let m = m0 { mstgItems = eraseTrModule (mstgItems m0) }
      (ctx, order) = baseCtx m
      st0w = freshWin
      -- Top-level binders own preassigned indices '0 .. n-1': seed the
      -- reservation counter past them so nested workers/thunks and
      -- string payloads never collide with (and clobber) top-level
      -- functions. The counter used to start at 0, so every nested
      -- reservation stole a top-level index: 'storeFun' overwrote the
      -- body while 'recordLive' kept both maps, producing duplicate
      -- live entries, out-of-range PCs and calls into wrong functions.
      st0s = freshShared { csNextFun = fromIntegral (Map.size (cxFunIdx ctx)) }
      exported = Map.fromList
        [(binderIdent b, binderExported b == Just True)
        | MBindGroup _ bs <- mstgItems m, MstgBind b _ <- bs]
      rep0 = Map.fromList
        [ (binderIdent b, nonEmptyReps (binderReps b))
        | MBindGroup _ bs <- mstgItems m, MstgBind b _ <- bs ]
      shape0 = cxShapes ctx
      (_, _, st1s) = unCg (mapM_ (compileItem ctx rep0 shape0) (mstgItems m)) st0w st0s
      keys = Map.keys (csFunBodies st1s)
      dense = keys == [0 .. fromIntegral (Map.size (csFunBodies st1s)) - 1]
      funs = if dense then map snd (Map.toAscList (csFunBodies st1s))
             else error ("MstgToBcoV2: non-dense csFunBodies keys: " ++ show keys)
      debug = reverse (csDebug st1s)
      live = reverse (csLive st1s)
  in BcoV2Module
      { modUnit = mstgUnit m
      , modModule = mstgName m
      , modProfile = MachineProfile (mstgTarget m) 64
      , modFuns = funs
      , modConsts = ConstPool (csPool st1s)
      , modImports = map (uncurry (extImport ctx)) order
      , modExports = collectExports ctx exported
      , modDebug = debug
      , modLive = live
      }

-- | Erase GHC breakpoint statics (@$trModule*@) plus the metadata
-- family that mentions them: debugger metadata (module-name strings
-- plus @TrNameS@\/@Module@ constructors from @ghc-internal@) and the
-- type-constructor metadata that references it (@$tc*@ family members
-- reference @$trModule@) have no managed-backend meaning. The names
-- are unwritable in Haskell source, so user code can never reference
-- them; the family only ever references itself. Erasure is a
-- fixpoint: seed on the @$trModule*@ roots, then drop every top-level
-- binder whose right-hand side mentions an already-erased binder
-- (via 'freeVarsRhsSet', which covers closures, constructor
-- right-hand sides, thunks and selectors). Erasing here (rather than
-- in the frontend adapter) keeps every real GHC session lowering
-- without touching sibling goldens. A live reference to erased
-- metadata still fails loudly at 'resolveGlobal' instead of silently
-- miscompiling.
eraseTrModule :: [MstgItem] -> [MstgItem]
eraseTrModule items = concatMap (erase erased) items
  where
    erased = closeSeed seed
    seed = [ binderIdent b
           | b <- concatMap boundBindersItem items
           , isTrM (binderIdent b) ]
    closeSeed dead =
      let newly =
            [ binderIdent b
            | MBindGroup _ bs <- items
            , MstgBind b rhs <- bs
            , binderIdent b `notElem` dead
            , any (`elem` dead) (freeVarsRhsSet rhs) ]
      in if null newly then dead else closeSeed (newly ++ dead)
    erase dead (MBindGroup rec bs) =
      case filter (not . (`elem` dead) . binderIdent . bindBinder) bs of
        [] -> []
        kept -> [MBindGroup rec kept]
    erase dead (MStringItem b _) | binderIdent b `elem` dead = []
    erase _ item = [item]
    bindBinder (MstgBind b _) = b
    isTrM ident = "$trModule" `isPrefixOf` miName ident

-- | Module context plus externals in order. Top-level binder indices are
-- preassigned in bind order so mutual recursion resolves symbolically.
baseCtx :: MstgModule -> (Ctx, [(MstgIdent, ArityInfo)])
baseCtx m = (ctx, exts)
  where
    binds = [(b, Right r) | MBindGroup _ bs <- mstgItems m, MstgBind b r <- bs]
      ++ [(b, Left payload) | MStringItem b payload <- mstgItems m]
    topIdx = Map.fromList (zip (map (binderIdent . fst) binds) [0 ..])
    exts = [(ident, arityOf ext) | ext@(MstgExternal ident _ _ _ _ _) <- mstgExternals m]
    impIdx = Map.fromList (zip (map fst exts) [0 ..])
    shapes = Map.fromList ([(binderIdent b, shapeOfRhs b r) | (b, r) <- binds] ++ [(i, extShape e) | e@(MstgExternal i _ _ _ _ _) <- mstgExternals m])
    argReps = Map.fromList ([(binderIdent b, argsOf r) | (b, r) <- binds] ++ [(i, fromMaybe [] mReps) | MstgExternal i _ _ _ mReps _ <- mstgExternals m])
    tops = Map.fromList [(binderIdent b, topEntry idx b r) | ((b, r), idx) <- zip binds [0 ..]]
    tags = Map.fromList [(conIdent c, fromIntegral (conTag c)) | c <- mstgDataCons m]
    layouts = Map.fromList [(conIdent c, conLayout c) | c <- mstgDataCons m]
    conTypes = Map.fromList [(conIdent c, conTyName c) | c <- mstgDataCons m]
    tyConMap = Map.fromList [(tyIdent t, tyConCons t) | t <- mstgTyCons m]
    ctx = Ctx topIdx tops impIdx shapes argReps tags layouts conTypes tyConMap (mstgName m)
    conIdent (MstgDataCon ident _ _ _ _) = ident
    conTag (MstgDataCon _ _ tag _ _) = tag
    conLayout (MstgDataCon _ _ _ _ layout) = layout
    conTyName (MstgDataCon _ ty _ _ _) = miName ty
    tyIdent (MstgTyCon ident _) = ident
    tyConCons (MstgTyCon _ cons) = [(c, fromIntegral t) | (c, t) <- cons]
    arityOf (MstgExternal _ arity _ _ mReps _) = case mReps of
      Just reps -> erasedArity reps
      Nothing -> mkArity (fromIntegral arity) 0 0
    extShape (MstgExternal _ _ _ _ mReps _) = maybe defaultResult resultShapeOf mReps
    shapeOfRhs b rhs = case rhs of
      Right (MClosure _ _ _ _ _ mTyReps _) -> shapeFrom mTyReps (binderReps b)
      _ -> resultShapeOf (binderReps b)
    argsOf rhs = case rhs of
      Right (MClosure _ _ _ args _ _ _) -> concatMap binderReps args
      _ -> []
    topEntry idx b rhs =
      let shape = shapeOfRhs b rhs
          args = argsOf rhs
          arity = erasedArity args
          kind = case rhs of
            Right (MClosure upd _ _ [] _ _ _) ->
              if upd == "reentrant" then TopFun else TopThunk (updateModeOf upd)
            Right (MClosure {}) -> TopFun
            Right (MThunk {}) -> TopThunk Updatable
            Right (MSingleEntry {}) -> TopThunk SingleEntry
            Right (MSelector {}) -> TopThunk Updatable
            Right (MConRhs {}) -> TopThunk Updatable
            Left _ -> TopThunk Updatable
       in TopEntry idx arity args shape kind

-- | Count non-void scalar and reference lanes.
countRepLanes :: [MstgRep] -> (Int, Int)
countRepLanes reps = (length [() | r <- reps, isScalarLane r], length [() | r <- reps, isRefRep r])
  where
    isScalarLane r = not (isVoidRep r) && not (isRefRep r)

-- | Shape from an optional closure result-rep list, falling back to the
-- binder reps and then to the default single lifted result.
shapeFrom :: Maybe [MstgRep] -> [MstgRep] -> ResultShape
shapeFrom mTyReps binderReps = case mTyReps of
  Just reps -> resultShapeOf reps
  Nothing
    | null binderReps -> defaultResult
    | otherwise -> resultShapeOf binderReps

-- | Symbolic import for one external.
extImport :: Ctx -> MstgIdent -> ArityInfo -> BcoV2Import
extImport _ ident arity = BcoV2Import unit modul (miName ident) arity
  where
    unit = maybe "" id (miUnit ident)
    modul = maybe "" id (miModule ident)

-- | Exports for top-level exported binders, in function-index order.
-- Exported-ness comes from the producer ('binderExported'): only
-- exported binders become published symbols, so linked bundles
-- resolve cross-module references against exactly this set.
collectExports :: Ctx -> Map.Map MstgIdent Bool -> [BcoV2Export]
collectExports ctx exported =
  [BcoV2Export (identLabel i) idx
  | (i, idx) <- Map.toAscList (cxFunIdx ctx)
  , Map.findWithDefault False i exported
  ]

-- ---------------------------------------------------------------------------
-- Top-level items.

-- | Compile one top-level item. Threaded maps seed every function
-- scope: representation lanes and value shapes of all top-level
-- binders.
compileItem :: Ctx -> RepEnv -> ShapeEnv -> MstgItem -> Cg ()
compileItem ctx rep0 shape0 item = case item of
  MBindGroup _ binds -> mapM_ (compileTopBind ctx rep0 shape0) binds
  MStringItem b payload -> do
    -- String payloads own a preassigned top-level index like every
    -- other binder: reserving a fresh one collides with (and
    -- overwrites) the top-level function at that index.
    idx <- funIdxOf ctx b
    pool <- poolConst (CText payload)
    let shape = resultShapeOf (binderReps b)
    withFreshWindow (do
      beginBlock (BlockId 0)
      dst <- freshR
      emitA (AI Poll)
      emitA (AI (ConstR (RegR (fromIntegral dst)) pool))
      ret <- addReturnSite (ReturnSite [OpR (RegR (fromIntegral dst))])
      emitA (AI (Return ret))
      sealBlock (BlockId 0) EndStop
      finishFun ctx (identLabel (binderIdent b)) idx (mkArity 0 0 0) shape emptyEnvLayout)

-- | Compile one top-level binding to a function.
compileTopBind :: Ctx -> RepEnv -> ShapeEnv -> MstgBind -> Cg ()
compileTopBind ctx rep0 shape0 (MstgBind b rhs) =
  let ctxTop = ctx { cxLabel = identLabel (binderIdent b) }
  in case rhs of
    MClosure upd _ _ args body mTyReps _
      | null args && updateModeOf upd /= Reentrant ->
          compileNullary ctxTop rep0 shape0 b body
      | otherwise ->
          compileFunBody ctxTop rep0 shape0 b args body (shapeFrom mTyReps (binderReps b))
    MConRhs _ con args _ -> compileTopCon ctxTop rep0 shape0 b con args
    MThunk body -> compileNullary ctxTop rep0 shape0 b body
    MSingleEntry body -> compileNullary ctxTop rep0 shape0 b body
    MSelector n con scrut ->
      compileNullary ctxTop rep0 shape0 b (MAllocSelector n con scrut)

-- | Top-level constructor CAF: suspend the allocation in a thunk
-- worker so every use allocates a fresh value.
compileTopCon :: Ctx -> RepEnv -> ShapeEnv -> MstgBinder -> MstgIdent -> [MstgArg] -> Cg ()
compileTopCon ctx rep0 shape0 b con args = do
  idx <- funIdxOf ctx b
  compileThunkBody ctx (identLabel (binderIdent b)) rep0 shape0 idx b [] (MCon con args)
    (resultShapeOf (binderReps b))

-- | Function index for a top-level binder (preassigned).
funIdxOf :: Ctx -> MstgBinder -> Cg Word32
funIdxOf ctx b = case Map.lookup (binderIdent b) (cxFunIdx ctx) of
  Just idx -> pure idx
  Nothing -> reserveFunIdx

-- | Nullary top-level binding: delegate to the generic thunk path with
-- no captures.
compileNullary :: Ctx -> RepEnv -> ShapeEnv -> MstgBinder -> MstgExpr -> Cg ()
compileNullary ctx rep0 shape0 b body = do
  idx <- funIdxOf ctx b
  compileThunkBody ctx (identLabel (binderIdent b)) rep0 shape0 idx b [] body (resultShapeOf (binderReps b))

-- ---------------------------------------------------------------------------
-- Scope and slot helpers.

-- | Representation lanes of a binder, defaulting a rep-less binder to
-- a single lifted lane (function and thunk values).
nonEmptyReps :: [MstgRep] -> [MstgRep]
nonEmptyReps [] = [MstgRep "lifted"]
nonEmptyReps reps = reps

-- | Parameter lanes of a binder: rep-less binders are zero-width (the
-- frontend adapter assigns 'State#' an empty 'PrimRep' list, so void
-- parameters arrive with no reps) and contribute no lanes, occupy no
-- slots and add no arity. Raw 'binderReps' (not 'nonEmptyReps') is
-- correct here: the top-level entry computation ('topEntry') already
-- uses raw reps, and the reference profile erases zero-width lanes
-- from every runtime boundary.
paramLanesOf :: MstgBinder -> [MstgRep]
paramLanesOf = binderReps

-- | Erased arity: zero-width lanes occupy no slot and are erased from
-- every runtime operand vector, so the application count is exactly
-- the occupied payload.
erasedArity :: [MstgRep] -> ArityInfo
erasedArity reps = mkArity (s + r) s r
  where
    (s, r) = countRepLanes reps

-- | Empty closure environment layout (top-level workers).
emptyEnvLayout :: EnvLayout
emptyEnvLayout = EnvLayout [] []

-- | Representation lanes known for an identifier: the threaded map,
-- else the module shape seed, else a single lifted lane.
repsOfVar :: Ctx -> RepEnv -> MstgIdent -> [MstgRep]
repsOfVar ctx repEnv ident =
  case Map.lookup ident repEnv of
    Just reps -> reps
    Nothing -> nonEmptyReps (Map.findWithDefault [] ident (cxArgReps ctx))

-- | Value shape known for an identifier: the threaded map, else the
-- module seed, else the default single lifted result.
valueShapeOf :: Ctx -> ShapeEnv -> MstgIdent -> ResultShape
valueShapeOf ctx shapeEnv ident =
  Map.findWithDefault defaultResult ident (Map.union shapeEnv (cxShapes ctx))

-- | Allocate one window slot per non-void lane, preserving lane
-- order per bank. Void lanes allocate nothing.
allocForLanes :: [MstgRep] -> Cg FunSlots
allocForLanes reps = go reps (FunSlots [] []) 
  where
    go [] acc = pure acc
    go (r : rs) (FunSlots ws rsAcc)
      | isVoidRep r = go rs (FunSlots ws rsAcc)
      | isRefRep r = do
          s <- freshR
          go rs (FunSlots ws (rsAcc ++ [s]))
      | otherwise = do
          s <- freshW
          go rs (FunSlots (ws ++ [s]) rsAcc)

-- | Rebuild the ordered operand vector for lane-ordered slots:
-- scalars consume @W@ slots in order, references @R@ slots, voids
-- are erased.
operandsOf :: [MstgRep] -> FunSlots -> [Operand]
operandsOf reps (FunSlots ws rs) = go reps ws rs
  where
    go [] _ _ = []
    go (r : rest) wss rss
      | isVoidRep r = go rest wss rss
      | isRefRep r = case rss of
          (s : ss) -> OpR (RegR (fromIntegral s)) : go rest wss ss
          [] -> error "MstgToBcoV2: reference slot underflow"
      | otherwise = case wss of
          (s : ss) -> OpW (RegW (fromIntegral s)) : go rest ss rss
          [] -> error "MstgToBcoV2: scalar slot underflow"

-- | Ordered result slots for a shape, allocating fresh window slots.
dstSlotsFor :: ResultShape -> Cg (FunSlots, [ResultSlot])
dstSlotsFor (ResultShape comps) = go comps (FunSlots [] []) []
  where
    go [] slots acc = pure (slots, reverse acc)
    go (c : rest) (FunSlots ws rs) acc = case c of
      ResCompW _ -> do
        s <- freshW
        go rest (FunSlots (ws ++ [s]) rs) (ResW (RegW (fromIntegral s)) : acc)
      ResCompR _ -> do
        s <- freshR
        go rest (FunSlots ws (rs ++ [s])) (ResR (RegR (fromIntegral s)) : acc)

-- | Emit a parallel-copy register transfer between same-shaped slot
-- vectors (join jumps, value copies). Cycles rotate through one
-- temporary slot per bank.
emitMoves :: FunSlots -> FunSlots -> Cg ()
emitMoves (FunSlots dstW dstR) (FunSlots srcW srcR) = do
  forM_ (resolveSlotMoves (zip dstW srcW)) (\(SlotMove d s) ->
    emitA (AI (MovW (RegW (fromIntegral d)) (RegW (fromIntegral s)))))
  forM_ (resolveSlotMoves (zip dstR srcR)) (\(SlotMove d s) ->
    emitA (AI (MovR (RegR (fromIntegral d)) (RegR (fromIntegral s)))))

-- | Move an operand vector into slot vectors (calls, prims and case
-- values converging on fixed destinations). Pool operands become
-- constants; voids are erased.
emitOpsToSlots :: [Operand] -> FunSlots -> Cg ()
emitOpsToSlots ops (FunSlots ws rs) = go ops ws rs
  where
    go [] _ _ = pure ()
    go (OpVoid : rest) wss rss = go rest wss rss
    go (OpW r : rest) (w : wss) rss = do
      emitA (AI (MovW (RegW (fromIntegral w)) r))
      go rest wss rss
    go (OpR r : rest) wss (s : rss) = do
      emitA (AI (MovR (RegR (fromIntegral s)) r))
      go rest wss rss
    go (OpPool p : rest) (w : wss) rss = do
      emitA (AI (ConstW (RegW (fromIntegral w)) p))
      go rest wss rss
    go (OpPool p : rest) wss (s : rss) = do
      emitA (AI (ConstR (RegR (fromIntegral s)) p))
      go rest wss rss
    go _ _ _ = error "MstgToBcoV2: operand/slot bank mismatch"

-- | Operand vector for a bound variable: value, closure, thunk and
-- join slots by kind. Thunks and functions used as data keep their
-- reference slot; entering happens at use sites.
varOperands :: Env -> RepEnv -> MstgIdent -> [Operand]
varOperands env repEnv ident = case Map.lookup ident env of
  Just (slots, VIValue {}) -> operandsOf (repLanes ident) slots
  Just (_, VIFun _ _ cslot _ _) -> [OpR cslot]
  Just (_, VIThunk slot _ _) -> [OpR slot]
  Just _ -> error "MstgToBcoV2: join label used as a value"
  Nothing -> error ("MstgToBcoV2: unbound variable: " ++ miName ident)
  where
    repLanes i = Map.findWithDefault [MstgRep "lifted"] i repEnv

-- | Capture set of a nested worker or thunk: every in-scope local
-- value except the sibling group being defined (siblings resolve to
-- direct calls, never captured) and the binder itself. Over-capture
-- is deliberate: the capture set of every member of one group is the
-- same outer scope, so direct sibling calls always find the callee
-- captures in scope without a closure-conversion fixpoint.
captureIdents :: Env -> [MstgIdent] -> MstgIdent -> [MstgIdent]
captureIdents env siblings self =
  [ ident | (ident, (_, vi)) <- Map.toList env
          , ident /= self
          , ident `notElem` siblings
          , capturable vi ]
  where
    -- Join labels never cross function boundaries; capturing one is a
    -- compile-time error at the use site, not a silent slot.
    capturable (VIValue {}) = True
    capturable (VIFun {}) = True
    capturable (VIThunk {}) = True
    capturable _ = False

-- ---------------------------------------------------------------------------
-- Arguments and constructors.

-- | Materialize call, constructor and primop arguments. Variables
-- reuse their slots; literals pool as self-describing constants
-- (numbers as 64-bit words, codepoints as 'SChar', strings as
-- 'CText'). The constant lane is cosmetic: the interpreter reads raw
-- bits and takes signedness and width from the consuming primop
-- descriptor. Fails closed on heap-derived addresses, labels and
-- live rubbish.
--
-- Identifiers outside the local environment resolve like variable
-- occurrences in tail and value positions ('compileVarTail',
-- 'compileVarInto'): top-level functions become closures, suspensions
-- are allocated and entered, and zero-width imports (@State#@ tokens
-- such as @realWorld#@\/@void#@) vanish exactly like local void
-- lanes (contributing no operand). Truly unbound identifiers still
-- fail closed through 'resolveGlobal'.
materializeArgs :: Ctx -> Env -> RepEnv -> [MstgArg] -> Cg [Operand]
materializeArgs ctx env repEnv args = fmap concat (forM args materialize)
  where
    materialize (MVarArg ident) = case Map.lookup ident env of
      Just _ -> pure (varOperands env repEnv ident)
      Nothing -> materializeGlobal ctx ident
    materialize (MLitArg lit) = materializeLit lit

-- | Materialize a top-level or external identifier in argument
-- position, mirroring value-position variable compilation.
materializeGlobal :: Ctx -> MstgIdent -> Cg [Operand]
materializeGlobal ctx ident = case nullaryConOf ctx ident of
  Just con -> (: []) <$> allocNullaryCon ctx con
  Nothing -> case resolveGlobal ctx ident of
    GTopFun te -> do
      slot <- allocTopClosure ctx te
      pure [OpR slot]
    GTopThunk te -> do
      slot <- allocTopThunk ctx te
      emitA (AI (Enter slot))
      pure [OpR slot]
    GImport i -> do
      let reps = Map.findWithDefault [] ident (cxArgReps ctx)
      if all isVoidRep reps
        then pure []
        else do
          slot <- allocImportClosure ctx ident i
          pure [OpR slot]

-- | Pool one literal.
materializeLit :: MstgLit -> Cg [Operand]
materializeLit lit = case lit of
  NumberLit _ text -> do
    w <- case reads text of
      [(i, "")] -> pure (i :: Integer)
      _ -> error ("MstgToBcoV2: bad numeric literal: " ++ text)
    pool <- poolConst (CWord SWord64 (fromInteger w))
    dst <- freshW
    let r = RegW (fromIntegral dst)
    emitA (AI (ConstW r pool))
    pure [OpW r]
  CharLit text -> do
    cp <- case reads text of
      [(i, "")] | i >= 0 && i <= 0x10FFFF -> pure (i :: Integer)
      _ -> case text of
        [c] -> pure (toInteger (ord c))
        _ -> error ("MstgToBcoV2: bad char literal: " ++ text)
    pool <- poolConst (CWord SChar (fromInteger cp))
    dst <- freshW
    let r = RegW (fromIntegral dst)
    emitA (AI (ConstW r pool))
    pure [OpW r]
  StringLit s -> do
    pool <- poolConst (CText s)
    dst <- freshR
    let r = RegR (fromIntegral dst)
    emitA (AI (ConstR r pool))
    pure [OpR r]
  NullAddrLit -> do
    pool <- poolConst (CWord (SAddr AddrBorrowed) 0)
    dst <- freshR
    let r = RegR (fromIntegral dst)
    emitA (AI (ConstR r pool))
    pure [OpR r]
  FloatBits hex -> do
    w <- hexBits hex 8 "float"
    pool <- poolConst (CWord SFloat (fromInteger w))
    dst <- freshW
    let r = RegW (fromIntegral dst)
    emitA (AI (ConstW r pool))
    pure [OpW r]
  DoubleBits hex -> do
    w <- hexBits hex 16 "double"
    pool <- poolConst (CWord SDouble (fromInteger w))
    dst <- freshW
    let r = RegW (fromIntegral dst)
    emitA (AI (ConstW r pool))
    pure [OpW r]
  RubbishLit _ ->
    error "MstgToBcoV2: live rubbish literal in executed position"
  LabelLit a b ->
    error ("MstgToBcoV2: label literal needs a loader: " ++ a ++ "." ++ b)
  where
    hexBits hex digits what
      | not (null hex) && length hex <= digits && all isHexDigit hex =
          pure (foldLeftStrict (\acc c -> acc * 16 + toInteger (digitToInt c)) 0 hex)
      | otherwise = error ("MstgToBcoV2: bad " ++ what ++ " bits: " ++ hex)

-- | Word key of a case-discriminant literal (numbers, codepoints and
-- bit patterns; strings, null addresses and rubbish are rejected).
litWord :: MstgLit -> Word64
litWord lit = case lit of
  NumberLit _ text -> case reads text of
    [(i, "")] -> fromInteger (i :: Integer)
    _ -> error ("MstgToBcoV2: bad numeric literal: " ++ text)
  CharLit text -> case reads text of
    [(i, "")] | i >= 0 && i <= 0x10FFFF -> fromInteger (i :: Integer)
    _ -> case text of
      [c] -> fromIntegral (ord c)
      _ -> error ("MstgToBcoV2: bad char literal: " ++ text)
  FloatBits hex -> hexWord hex 8 "float"
  DoubleBits hex -> hexWord hex 16 "double"
  _ -> error "MstgToBcoV2: literal is not a case discriminant"
  where
    hexWord hex digits what
      | not (null hex) && length hex <= digits && all isHexDigit hex =
          foldLeftStrict (\acc c -> acc * 16 + fromIntegral (digitToInt c)) 0 hex
      | otherwise = error ("MstgToBcoV2: bad " ++ what ++ " bits: " ++ hex)

-- | Nullary data constructor referenced as a global value: GHC
-- shares e.g. @[]@ as a top-level reference (@MVar@ over the @v@
-- namespace) rather than rebuilding it per use. Maps the value
-- identifier to the constructor identifier (same unit\/module\/name,
-- @d@ namespace) when the constructor takes no fields.
nullaryConOf :: Ctx -> MstgIdent -> Maybe MstgIdent
nullaryConOf ctx ident =
  let con = ident { miNamespace = "d" }
  in case Map.lookup con (cxLayouts ctx) of
    Just (FieldReps []) -> Just con
    _ -> Nothing

-- | Allocate a nullary-constructor value for a global reference,
-- returning the reference operand holding it.
allocNullaryCon :: Ctx -> MstgIdent -> Cg Operand
allocNullaryCon ctx con = do
  (_dst, site) <- conSiteOf ctx con []
  siteIdx <- addConSite site
  emitA (AI (AllocCon siteIdx))
  pure (OpR (csDst site))

-- | Build the constructor allocation site for a data constructor:
-- descriptor from the module tables, bank-checked operands, fresh
-- destination. Unboxed-layout constructors never appear in 'MCon'
-- position (they lower through 'MUnboxedReturn').
conSiteOf :: Ctx -> MstgIdent -> [Operand] -> Cg (RegR, ConSite)
conSiteOf ctx con ops = do
  tag <- case Map.lookup con (cxTags ctx) of
    Just t -> pure t
    Nothing -> error ("MstgToBcoV2: unknown constructor: " ++ miName con)
  layout <- case Map.lookup con (cxLayouts ctx) of
    Just l -> pure l
    Nothing -> error ("MstgToBcoV2: unknown constructor layout: " ++ miName con)
  tyname <- case Map.lookup con (cxConTypes ctx) of
    Just t -> pure t
    Nothing -> error ("MstgToBcoV2: unknown constructor type: " ++ miName con)
  fields <- case layout of
    FieldReps reps -> forM reps fieldRep
    UnboxedLayout s ->
      error ("MstgToBcoV2: unboxed constructor in MCon position: " ++ s)
  -- NOTE: only the allocation site maps 'addr' to the reference
  -- bank. Case projections ('bindConFields', 'selectorField') still
  -- treat 'addr' lanes as scalar and fail closed if ever exercised;
  -- no GHC session in the reference profile scrutinizes an 'Addr#'
  -- constructor field.
  when (length ops /= length fields) $
    error ("MstgToBcoV2: constructor arity mismatch: " ++ miName con)
  forM_ (zip fields ops) checkBank
  dst <- freshR
  let dstR = RegR (fromIntegral dst)
  pure (dstR, ConSite (ConDesc tyname (miName con) tag fields) dstR ops)
  where
    -- Unboxed 'Addr#' fields (e.g. 'TrNameS' holding a module-name
    -- string) live in the reference bank as 'RefUnlifted': the runtime
    -- carries string data as a reference ('RText'), never as a scalar
    -- word, matching the unlifted-operand convention documented at
    -- the top of this module.
    fieldRep r = case (refClassOf r, scalarRepOf r) of
      (Just k, _) -> pure (FR k)
      (_, Just SVoid) -> error "MstgToBcoV2: void constructor field"
      (_, Just (SAddr _)) -> pure (FR RefUnlifted)
      (_, Just sr) -> pure (FW sr)
      _ -> error "MstgToBcoV2: bad constructor field rep"
    checkBank (FW _, OpW _) = pure ()
    checkBank (FR _, OpR _) = pure ()
    checkBank (FW _, OpPool _) = pure ()
    checkBank (FR _, OpPool _) = pure ()
    checkBank _ = error ("MstgToBcoV2: constructor bank mismatch: " ++ miName con)

-- ---------------------------------------------------------------------------
-- Case expressions.

-- | Compile a case: evaluate the scrutinee, dispatch through a tag or
-- literal 'Switch' (or nothing for default-only cases), and compile
-- each alternative in its own block. Non-tail cases converge on a
-- join block that stays open for the continuation.
compileCase :: Ctx -> Env -> RepEnv -> ShapeEnv -> MstgExpr -> MstgBinder
            -> [MstgAlt] -> RetCont -> Cg ()
compileCase ctx env repEnv shapeEnv scrut bndr alts ret = do
  when (null alts) $ error "MstgToBcoV2: empty case"
  let scrutLanes = nonEmptyReps (binderReps bndr)
  scrutSlots <- allocForLanes scrutLanes
  compileExprInto ctx env repEnv shapeEnv scrut scrutSlots
  let scrutOps = operandsOf scrutLanes scrutSlots
      dataAlts = [(con, bs, rhs) | MstgAlt (MDataAlt con) bs rhs <- alts]
      litAlts = [(lit, bs, rhs) | MstgAlt (MLitAlt lit) bs rhs <- alts]
      defAlts = [(bs, rhs) | MstgAlt MDefaultAlt bs rhs <- alts]
  when (not (null dataAlts) && not (null litAlts)) $
    error "MstgToBcoV2: mixed data/literal case"
  when (length defAlts > 1) $ error "MstgToBcoV2: multiple default alternatives"
  joinBidM <- case ret of
    RCCaller -> pure Nothing
    RCSlots _ _ -> fmap Just freshBlockId
  case (dataAlts, litAlts, defAlts) of
    ([(con, fbs, rhs)], [], []) | isUnboxedDataCon ctx con scrutOps -> do
      let pairs = [(binderIdent fb, nonEmptyReps (binderReps fb)) | fb <- fbs]
          triples = (binderIdent bndr, scrutSlots, scrutLanes)
            : zipTriples pairs (splitLaneSlots pairs scrutSlots)
          (env1, rep1, shape1) =
            bindValueTriples triples env repEnv shapeEnv
      case ret of
        RCCaller -> compileExprTail ctx env1 rep1 shape1 rhs
        RCSlots dst _ -> compileExprInto ctx env1 rep1 shape1 rhs dst
    (_ : _, [], _) -> case scrutOps of
      [OpR scrutR] -> compileDataCase ctx env repEnv shapeEnv bndr
        scrutLanes scrutSlots scrutR dataAlts defAlts ret joinBidM
      _ -> error "MstgToBcoV2: data case on scalar scrutinee"
    ([], _ : _, _) -> case scrutOps of
      [OpW scrutW] -> compileLitCase ctx env repEnv shapeEnv bndr
        scrutLanes scrutSlots scrutW litAlts defAlts ret joinBidM
      _ -> error "MstgToBcoV2: literal case on reference scrutinee"
    ([], [], [(dbs, drhs)]) -> do
      let triples = bindScrutinee bndr dbs scrutSlots scrutLanes
          (env1, rep1, shape1) =
            bindValueTriples triples env repEnv shapeEnv
      case ret of
        RCCaller -> compileExprTail ctx env1 rep1 shape1 drhs
        RCSlots dst _ -> compileExprInto ctx env1 rep1 shape1 drhs dst
    _ -> error "MstgToBcoV2: empty case"

-- | Unboxed-tuple data alternative: the scrutinee already evaluated to
-- its multi-lane scalar/reference components (no heap object, no 'Tag',
-- no 'Switch'). Detected via the @"(#"@ constructor prefix, an
-- 'UnboxedLayout' entry, or a non-reference scrutinee operand vector.
isUnboxedDataCon :: Ctx -> MstgIdent -> [Operand] -> Bool
isUnboxedDataCon ctx con scrutOps =
  "(#" `isPrefixOf` miName con
    || (case Map.lookup con (cxLayouts ctx) of
          Just (UnboxedLayout _) -> True
          _ -> False)
    || (case scrutOps of
          [OpR _] -> False
          _ -> True)

-- | Bind the case binder (and default binders) to the scrutinee
-- slots. All names alias the same value.
bindScrutinee :: MstgBinder -> [MstgBinder] -> FunSlots -> [MstgRep]
              -> [(MstgIdent, FunSlots, [MstgRep])]
bindScrutinee bndr binds slots lanes =
  [ (binderIdent b, slots, lanes) | b <- bndr : binds ]

-- | Data case: tag the constructor and switch over constructor tags.
compileDataCase :: Ctx -> Env -> RepEnv -> ShapeEnv -> MstgBinder -> [MstgRep]
               -> FunSlots -> RegR -> [(MstgIdent, [MstgBinder], MstgExpr)]
               -> [([MstgBinder], MstgExpr)] -> RetCont -> Maybe BlockId -> Cg ()
compileDataCase ctx env repEnv shapeEnv bndr scrutLanes scrutSlots scrutR
    dataAlts defAlts ret joinBidM = do
  -- STG forces the scrutinee to WHNF before casing on its tag: the
  -- scrutinee register may hold an unevaluated thunk (e.g. a lifted
  -- function parameter). 'Enter' on an already-evaluated value is a
  -- no-op, so this is safe on every path.
  emitA (AI (Enter scrutR))
  tagDst <- freshW
  let tagW = RegW (fromIntegral tagDst)
  emitA (AI (Tag tagW scrutR))
  altBids <- forM dataAlts (\_ -> freshBlockId)
  defBidM <- case defAlts of
    [] -> pure Nothing
    [_] -> fmap Just freshBlockId
    _ -> error "MstgToBcoV2: multiple default alternatives"
  let altTags = [ tagOf con | (con, _, _) <- dataAlts ]
      altKeys = zip altTags altBids
  emitA (ASwitch tagW)
  cur <- currentBlock
  sealBlock cur (EndSwitch tagW [(fromIntegral t, b) | (t, b) <- altKeys] defBidM)
  forM_ (zip dataAlts altBids) (\((con, fbs, rhs), bid) -> do
    beginBlock bid
    emitA (AI Poll)
    fieldTriples <- bindConFields ctx con fbs scrutR
    let scrutTriples = bindScrutinee bndr [] scrutSlots scrutLanes
        (env1, rep1, shape1) =
          bindValueTriples (fieldTriples ++ scrutTriples) env repEnv shapeEnv
    compileAltTail ctx env1 rep1 shape1 rhs ret joinBidM)
  case (defAlts, defBidM) of
    ([(dbs, drhs)], Just dbid) -> do
      beginBlock dbid
      emitA (AI Poll)
      let triples = bindScrutinee bndr dbs scrutSlots scrutLanes
          (env1, rep1, shape1) =
            bindValueTriples triples env repEnv shapeEnv
      compileAltTail ctx env1 rep1 shape1 drhs ret joinBidM
    _ -> pure ()
  case joinBidM of
    Just jbid -> beginBlock jbid
    Nothing -> pure ()
  where
    tagOf con = case Map.lookup con (cxTags ctx) of
      Just t -> t
      Nothing -> error ("MstgToBcoV2: unknown constructor: " ++ miName con)

-- | Bind data-constructor fields: project each field, check binder
-- layout agreement, and alias the scrutinee binder.
bindConFields :: Ctx -> MstgIdent -> [MstgBinder] -> RegR
              -> Cg [(MstgIdent, FunSlots, [MstgRep])]
bindConFields ctx con fbs scrutR = do
  layout <- case Map.lookup con (cxLayouts ctx) of
    Just (FieldReps reps) -> pure reps
    Just (UnboxedLayout s) ->
      error ("MstgToBcoV2: unboxed layout in data case: " ++ s)
    Nothing -> error ("MstgToBcoV2: unknown constructor: " ++ miName con)
  let binderLaness = [ nonEmptyReps (binderReps b) | b <- fbs ]
      nWantS = length [ () | r <- layout, not (isVoidRep r) && not (isRefRep r) ]
      nWantR = length [ () | r <- layout, isRefRep r ]
      nGotS = length [ () | ls <- binderLaness, r <- ls, not (isVoidRep r) && not (isRefRep r) ]
      nGotR = length [ () | ls <- binderLaness, r <- ls, isRefRep r ]
  when (nWantS /= nGotS || nWantR /= nGotR) $
    error ("MstgToBcoV2: field/binder mismatch: " ++ miName con)
  fieldSlots <- allocForLanes layout
  emitLoadFields fieldSlots layout
  pure (zipTriples (zip (map binderIdent fbs) binderLaness)
          (splitLaneSlots (zip (map binderIdent fbs) binderLaness) fieldSlots))
  where
    emitLoadFields (FunSlots ws rs) lanes = go lanes ws rs 0
      where
        go :: [MstgRep] -> [Int] -> [Int] -> Int -> Cg ()
        go [] _ _ _ = pure ()
        go (r : rest) wss rss fi
          | isVoidRep r = go rest wss rss fi
          | isRefRep r = case rss of
              (s : ss) -> do
                emitA (AI (LoadFieldR (RegR (fromIntegral s)) scrutR (fromIntegral fi)))
                go rest wss ss (fi + 1)
              [] -> error "MstgToBcoV2: field slot underflow"
          | otherwise = case wss of
              (s : ss) -> do
                emitA (AI (LoadFieldW (RegW (fromIntegral s)) scrutR (fromIntegral fi)))
                go rest ss rss (fi + 1)
              [] -> error "MstgToBcoV2: field slot underflow"

-- | Literal case: switch over the scalar value directly.
compileLitCase :: Ctx -> Env -> RepEnv -> ShapeEnv -> MstgBinder -> [MstgRep]
              -> FunSlots -> RegW -> [(MstgLit, [MstgBinder], MstgExpr)]
              -> [([MstgBinder], MstgExpr)] -> RetCont -> Maybe BlockId -> Cg ()
compileLitCase ctx env repEnv shapeEnv bndr scrutLanes scrutSlots scrutW
    litAlts defAlts ret joinBidM = do
  altBids <- forM litAlts (\_ -> freshBlockId)
  defBidM <- case defAlts of
    [] -> pure Nothing
    [_] -> fmap Just freshBlockId
    _ -> error "MstgToBcoV2: multiple default alternatives"
  let altKeys = zip (map (litWord . fst3) litAlts) altBids
  emitA (ASwitch scrutW)
  cur <- currentBlock
  sealBlock cur (EndSwitch scrutW altKeys defBidM)
  forM_ (zip litAlts altBids) (\((_, fbs, rhs), bid) -> do
    beginBlock bid
    emitA (AI Poll)
    let triples = bindScrutinee bndr fbs scrutSlots scrutLanes
        (env1, rep1, shape1) =
          bindValueTriples triples env repEnv shapeEnv
    compileAltTail ctx env1 rep1 shape1 rhs ret joinBidM)
  case (defAlts, defBidM) of
    ([(dbs, drhs)], Just dbid) -> do
      beginBlock dbid
      emitA (AI Poll)
      let triples = bindScrutinee bndr dbs scrutSlots scrutLanes
          (env1, rep1, shape1) =
            bindValueTriples triples env repEnv shapeEnv
      compileAltTail ctx env1 rep1 shape1 drhs ret joinBidM
    _ -> pure ()
  case joinBidM of
    Just jbid -> beginBlock jbid
    Nothing -> pure ()
  where
    fst3 (a, _, _) = a

-- | Compile one alternative body: tails return or jump, value
-- positions converge on the join block.
compileAltTail :: Ctx -> Env -> RepEnv -> ShapeEnv -> MstgExpr -> RetCont
               -> Maybe BlockId -> Cg ()
compileAltTail ctx env repEnv shapeEnv rhs ret joinBidM = case (ret, joinBidM) of
  (RCCaller, _) -> compileExprTail ctx env repEnv shapeEnv rhs
  (RCSlots dst _, Just jbid) -> do
    compileExprInto ctx env repEnv shapeEnv rhs dst
    emitA (AJmp jbid)
    bid <- currentBlock
    sealBlock bid (EndJmp jbid)
  (RCSlots dst _, Nothing) ->
    compileExprInto ctx env repEnv shapeEnv rhs dst

-- ---------------------------------------------------------------------------
-- Primitive operations.

-- | Lowered primop classes. Arithmetic and comparisons execute;
-- mutable-reference primops, unknown primops and STM/concurrency
-- primops fail closed in the reference interpreter; masking executes
-- with advisory semantics; catch and raise manipulate the explicit
-- exception continuation.
data PrimLower
  = PLArith PrimFamily String ScalarRep
  | PLMutRef Bool
  | PLCatch
  | PLRaise
  | PLMask String
  | PLTagToEnum
  | PLOther String
  deriving (Eq, Show)

-- | Classify a primitive operation. Identity casts are 'Nothing' at
-- the use site (reuse the register); everything else lowers to a
-- typed 'PrimSite'.
classifyPrimOp :: MstgOp -> [MstgRep] -> PrimLower
classifyPrimOp op reps = case op of
  MPrimOp name
    | isCatchPrimop name -> PLCatch
    | isRaisePrimop name -> PLRaise
    | isMaskPrimop name -> PLMask (maskOpOf name)
    | isMutRefPrimop name -> PLMutRef (isByteArrayPrimop name)
    | name == "tagToEnum#" -> PLTagToEnum
    | Just (fam, opStr) <- primArithOf name -> PLArith fam opStr (primWidthOf reps)
    | otherwise -> PLOther name
  MPrimCall _ name -> PLOther ("primcall:" ++ name)
  MForeignDynamic _ name -> error ("MstgToBcoV2: foreign dynamic outside adapter: " ++ name)
  MForeignStatic _ name _ _ -> error ("MstgToBcoV2: foreign static outside adapter: " ++ name)
  where
    maskOpOf name
      | name == "maskAsyncExceptions#" = "maskUnint"
      | otherwise = "maskInt"
    primWidthOf rs = case [ sr | r <- rs, Just sr <- [scalarRepOf r], sr /= SVoid ] of
      (sr : _) -> sr
      [] -> SWord

-- | Byte-array family primops (the rest of the mutable references
-- use the 'PMutVar' family).
isByteArrayPrimop :: String -> Bool
isByteArrayPrimop name = any (`isPrefixOf` name) bytePrefixes
  where
    bytePrefixes =
      [ "newByteArray", "readByteArray", "writeByteArray", "indexByteArray"
      , "sizeofByteArray", "getSizeofMutableByteArray", "sameMutableByteArray"
      , "newMutableByteArray", "readMutableByteArray", "writeMutableByteArray"
      , "indexMutableByteArray", "sizeofMutableByteArray", "freezeByteArray"
      , "unsafeFreezeByteArray", "thawByteArray", "unsafeThawByteArray"
      , "copyByteArray", "copyMutableByteArray", "setByteArray", "fillByteArray"
      , "copyAddrToByteArray", "copyByteArrayToAddr", "newPinnedByteArray"
      , "newAlignedPinnedByteArray", "isPinnedByteArray", "byteArrayContents"
      , "isMutableByteArrayPinned"
      ]

-- | Fresh result slots for non-void primop result lanes: scalars in
-- @W@, references (boxed by the interpreter) in @R@.
primOuts :: [MstgRep] -> Cg ([ResultSlot], [Operand])
primOuts reps = do
  outs <- forM (filter (not . isVoidRep) reps) (\r ->
    if isRefRep r
      then do
        s <- freshR
        pure (ResR (RegR (fromIntegral s)))
      else do
        s <- freshW
        pure (ResW (RegW (fromIntegral s))))
  pure (outs, map slotOperand outs)

-- | Emit a primop with pooled handler-free services shared by both
-- positions: returns the value operands.
emitPrimOp :: PrimFamily -> String -> ScalarRep -> [Operand] -> [MstgRep] -> Cg [Operand]
emitPrimOp fam opStr width argOps reps = do
  (outs, ops) <- primOuts reps
  site <- addPrimSite (PrimSite (PrimDesc fam opStr width 1) argOps outs)
  emitA (AI (Prim site))
  pure ops

-- | Tail primop: evaluate the service and return its values.
compilePrimTail :: Ctx -> Env -> RepEnv -> ShapeEnv -> MstgOp -> [MstgArg]
                -> [MstgRep] -> Maybe MstgIdent -> Cg ()
compilePrimTail ctx env repEnv shapeEnv op args reps mTy = do
  argOps <- materializeArgs ctx env repEnv args
  case classifyPrimOp op reps of
    PLArith fam opStr width -> do
      ops <- emitPrimOp fam opStr width argOps reps
      emitTailReturn ops
    PLMutRef isByte -> do
      ops <- emitPrimOp (if isByte then PByteArray else PMutVar) (primNameOf op) SWord argOps reps
      emitTailReturn ops
    PLOther name -> do
      ops <- emitPrimOp (POther name) name SWord argOps reps
      emitTailReturn ops
    PLCatch -> compileCatchTail ctx argOps reps
    PLRaise -> compileRaiseTail argOps
    PLMask maskOp -> compileMaskTail argOps maskOp
    PLTagToEnum -> compileTagToEnumTail ctx mTy argOps
  where
    _ = shapeEnv

-- | Value primop: evaluate the service into fixed slots.
compilePrimInto :: Ctx -> Env -> RepEnv -> ShapeEnv -> MstgOp -> [MstgArg]
                -> [MstgRep] -> Maybe MstgIdent -> FunSlots -> Cg ()
compilePrimInto ctx env repEnv shapeEnv op args reps mTy dst = do
  argOps <- materializeArgs ctx env repEnv args
  case classifyPrimOp op reps of
    PLArith fam opStr width -> do
      ops <- emitPrimOp fam opStr width argOps reps
      emitOpsToSlots ops dst
    PLMutRef isByte -> do
      ops <- emitPrimOp (if isByte then PByteArray else PMutVar) (primNameOf op) SWord argOps reps
      emitOpsToSlots ops dst
    PLOther name -> do
      ops <- emitPrimOp (POther name) name SWord argOps reps
      emitOpsToSlots ops dst
    PLCatch -> compileCatchInto argOps reps dst
    PLRaise -> compileRaiseInto argOps
    PLMask maskOp -> compileMaskInto argOps maskOp dst
    PLTagToEnum -> compileTagToEnumInto ctx mTy argOps dst
  where
    _ = (env, repEnv, shapeEnv)

-- | Primop name for service descriptors.
primNameOf :: MstgOp -> String
primNameOf (MPrimOp name) = name
primNameOf (MPrimCall _ name) = name
primNameOf _ = "unknown"

-- | Raising primop in tail position: throw with no successor.
compileRaiseTail :: [Operand] -> Cg ()
compileRaiseTail argOps = case argOps of
  [exn] -> do
    site <- addPrimSite (PrimSite (PrimDesc PRaise "throw" SWord 1) [exn] [])
    emitA (AI (Prim site))
    bid <- currentBlock
    sealBlock bid EndDead
  _ -> error "MstgToBcoV2: raise takes one exception argument"

-- | Raising primop in value position: throw, then jump to an
-- unreachable self-loop (validation needs an in-range target that
-- never executes).
compileRaiseInto :: [Operand] -> Cg ()
compileRaiseInto argOps = case argOps of
  [exn] -> do
    site <- addPrimSite (PrimSite (PrimDesc PRaise "throw" SWord 1) [exn] [])
    emitA (AI (Prim site))
    dead <- deadLoopBlock
    emitA (AJmp dead)
    bid <- currentBlock
    sealBlock bid (EndJmp dead)
  _ -> error "MstgToBcoV2: raise takes one exception argument"

-- | Catch in tail position: push the handler around the guarded
-- body application, pop on the normal path, and apply the handler on
-- the throw path. Both paths return. The body is a state-expecting
-- closure whose 'State#' lane is erased, so it applies to zero
-- arguments ('Enter' only resumes thunks and is a no-op on function
-- closures).
compileCatchTail :: Ctx -> [Operand] -> [MstgRep] -> Cg ()
compileCatchTail _ctx argOps reps = case argOps of
  [OpR bodyR, OpR handlerR] -> do
    hbid <- freshBlockId
    emitA (APushHandler hbid)
    (grdSlots, grdOps) <- primOuts reps
    grdSite <- addCallSite (CallSite (UnknownTarget bodyR) [] grdSlots
      (mkArity 0 0 0) (resultShapeOf reps))
    emitA (AI (Apply grdSite))
    popSite <- addPrimSite (PrimSite (PrimDesc PCatch "popHandler" SWord 1) [] [])
    emitA (AI (Prim popSite))
    emitTailReturn grdOps
    beginBlock hbid
    emitA (AI Poll)
    (resSlots, resOps) <- primOuts reps
    site <- addCallSite (CallSite (UnknownTarget handlerR) [OpR (RegR 0)] resSlots
      (mkArity 1 0 1) (resultShapeOf reps))
    emitA (AI (Apply site))
    emitTailReturn resOps
  _ -> error "MstgToBcoV2: catch takes body and handler references"

-- | Catch in value position: like the tail shape, but both paths
-- converge on a join block holding the guarded value. The body
-- applies to zero arguments (erased 'State#' lane) and writes its
-- value straight into the destination slots.
compileCatchInto :: [Operand] -> [MstgRep] -> FunSlots -> Cg ()
compileCatchInto argOps reps dst = case argOps of
  [OpR bodyR, OpR handlerR] -> do
    hbid <- freshBlockId
    jbid <- freshBlockId
    emitA (APushHandler hbid)
    grdRes <- resSlotsShape (resultShapeOf reps) dst
    grdSite <- addCallSite (CallSite (UnknownTarget bodyR) [] grdRes
      (mkArity 0 0 0) (resultShapeOf reps))
    emitA (AI (Apply grdSite))
    popSite <- addPrimSite (PrimSite (PrimDesc PCatch "popHandler" SWord 1) [] [])
    emitA (AI (Prim popSite))
    emitA (AJmp jbid)
    bid <- currentBlock
    sealBlock bid (EndJmp jbid)
    beginBlock hbid
    emitA (AI Poll)
    res <- resSlotsShape (resultShapeOf reps) dst
    site <- addCallSite (CallSite (UnknownTarget handlerR) [OpR (RegR 0)] res
      (mkArity 1 0 1) (resultShapeOf reps))
    emitA (AI (Apply site))
    emitA (AJmp jbid)
    hcur <- currentBlock
    sealBlock hcur (EndJmp jbid)
    beginBlock jbid
  _ -> error "MstgToBcoV2: catch takes body and handler references"

-- | Masking in tail position: push the mask, evaluate, unmask.
compileMaskTail :: [Operand] -> String -> Cg ()
compileMaskTail argOps maskOp = case argOps of
  [OpR bodyR] -> do
    pushSite <- addPrimSite (PrimSite (PrimDesc (POther maskOp) maskOp SWord 1) [] [])
    emitA (AI (Prim pushSite))
    emitA (AI (Enter bodyR))
    unmaskSite <- addPrimSite (PrimSite (PrimDesc (POther "unmask") "unmask" SWord 1) [] [])
    emitA (AI (Prim unmaskSite))
    emitTailReturn [OpR bodyR]
  _ -> error "MstgToBcoV2: mask takes one action reference"

-- | Masking in value position.
compileMaskInto :: [Operand] -> String -> FunSlots -> Cg ()
compileMaskInto argOps maskOp dst = case argOps of
  [OpR bodyR] -> do
    pushSite <- addPrimSite (PrimSite (PrimDesc (POther maskOp) maskOp SWord 1) [] [])
    emitA (AI (Prim pushSite))
    emitA (AI (Enter bodyR))
    unmaskSite <- addPrimSite (PrimSite (PrimDesc (POther "unmask") "unmask" SWord 1) [] [])
    emitA (AI (Prim unmaskSite))
    emitOpsToSlots [OpR bodyR] dst
  _ -> error "MstgToBcoV2: mask takes one action reference"

-- | @tagToEnum#@ over a known enumeration: switch over the tag and
-- allocate the matching nullary constructor.
compileTagToEnumTail :: Ctx -> Maybe MstgIdent -> [Operand] -> Cg ()
compileTagToEnumTail ctx mTy argOps = do
  alts <- enumAlts ctx mTy
  case argOps of
    [OpW scrutW] -> do
      altBids <- forM alts (\_ -> freshBlockId)
      emitA (ASwitch scrutW)
      cur <- currentBlock
      sealBlock cur (EndSwitch scrutW (zip (map snd alts) altBids) Nothing)
      forM_ (zip alts altBids) (\((con, _), bid) -> do
        beginBlock bid
        emitA (AI Poll)
        ops <- materializeArgs ctx Map.empty Map.empty []
        -- NOTE: empty environments; no variables in scope here
        (_dst, site) <- conSiteOf ctx con ops
        siteIdx <- addConSite site
        emitA (AI (AllocCon siteIdx))
        emitTailReturn [OpR (csDst site)])
    _ -> error "MstgToBcoV2: tagToEnum takes one tag"

-- | @tagToEnum#@ in value position.
compileTagToEnumInto :: Ctx -> Maybe MstgIdent -> [Operand] -> FunSlots -> Cg ()
compileTagToEnumInto ctx mTy argOps dst = do
  alts <- enumAlts ctx mTy
  case (argOps, dst) of
    ([OpW scrutW], FunSlots [] [_]) -> do
      altBids <- forM alts (\_ -> freshBlockId)
      jbid <- freshBlockId
      emitA (ASwitch scrutW)
      cur <- currentBlock
      sealBlock cur (EndSwitch scrutW (zip (map snd alts) altBids) Nothing)
      forM_ (zip alts altBids) (\((con, _), bid) -> do
        beginBlock bid
        emitA (AI Poll)
        ops <- materializeArgs ctx Map.empty Map.empty []
        -- NOTE: empty environments; no variables in scope here
        (_fresh, site) <- conSiteOf ctx con ops
        siteIdx <- addConSite site
        emitA (AI (AllocCon siteIdx))
        emitOpsToSlots [OpR (csDst site)] dst
        emitA (AJmp jbid)
        sealed <- currentBlock
        sealBlock sealed (EndJmp jbid))
      beginBlock jbid
    _ -> error "MstgToBcoV2: tagToEnum produces one reference"

-- | Enumeration constructors with tags for @tagToEnum#@.
enumAlts :: Ctx -> Maybe MstgIdent -> Cg [(MstgIdent, Word64)]
enumAlts ctx mTy = case mTy of
  Just ty -> case Map.lookup ty (cxTyConCons ctx) of
    Just cons -> pure [ (con, fromIntegral tag) | (con, tag) <- cons ]
    Nothing -> error "MstgToBcoV2: tagToEnum over unknown type constructor"
  Nothing -> error "MstgToBcoV2: tagToEnum needs a result type"

-- ---------------------------------------------------------------------------
-- Let bindings and join points.

-- | Pure operand count of call arguments (variables contribute their
-- lane counts, literals one operand each). Used to decide saturation
-- without emitting code. Globals count exactly what 'materializeGlobal'
-- would emit (closures and entered suspensions one operand, zero-width
-- imports none).
argOpCount :: Ctx -> Env -> RepEnv -> [MstgArg] -> Int
argOpCount ctx env repEnv args = sum (map count args)
  where
    count (MVarArg ident) = case Map.lookup ident env of
      Just _ -> length (varOperands env repEnv ident)
      Nothing -> globalOpCount ctx ident
    count (MLitArg _) = 1

-- | Operand count of a global identifier in argument position, without
-- emitting code (mirrors 'materializeGlobal').
globalOpCount :: Ctx -> MstgIdent -> Int
globalOpCount ctx ident = case resolveGlobal ctx ident of
  GTopFun _ -> 1
  GTopThunk _ -> 1
  GImport _ ->
    if all isVoidRep (Map.findWithDefault [] ident (cxArgReps ctx)) then 0 else 1

-- | Callee arity and result shape for saturation decisions. Unknown
-- heads (values, suspensions without application bodies) report
-- 'Nothing' and the caller falls back leniently.
calleeShapeArity :: Ctx -> Env -> RepEnv -> ShapeEnv -> MstgIdent
                 -> Maybe (ArityInfo, ResultShape, [MstgIdent])
calleeShapeArity ctx env repEnv shapeEnv ident = case Map.lookup ident env of
  Just (_, VIFun _ captures _ arity shape) -> Just (arity, shape, captures)
  Just (_, VIThunk _ vshape mapp) -> case mapp of
    Just s -> Just (mkArity 0 0 0, s, [])
    Nothing -> Just (mkArity 0 0 0, vshape, [])
  Just _ -> Nothing
  Nothing -> case resolveGlobal ctx ident of
    GTopFun te -> Just (teArity te, teResult te, [])
    GTopThunk te -> Just (mkArity 0 0 0, teResult te, [])
    GImport _ ->
      let reps = Map.findWithDefault [] ident (cxArgReps ctx)
      in Just (erasedArity reps, valueShapeOf ctx shapeEnv ident, [])
  where
    _ = repEnv

-- | Application shape of a thunk body: under-applied heads promise
-- the head's result shape on further application; declared direct
-- calls promise their reps; anything else promises nothing.
applyShapeOfBody :: Ctx -> Env -> RepEnv -> ShapeEnv -> MstgExpr -> Maybe ResultShape
applyShapeOfBody ctx env repEnv shapeEnv body = case body of
  MApp f args -> case calleeShapeArity ctx env repEnv shapeEnv f of
    Just (arity, shape, captures) ->
      let capCount = sum (map (length . varOperands env repEnv) captures)
          nOps = capCount + argOpCount ctx env repEnv args
      in if nOps < appArity arity then Just shape else Nothing
    Nothing -> Nothing
  MDirectCall _ _ reps -> Just (resultShapeOf reps)
  _ -> Nothing

-- | One reserved let binding: scope entries plus deferred work.
data LetTask
  = FunTask Word32 Word32 MstgBinder [MstgIdent] [MstgBinder] MstgExpr ResultShape
  | ThunkTask Word32 MstgBinder [MstgIdent] MstgExpr ResultShape UpdateMode
  deriving (Eq, Show)

-- | Reserve one let binding: worker indices and closure slots are
-- allocated up front so mutual recursion resolves while bodies
-- compile; workers compile after the whole group scope exists.
reserveBind :: Ctx -> Env -> RepEnv -> ShapeEnv -> [MstgIdent] -> MstgBind
            -> Cg (Env, RepEnv, ShapeEnv, [LetTask], [(ClosureSite, RegR, [MstgIdent])])
reserveBind ctx env repEnv shapeEnv siblings (MstgBind b rhs) = do
  let self = binderIdent b
      captures = captureIdents env siblings self
      capLanes = concatMap (repsOfVar ctx repEnv) captures
  case rhs of
    MClosure upd _ _ args cbody mTyReps _
      | null args && updateModeOf upd /= Reentrant -> do
          tidx <- reserveFunIdx
          tslot <- freshR
          let tR = RegR (fromIntegral tslot)
              shape = resultShapeOf (nonEmptyReps (binderReps b))
              env1 = Map.insert self (emptySlots, VIThunk tR shape Nothing) env
              rep1 = Map.insert self (nonEmptyReps (binderReps b)) repEnv
              shape1 = Map.insert self shape shapeEnv
              mode = updateModeOf upd
              task = ThunkTask tidx b captures cbody shape mode
              alloc = (ClosureSite (ClosureDesc (LocalFun tidx)
                        (captureLayout capLanes) (mkArity 0 0 0) mode) tR [], tR, captures)
          pure (env1, rep1, shape1, [task], [alloc])
      | otherwise -> do
          widx <- reserveFunIdx
          aidx <- if null captures then pure widx else reserveFunIdx
          cslot <- freshR
          let cR = RegR (fromIntegral cslot)
              lanes = nonEmptyReps (binderReps b)
              shape = shapeFrom mTyReps (binderReps b)
              paramLanes = concatMap paramLanesOf args
              arity = erasedArity (capLanes ++ paramLanes)
              env1 = Map.insert self (emptySlots, VIFun widx captures cR arity shape) env
              rep1 = Map.insert self lanes repEnv
              shape1 = Map.insert self shape shapeEnv
              entry = if null captures then widx else aidx
              alloc = (ClosureSite (ClosureDesc (LocalFun entry)
                        (captureLayout capLanes) (erasedArity paramLanes) Reentrant) cR [], cR, captures)
              task = FunTask widx aidx b captures args cbody shape
          pure (env1, rep1, shape1, [task], [alloc])
    MThunk cbody -> reserveThunk self captures capLanes Updatable cbody
    MSingleEntry cbody -> reserveThunk self captures capLanes SingleEntry cbody
    MSelector n con scrutArg ->
      reserveThunk self captures capLanes Updatable (MAllocSelector n con scrutArg)
    MConRhs _ con args _ -> do
      let lanes = nonEmptyReps (binderReps b)
          shape = resultShapeOf (binderReps b)
      slots <- allocForLanes lanes
      ops <- materializeArgs ctx env repEnv args
      (_dst, site) <- conSiteOf ctx con ops
      siteIdx <- addConSite site
      let env1 = Map.insert self (slots, VIValue slots shape) env
          rep1 = Map.insert self lanes repEnv
          shape1 = Map.insert self shape shapeEnv
          allocInstr = AI (AllocCon siteIdx)
      emitA allocInstr
      case slots of
        FunSlots [] [s] ->
          emitA (AI (MovR (RegR (fromIntegral s)) (csDst site)))
        _ -> error "MstgToBcoV2: constructor destination must be one reference"
      pure (env1, rep1, shape1, [], [])
  where
    reserveThunk self captures capLanes mode cbody = do
      tidx <- reserveFunIdx
      tslot <- freshR
      let tR = RegR (fromIntegral tslot)
          shape = resultShapeOf (nonEmptyReps (binderReps b))
          env1 = Map.insert self (emptySlots, VIThunk tR shape Nothing) env
          rep1 = Map.insert self (nonEmptyReps (binderReps b)) repEnv
          shape1 = Map.insert self shape shapeEnv
          task = ThunkTask tidx b captures cbody shape mode
          alloc = (ClosureSite (ClosureDesc (LocalFun tidx)
                    (captureLayout capLanes) (mkArity 0 0 0) mode) tR [], tR, captures)
      pure (env1, rep1, shape1, [task], [alloc])

-- | Total strict left fold replacing every former qualified
-- 'Data.List.foldl'' site in this module (INV-QUAL-004): explicit
-- @[]@ \/ @(:)@ recursion with the accumulator forced at every step,
-- so the result is identical to 'foldl'' on every input with no
-- partial indexing and no lazy left-nest space leak.
foldLeftStrict :: (b -> a -> b) -> b -> [a] -> b
foldLeftStrict _ acc [] = acc
foldLeftStrict f acc (x : xs) =
  let acc' = f acc x
  in acc' `seq` foldLeftStrict f acc' xs

-- | Fill thunk application shapes once the whole group scope exists.
-- Left-to-right over bind order so definition-before-use chains
-- resolve in one pass; anything else falls back leniently to the
-- value shape at the use site.
fillApplyShapes :: Ctx -> Env -> RepEnv -> ShapeEnv -> [LetTask] -> Env
fillApplyShapes ctx env repEnv shapeEnv tasks = foldLeftStrict fill env tasks
  where
    fill e (ThunkTask _ b _ cbody _ _) =
      Map.adjust (\(slots, vi) -> case vi of
        VIThunk slot vshape _ ->
          (slots, VIThunk slot vshape (applyShapeOfBody ctx e repEnv shapeEnv cbody))
        _ -> (slots, vi))
        (binderIdent b) e
    fill e _ = e

-- | Compile one deferred let task in a fresh window.
compileTask :: Ctx -> RepEnv -> ShapeEnv -> LetTask -> Cg ()
compileTask ctx rep0 shape0 task = case task of
  FunTask widx aidx b captures args cbody shape -> do
    arity <- compileLocalWorker ctx rep0 shape0 widx b captures args cbody shape
    when (not (null captures)) $
      compileAdapter ctx rep0 b aidx widx captures args arity shape
        (captureLayout (concatMap (repsOfVar ctx rep0) captures))
  ThunkTask tidx b captures cbody shape _mode ->
    compileThunkBody ctx (cxLabel ctx ++ "." ++ identLabel (binderIdent b) ++ ".thunk") rep0 shape0 tidx b captures cbody shape

-- | Emit one deferred closure allocation with its environment. The
-- capture operands materialize here (in the enclosing scope) and are
-- checked against the closure layout before publication.
emitAllocTask :: Env -> RepEnv -> (ClosureSite, RegR, [MstgIdent]) -> Cg ()
emitAllocTask env repEnv (site, dstR, capIdents) = do
  capOps <- fmap concat (forM capIdents (\c -> pure (varOperands env repEnv c)))
  let desc = clsDesc site
      wantS = length (envScalars (cloEnv desc))
      wantR = length (envRefs (cloEnv desc))
      gotS = length [ () | OpW _ <- capOps ]
      gotR = length [ () | OpR _ <- capOps ]
  when (gotS /= wantS || gotR /= wantR) $
    error "MstgToBcoV2: closure environment mismatch"
  let siteFull = site { clsEnvArgs = capOps }
  siteIdx <- addClosureSite siteFull
  case cloUpdate desc of
    Reentrant -> emitA (AI (AllocFun siteIdx))
    _ -> emitA (AI (AllocThunk siteIdx))
  _ <- pure dstR
  pure ()

-- | Compile a recursive or non-recursive let group: reserve the whole
-- scope, compile workers, publish closures in order, then the body.
compileLet :: Ctx -> Env -> RepEnv -> ShapeEnv -> [MstgBind] -> MstgExpr
           -> RetCont -> Cg ()
compileLet ctx env repEnv shapeEnv binds body ret = do
  let siblings = [ binderIdent b | MstgBind b _ <- binds ]
  (env1, rep1, shape1, tasks, allocs) <- reserveAll siblings env repEnv shapeEnv binds
  let env2 = fillApplyShapes ctx env1 rep1 shape1 tasks
  forM_ tasks (compileTask ctx rep1 shape1)
  forM_ allocs (emitAllocTask env2 rep1)
  case ret of
    RCCaller -> compileExprTail ctx env2 rep1 shape1 body
    RCSlots dst _ -> compileExprInto ctx env2 rep1 shape1 body dst
  where
    reserveAll _ e r s [] = pure (e, r, s, [], [])
    reserveAll sibs e r s (b : rest) = do
      (e1, r1, s1, tasks1, allocs1) <- reserveBind ctx e r s sibs b
      (e2, r2, s2, tasks2, allocs2) <- reserveAll sibs e1 r1 s1 rest
      pure (e2, r2, s2, tasks1 ++ tasks2, allocs1 ++ allocs2)

-- | Compile a join-point group: each join becomes a local block with
-- fixed incoming slots; jumps are parallel-copy moves plus 'Jmp'
-- with zero closures allocated on the jump path.
compileJoins :: Ctx -> Env -> RepEnv -> ShapeEnv -> [MstgBind] -> MstgExpr
             -> RetCont -> Cg ()
compileJoins ctx env repEnv shapeEnv binds body ret = do
  let _siblings = [ binderIdent b | MstgBind b _ <- binds ] :: [MstgIdent]
  infos <- forM binds (\(MstgBind b rhs) -> case rhs of
    MClosure _ _ _ args cbody _ _ -> do
      jbid <- freshBlockId
      let paramLanes = concatMap (nonEmptyReps . binderReps) args
      jslots <- allocForLanes paramLanes
      pure (b, args, cbody, jbid, jslots, paramLanes)
    _ -> error "MstgToBcoV2: join points must be closures")
  let env1 = foldr insertJoin env infos
      insertJoin (b, _, _, jbid, jslots, _) e =
        Map.insert (binderIdent b) (jslots, VIJoin jbid jslots) e
      joinLanes = [ (b, paramLanes) | (b, _, _, _, _, paramLanes) <- infos ]
      rep1 = foldr (\(b, ls) r -> Map.insert (binderIdent b) ls r) repEnv joinLanes
      shape1 = foldr (\(b, ls) s ->
                Map.insert (binderIdent b) (resultShapeOf ls) s) shapeEnv joinLanes
  -- The enclosing block is open on entry, so a join block can never
  -- come first ("beginBlock with unsealed block"). In tail position the
  -- body seals the block, so compile it first and emit each join block
  -- after. In value position the body falls through, so jump over the
  -- join blocks to a fresh continuation (the 'compileCase' pattern) and
  -- let each join body converge on it.
  case ret of
    RCCaller -> do
      compileExprTail ctx env1 rep1 shape1 body
      forM_ infos (\(b, args, cbody, jbid, jslots, _) ->
        compileJoinBody ctx env1 rep1 shape1 (b, args, cbody, jbid, jslots)
          compileExprTail)
    RCSlots dst _ -> do
      contBid <- freshBlockId
      compileExprInto ctx env1 rep1 shape1 body dst
      emitA (AJmp contBid)
      cur <- currentBlock
      sealBlock cur (EndJmp contBid)
      forM_ infos (\(b, args, cbody, jbid, jslots, _) -> do
        beginBlock jbid
        emitA (AI Poll)
        let pairs = [ (binderIdent a, nonEmptyReps (binderReps a)) | a <- args ]
            triples = zipTriples pairs (splitLaneSlots pairs jslots)
            (envB, repB, shapeB) =
              bindValueTriples triples env1 rep1 shape1
        _ <- pure b
        compileExprInto ctx envB repB shapeB cbody dst
        emitA (AJmp contBid)
        sealed <- currentBlock
        sealBlock sealed (EndJmp contBid))
      beginBlock contBid
  where
    compileJoinBody c e r s (b, args, cbody, jbid, jslots) tail_ = do
      beginBlock jbid
      emitA (AI Poll)
      let pairs = [ (binderIdent a, nonEmptyReps (binderReps a)) | a <- args ]
          triples = zipTriples pairs (splitLaneSlots pairs jslots)
          (envB, repB, shapeB) =
            bindValueTriples triples e r s
      _ <- pure b
      tail_ c envB repB shapeB cbody

-- ---------------------------------------------------------------------------
-- B3 O(N log N) lowering helpers.
-- ---------------------------------------------------------------------------
--
-- Note [B3 BcoV2 Arm32 Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The legacy paths above scan association lists once per query:
-- 'primArithOf' runs twenty @elem@ scans over the primop families per
-- prim site, 'isMutRefPrimop' runs one @elem@ plus sixty
-- @isPrefixOf@ scans per name, 'resolveBodies' concatenates
-- (@instrs ++ tailInstrs ++ go rest ...@) once per block, 'dstSlotsFor'
-- snoc-appends (@ws ++ [s]@) once per result lane, 'captureIdents'
-- runs a @notElem@ scan over the sibling group per environment entry,
-- and 'eraseTrModule' re-runs @notElem@\/@elem@ list scans per
-- candidate per fixpoint round.
--
-- The @B3@ entry points below keep exactly identical results
-- (agreement with the legacy paths is pinned where the modules link;
-- pure helpers are additionally cross-checked by a throwaway
-- differential probe during development) while replacing the
-- quadratic scans with indexed single passes: 'primArithOfB3' is one
-- 'Map.Map' lookup into a statically built table ('primArithTableB3',
-- first guard wins on the few names listed in two families, exactly
-- like the legacy guard order); 'isMutRefPrimopB3' is one
-- 'Set.Set' lookup plus one prefix-trie walk ('mutTrieB3');
-- 'resolveBodiesB3' threads a difference list instead of
-- re-concatenating; 'dstSlotsForB3' conses onto reversed
-- accumulators; 'captureIdentsB3' tests membership in a 'Set.Set';
-- 'eraseTrModuleB3' closes the seed with a worklist over a reverse
-- dependency index ('closeSeedB3'). No new flags, no
-- benchmark-name special-casing (INV-QUAL-006); output is
-- deterministic across runs and platforms. See Note [B3 BcoV2 Arm32
-- Perf].

-- | Canonical primop mapping as a single indexed table: one
-- 'Map.Map' lookup instead of twenty 'elem' scans. First guard wins
-- on names listed in two families (e.g. @not#@, the unchecked
-- shifts), exactly like the legacy guard order of 'primArithOf'.
primArithTableB3 :: Map.Map String (PrimFamily, String)
primArithTableB3 = Map.fromListWith pickFirst (concat
  [ [(n, (PInt, primIntOpB3 n)) | n <- intBinB3]
  , [(n, (PWord, primWordOpB3 n)) | n <- wordBinB3]
  , [(n, (PInt, primIntOpB3 (primStrip64B3 n))) | n <- int64BinB3]
  , [(n, (PWord, primWordOpB3 (primStrip64B3 n))) | n <- word64BinB3]
  , [(n, (PWord, "and")) | n <- narrowWordB3]
  , [(n, (PInt, primIntUnOpB3 n)) | n <- intUnB3]
  , [(n, (PWord, primWordUnOpB3 n)) | n <- wordUnB3]
  , [(n, (PInt, primCmpOpB3 (primStripHashB3 n))) | n <- intCmpB3]
  , [(n, (PWord, primCmpOpB3 (primStripWordCmpB3 n))) | n <- wordCmpB3]
  , [(n, (PInt, primCmpOpB3 (primStripHashB3 (primStrip64B3 n)))) | n <- int64CmpB3]
  , [(n, (PWord, primCmpOpB3 (primStripWordCmpB3 (primStrip64B3 n)))) | n <- word64CmpB3]
  , [("quotRemInt#", (PQuotRem, "quotRem")), ("quotRemWord#", (PQuotRem, "quotRem"))]
  , [("popCnt#", (PPopCnt, "popCount"))]
  , [("clz#", (PClz, "clz")), ("clzWord#", (PClz, "clz"))]
  , [("ctz#", (PCtz, "ctz")), ("ctzWord#", (PCtz, "ctz"))]
  , [(n, (PDouble, primDblOpB3 n)) | n <- dblBinB3]
  , [("negateDouble##", (PDouble, "neg"))]
  , [(n, (PFloat, primFltOpB3 n)) | n <- fltBinB3]
  , [("negateFloat#", (PFloat, "neg"))]
  , [(n, (PChar, primCmpOpB3 (primStripCharCmpB3 n))) | n <- charCmpB3]
  , [("ord#", (PChar, "ord")), ("chr#", (PChar, "chr"))]
  , [(n, (PWord, primAddrOpB3 n)) | n <- addrArithB3]
  ])
  where
    -- 'Map.fromListWith' combines as @f later earlier@; keeping the
    -- earlier entry prefers the first legacy guard. The lists above
    -- are concatenated in legacy guard order, so e.g. @not#@ keeps
    -- its 'PInt' entry and the unchecked shifts keep 'PInt'.
    pickFirst _later earlier = earlier
    intBinB3 = ["+#", "-#", "*#", "quotInt#", "remInt#", "and#", "or#", "xor#", "uncheckedShiftL#", "uncheckedShiftRL#", "uncheckedShiftRA#"]
    wordBinB3 = ["plusWord#", "subWord#", "mulWord#", "quotWord#", "remWord#", "and#", "or#", "xor#", "uncheckedShiftL#", "uncheckedShiftRL#", "uncheckedShiftRA#"]
    int64BinB3 = ["plusInt64#", "subInt64#", "mulInt64#", "quotInt64#", "remInt64#", "and64#", "or64#", "xor64#"]
    word64BinB3 = ["plusWord64#", "subWord64#", "mulWord64#", "quotWord64#", "remWord64#", "and64#", "or64#", "xor64#"]
    narrowWordB3 = ["narrow8Word#", "narrow16Word#", "narrow32Word#", "wordToWord8#", "wordToWord16#", "wordToWord32#", "wordToWord64#"]
    intUnB3 = ["negateInt#", "not#"]
    wordUnB3 = ["not#"]
    intCmpB3 = ["==#", "/=#", "<#", "<=#", ">#", ">=#"]
    wordCmpB3 = ["eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#"]
    int64CmpB3 = ["eqInt64#", "neInt64#", "ltInt64#", "leInt64#", "gtInt64#", "geInt64#"]
    word64CmpB3 = ["eqWord64#", "neWord64#", "ltWord64#", "leWord64#", "gtWord64#", "geWord64#"]
    dblBinB3 = ["+##", "-##", "*##", "/##", "==##", "/=##", "<##", "<=##", ">##", ">=##"]
    fltBinB3 = ["plusFloat#", "minusFloat#", "timesFloat#", "divideFloat#", "eqFloat#", "neFloat#", "ltFloat#", "leFloat#", "gtFloat#", "geFloat#"]
    charCmpB3 = ["eqChar#", "neChar#", "ltChar#", "leChar#", "gtChar#", "geChar#"]
    addrArithB3 = ["plusAddr#", "minusAddr#", "remAddr#", "diffAddr#"]

-- | Indexed primop classification. Agrees with 'primArithOf' exactly.
primArithOfB3 :: String -> Maybe (PrimFamily, String)
primArithOfB3 name = Map.lookup name primArithTableB3

-- | Integer binary op mapping (replicates the @intOp@ cases of
-- 'primArithOf', evaluated only on table keys during construction).
primIntOpB3 :: String -> String
primIntOpB3 n = case n of
  "+#" -> "add"
  "-#" -> "sub"
  "*#" -> "mul"
  "quotInt#" -> "quot"
  "remInt#" -> "rem"
  "and#" -> "and"
  "or#" -> "or"
  "xor#" -> "xor"
  "uncheckedShiftL#" -> "shl"
  _ -> "shr"

-- | Word binary op mapping (replicates @wordOp@).
primWordOpB3 :: String -> String
primWordOpB3 n = case n of
  "plusWord#" -> "add"
  "subWord#" -> "sub"
  "mulWord#" -> "mul"
  "quotWord#" -> "quot"
  "remWord#" -> "rem"
  "and#" -> "and"
  "or#" -> "or"
  "xor#" -> "xor"
  "uncheckedShiftL#" -> "shl"
  _ -> "shr"

-- | Unary op mappings (replicate @intUnOp@\/@wordUnOp@).
primIntUnOpB3 :: String -> String
primIntUnOpB3 "negateInt#" = "neg"
primIntUnOpB3 _ = "not"

-- | Replicates @wordUnOp@.
primWordUnOpB3 :: String -> String
primWordUnOpB3 _ = "not"

-- | Comparison op mapping (replicates @cmpOp@).
primCmpOpB3 :: String -> String
primCmpOpB3 n = case n of
  "==" -> "eq"
  "/=" -> "ne"
  "<" -> "lt"
  "<=" -> "le"
  ">" -> "gt"
  _ -> "ge"

-- | Double op mapping (replicates @dblOp@ on table keys).
primDblOpB3 :: String -> String
primDblOpB3 n = case n of
  "+##" -> "add"
  "-##" -> "sub"
  "*##" -> "mul"
  "/##" -> "div"
  "==##" -> "eq"
  "/=##" -> "ne"
  "<##" -> "lt"
  "<=##" -> "le"
  ">##" -> "gt"
  _ -> "ge"

-- | Float op mapping (replicates @fltOp@ on table keys: the four
-- arithmetic prefixes first, comparison suffixes after).
primFltOpB3 :: String -> String
primFltOpB3 n
  | "plus" `isPrefixOf` n = "add"
  | "minus" `isPrefixOf` n = "sub"
  | "times" `isPrefixOf` n = "mul"
  | "divide" `isPrefixOf` n = "div"
  | otherwise = primCmpOpB3 (primStripFloatB3 n)
  where
    primStripFloatB3 m
      | "eqFloat" `isPrefixOf` m = "=="
      | "neFloat" `isPrefixOf` m = "/="
      | "ltFloat" `isPrefixOf` m = "<"
      | "leFloat" `isPrefixOf` m = "<="
      | "gtFloat" `isPrefixOf` m = ">"
      | otherwise = ">="

-- | Address op mapping (replicates @addrOp@).
primAddrOpB3 :: String -> String
primAddrOpB3 n = case n of
  "plusAddr#" -> "add"
  "minusAddr#" -> "sub"
  "remAddr#" -> "rem"
  _ -> "sub"

-- | Name strippers (replicate @strip64@\/@stripHash@\/@dropWordAffix@
-- and @stripCharCmp@ on table keys).
primStrip64B3 :: String -> String
primStrip64B3 n = take (length n - 4) n

-- | Replicates @stripHash@.
primStripHashB3 :: String -> String
primStripHashB3 = filter (/= '#')

-- | Replicates @stripWordCmp@.
primStripWordCmpB3 :: String -> String
primStripWordCmpB3 n = primStripHashB3 (primDropWordAffixB3 n)
  where
    primDropWordAffixB3 m
      | "eqWord" `isPrefixOf` m = "==" ++ drop 6 m
      | "neWord" `isPrefixOf` m = "/=" ++ drop 6 m
      | "ltWord" `isPrefixOf` m = "<" ++ drop 6 m
      | "leWord" `isPrefixOf` m = "<=" ++ drop 6 m
      | "gtWord" `isPrefixOf` m = ">" ++ drop 6 m
      | "geWord" `isPrefixOf` m = ">=" ++ drop 6 m
      | otherwise = m

-- | Replicates @stripCharCmp@.
primStripCharCmpB3 :: String -> String
primStripCharCmpB3 n
  | "eqChar" `isPrefixOf` n = "=="
  | "neChar" `isPrefixOf` n = "/="
  | "ltChar" `isPrefixOf` n = "<"
  | "leChar" `isPrefixOf` n = "<="
  | "gtChar" `isPrefixOf` n = ">"
  | otherwise = ">="

-- | Prefix trie for mutable-reference primop names: one @O(len)@
-- walk instead of sixty @isPrefixOf@ scans.
data MutTrieB3 = MutTrieB3 !Bool !(Map.Map Char MutTrieB3)
  deriving (Eq, Show)

-- | Insert one prefix into a trie.
trieInsertB3 :: String -> MutTrieB3 -> MutTrieB3
trieInsertB3 [] (MutTrieB3 _ kids) = MutTrieB3 True kids
trieInsertB3 (c : cs) (MutTrieB3 term kids) =
  MutTrieB3 term (Map.alter go c kids)
  where
    go Nothing = Just (trieInsertB3 cs (MutTrieB3 False Map.empty))
    go (Just k) = Just (trieInsertB3 cs k)

-- | Match a name against the trie: 'True' when a stored prefix is a
-- prefix of the name. Agrees with @any (`isPrefixOf` name)@ over the
-- same prefix list.
trieMatchB3 :: MutTrieB3 -> String -> Bool
trieMatchB3 (MutTrieB3 term _) [] = term
trieMatchB3 (MutTrieB3 term kids) (c : cs) =
  term || case Map.lookup c kids of
    Nothing -> False
    Just k -> trieMatchB3 k cs

-- | Mutable-reference prefix list (same spellings as 'isMutRefPrimop').
mutPrefixesB3 :: [String]
mutPrefixesB3 =
  [ "newMutVar", "readMutVar", "writeMutVar", "sameMutVar"
  , "casMutVar", "atomicModifyMutVar"
  , "newMVar", "readMVar", "writeMVar", "sameMVar", "takeMVar", "putMVar", "tryTakeMVar", "tryPutMVar"
  , "newTVar", "readTVar", "writeTVar", "sameTVar", "readTVarIO"
  , "newByteArray", "readByteArray", "writeByteArray", "indexByteArray"
  , "sizeofByteArray", "getSizeofMutableByteArray", "sameMutableByteArray"
  , "newMutableByteArray", "readMutableByteArray", "writeMutableByteArray"
  , "indexMutableByteArray", "sizeofMutableByteArray"
  , "freezeByteArray", "unsafeFreezeByteArray", "thawByteArray", "unsafeThawByteArray"
  , "cloneArray", "cloneSmallArray", "cloneMutableArray", "cloneSmallMutableArray"
  , "newArray", "readArray", "writeArray", "indexArray", "sizeofArray"
  , "newSmallArray", "readSmallArray", "writeSmallArray", "indexSmallArray", "sizeofSmallArray"
  , "newMutBox", "readMutBox", "writeMutBox", "sameMutBox"
  , "newWeak", "mkWeak", "deRefWeak", "addCFinalizerToWeak"
  , "newStablePtr", "deRefStablePtr", "freeStablePtr"
  , "makeStableName", "eqStableName", "stableNameToInt"
  , "newPinnedByteArray", "newAlignedPinnedByteArray", "isPinnedByteArray"
  , "byteArrayContents", "isMutableByteArrayPinned"
  , "copyByteArray", "copyMutableByteArray", "setByteArray", "fillByteArray"
  , "copyAddrToByteArray", "copyByteArrayToAddr"
  ]

-- | The trie over 'mutPrefixesB3', built once.
mutTrieB3 :: MutTrieB3
mutTrieB3 = foldr trieInsertB3 (MutTrieB3 False Map.empty) mutPrefixesB3

-- | Exact mutable-reference names (same spellings as 'isMutRefPrimop').
mutExactSetB3 :: Set.Set String
mutExactSetB3 = Set.fromList
  [ "sameArray", "sameSmallArray", "sameMutableArray", "sameSmallMutableArray"
  , "sizeofMutableArray", "sizeofMutableSmallArray"
  , "unsafeFreezeArray", "unsafeFreezeSmallArray", "unsafeThawArray", "unsafeThawSmallArray"
  ]

-- | Indexed mutable-reference test. Agrees with 'isMutRefPrimop'.
isMutRefPrimopB3 :: String -> Bool
isMutRefPrimopB3 name =
  Set.member name mutExactSetB3 || trieMatchB3 mutTrieB3 name

-- | Resolve all bodies to one instruction stream, threading the PC
-- and the handler-site counter. Identical output to 'resolveBodies';
-- the outer per-block concatenation is a difference list instead of
-- re-traversing the prefix (@instrs ++ tailInstrs ++ go rest ...@).
resolveBodiesB3 :: [(BlockId, [Asm], BlockEnd)] -> (BlockId -> Int)
               -> Map.Map BlockId Int -> Int -> [Instr]
resolveBodiesB3 bodies pcOf switchPos nPrim = go bodies 0 0 id
  where
    jm = jumpThreadMap bodies
    go [] _ _ dl = dl []
    go ((bid, asm, end) : rest) pc hk dl =
      let (instrs, hkAfter) = resolveAsmsB3 bid asm pc hk
          pcAfter = pc + length instrs
          tailInstrs = resolveEndB3 asm end pcAfter
      in go rest (pcAfter + length tailInstrs) hkAfter
           (dl . (instrs ++) . (tailInstrs ++))
    resolveAsmsB3 bid asm pc hk = goAsm asm pc hk
      where
        goAsm [] _ hkAcc = ([], hkAcc)
        goAsm (a : rest) pcCur hkAcc =
          let (instr, hkNext) = resolveAsm1B3 bid a pcCur hkAcc
              (restInstrs, hkFinal) = goAsm rest (pcCur + 1) hkNext
          in (instr : restInstrs, hkFinal)
    resolveAsm1B3 bid a pcCur hkAcc = case a of
      AI i -> (i, hkAcc)
      ABreak _ -> (Break, hkAcc)
      AJmp t -> (Jmp (pcOf (threadJump jm t) - (pcCur + 1)), hkAcc)
      ABrCond test r t -> (BrCond test r (pcOf (threadJump jm t) - (pcCur + 1)), hkAcc)
      ASwitch _scrut -> case Map.lookup bid switchPos of
        Just k -> (Switch (fromIntegral k), hkAcc)
        Nothing -> error "MstgToBcoV2: switch node outside switch block"
      APushHandler _ -> (Prim (fromIntegral (nPrim + hkAcc)), hkAcc + 1)
    resolveEndB3 asm end pcAfter = case end of
      EndFall next
        | pcOf next == pcAfter -> []
        | otherwise -> error "MstgToBcoV2: non-adjacent fallthrough"
      EndJmp t -> [Jmp (pcOf (threadJump jm t) - (pcAfter + 1))]
      EndSwitch scrut _ _ -> case reverse asm of
        (ASwitch scrutLast : _) | scrutLast == scrut -> []
        _ -> error "MstgToBcoV2: switch block must end with ASwitch"
      EndStop -> []
      EndDead -> []

-- | Ordered result slots for a shape, allocating fresh window slots.
-- Identical output to 'dstSlotsFor'; slots cons onto reversed
-- accumulators instead of snoc-appending (@ws ++ [s]@).
dstSlotsForB3 :: ResultShape -> Cg (FunSlots, [ResultSlot])
dstSlotsForB3 (ResultShape comps) = go comps [] [] []
  where
    go [] ws rs acc = pure (FunSlots (reverse ws) (reverse rs), reverse acc)
    go (c : rest) ws rs acc = case c of
      ResCompW _ -> do
        s <- freshW
        go rest (s : ws) rs (ResW (RegW (fromIntegral s)) : acc)
      ResCompR _ -> do
        s <- freshR
        go rest ws (s : rs) (ResR (RegR (fromIntegral s)) : acc)

-- | Capture set of a nested worker or thunk. Identical output to
-- 'captureIdents'; the sibling group is a 'Set.Set' instead of a
-- per-entry @notElem@ scan.
captureIdentsB3 :: Env -> [MstgIdent] -> MstgIdent -> [MstgIdent]
captureIdentsB3 env siblings self =
  [ ident
  | (ident, (_, vi)) <- Map.toList env
  , ident /= self
  , not (Set.member ident sibSet)
  , capturableB3 vi
  ]
  where
    sibSet = Set.fromList siblings
    capturableB3 (VIValue {}) = True
    capturableB3 (VIFun {}) = True
    capturableB3 (VIThunk {}) = True
    capturableB3 _ = False

-- | Erase GHC breakpoint statics plus the metadata family that
-- mentions them. Identical output to 'eraseTrModule'; the fixpoint
-- closes over a reverse dependency index ('closeSeedB3') and tests
-- membership in a 'Set.Set' instead of re-scanning erasure lists.
eraseTrModuleB3 :: [MstgItem] -> [MstgItem]
eraseTrModuleB3 items = concatMap (erase erased) items
  where
    allBinds = [(b, rhs) | MBindGroup _ bs <- items, MstgBind b rhs <- bs]
    seed = Set.fromList
      [binderIdent b | (b, _) <- allBinds, isTrMB3 (binderIdent b)]
    erased = closeSeedB3 allBinds seed
    erase dead (MBindGroup rec bs) =
      case filter (not . (`Set.member` dead) . binderIdent . bindBinderB3) bs of
        [] -> []
        kept -> [MBindGroup rec kept]
    erase dead (MStringItem b _) | Set.member (binderIdent b) dead = []
    erase _ item = [item]
    bindBinderB3 (MstgBind b _) = b
    isTrMB3 ident = "$trModule" `isPrefixOf` miName ident

-- | Close the erasure seed: every binder whose right-hand side
-- mentions an erased binder is erased too. Worklist over the reverse
-- dependency index, so each binder and each use-edge is processed
-- once (@O((V+E) log V)@ instead of a quadratic rescan per round).
closeSeedB3 :: [(MstgBinder, MstgRhs)] -> Set.Set MstgIdent -> Set.Set MstgIdent
closeSeedB3 allBinds seed = bfs seed (Seq.fromList (Set.toList seed))
  where
    uses :: Map.Map MstgIdent [MstgIdent]
    uses = Map.fromListWith (++)
      [(dep, [binderIdent b]) | (b, rhs) <- allBinds, dep <- Set.toList (freeVarsRhsSet rhs)]
    bfs dead queue = case Seq.viewl queue of
      Seq.EmptyL -> dead
      x Seq.:< xs ->
        let fresh =
              [ u
              | u <- Map.findWithDefault [] x uses
              , not (Set.member u dead)
              ]
            deadNext = foldr Set.insert dead fresh
        in bfs deadNext (xs Seq.>< Seq.fromList fresh)
