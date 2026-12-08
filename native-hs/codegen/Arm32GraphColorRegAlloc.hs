{-# OPTIONS_GHC -Wall -Werror #-}
{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Phase 2 (Lane C): Chaitin-Briggs\/George-Briggs iterated coalescing
-- allocator over 'Arm32Instr'.
--
-- Virtual registers are encoded directly in the instruction stream:
-- 'Gpr' numbers >= 16, 'DReg' numbers >= 32 and 'SReg' numbers >= 32
-- denote temporaries; lower numbers are precolored machine registers.
-- The allocator runs a CFG with backward liveness fixed-point,
-- interference with a MOV\/VMOV move worklist, George\/Briggs
-- coalescing, a degree-normalized spill-cost heuristic and spill-slot
-- assignment, exposing spill\/move counts for differential comparison
-- against the linear allocator.
--
-- Note [B3 Arm32 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- B3 single-pass optimisation slice: one fused 'useDef'\/'moveTemps'
-- annotation pass feeds node collection, move collection and edge
-- insertion (see 'buildInterference'); the move-related test uses
-- 'Set.disjoint' with no intermediate list (see 'moveRelated'); the
-- Briggs census stops at K (see 'coalesceOk'); use\/def segments are
-- right-associated (see 'useDef', 'callExtra'). Allocation decisions,
-- worklist order and spill costs are unchanged.
module Arm32GraphColorRegAlloc
  ( GraphConfig (..)
  , defaultGraphConfig
  , graphConfigFromTarget
  , graphKGr
  , graphKFp
  , gprPool
  , fpPool
  , GVReg (..)
  , GraphAllocResult (..)
  , allocateGraph
  , triviallyColorable
  , graphLint
  , graphSpillAddr
  , graphSpillLoad
  , graphSpillStore
  , graphConfigErrors
  , graphSpillSlotErrors
  , graphSpillAddrChecked
  , graphSpillLoadChecked
  , graphSpillStoreChecked
  , graphPoolAbiErrors
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.List (sortBy)
import Data.Maybe (mapMaybe)
import Data.Ord (comparing)

import Arm32Cond (Cond (..))
import Arm32Config (ArmTarget (..))
import Arm32Instr
  ( FpReg (..)
  , Instr (..)
  , amodeMem
  , instrReadsGpr
  , instrWritesGpr
  , isControlFlow
  )
import Arm32Regs
  ( DReg (..)
  , Gpr (..)
  , MemAddr (..)
  , MemWidth (..)
  , Operand2 (..)
  , SReg (..)
  , freeDRegs
  , freeGprs
  , regIp
  , regLr
  , regPc
  , regSpC
  , stgDReserved
  )

-- ---------------------------------------------------------------------------
-- Configuration and virtual registers.
-- ---------------------------------------------------------------------------

-- | Allocator configuration. 'gcUseLr' gates r14 membership in the GPR
-- pool (the Phase-0 audit); 'gcDRegs' is 0 (FPSoft), 16 (D16) or 32
-- (D32); 'gcSlotBytes' is the spill-slot granularity (8: every slot
-- holds a pair\/double, matching the linear allocator).
data GraphConfig = GraphConfig
  { gcUseLr :: !Bool
  , gcDRegs :: !Int
  , gcSlotBytes :: !Int
  } deriving (Eq, Ord, Show)

-- | Normalised configuration: D-register counts below 16 mean no FPU,
-- 16..31 mean D16, 32 and above mean D32; non-positive slot sizes fall
-- back to 8 bytes.
defaultGraphConfig :: Bool -> Int -> GraphConfig
defaultGraphConfig useLr dregs = GraphConfig useLr normD 8
  where
    normD
      | dregs >= 32 = 32
      | dregs >= 16 = 16
      | otherwise = 0

-- | Configuration derived from the NCG target view; r14 membership is
-- supplied separately by the caller (Phase-0 audit outcome).
graphConfigFromTarget :: ArmTarget -> Bool -> GraphConfig
graphConfigFromTarget t useLr = defaultGraphConfig useLr (atDRegs t)

-- | Allocatable GPRs: r0-r3 plus r14 when audited. r12 (ip) is never a
-- member: it is the large-offset and veneer scratch and must stay dead
-- across branches and calls.
gprPool :: GraphConfig -> [Gpr]
gprPool cfg = freeGprs (gcUseLr cfg)

-- | Allocatable D-registers: 12 under D16, 28 under D32, none under
-- FPSoft. A single-precision virtual occupies a whole D-register (its
-- even S half), matching the linear allocator convention.
fpPool :: GraphConfig -> [DReg]
fpPool cfg
  | gcDRegs cfg >= 32 = map DReg (freeDRegs True)
  | gcDRegs cfg >= 16 = map DReg (freeDRegs False)
  | otherwise = []

-- | Number of GPR colors: 5 with r14, else 4.
graphKGr :: GraphConfig -> Int
graphKGr cfg = length (gprPool cfg)

-- | Number of FP colors: 28 under D32, 12 under D16, 0 under FPSoft.
graphKFp :: GraphConfig -> Int
graphKFp cfg = length (fpPool cfg)

-- | Virtual register: the key used in allocation results. 'Gpr' numbers
-- >= 16 map to 'GVInt' (@n - 16@), 'DReg' numbers >= 32 to 'GVDbl'
-- (@n - 32@) and 'SReg' numbers >= 32 to 'GVSgl' (@n - 32@).
data GVReg
  = GVInt !Int
  | GVDbl !Int
  | GVSgl !Int
  deriving (Eq, Ord, Show)

-- First GPR number denoting a virtual.
virtGprBase :: Int
virtGprBase = 16

-- First D-register\/S-register number denoting a virtual.
virtDRegBase :: Int
virtDRegBase = 32

virtSRegBase :: Int
virtSRegBase = 32

-- ---------------------------------------------------------------------------
-- Internal temporaries.
-- ---------------------------------------------------------------------------

-- | Flow-graph temporary: virtuals plus precolored machine registers.
-- Physical singles are folded onto their parent double
-- (@s `div` 2@); virtual singles and doubles stay distinct and each
-- receive a whole D-register.
data Temp
  = TVirtG !Int
  | TPhysG !Int
  | TVirtD !Int
  | TVirtS !Int
  | TPhysD !Int
  deriving (Eq, Ord, Show)

isVirtTemp :: Temp -> Bool
isVirtTemp t = case t of
  TVirtG _ -> True
  TVirtD _ -> True
  TVirtS _ -> True
  _ -> False

isGprTemp :: Temp -> Bool
isGprTemp t = case t of
  TVirtG _ -> True
  TPhysG _ -> True
  _ -> False

tempGVReg :: Temp -> Maybe GVReg
tempGVReg t = case t of
  TVirtG i -> Just (GVInt i)
  TVirtD i -> Just (GVDbl i)
  TVirtS i -> Just (GVSgl i)
  _ -> Nothing

gprTemp :: Gpr -> Temp
gprTemp (Gpr n)
  | n >= virtGprBase = TVirtG (n - virtGprBase)
  | otherwise = TPhysG n

dregTemp :: DReg -> Temp
dregTemp (DReg n)
  | n >= virtDRegBase = TVirtD (n - virtDRegBase)
  | otherwise = TPhysD n

sregTemp :: SReg -> Temp
sregTemp (SReg n)
  | n >= virtSRegBase = TVirtS (n - virtSRegBase)
  | otherwise = TPhysD (n `div` 2)

fpTemp :: FpReg -> Temp
fpTemp r = case r of
  FpD d -> dregTemp d
  FpS s -> sregTemp s

-- | A temporary is a graph node when it is virtual or a member of the
-- corresponding allocatable pool. Edges against reserved machine
-- registers (STG pointers, sp, pc, non-pool D-regs) never constrain
-- coloring, so they are projected away at graph build time.
isGraphTemp :: GraphConfig -> Temp -> Bool
isGraphTemp cfg t = case t of
  TVirtG _ -> True
  TVirtD _ -> True
  TVirtS _ -> True
  TPhysG n -> Gpr n `elem` gprPool cfg
  TPhysD n -> DReg n `elem` fpPool cfg

classK :: GraphConfig -> Temp -> Int
classK cfg t
  | isGprTemp t = graphKGr cfg
  | otherwise = graphKFp cfg

-- ---------------------------------------------------------------------------
-- Per-instruction use\/def and moves.
-- ---------------------------------------------------------------------------

-- | FP-class uses and definitions. The GPR halves of cross-class moves
-- are already covered by 'instrReadsGpr'\/'instrWritesGpr'.
fpUseDef :: Instr -> ([Temp], [Temp])
fpUseDef i = case i of
  IVldr _ d _ _ -> ([], [dregTemp d])
  IVstr _ d _ _ -> ([dregTemp d], [])
  IVldrS _ s _ _ -> ([], [sregTemp s])
  IVstrS _ s _ _ -> ([sregTemp s], [])
  IVadd _ _ d a b -> ([fpTemp a, fpTemp b], [fpTemp d])
  IVsub _ _ d a b -> ([fpTemp a, fpTemp b], [fpTemp d])
  IVmul _ _ d a b -> ([fpTemp a, fpTemp b], [fpTemp d])
  IVdiv _ _ d a b -> ([fpTemp a, fpTemp b], [fpTemp d])
  IVneg _ _ d a -> ([fpTemp a], [fpTemp d])
  IVabs _ _ d a -> ([fpTemp a], [fpTemp d])
  IVsqrt _ _ d a -> ([fpTemp a], [fpTemp d])
  IVcmp _ _ a b -> ([fpTemp a, fpTemp b], [])
  IVcmpe _ _ a b -> ([fpTemp a, fpTemp b], [])
  IVmrs -> ([], [])
  IVcvt _ _ _ d s -> ([fpTemp s], [fpTemp d])
  IVcvtSI _ _ d s -> ([sregTemp s], [fpTemp d])
  IVcvtSU _ _ d s -> ([sregTemp s], [fpTemp d])
  IVcvtIS _ _ s d -> ([fpTemp d], [sregTemp s])
  IVcvtIU _ _ s d -> ([fpTemp d], [sregTemp s])
  IVmovCS _ s _ -> ([], [sregTemp s])
  IVmovSC _ _ s -> ([sregTemp s], [])
  IVmovD2C _ _ _ d -> ([dregTemp d], [])
  IVmovC2D _ d _ _ -> ([], [dregTemp d])
  IVmovDD _ d s -> ([dregTemp s], [dregTemp d])
  IVmovSS _ s d -> ([sregTemp d], [sregTemp s])
  _ -> ([], [])

-- | Pool-clobber definitions of a call: the whole allocatable pool is
-- caller-saved (d12-d15 conservatively included), plus the ip scratch
-- the veneer may use. Killing ip here keeps it dead across calls for
-- the '-dasm-lint' invariant.
callExtra :: GraphConfig -> Instr -> ([Temp], [Temp])
callExtra cfg i = case i of
  IBl _ -> ([], poolClobbers)
  IBlxReg _ -> ([], poolClobbers)
  _ -> ([], [])
  where
    poolClobbers =
      map (TPhysG . gprNum) (gprPool cfg)
        ++ (map (TPhysD . dregNum) (fpPool cfg)
           ++ [TPhysG (gprNum regIp)])

-- | Combined use\/def sets over 'Temp'.
--
-- See Note [B3 Arm32 NCG Perf]: the three use (and three def) segments
-- are associated to the right, so each segment list is traversed once
-- instead of re-walking the leading segments per @(++)@ level.
useDef :: GraphConfig -> Instr -> ([Temp], [Temp])
useDef cfg i =
  (gu ++ (fu ++ cu), gd ++ (fd ++ cd))
  where
    gu = map gprTemp (instrReadsGpr i)
    gd = map gprTemp (instrWritesGpr i)
    (fu, fd) = fpUseDef i
    (cu, cd) = callExtra cfg i

-- | Coalesceable reg-reg moves with an always-executed condition (a
-- predicated move may not execute, so merging would be unsound). Both
-- ends must be graph nodes of the same class.
moveTemps :: GraphConfig -> Instr -> Maybe (Temp, Temp)
moveTemps cfg i = case i of
  IMov False C_AL d (OpReg s) -> check (gprTemp d) (gprTemp s)
  IVmovDD C_AL d s -> check (dregTemp d) (dregTemp s)
  IVmovSS C_AL d s -> check (sregTemp d) (sregTemp s)
  _ -> Nothing
  where
    check d s
      | d /= s
      , isGraphTemp cfg d
      , isGraphTemp cfg s
      , isGprTemp d == isGprTemp s = Just (d, s)
      | otherwise = Nothing

-- ---------------------------------------------------------------------------
-- CFG and backward liveness fixed-point.
-- ---------------------------------------------------------------------------

-- | Basic block: global instruction indices plus instructions.
data Block = Block
  { bInstrs :: ![(Int, Instr)]
  } deriving (Eq, Show)

-- | Split into basic blocks. A block ends after any control-flow
-- instruction; a new block starts before every label.
splitBlocks :: [Instr] -> [Block]
splitBlocks is = map Block (reverse final)
  where
    (openBlk, doneBlks) = go ([], []) (zip [0 ..] is)
    go !acc [] = acc
    go !acc ((idx, i) : rest) =
      let !acc2 = step acc (idx, i)
      in go acc2 rest
    final
      | null openBlk = doneBlks
      | otherwise = reverse openBlk : doneBlks
    step (curOpen, curDone) (idx, i) =
      let (open0, done0) = if isLabel i && not (null curOpen)
                           then ([], reverse curOpen : curDone)
                           else (curOpen, curDone)
          open1 = (idx, i) : open0
      in if isControlFlow i
         then ([], reverse open1 : done0)
         else (open1, done0)
    isLabel i = case i of
      ILabel _ -> True
      _ -> False

-- | Successors by block index: conditional branches take the target
-- plus fall-through, unconditional branches take the target only,
-- calls fall through, and indirect jumps\/returns are terminal.
-- HS-CODEGEN-REMAINING-AUDIT-TOTAL-INDEX: block indexing is total.
-- 'blockSuccs'/'livenessFixpoint' walk @zip [0 ..] blocks@ instead of
-- @blocks !! b@, and the last-instruction dispatch matches on
-- @reverse@ instead of the partial 'last', so no guard can drift out
-- of sync with its indexing site.
blockSuccs :: [Block] -> Map.Map Int [Int]
blockSuccs blocks = Map.fromList [(b, succOf b blk) | (b, blk) <- zip [0 ..] blocks]
  where
    labelOf = Map.fromList
      [ (lbl, b)
      | (b, blk) <- zip [0 ..] blocks
      , (_, ILabel lbl) <- take 1 (bInstrs blk)
      ]
    succOf b blk = case reverse (bInstrs blk) of
      [] -> fall b
      (_, li) : _rest -> case li of
        IB c lbl
          | c == C_AL -> maybeToList (Map.lookup lbl labelOf)
          | otherwise -> maybeToList (Map.lookup lbl labelOf) ++ fall b
        IBl _ -> fall b
        IBlxReg _ -> []
        IBxReg _ -> []
        i | isControlFlow i -> []
          | otherwise -> fall b
    fall b
      | b + 1 < length blocks = [b + 1]
      | otherwise = []
    maybeToList m = case m of
      Just x -> [x]
      Nothing -> []

-- | Per-block uses (read before any local definition) and definitions.
blockUseDef :: GraphConfig -> Block -> (Set.Set Temp, Set.Set Temp)
blockUseDef cfg blk = go (Set.empty, Set.empty) (bInstrs blk)
  where
    go !acc [] = acc
    go !acc (x : rest) =
      let !acc2 = step acc x
      in go acc2 rest
    step (uses, defs) (_, i) =
      let (u, d) = useDef cfg i
          uses' = uses `Set.union` (Set.fromList u `Set.difference` defs)
      in (uses', defs `Set.union` Set.fromList d)

-- | Backward liveness fixed-point: @liveIn[b] = use_b U (out_b - def_b)@.
livenessFixpoint
  :: [Block]
  -> Map.Map Int [Int]
  -> (GraphConfig -> Block -> (Set.Set Temp, Set.Set Temp))
  -> GraphConfig
  -> (Map.Map Int (Set.Set Temp), Map.Map Int (Set.Set Temp))
livenessFixpoint blocks succs ud cfg = go initIn initOut
  where
    n = length blocks
    uds = Map.fromList [(b, ud cfg blk) | (b, blk) <- zip [0 ..] blocks]
    initIn = Map.fromList [(b, Set.empty) | b <- [0 .. n - 1]]
    initOut = Map.fromList [(b, Set.empty) | b <- [0 .. n - 1]]
    go liveIn liveOut =
      let (liveIn', liveOut', changed) = goB (liveIn, liveOut, False) [0 .. n - 1]
      in if changed then go liveIn' liveOut' else (liveIn', liveOut')
    goB !acc [] = acc
    goB !acc (b : rest) =
      let !acc2 = step acc b
      in goB acc2 rest
    step (li, lo, ch) b =
      let out = Set.unions [Map.findWithDefault Set.empty s li | s <- Map.findWithDefault [] b succs]
          (uses, defs) = Map.findWithDefault (Set.empty, Set.empty) b uds
          inn = uses `Set.union` (out `Set.difference` defs)
          loOld = Map.findWithDefault Set.empty b lo
          liOld = Map.findWithDefault Set.empty b li
      in ( Map.insert b inn li
         , Map.insert b out lo
         , ch || out /= loOld || inn /= liOld
         )

-- | Per-instruction live-after sets, in instruction order.
liveAfterSets
  :: GraphConfig -> [Instr] -> [Block] -> Map.Map Int (Set.Set Temp) -> [Set.Set Temp]
liveAfterSets cfg _ blocks liveOut = concatMap perBlock (zip [0 ..] blocks)
  where
    perBlock (b, blk) = kesinss
      where
        -- Walking the block backwards while consing yields forward order.
        (_, kesinss) = goK (Map.findWithDefault Set.empty b liveOut, []) (reverse (bInstrs blk))
        goK !acc [] = acc
        goK !acc (x : rest) =
          let !acc2 = step acc x
          in goK acc2 rest
        step (live, acc) (_, i) =
          let (u, d) = useDef cfg i
              live' = (live `Set.difference` Set.fromList d) `Set.union` Set.fromList u
          in (live', live : acc)

-- | Liveness environment shared by the builder, the lint and the
-- trivial-colorability test.
data LiveEnv = LiveEnv
  { leBlocks :: ![Block]
  , leSuccs :: !(Map.Map Int [Int])
  , leLiveIn :: !(Map.Map Int (Set.Set Temp))
  , leLiveOut :: !(Map.Map Int (Set.Set Temp))
  , leAfter :: ![Set.Set Temp]
  } deriving (Eq, Show)

buildLiveEnv :: GraphConfig -> [Instr] -> LiveEnv
buildLiveEnv cfg is =
  let blocks = splitBlocks is
      succs = blockSuccs blocks
      (li, lo) = livenessFixpoint blocks succs blockUseDef cfg
  in LiveEnv blocks succs li lo (liveAfterSets cfg is blocks lo)

-- ---------------------------------------------------------------------------
-- Interference graph with a move worklist.
-- ---------------------------------------------------------------------------

type AdjMap = Map.Map Temp (Set.Set Temp)

-- | Insert a symmetric edge (self-edges dropped).
addEdge :: Temp -> Temp -> AdjMap -> AdjMap
addEdge a b adj
  | a == b = adj
  | otherwise = Map.insertWith Set.union a (Set.singleton b)
      (Map.insertWith Set.union b (Set.singleton a) adj)

-- | Full interference adjacency over graph nodes. Move instructions do
-- not create an edge between their own source and destination; entry
-- live-ins form a clique.
--
-- See Note [B3 Arm32 NCG Perf]: the pre-B3 builder evaluated
-- 'useDef' twice per instruction ('allVirt' plus 'addInstr') and
-- 'moveTemps' twice ('moves' plus 'addInstr'). This version annotates
-- the stream once in a single fused pass and reuses the annotation for
-- all three consumers, so per-instruction decode is O(1) amortised and
-- the whole builder stays O(n log n) in the instruction count.
buildInterference :: GraphConfig -> [Instr] -> LiveEnv -> (AdjMap, [(Temp, Temp)])
buildInterference cfg is env = (adjFinal, moves)
  where
    -- Single fused annotation pass: each instruction is decoded once.
    annotated :: [(Instr, ([Temp], [Temp]), Maybe (Temp, Temp))]
    annotated = [(i, useDef cfg i, moveTemps cfg i) | i <- is]
    moves = goMoves [] annotated
    goMoves !acc [] = acc
    goMoves !acc (a : rest) =
      let !acc2 = collectMoves acc a
      in goMoves acc2 rest
    collectMoves acc (_, _, mv) = case mv of
      Just p -> p : acc
      Nothing -> acc
    -- Every virtual occurring anywhere is a node, even when isolated.
    allVirt = Set.fromList
      [ t
      | (_, (u, d), _) <- annotated
      , t <- u ++ d
      , isVirtTemp t
      ]
    adjSeed = Map.fromSet (const Set.empty) allVirt
    entryLive = case leBlocks env of
      [] -> Set.empty
      _ -> Map.findWithDefault Set.empty 0 (leLiveIn env)
    nodes0 = Set.filter (isGraphTemp cfg) entryLive
    adjEntry = goOuter adjSeed (Set.toList nodes0)
    goOuter !a [] = a
    goOuter !a (t : rest) =
      let !a2 = goInner t a (Set.toList (Set.delete t nodes0))
      in goOuter a2 rest
    goInner _ !b [] = b
    goInner t !b (u : us) =
      let !b2 = addEdge t u b
      in goInner t b2 us
    adjFinal = goAdj adjEntry (zip annotated (leAfter env))
    goAdj !adj [] = adj
    goAdj !adj (x : rest) =
      let !adj2 = addInstr adj x
      in goAdj adj2 rest
    addInstr adj ((_, (_, d), mv), liveAfter) =
      let live = Set.filter (isGraphTemp cfg) liveAfter
      in goD live mv adj d
    goD _ _ !a [] = a
    goD live mv !a (dd : rest) =
      let !a2 = addDef live mv a dd
      in goD live mv a2 rest
    addDef live mv adj dd
      | not (isGraphTemp cfg dd) = adj
      | otherwise =
          let others = case mv of
                Just (dst, src)
                  | dst == dd -> Set.delete src live
                  | otherwise -> live
                Nothing -> live
          in goE dd adj (Set.toList (Set.delete dd others))
    goE _ !a [] = a
    goE dd !a (t : rest) =
      let !a2 = addEdge dd t a
      in goE dd a2 rest

-- | Degree-normalized spill costs: occurrence counts (uses plus defs).
spillCosts :: GraphConfig -> [Instr] -> Map.Map Temp Int
spillCosts cfg is = go Map.empty is
  where
    go !acc [] = acc
    go !acc (i : rest) =
      let !acc2 = step acc i
      in go acc2 rest
    step acc i =
      let (u, d) = useDef cfg i
      in goT acc (u ++ d)
    goT !m [] = m
    goT !m (t : ts) =
      let !m2 = Map.insertWith (+) t 1 m
      in goT m2 ts

-- ---------------------------------------------------------------------------
-- Iterated coalescing (Chaitin-Briggs simplify plus George\/Briggs).
-- ---------------------------------------------------------------------------

-- | Mutable-in-spirit allocator state, threaded functionally.
data GState = GState
  { gAdj :: !AdjMap
  , gDegree :: !(Map.Map Temp Int)
  , gMovesById :: !(Map.Map Int (Temp, Temp))
  , gActive :: !(Set.Set Int)
  , gMoveList :: !(Map.Map Temp (Set.Set Int))
  , gAlias :: !(Map.Map Temp Temp)
  , gSimplify :: ![Temp]
  , gFreeze :: !(Set.Set Temp)
  , gSpillWL :: !(Set.Set Temp)
  , gStack :: ![Temp]
  , gCoalescedN :: !Int
  , gPre :: !(Set.Set Temp)
  }

-- | Follow coalescing aliases to the current representative.
resolve :: GState -> Temp -> Temp
resolve st t = case Map.lookup t (gAlias st) of
  Just u -> resolve st u
  Nothing -> t

-- | Neighbours still in the graph (not on the select stack and not
-- already coalesced away).
adjacent :: GState -> Set.Set Temp -> Temp -> Set.Set Temp
adjacent st removed t =
  Set.difference (Map.findWithDefault Set.empty t (gAdj st)) removed

removedSet :: GState -> Set.Set Temp
removedSet st =
  Set.fromList (gStack st)
    `Set.union` Map.keysSet (gAlias st)

moveRelated :: GState -> Temp -> Bool
moveRelated st t =
  -- See Note [B3 Arm32 NCG Perf]: the pre-B3 test materialised the
  -- move-id set as a list and scanned it with 'any' (O(n) allocation
  -- per query, issued per node during classification). 'disjoint' runs
  -- the same membership test directly on the sets with no intermediate
  -- list.
  not (Set.disjoint (Map.findWithDefault Set.empty t (gMoveList st)) (gActive st))

initState :: GraphConfig -> AdjMap -> [(Temp, Temp)] -> GState
initState cfg adj moves = st0 { gSimplify = sim, gFreeze = frz, gSpillWL = spl }
  where
    allNodes = Set.fromList (Map.keys adj)
    virtNodes = Set.filter isVirtTemp allNodes
    pre = Set.difference allNodes virtNodes
    deg = Map.mapWithKey (\t ns -> if Set.member t pre then maxBound else Set.size ns) adj
    movesById = Map.fromList (zip [0 ..] moves)
    moveList = goML Map.empty (Map.toList movesById)
    goML !m [] = m
    goML !m (x : rest) =
      let !m2 = insertMove m x
      in goML m2 rest
    insertMove m (mid, (a, b)) =
      Map.insertWith Set.union a (Set.singleton mid)
        (Map.insertWith Set.union b (Set.singleton mid) m)
    st0 = GState adj deg movesById (Map.keysSet movesById) moveList
      Map.empty [] Set.empty Set.empty [] 0 pre
    (sim, frz, spl) = goC ([], Set.empty, Set.empty) (Set.toList virtNodes)
    goC !acc [] = acc
    goC !acc (t : rest) =
      let !acc2 = classify acc t
      in goC acc2 rest
    classify (s, f, p) t
      | Map.findWithDefault 0 t deg >= classK cfg t = (s, f, Set.insert t p)
      | moveRelated st0 t = (s, Set.insert t f, p)
      | otherwise = (t : s, f, p)

-- | George test (one end precolored): every neighbour of the virtual
-- end either has low degree or already interferes with the precolored
-- end. Briggs test (both virtual): fewer than K high-degree combined
-- neighbours.
coalesceOk :: GraphConfig -> GState -> Temp -> Temp -> Bool
coalesceOk cfg st a b
  | Set.member a (gPre st) = george b a
  | Set.member b (gPre st) = george a b
  | otherwise = briggs a b
  where
    removed = removedSet st
    george v p = all okT (Set.toList (adjacent st removed v))
      where
        okT t = Map.findWithDefault 0 t (gDegree st) < classK cfg t
          || Set.member t (gPre st)
          || Set.member t (Map.findWithDefault Set.empty p (gAdj st))
    briggs x y =
      let combined = adjacent st removed x `Set.union` adjacent st removed y
          k = classK cfg x
          -- See Note [B3 Arm32 NCG Perf]: the pre-B3 test counted every
          -- high-degree neighbour through a materialised list; only the
          -- verdict "fewer than K" matters, so counting stops at K
          -- ('take k') with identical results and no O(n) census.
      in length (take k (filter (\t -> Map.findWithDefault 0 t (gDegree st) >= k) (Set.toList combined))) < k

-- | Merge @b@ into @a@: union the move lists; every live neighbour
-- of @b@ loses @b@, and gains @a@ only when the edge is new (net
-- degree change of zero in that case, minus one otherwise).
combine :: GraphConfig -> GState -> Temp -> Temp -> GState
combine cfg st a b = fixup (goB st0 adjB)
  where
    mlB = Map.findWithDefault Set.empty b (gMoveList st)
    mlA = Map.findWithDefault Set.empty a (gMoveList st)
    st0 = st { gAlias = Map.insert b a (gAlias st)
             , gMoveList = Map.insert a (mlA `Set.union` mlB) (gMoveList st)
             }
    adjB = Set.toList (adjacent st0 (removedSet st0) b)
    goB !s [] = s
    goB !s (t : ts) =
      let !s2 = addB s t
      in goB s2 ts
    addB s t
      | t == a = s
      | Set.member t (Map.findWithDefault Set.empty a (gAdj s)) = dec t s
      | otherwise = s { gAdj = addEdge t a (gAdj s)
                      , gDegree = bump a (gDegree s) }
    dec t s
      | Set.member t (gPre st) = s
      | otherwise = s { gDegree = Map.adjust (subtract 1) t (gDegree s) }
    bump t m
      | Set.member t (gPre st) = m
      | otherwise = Map.insertWith (+) t 1 m
    -- A frozen node pushed to K or above by the merge goes back to spill.
    fixup s
      | not (Set.member a (gPre st))
      , Set.member a (gFreeze s)
      , Map.findWithDefault 0 a (gDegree s) >= classK cfg a =
          s { gFreeze = Set.delete a (gFreeze s)
            , gSpillWL = Set.insert a (gSpillWL s) }
      | otherwise = s

-- | Decrement a neighbour degree on simplify-pop; a node dropping to
-- K-1 becomes low-degree and leaves the spill worklist.
decrementDegree :: GraphConfig -> GState -> Temp -> GState
decrementDegree cfg st t
  | Set.member t (gPre st) = st
  | otherwise =
      let d = Map.findWithDefault 0 t (gDegree st)
          d' = d - 1
          st1 = st { gDegree = Map.insert t d' (gDegree st) }
      in if d == classK cfg t
         then enableMoves (Set.insert t (adjacent st1 (removedSet st1) t)) st1
         else st1

-- | Move-related neighbours of a freshly low-degree node graduate
-- from spill to freeze\/simplify.
enableMoves :: Set.Set Temp -> GState -> GState
enableMoves nodes st = goE st (Set.toList nodes)
  where
    goE !s [] = s
    goE !s (t : ts) =
      let !s2 = enable s t
      in goE s2 ts
    enable s t
      | not (moveRelated s t) =
          if Set.member t (gSpillWL s)
          then s { gSpillWL = Set.delete t (gSpillWL s)
                 , gSimplify = t : gSimplify s }
          else s
      | otherwise =
          if Set.member t (gSpillWL s)
          then s { gSpillWL = Set.delete t (gSpillWL s)
                 , gFreeze = Set.insert t (gFreeze s) }
          else s

simplifyStep :: GraphConfig -> GState -> GState
simplifyStep cfg st = case gSimplify st of
  [] -> st
  (t : rest) ->
    let st0 = st { gSimplify = rest, gStack = t : gStack st }
        removed = removedSet st0
    in goS st0 (Set.toList (adjacent st0 removed t))
  where
    goS !s [] = s
    goS !s (u : us) =
      let !s2 = decrementDegree cfg s u
      in goS s2 us

-- | Try one active move: already-joined moves count as coalesced;
-- two distinct precolored ends or an existing edge make it
-- constrained; feasible pairs combine (George\/Briggs); an
-- infeasible pair is frozen (dropped without an edge).
coalesceStep :: GraphConfig -> GState -> (GState, Bool)
coalesceStep cfg st = case Set.minView (gActive st) of
  Nothing -> (st, False)
  Just (mid, active') ->
    let stDropped = st { gActive = active' }
        (u0, v0) = Map.findWithDefault (TPhysG 0, TPhysG 0) mid (gMovesById st)
        a = resolve st u0
        b = resolve st v0
    in if a == b
       then (stDropped { gCoalescedN = gCoalescedN st + 1 }, True)
       else if (Set.member a (gPre st) && Set.member b (gPre st))
               || Set.member b (Map.findWithDefault Set.empty a (gAdj st))
            then (stDropped { gAdj = addEdge a b (gAdj st)
                            , gDegree = bumpBoth a b (gDegree st) }, True)
            else tryCombine stDropped a b
  where
    bumpBoth a b m = bumpOne b (bumpOne a m)
    bumpOne t m
      | Set.member t (gPre st) = m
      | otherwise = Map.insertWith (+) t 1 m
    tryCombine s a b
      -- A stale move touches the select stack; it can no longer merge.
      | Set.member a (removedSet s) || Set.member b (removedSet s) = (s, True)
      | otherwise =
          let (x, y) = if Set.member b (gPre s) then (b, a) else (a, b)
          in if coalesceOk cfg s x y
             then ( countSucc (enableMoves (Set.singleton x) (combine cfg s x y))
                  , True
                  )
             else (s, True)
    countSucc s = s { gCoalescedN = gCoalescedN s + 1 }

-- | Abandon coalescing for a frozen node: its moves leave the active
-- set and low-degree neighbours graduate to simplify.
freezeStep :: GraphConfig -> GState -> GState
freezeStep cfg st = case Set.minView (gFreeze st) of
  Nothing -> st
  Just (u, frz') ->
    let st0 = st { gFreeze = frz', gSimplify = u : gSimplify st }
        mids = Map.findWithDefault Set.empty u (gMoveList st0)
        st1 = goF u st0 (Set.toList mids)
    in checkNeighbours st1 u
  where
    goF _ !s [] = s
    goF u !s (mid : ms) =
      let !s2 = freezeMove u s mid
      in goF u s2 ms
    freezeMove u s mid = case Map.lookup mid (gMovesById s) of
      Nothing -> s
      Just (x0, y0) ->
        let x = resolve s x0
            y = resolve s y0
            v = if y == u then x else y
        in if Set.member mid (gActive s)
           then s { gActive = Set.delete mid (gActive s)
                  , gMoveList = Map.adjust (Set.delete mid) v (gMoveList s) }
           else s
    checkNeighbours s u =
      let removed = removedSet s
          ns = Set.toList (adjacent s removed u)
      in goN s ns
    goN !s' [] = s'
    goN !s' (v : vs) =
      let !s2 = if not (moveRelated s' v)
                   && Map.findWithDefault 0 v (gDegree s') < classK cfg v
                   && Set.member v (gFreeze s')
                then s' { gFreeze = Set.delete v (gFreeze s')
                        , gSimplify = v : gSimplify s' }
                else s'
      in goN s2 vs

-- | Optimistic spill selection: the lowest degree-normalized
-- @(uses + defs) \/ degree@ cost leaves the spill worklist for the
-- simplify list; whether it truly spills is decided at select time.
spillStep :: Map.Map Temp Int -> GState -> GState
spillStep costs st
  | Set.null (gSpillWL st) = st
  | otherwise =
      let m = minimumByRatio (Set.toList (gSpillWL st))
      in st { gSpillWL = Set.delete m (gSpillWL st)
            , gSimplify = m : gSimplify st }
  where
    -- Total minimum: 'spillStep' only calls this on a non-empty
    -- worklist (guarded by 'Set.null'), so '[]' is unreachable and
    -- fails closed instead of inheriting 'foldl1's partiality.
    minimumByRatio [] = error "spillStep: empty spill worklist (unreachable)"
    minimumByRatio (x : xs) = goP x xs
    goP !best [] = best
    goP !best (t : ts) =
      let !best2 = pick best t
      in goP best2 ts
    pick best t = if ratio t < ratio best then t else best
    ratio t =
      let c = fromIntegral (Map.findWithDefault 1 t costs) :: Double
          d = fromIntegral (max 1 (Map.findWithDefault 1 t (gDegree st))) :: Double
      in c / d

-- | Main loop: simplify, coalesce, freeze, then optimistic spill.
iterateAlloc :: GraphConfig -> Map.Map Temp Int -> GState -> GState
iterateAlloc cfg costs = go
  where
    go st
      | not (null (gSimplify st)) = go (simplifyStep cfg st)
      | not (Set.null (gActive st)) = case coalesceStep cfg st of
          (st', True) -> go st'
          (st', False) -> go (freezeStep cfg st')
      | not (Set.null (gFreeze st)) = go (freezeStep cfg st)
      | not (Set.null (gSpillWL st)) = go (spillStep costs st)
      | otherwise = st

-- ---------------------------------------------------------------------------
-- Select (color assignment) and results.
-- ---------------------------------------------------------------------------

-- | Allocation result. Virtuals map to a physical register ('Right')
-- or a spill slot index ('Left'); slots are 'gcSlotBytes' wide and
-- shared across classes. Counts support differential comparison
-- against the linear allocator.
data GraphAllocResult = GraphAllocResult
  { garGpr :: ![(Int, Either Int Gpr)]
  , garFpD :: ![(Int, Either Int DReg)]
  , garFpS :: ![(Int, Either Int DReg)]
  , garSpillBytes :: !Int
  , garSpillCount :: !Int
  , garGprSpills :: !Int
  , garFpSpills :: !Int
  , garMoves :: !Int
  , garCoalesced :: !Int
  , garIpClean :: !Bool
  } deriving (Eq, Ord, Show)

-- | Pop the select stack, coloring each virtual with the first pool
-- register avoided by its already-colored neighbours (precolored
-- neighbours contribute their own register). Failure means an actual
-- spill. Coalesced nodes inherit their representative's outcome.
selectColors
  :: GraphConfig -> AdjMap -> GState -> (Map.Map Temp Temp, Set.Set Temp)
selectColors cfg fullAdj st = go (gStack st) Map.empty Set.empty
  where
    poolG = map (TPhysG . gprNum) (gprPool cfg)
    poolF = map (TPhysD . dregNum) (fpPool cfg)
    go [] colors spills = (colors, spills)
    go (t : rest) colors spills =
      let nbrs = Map.findWithDefault Set.empty t fullAdj
          used = Set.fromList (mapMaybe (coloredNeighbor colors) (Set.toList nbrs))
          pool = if isGprTemp t then poolG else poolF
      in case filter (`Set.notMember` used) pool of
        (c : _) -> go rest (Map.insert t c colors) spills
        [] -> go rest colors (Set.insert t spills)
    coloredNeighbor colors n
      | Set.member n (gPre st) = Just n
      | otherwise = Map.lookup (resolve st n) colors

-- | Top-level entry: liveness, interference, iterated coalescing,
-- select, spill-slot assignment.
allocateGraph :: GraphConfig -> [Instr] -> GraphAllocResult
allocateGraph cfg is = GraphAllocResult
  { garGpr = sortBy (comparing fst) gprAssign
  , garFpD = sortBy (comparing fst) fpDAssign
  , garFpS = sortBy (comparing fst) fpSAssign
  , garSpillBytes = (nSlots + extraSlots) * gcSlotBytes cfg
  , garSpillCount = Set.size spills
  , garGprSpills = length [() | t <- Set.toList spills, isGprTemp t]
  , garFpSpills = length [() | t <- Set.toList spills, not (isGprTemp t)]
  , garMoves = length moves
  , garCoalesced = gCoalescedN final
  , garIpClean = null (graphLint is)
  }
  where
    env = buildLiveEnv cfg is
    (adj, moves) = buildInterference cfg is env
    costs = spillCosts cfg is
    final = iterateAlloc cfg costs (initState cfg adj moves)
    (colors, spills) = selectColors cfg adj final
    -- A node coalesced into a precolored root takes that register.
    outcome t
      | Set.member t spills = Nothing
      | otherwise =
          let r = resolve final t
          in if Set.member r (gPre final)
             then Just r
             else case Map.lookup r colors of
               Just c -> Just c
               Nothing -> Map.lookup t colors
    -- A virtual missing from both maps is isolated and uncolored: it
    -- takes the first pool register (or a slot when the pool is empty).
    fallback t
      | isGprTemp t = case poolG0 of
          (c : _) -> Just c
          [] -> Nothing
      | otherwise = case poolF0 of
          (c : _) -> Just c
          [] -> Nothing
    poolG0 = map (TPhysG . gprNum) (gprPool cfg)
    poolF0 = map (TPhysD . dregNum) (fpPool cfg)
    -- Select spills are authoritative: a spilled node always takes a
    -- slot, never the fallback register.
    assign t
      | Set.member t spills = Left (slotOf t)
      | otherwise = case outcome t of
          Just c -> Right c
          Nothing -> case fallback t of
            Just c -> Right c
            Nothing -> Left (slotOf t)
    virtIds = sortBy (comparing snd)
      [ (t, i)
      | t <- Map.keys adj
      , Just g <- [tempGVReg t]
      , i <- [gvId g]
      ]
    gvId g = case g of
      GVInt i -> i
      GVDbl i -> i
      GVSgl i -> i
    spilledIds = sortBy (comparing snd)
      [ (t, i) | (t, i) <- virtIds, Set.member t spills ]
    -- 'slotMap' covers every spilled virtual by construction, so the
    -- 'Nothing' case of 'slotOf' is unreachable. It allocates a fresh
    -- past-the-end slot instead of aliasing slot 0 (the old
    -- 'Map.findWithDefault 0' default silently aliased two spills onto
    -- the same 8 bytes), and 'garSpillBytes' covers the fallback, so
    -- even a future caller bug degrades to one wasted slot, never to
    -- silent spill-slot aliasing.
    slotMap = Map.fromList [(u, s) | (s, (u, _)) <- zip [0 ..] spilledIds]
    slotOf t = case Map.lookup t slotMap of
      Just s -> s
      Nothing -> nSlots
    nSlots = length spilledIds
    extraSlots = length [t | (t, _) <- virtIds, Set.member t spills, Map.notMember t slotMap]
    gprAssign =
      [ (i, fmap gprOf (assign t)) | (t, i) <- virtIds, isGprTemp t ]
    fpDAssign =
      [ (i, fmap dregOf (assign t))
      | (t, i) <- virtIds
      , case t of TVirtD _ -> True; _ -> False
      ]
    fpSAssign =
      [ (i, fmap dregOf (assign t))
      | (t, i) <- virtIds
      , case t of TVirtS _ -> True; _ -> False
      ]
    gprOf c = case c of
      TPhysG n -> Gpr n
      _ -> Gpr 0
    dregOf c = case c of
      TPhysD n -> DReg n
      _ -> DReg 0

-- | Sufficient colorability test: every virtual has fewer
-- color-relevant neighbours than its class K. A 'False' answer does
-- not imply spilling (the iterated allocator may still color).
triviallyColorable :: GraphConfig -> [Instr] -> Bool
triviallyColorable cfg is = all okVirt (Map.toList adj)
  where
    env = buildLiveEnv cfg is
    (adj, _) = buildInterference cfg is env
    okVirt (t, ns)
      | not (isVirtTemp t) = True
      | otherwise = Set.size ns < classK cfg t

-- ---------------------------------------------------------------------------
-- '-dasm-lint' style invariant and spill-slot hooks.
-- ---------------------------------------------------------------------------

-- | Liveness-based ip check: r12 must not be live across any branch,
-- call, indirect jump or block boundary (labels included). Computed
-- from the same backward fixed-point as the allocator, so it catches
-- veneer-clobbered values the syntactic check cannot see.
graphLint :: [Instr] -> [String]
graphLint is = concat (zipWith3 checkOne [0 ..] is (leAfter env0))
  where
    cfg0 = defaultGraphConfig True 32
    env0 = buildLiveEnv cfg0 is
    liveInAt idx = liveInOf (blockOf idx)
    blocks = leBlocks env0
    blockStarts = scanl (+) 0 (map (length . bInstrs) blocks)
    blockOf idx = length (takeWhile (<= idx) blockStarts) - 1
    liveInOf b = Map.findWithDefault Set.empty b (leLiveIn env0)
    ipLive s = Set.member (TPhysG (gprNum regIp)) s
    checkOne idx i liveAfter =
      let boundary = case i of
            ILabel _ -> ipLive (liveInAt idx)
            _ | isControlFlow i -> ipLive liveAfter
              | otherwise -> False
      in if boundary
         then ["ip (r12) live across control flow at instruction " ++ show idx]
         else []

-- | Spill address for a slot: small offsets use direct @[base, #off]@;
-- out-of-range offsets go through ip via 'amodeMem', whose ip
-- definition is immediately consumed by the accompanying access.
graphSpillAddr :: GraphConfig -> Gpr -> Int -> ([Instr], MemAddr)
graphSpillAddr cfg base slot = amodeMem MW_Word base (slot * gcSlotBytes cfg)

-- | Spill load hook: prefix plus @LDR dst, addr@.
graphSpillLoad :: GraphConfig -> Gpr -> Gpr -> Int -> [Instr]
graphSpillLoad cfg base dst slot =
  let (pre, addr) = graphSpillAddr cfg base slot
  in pre ++ [ILdr MW_Word C_AL dst addr]

-- | Spill store hook: prefix plus @STR src, addr@.
graphSpillStore :: GraphConfig -> Gpr -> Gpr -> Int -> [Instr]
graphSpillStore cfg base src slot =
  let (pre, addr) = graphSpillAddr cfg base slot
  in pre ++ [IStr MW_Word C_AL src addr]

-- ---------------------------------------------------------------------------
-- Fail-closed configuration, spill-slot and ABI guards.
-- ---------------------------------------------------------------------------

-- | Configuration errors: a non-positive spill stride makes every spill
-- slot alias (stride 0 folds all slots onto offset 0) or run downhill
-- (negative stride mirrors slots below the spill base), so no spill
-- address built from this configuration can be trusted.
-- 'defaultGraphConfig' always yields stride 8; only a hand-built
-- 'GraphConfig' can trip this guard.
graphConfigErrors :: GraphConfig -> [String]
graphConfigErrors cfg
  | gcSlotBytes cfg <= 0 =
      [ "spill-slot stride (gcSlotBytes) must be positive, got "
        ++ show (gcSlotBytes cfg)
      ]
  | otherwise = []

-- | Spill-slot errors for one slot index: a negative slot addresses
-- memory below the spill base (underflow into whatever the frame base
-- points past, typically another frame's data), and a non-positive
-- stride aliases every slot (see 'graphConfigErrors').
graphSpillSlotErrors :: GraphConfig -> Int -> [String]
graphSpillSlotErrors cfg slot =
  ["spill slot underflow: negative slot " ++ show slot | slot < 0]
    ++ graphConfigErrors cfg

-- | Spill-base errors: the spill sequence materialises large offsets
-- through ip and addresses @[base, #off]@ otherwise, so the base must
-- be the frame base, never an ABI-reserved register. ip (r12) is the
-- sequence's own scratch, the C stack pointer (r13) is not the Haskell
-- frame, and pc (r15) is not addressable as a base.
graphSpillBaseErrors :: Gpr -> [String]
graphSpillBaseErrors base
  | base == regIp =
      ["spill base r12 (ip) clobbers the large-offset scratch"]
  | base == regSpC =
      ["spill base r13 (sp) is not the Haskell frame base"]
  | base == regPc =
      ["spill base r15 (pc) is not addressable as a frame base"]
  | otherwise = []

-- | Checked spill address: refuses slot underflow, degenerate strides
-- and ABI-reserved bases, otherwise exactly 'graphSpillAddr'.
graphSpillAddrChecked :: GraphConfig -> Gpr -> Int -> Either String ([Instr], MemAddr)
graphSpillAddrChecked cfg base slot = case graphSpillSlotErrors cfg slot ++ graphSpillBaseErrors base of
  [] -> Right (graphSpillAddr cfg base slot)
  (e : _) -> Left ("refuse-arm32-graph: " ++ e)

-- | Checked spill load: prefix plus @LDR dst, addr@, refused like
-- 'graphSpillAddrChecked'.
graphSpillLoadChecked :: GraphConfig -> Gpr -> Gpr -> Int -> Either String [Instr]
graphSpillLoadChecked cfg base dst slot = case graphSpillSlotErrors cfg slot ++ graphSpillBaseErrors base of
  [] -> Right (graphSpillLoad cfg base dst slot)
  (e : _) -> Left ("refuse-arm32-graph: " ++ e)

-- | Checked spill store: prefix plus @STR src, addr@, refused like
-- 'graphSpillAddrChecked'.
graphSpillStoreChecked :: GraphConfig -> Gpr -> Gpr -> Int -> Either String [Instr]
graphSpillStoreChecked cfg base src slot = case graphSpillSlotErrors cfg slot ++ graphSpillBaseErrors base of
  [] -> Right (graphSpillStore cfg base src slot)
  (e : _) -> Left ("refuse-arm32-graph: " ++ e)

-- | Allocatable-pool ABI errors: the GPR pool must never contain the
-- large-offset scratch (r12), the C stack pointer (r13) or the program
-- counter (r15); the link register (r14) joins only once the Phase-0
-- audit seats it ('gcUseLr'). The FP pool must avoid the STG-reserved
-- D-registers ('stgDReserved', d8..d11). 'gprPool'\/'fpPool' derive
-- these sets from the configuration, so a clean configuration reports
-- no errors; the guard pins the invariant against future pool edits.
graphPoolAbiErrors :: GraphConfig -> [String]
graphPoolAbiErrors cfg =
  ["ip (r12) in GPR pool clobbers the large-offset scratch" | regIp `elem` gprPool cfg]
    ++ ["C stack pointer (r13) in GPR pool" | regSpC `elem` gprPool cfg]
    ++ ["pc (r15) in GPR pool" | regPc `elem` gprPool cfg]
    ++ ["lr (r14) in GPR pool without the Phase-0 audit (gcUseLr)" | regLr `elem` gprPool cfg, not (gcUseLr cfg)]
    ++ ["STG-reserved D-register d" ++ show n ++ " in FP pool" | n <- map dregNum (fpPool cfg), n `elem` stgDReserved]
