-- SPDX-License-Identifier: Apache-2.0
-- | Phase 1: linear-scan register allocator over GPR and D-register files.
module Arm32LinearRegAlloc
  ( VReg (..)
  , PhysReg (..)
  , LiveRange (..)
  , AllocConfig (..)
  , defaultAllocConfig
  , AllocResult (..)
  , allocRegs
  ) where

import Data.List (sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import qualified Data.Set as Set

import Arm32Regs

-- | Virtual register: integer (GPR class) or double (D-register class).
-- A 'Float' vreg is assigned a whole D-register and lives in its even
-- S half, avoiding S\/D aliasing in the allocator.
data VReg
  = VInt !Int
  | VDbl !Int
  deriving (Eq, Ord, Show)

-- | Physical assignment target.
data PhysReg
  = PReg !Gpr
  | PDReg !DReg
  deriving (Eq, Ord, Show)

-- | Half-open live interval [start, end).
data LiveRange = LiveRange
  { lrVReg :: !VReg
  , lrStart :: !Int
  , lrEnd :: !Int
  } deriving (Eq, Ord, Show)

-- | Allocator configuration: free pools plus spill slot granularity.
data AllocConfig = AllocConfig
  { acGprs :: ![Gpr]
  , acDRegs :: ![DReg]
  , acSlotBytes :: !Int -- ^ spill slot size (8: every slot holds a pair\/double)
  } deriving (Eq, Ord, Show)

-- | Default config: r0-r3 (+lr when audited), D-pool by FPU width.
-- D31 is reserved as the FP convert scratch (see CodeGenFloat).
defaultAllocConfig :: Bool -> Bool -> AllocConfig
defaultAllocConfig withLr isD32 = AllocConfig
  { acGprs = freeGprs withLr
  , acDRegs = map DReg (filter (/= 31) (freeDRegs isD32))
  , acSlotBytes = 8
  }

-- | Allocation result: assignment per vreg ('Left' = spill slot index) and
-- total spill area in bytes.
data AllocResult = AllocResult
  { arAssign :: ![(VReg, Either Int PhysReg)]
  , arSpillBytes :: !Int
  } deriving (Eq, Ord, Show)

-- | Linear scan with furthest-end spilling. Intervals are assigned in order
-- of start position; when a class pool is exhausted, the live interval
-- (active or incoming) with the furthest end spills to a fresh slot.
--
-- Note [B3 Arm32 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- The pre-B3 scan resolved each interval's end with a linear 'endOf'
-- walk over the whole range list (O(n) per interval, O(n^2) total) and
-- tested pool occupancy with 'notElem' over a list (O(K) per interval).
-- This version hoists all ends into one strict 'Map' in a single pass
-- and tracks occupancy with a 'Set', so the whole scan is
-- O(n log n). Assignment order, tie-breaking (first maximum end wins)
-- and spill-slot numbering are unchanged: 'activeAt' still walks the
-- already-decided assignments in order, and 'spillFurthest' still picks
-- the first live candidate attaining the maximum end.
allocRegs :: AllocConfig -> [LiveRange] -> AllocResult
allocRegs cfg ranges = AllocResult (reverse assigns) (slots * acSlotBytes cfg)
  where
    ordered = sortBy (comparing lrStart) ranges
    -- Single-pass end table: first occurrence in 'ranges' order wins,
    -- matching the old linear 'endOf' (which returned the first match).
    ends :: Map VReg Int
    ends = foldr (\(LiveRange v _ e) m -> Map.insert v e m) Map.empty ranges
    (assigns, slots) = scanAll ([], 0) ordered
    -- Strict left-to-right scan over the ordered intervals: the
    -- accumulator is forced at every step, exactly the evaluation order
    -- and result of a strict left fold, spelled as total explicit
    -- recursion so the module stays warning-clean back to GHC 9.8.
    scanAll :: ([(VReg, Either Int PhysReg)], Int) -> [LiveRange] -> ([(VReg, Either Int PhysReg)], Int)
    scanAll acc [] = acc
    scanAll acc (r : rs) =
      let acc' = step acc r
      in acc' `seq` scanAll acc' rs
    step :: ([(VReg, Either Int PhysReg)], Int) -> LiveRange -> ([(VReg, Either Int PhysReg)], Int)
    step (done, nSlots) lr =
      let live = [(v, e, p) | (v, e, p) <- activeAt done lr, e > lrStart lr]
          used = Set.fromList [p | (_, _, Just p) <- live]
          free = filter (`Set.notMember` used) (poolOf (lrVReg lr))
      in case free of
        (p : _) -> ((lrVReg lr, Right p) : done, nSlots)
        [] -> spillFurthest done nSlots live lr
    -- Active assignments overlapping this point, with their ends.
    activeAt :: [(VReg, Either Int PhysReg)] -> LiveRange -> [(VReg, Int, Maybe PhysReg)]
    activeAt done lr =
      [ (v, e, toPhys a)
      | (v, a) <- done
      , Just e <- [Map.lookup v ends]
      , e > lrStart lr
      ]
    toPhys :: Either Int PhysReg -> Maybe PhysReg
    toPhys a = case a of
      Right p -> Just p
      Left _ -> Nothing
    poolOf :: VReg -> [PhysReg]
    poolOf v = case v of
      VInt _ -> map PReg (acGprs cfg)
      VDbl _ -> map PDReg (acDRegs cfg)
    spillFurthest :: [(VReg, Either Int PhysReg)] -> Int -> [(VReg, Int, Maybe PhysReg)] -> LiveRange -> ([(VReg, Either Int PhysReg)], Int)
    spillFurthest done nSlots live lr =
      let candidates = [(v, e) | (v, e, Just _) <- live] ++ [(lrVReg lr, lrEnd lr)]
          -- Total maximum: 'candidates' always carries the incoming
          -- interval, so '[]' is unreachable and fails closed instead
          -- of inheriting 'maximum's partiality.
          maximumEnd [] = error "allocRegs: empty spill candidates (unreachable)"
          maximumEnd (e : es) = maxEndStrict e es
          -- Total strict maximum over a non-empty end list: the running
          -- maximum is forced at every step, identical to a strict left
          -- fold, spelled as explicit recursion for GHC 9.8 compat.
          maxEndStrict :: Int -> [Int] -> Int
          maxEndStrict acc [] = acc
          maxEndStrict acc (x : xs) =
            let acc' = max acc x
            in acc' `seq` maxEndStrict acc' xs
          furthest = maximumEnd (map snd candidates)
      in if lrEnd lr >= furthest
         then ((lrVReg lr, Left nSlots) : done, nSlots + 1)
         else case [v | (v, e, Just _) <- live, e == furthest] of
           (v : _) ->
             let done' = map (\(v', a) -> if v' == v then (v', Left nSlots) else (v', a)) done
                 freed = case [p | (v', _, Just p) <- live, v' == v] of
                   (p : _) -> p
                   [] -> error "allocRegs: spilled interval has no register"
             in ((lrVReg lr, Right freed) : filter (\(v', _) -> v' /= lrVReg lr) done', nSlots + 1)
           [] -> ((lrVReg lr, Left nSlots) : done, nSlots + 1)
