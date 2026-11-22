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
import Data.Ord (comparing)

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
allocRegs :: AllocConfig -> [LiveRange] -> AllocResult
allocRegs cfg ranges = AllocResult (reverse assigns) (slots * acSlotBytes cfg)
  where
    ordered = sortBy (comparing lrStart) ranges
    (assigns, slots) = foldl step ([], 0) ordered
    step :: ([(VReg, Either Int PhysReg)], Int) -> LiveRange -> ([(VReg, Either Int PhysReg)], Int)
    step (done, nSlots) lr =
      let live = [(v, e, p) | (v, e, p) <- activeAt done lr, e > lrStart lr]
          used = [p | (_, _, Just p) <- live]
          free = filter (`notElem` used) (poolOf (lrVReg lr))
      in case free of
        (p : _) -> ((lrVReg lr, Right p) : done, nSlots)
        [] -> spillFurthest done nSlots live lr
    -- Active assignments overlapping this point, with their ends.
    activeAt :: [(VReg, Either Int PhysReg)] -> LiveRange -> [(VReg, Int, Maybe PhysReg)]
    activeAt done lr =
      [ (v, e, toPhys a)
      | (v, a) <- done
      , Just e <- [endOf v]
      , e > lrStart lr
      ]
    endOf :: VReg -> Maybe Int
    endOf v = case [lrEnd r | r <- ranges, lrVReg r == v] of
      (e : _) -> Just e
      [] -> Nothing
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
          furthest = maximum (map snd candidates)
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
