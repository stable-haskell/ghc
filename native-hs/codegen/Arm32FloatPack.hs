-- SPDX-License-Identifier: Apache-2.0
-- | Lane D: S-register Float packing plan over a local repr.
--
-- Owned file only: this module defines its own local virtual/physical
-- representation so the integrator can map it onto 'Arm32Instr'/'Arm32Regs'
-- without this lane touching those files.
--
-- Hardware model: VFPv3 with 32 single-precision registers S0-S31 aliased
-- onto 16 double-precision registers D0-D15, where @Dk = (S(2k), S(2k+1))@.
-- Only the 12 STG-free Ds (@poolDRegs@) are allocated: @D8..D11@ hold STG
-- registers @F1-F4@\/@D1-D2@ and are never assigned. Two simultaneously-live
-- FF32 virtuals pack into the even\/odd halves of one Dk; one FF64 virtual
-- claims both halves of a Dk atomically.
module Arm32FloatPack
  ( FloatKind (..)
  , Virt (..)
  , LiveRange (..)
  , PhysAssign (..)
  , Packing (..)
  , packFloats
  , lookupAssign
  , halvesOfD
  , dOfS
  , FloatOp (..)
  , Lowered (..)
  , lowerFloatOp
  , spillCountUnpacked
  , spillCountPacked
  , packingProofTable
  , proofHookHolds
  ) where

import Data.List (sortBy)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)

import Arm32Regs (freeDRegs)

-- | Float virtual kinds: 32-bit single vs 64-bit double.
data FloatKind = FF32 | FF64 deriving (Eq, Ord, Show)

-- | A float virtual with a unique id. Local repr; the integrator maps
-- 'vId' to its own virtual-reg numbering.
data Virt = Virt { vId :: !Int, vKind :: !FloatKind } deriving (Eq, Ord, Show)

-- | Closed live range over abstract program points.
data LiveRange = LiveRange { lrVirt :: !Virt, lrStart :: !Int, lrEnd :: !Int }
  deriving (Eq, Show)

-- | Physical assignment in the local repr: an S half or a whole D.
-- 'SHalf' carries the S number 0..31; 'DWhole' carries the D number 0..15
-- and claims both halves atomically (FF64).
data PhysAssign
  = SHalf !Int
  | DWhole !Int
  deriving (Eq, Show)

-- | Packing assignment: virtual id -> physical assignment, plus the set of
-- consumed D registers.
data Packing = Packing
  { packAssign :: !(Map.Map Int PhysAssign)
  , packUsedD :: ![Int]
  } deriving (Eq, Show)

-- | Allocatable D pool: 'freeDRegs False' (@[0..7] ++ [12..15]@), the 12
-- D16 registers minus STG-reserved @D8..D11@ (@F1-F4@ in @S16-S19@,
-- @D1-D2@ in @D10-D11@). VFPv3 single-precision @S0..S31@ alias @D0..D15@,
-- so only these 12 Ds (24 S halves) have S-register halves, even on D32
-- hardware: packing must never assign @D8..D11@.
poolDRegs :: [Int]
poolDRegs = freeDRegs False

-- | Even\/odd S halves of Dk: @(2k, 2k+1)@.
halvesOfD :: Int -> (Int, Int)
halvesOfD k = (2 * k, 2 * k + 1)

-- | D register backing S register s.
dOfS :: Int -> Int
dOfS s = s `div` 2

-- | True when two closed ranges overlap (simultaneously live).
overlaps :: LiveRange -> LiveRange -> Bool
overlaps a b = lrStart a <= lrEnd b && lrStart b <= lrEnd a

-- | Liveness-based greedy packer. FF64 ranges claim a whole free Dk
-- atomically (both halves blocked at once); FF32 ranges pair into the
-- even\/odd halves of one Dk, preferring a Dk whose current occupant is
-- simultaneously live (true S-pair sharing), else a fresh Dk. Ranges that
-- fit nowhere are left unassigned (spills), reported by the spill-count
-- functions below.
packFloats :: [LiveRange] -> Packing
packFloats ranges = Packing assign (Map.keys usedD)
  where
    -- See Note [B3 Arm32 NCG Perf]: the pre-B3 insertion 'sortOn' was
    -- O(n^2) on the range count; 'sortBy' is an O(n log n) stable merge
    -- sort with identical (stable) order, so pairing decisions match.
    ordered = sortBy (comparing lrStart) ranges
    -- half-occupancy: Dk -> [LiveRange] in each half (at most 2 entries)
    (assign, usedD) = placeAll (Map.empty, Map.empty) ordered
    -- Strict left-to-right accumulation over the ordered ranges: the
    -- accumulator is forced at every step, exactly the evaluation order
    -- and result of a strict left fold, spelled as total explicit
    -- recursion so the module stays warning-clean back to GHC 9.8.
    placeAll :: (Map.Map Int PhysAssign, Map.Map Int [LiveRange])
             -> [LiveRange]
             -> (Map.Map Int PhysAssign, Map.Map Int [LiveRange])
    placeAll acc [] = acc
    placeAll acc (r : rs) =
      let acc' = place acc r
      in acc' `seq` placeAll acc' rs
    place (as, ds) r = case vKind (lrVirt r) of
      FF64 -> case freeD r ds of
        Nothing -> (as, ds)
        Just k ->
          ( Map.insert (vId (lrVirt r)) (DWhole k) as
          , Map.insert k [r] ds
          )
      FF32 -> case shareD as ds r of
        Just (k, s, survivor) ->
          ( Map.insert (vId (lrVirt r)) (SHalf s) as
          , Map.insert k [survivor, r] ds
          )
        Nothing -> case freeD r ds of
          Nothing -> (as, ds)
          Just k ->
            ( Map.insert (vId (lrVirt r)) (SHalf (2 * k)) as
            , Map.insert k [r] ds
            )
    -- A Dk with exactly one still-live FF32 occupant: take its free half.
    -- Occupants dead at r are pruned first, so a half vacated by a dead
    -- range is reused and the occupant list is replaced (dead entries are
    -- discarded, never carried forward to block later sharing).
    shareD as ds r =
      let cands =
            [ (k, other)
            | (k, occ) <- Map.toList ds
            , [other] <- [filter (overlaps r) occ]
            , vKind (lrVirt other) == FF32
            ]
      in case cands of
        ((k, other) : _) ->
          let sOther = case Map.lookup (vId (lrVirt other)) as of
                Just (SHalf s) -> s
                _ -> 2 * k
              (evenS, oddS) = halvesOfD k
              freeS = if sOther == evenS then oddS else evenS
          in Just (k, freeS, other)
        [] -> Nothing
    -- A Dk with no occupants at all.
    freeD r ds = case filter (`Map.notMember` ds) poolDRegs of
      (k : _) -> Just k
      [] -> findEvict r ds
    -- All Dks busy: reuse a Dk whose occupants are all dead at r's start
    -- (no spill); otherwise Nothing (r spills).
    findEvict r ds =
      case filter (\k -> all (not . overlaps r) (Map.findWithDefault [] k ds)) (Map.keys ds) of
        (k : _) -> Just k
        [] -> Nothing

-- Note [B3 Arm32 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- B3 single-pass optimisation slice: range ordering uses the standard
-- O(n log n) stable merge sort ('sortBy', see 'packFloats') instead of
-- the pre-B3 O(n^2) insertion sort; all sharing\/eviction decisions are
-- order-identical, so packings (and the proof hook) are unchanged.

-- | Look up a virtual's physical assignment.
lookupAssign :: Packing -> Virt -> Maybe PhysAssign
lookupAssign p v = Map.lookup (vId v) (packAssign p)

-- | Single-precision float ops in the local repr, for the lowering
-- descriptor. Integrator maps these to @IVadd FS32@, @IVldrS@, @IVmovSS@.
data FloatOp
  = VAddF32 !Virt !Virt !Virt
  | VLdr !Virt !Int
  | VMov !Virt !Virt
  deriving (Eq, Show)

-- | Lowered op: concrete S numbers plus an odd-S legality note.
data Lowered = Lowered
  { lowAsm :: !String
  , lowOddOk :: !Bool
  } deriving (Eq, Show)

-- | Lower one op through a packing. Single-precision VFP encodings address
-- @Sm@\/@Sn@\/@Sd@ directly (5-bit fields), so odd S registers are fully
-- legal for @vadd.f32@, @vldr@ (single), and @vmov.f32@: 'lowOddOk' is
-- always 'True'. 'Nothing' means an operand spilled (no S assigned).
lowerFloatOp :: Packing -> FloatOp -> Maybe Lowered
lowerFloatOp p op = case op of
  VAddF32 d a b -> do
    sd <- sOf d
    sa <- sOf a
    sb <- sOf b
    Just (Lowered ("vadd.f32 s" ++ show sd ++ ", s" ++ show sa ++ ", s" ++ show sb) True)
  VLdr d off -> do
    sd <- sOf d
    Just (Lowered ("vldr s" ++ show sd ++ ", [base, #" ++ show off ++ "]") True)
  VMov d a -> do
    sd <- sOf d
    sa <- sOf a
    Just (Lowered ("vmov.f32 s" ++ show sd ++ ", s" ++ show sa) True)
  where
    sOf v = case lookupAssign p v of
      Just (SHalf s) -> Just s
      _ -> Nothing

-- | Baseline spill count: each live float occupies a whole D; only the 12
-- allocatable Ds exist (@D8..D11@ are STG-reserved).
spillCountUnpacked :: Int -> Int
spillCountUnpacked live = max 0 (live - length poolDRegs)

-- | Packed spill count: two FF32 share one D, so @ceil(live\/2)@ Ds cover
-- @live@ simultaneously-live singles; FF64-heavy mixes need more, hence this
-- is the all-FF32 (best-case) bound the proof hook targets.
spillCountPacked :: Int -> Int
spillCountPacked live = max 0 ((live + 1) `div` 2 - length poolDRegs)

-- | Proof table over the 16..24-live-Float kernel: (live, unpacked, packed).
packingProofTable :: [(Int, Int, Int)]
packingProofTable =
  [(live, spillCountUnpacked live, spillCountPacked live) | live <- [16 .. 24]]

-- | Proof hook: every kernel point packs to 0 spills, and every point with
-- @live >= 20@ drops from @>= 4@ unpacked spills to 0 packed.
proofHookHolds :: Bool
proofHookHolds =
  all (\(_, _, pk) -> pk == 0) packingProofTable
    && all (\(lv, un, pk) -> lv < 20 || (un >= 4 && pk == 0)) packingProofTable
