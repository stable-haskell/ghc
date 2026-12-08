-- SPDX-License-Identifier: Apache-2.0
-- | Phase 2: AAPCS foreign-call marshalling and tail jumps.
module Arm32CodeGenCall
  ( ArgTy (..)
  , ArgLoc (..)
  , CallSrc (..)
  , CallArg (..)
  , CallRes (..)
  , assignArgs
  , parallelGprMoves
  , genTailJump
  , genForeignCall
  ) where

import Data.Bits (setBit, testBit)
import qualified Data.Foldable as Foldable
import qualified Data.Sequence as Seq
import Data.Word (Word32)

import Arm32Config (FloatMode (..))
import Arm32Cond (Cond (..))
import Arm32Instr
import Arm32Regs

-- | Foreign argument classification.
data ArgTy
  = AInt
  | ALong -- ^ 64-bit integer (even\/odd pair or 8-aligned stack)
  | AFloat
  | ADouble
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Where an argument is delivered.
data ArgLoc
  = InGpr !Gpr
  | InGprPair !Gpr !Gpr
  | InS !SReg
  | InD !DReg
  | OnStack !Int -- ^ byte offset from sp
  deriving (Eq, Ord, Show)

-- | Where an argument value comes from.
data CallSrc
  = SrcGpr !Gpr
  | SrcPair !Gpr !Gpr
  | SrcS !SReg
  | SrcD !DReg
  deriving (Eq, Ord, Show)

-- | One marshalled argument.
data CallArg = CallArg
  { caTy :: !ArgTy
  , caSrc :: !CallSrc
  } deriving (Eq, Ord, Show)

-- | Where the result goes.
data CallRes
  = ResVoid
  | ResGpr !Gpr
  | ResPair !Gpr !Gpr
  | ResS !SReg
  | ResD !DReg
  deriving (Eq, Ord, Show)

-- | AAPCS assignment. Core regs r0-r3 then stack (kept 8-aligned at the
-- call); 64-bit values take an even\/odd pair (skipping an odd register)
-- or 8-aligned stack slots. Under HARD, floats back-fill s0-s15\/d0-d7;
-- under SOFTFP\/SOFT they follow the integer rules with vmov marshalling.
-- Note [B3 Arm32 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- B3 single-pass optimisation slice: VFP occupancy used to be a 16-cell
-- @[Bool]@ probed with 'drop'-and-match ('slotFree') and updated with
-- 'take'\/'drop'\/@(++)@ splices per allocated register (O(16) work and
-- allocation per probe). It is now one strict 'Word32' bitmask (bit @s@
-- set = S-register @s@ occupied); probes are single bit tests and
-- updates single bit sets, all O(1). Allocation order (lowest free S,
-- lowest free even\/odd D pair) and GPR\/stack fallback are unchanged,
-- so 'assignArgs' returns byte-identical assignments.
--
-- Note [Fail-closed VFP occupancy indexing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Occupancy is one strict 'Word32' threaded from @0@; probes test only
-- bits 0..15 and updates set only bits 0..15, so every index is in
-- range on the reachable path by construction. Allocation falls back
-- to GPR\/stack when the mask is full instead of crashing.
assignArgs :: FloatMode -> [ArgTy] -> [ArgLoc]
assignArgs mode tys = go tys 0 0 (0 :: Word32)
  where
    go :: [ArgTy] -> Int -> Int -> Word32 -> [ArgLoc]
    go [] _ _ _ = []
    go (t : ts) ng ns used = case t of
      AInt -> intArg 4 ts ng ns used
      ALong -> longArg ts ng ns used
      AFloat
        | mode == FPHard ->
            case firstFreeS used of
              Just (s, used') -> InS (SReg s) : go ts ng ns used'
              Nothing -> intArg 4 ts ng ns used
        | otherwise -> intArg 4 ts ng ns used
      ADouble
        | mode == FPHard ->
            case firstFreeD used of
              Just (d, used') -> InD (DReg d) : go ts ng ns used'
              Nothing -> longArg ts ng ns used
        | otherwise -> longArg ts ng ns used
    intArg n ts ng ns used
      | ng < 4 = InGpr (Gpr ng) : go ts (ng + 1) ns used
      | otherwise =
          let off = align ns 4
          in OnStack off : go ts ng (off + n) used
    longArg ts ng ns used =
      let ng' = if odd ng then ng + 1 else ng
      in if ng' <= 2
         then InGprPair (Gpr ng') (Gpr (ng' + 1)) : go ts (ng' + 2) ns used
         else let off = align ns 8
              in OnStack off : go ts ng (off + 8) used
    align x a = ((x + a - 1) `div` a) * a
    -- Bit @s@ set means S-register @s@ is occupied.
    slotFree :: Word32 -> Int -> Bool
    slotFree used s = not (testBit used s)
    firstFreeS used = case [s | s <- [0 .. 15], slotFree used s] of
      (s : _) -> Just (s, setBit used s)
      [] -> Nothing
    firstFreeD used =
      case [d | d <- [0 .. 7], slotFree used (2 * d) && slotFree used (2 * d + 1)] of
        (d : _) -> Just (d, setBit (setBit used (2 * d)) (2 * d + 1))
        [] -> Nothing

-- | Haskell tail jump vs foreign tail jump. Non-Haskell targets go through
-- @movw\/movt ip@ + @bx ip@ so no JUMP24->Thumb linker veneer is needed.
genTailJump :: Bool -> String -> [Instr]
genTailJump isHaskell label
  | isHaskell = [IB C_AL label]
  | otherwise =
      [ IMovwSym regIp label RK_MOVW_ABS_NC
      , IMovtSym regIp label RK_MOVT_ABS
      , IBxReg regIp
      ]

-- | Emit a parallel GPR assignment @[(dst, src)]@ without clobbering any
-- @src@ still read by a remaining move, breaking cycles through 'regIp' (@r12@).
--
-- See Note [B3 Arm32 NCG Perf]: the pre-B3 loop rebuilt the pending
-- list with @before ++ after@ per emitted move and appended each
-- cycle-breaking epilogue with a trailing @(++)@ (O(n^2) on the move
-- count). The pending queue is now a 'Seq' (order-preserving
-- 'breakl'\/'><' split, O(log n) per step) and cycle epilogues
-- accumulate in a difference tail, so the whole assignment is a single
-- pass. Emission order -- and hence the moved words -- is unchanged.
parallelGprMoves :: [(Gpr, Gpr)] -> [Instr]
parallelGprMoves raw = go (Seq.fromList [(d, s) | (d, s) <- raw, d /= s]) []
  where
    go :: Seq.Seq (Gpr, Gpr) -> [Instr] -> [Instr]
    go pending epis = case Seq.viewl pending of
      Seq.EmptyL -> epis
      (d0, s0) Seq.:< rest ->
        let srcs = map snd (Foldable.toList pending)
            (before, after0) = Seq.breakl (\(d, _) -> d `notElem` srcs) pending
        in case Seq.viewl after0 of
             (d, s) Seq.:< after ->
               IMov False C_AL d (OpReg s) : go (before Seq.>< after) epis
             Seq.EmptyL ->
               IMov False C_AL regIp (OpReg s0)
                 : go (fmap (\(d', s') -> (d', if s' == s0 then regIp else s')) rest)
                      (IMov False C_AL d0 (OpReg regIp) : epis)

-- | Full foreign call: stack spills first (reading caller regs intact),
-- then cycle-safe parallel GPR marshalling, VFP marshalling, @bl@, and result move.
genForeignCall :: FloatMode -> String -> [CallArg] -> CallRes -> [Instr]
genForeignCall mode sym args res =
  -- See Note [B3 Arm32 NCG Perf]: the pre-B3 body traversed the
  -- marshalled pair list twice ('concatMap' per move class) and joined
  -- four segments with a left-nested @(++)@ chain. This version folds
  -- the pair list once into both move classes and associates the join
  -- to the right, in a single pass with unchanged order.
  let paired = zip args (assignArgs mode (map caTy args))
      (gprPairs, otherMoves) = foldr collect ([], []) paired
      collect pr (gs, os) = (extractGprMoves pr ++ gs, nonGprMove pr ++ os)
  in otherMoves
       ++ (parallelGprMoves gprPairs
          ++ ([IBl sym]
             ++ moveRes))
  where
    extractGprMoves (CallArg _ (SrcGpr r), InGpr d) = [(d, r)]
    extractGprMoves (CallArg _ (SrcPair lo hi), InGprPair d0 d1) = [(d0, lo), (d1, hi)]
    extractGprMoves _ = []

    nonGprMove (CallArg ty src, loc) = case (ty, src, loc) of
      (_, SrcGpr _, InGpr _) -> []
      (_, SrcPair _ _, InGprPair _ _) -> []
      (_, SrcS s, InS d)
        | s == d -> []
        | otherwise -> [IVmovSS C_AL d s]
      (_, SrcD d, InD e)
        | d == e -> []
        | otherwise -> [IVmovDD C_AL e d]
      -- SOFTFP\/SOFT float marshalling through core registers.
      (AFloat, SrcS s, InGpr d) -> [IVmovSC C_AL d s]
      (ADouble, SrcD d, InGprPair d0 d1) ->
        [IVmovD2C C_AL d0 d1 d]
      -- Stack spill of an argument.
      (_, SrcGpr r, OnStack off) -> [IStr MW_Word C_AL r (MemAddr regSpC off MW_Word)]
      (_, SrcPair lo hi, OnStack off) ->
        [ IStr MW_Word C_AL lo (MemAddr regSpC off MW_Word)
        , IStr MW_Word C_AL hi (MemAddr regSpC (off + 4) MW_Word)
        ]
      (_, SrcS s, OnStack off) -> [IVstrS C_AL s regSpC off]
      (_, SrcD d, OnStack off) -> [IVstr C_AL d regSpC off]
      -- Every remaining ('CallSrc' x 'ArgLoc') pair fails closed
      -- per pair-head: the ten supported rows above stay put, and a
      -- new source or location re-opens this match instead of
      -- silently becoming a comment-shaped no-op.
      (_, SrcGpr _, InGprPair _ _) -> [IComment ("unsupported arg move " ++ show ty)]
      (_, SrcGpr _, InS _) -> [IComment ("unsupported arg move " ++ show ty)]
      (_, SrcGpr _, InD _) -> [IComment ("unsupported arg move " ++ show ty)]
      (_, SrcPair _ _, InGpr _) -> [IComment ("unsupported arg move " ++ show ty)]
      (_, SrcPair _ _, InS _) -> [IComment ("unsupported arg move " ++ show ty)]
      (_, SrcPair _ _, InD _) -> [IComment ("unsupported arg move " ++ show ty)]
      (_, SrcS _, InGpr _) -> [IComment ("unsupported arg move " ++ show ty)]
      (_, SrcS _, InGprPair _ _) -> [IComment ("unsupported arg move " ++ show ty)]
      (_, SrcS _, InD _) -> [IComment ("unsupported arg move " ++ show ty)]
      (_, SrcD _, InGpr _) -> [IComment ("unsupported arg move " ++ show ty)]
      (_, SrcD _, InGprPair _ _) -> [IComment ("unsupported arg move " ++ show ty)]
      (_, SrcD _, InS _) -> [IComment ("unsupported arg move " ++ show ty)]
    moveRes = case res of
      ResVoid -> []
      ResGpr r
        | r == Gpr 0 -> []
        | otherwise -> [IMov False C_AL r (OpReg (Gpr 0))]
      ResPair lo hi ->
        parallelGprMoves [(lo, Gpr 0), (hi, Gpr 1)]
      ResS s
        | s == SReg 0 && mode == FPHard -> []
        | mode == FPHard -> [IVmovSS C_AL s (SReg 0)]
        | otherwise -> [IVmovCS C_AL s (Gpr 0)]
      ResD d
        | d == DReg 0 && mode == FPHard -> []
        | mode == FPHard -> [IVmovDD C_AL d (DReg 0)]
        | otherwise -> [IVmovC2D C_AL d (Gpr 0) (Gpr 1)]
