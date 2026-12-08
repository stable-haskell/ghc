-- SPDX-License-Identifier: Apache-2.0
-- | Phase 5: peephole optimizer (redundant-move elimination, adjacent
-- ldr\/str merging into ldm\/stm, duplicate-cmp fusion).
module Arm32Peephole
  ( peephole
  , dropMovId
  , mergeLdSt
  , dropDupCmp
  ) where

import Arm32Cond (Cond (..))
import Arm32Instr
-- 'MemAddr'/'MW_Word'/'OpReg' used below resolve through 'Arm32Instr'
-- (explicit re-export); a direct 'Arm32Regs' import is redundant and
-- trips -Wunused-imports under -Wall -Werror.

-- | Run all passes to fixpoint (bounded: at most 5 rounds).
--
-- See Note [B3 Arm32 NCG Perf].
peephole :: [Instr] -> [Instr]
peephole = go (5 :: Int)
  where
    go 0 is = is
    go n is =
      let is' = peepholeStep is
      in if is' == is then is else go (n - 1) is'

-- | One fused optimizer round: a single left-to-right traversal applying
-- the 'dropMovId', 'mergeLdSt' and 'dropDupCmp' rules together.
--
-- Note [B3 Arm32 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- The pre-B3 round traversed the stream three times (once per rule)
-- plus a full-list '(==)' comparison per round. This fused step applies
-- all three rules in one strict pass with a bounded lookahead that skips
-- runs of 'isMovId'-droppable moves: merging (or cmp-fusing) across such
-- a run replicates exactly what the old pipeline observed after its
-- 'dropMovId' sweep, because every skipped instruction was dropped by
-- that sweep anyway. The fixpoint driver above is unchanged (same bound,
-- same equality stop), so the converged output is byte-identical while
-- each round pays one traversal instead of three plus two intermediate
-- lists. The three exported passes keep their historical definitions
-- (rebuilt on the shared predicates below) as the differential oracle.
peepholeStep :: [Instr] -> [Instr]
peepholeStep [] = []
peepholeStep [i]
  | isMovId i = []
  | otherwise = [i]
peepholeStep (a : b : rest)
  | isMovId a = peepholeStep (b : rest)
  | otherwise = case skipMovIds (b : rest) of
      (c : rest')
        | Just m <- mergePair a c -> m : peepholeStep rest'
        | sameCmp a c -> a : peepholeStep rest'
      -- The skipped stream is an unbounded '[Instr]': the no-merge
      -- fallthrough names its binding instead of discarding it.
      _other -> a : peepholeStep (b : rest)
  where
    -- Split off the leading run of moves the old 'dropMovId' sweep
    -- would have removed before 'mergeLdSt'\/'dropDupCmp' ran.
    skipMovIds :: [Instr] -> [Instr]
    skipMovIds [] = []
    skipMovIds (i : is)
      | isMovId i = skipMovIds is
      | otherwise = i : is

-- | Eliminate identity moves (@mov rX, rX@ and VFP self-moves).
dropMovId :: [Instr] -> [Instr]
dropMovId = filter (not . isMovId)

-- | Identity-move predicate shared by 'dropMovId' and 'peepholeStep'.
--
-- 'Instr' is matched per-head: only self-moves are identity, and every
-- other head explicitly is not, so a new instruction form cannot
-- silently become droppable.
isMovId :: Instr -> Bool
isMovId i = case i of
  IMov _ _ d (OpReg s) -> d == s
  -- A move of an immediate or shifted value always changes the
  -- destination register: named per-'Operand2' head, never defaulted.
  IMov _ _ _ (OpImm _) -> False
  IMov _ _ _ (OpShift _ _) -> False
  IVmovDD _ d a -> d == a
  IVmovSS _ d a -> d == a
  IAdd _ _ _ _ _ -> False
  IAdc _ _ _ _ _ -> False
  ISub _ _ _ _ _ -> False
  ISbc _ _ _ _ _ -> False
  IRsb _ _ _ _ _ -> False
  IRsc _ _ _ _ _ -> False
  IAnd _ _ _ _ _ -> False
  IOrr _ _ _ _ _ -> False
  IEor _ _ _ _ _ -> False
  IBic _ _ _ _ _ -> False
  IMvn _ _ _ _ -> False
  IMovw _ _ -> False
  IMovt _ _ -> False
  IMovwSym _ _ _ -> False
  IMovtSym _ _ _ -> False
  ICmp _ _ _ -> False
  ICmn _ _ _ -> False
  ITst _ _ _ -> False
  ITeq _ _ _ -> False
  IMul _ _ _ _ _ -> False
  IMla _ _ _ _ _ _ -> False
  IMls _ _ _ _ _ -> False
  IUmull _ _ _ _ _ _ -> False
  ISmull _ _ _ _ _ _ -> False
  IUmlal _ _ _ _ _ _ -> False
  ISdiv _ _ _ _ -> False
  IUdiv _ _ _ _ -> False
  IClz _ _ _ -> False
  IRbit _ _ _ -> False
  IRev _ _ _ -> False
  IRev16 _ _ _ -> False
  IUxtb _ _ _ -> False
  IUxth _ _ _ -> False
  ISxtb _ _ _ -> False
  ISxth _ _ _ -> False
  IUbfx _ _ _ _ _ -> False
  ISbfx _ _ _ _ _ -> False
  IBfi _ _ _ _ _ -> False
  ILdr _ _ _ _ -> False
  IStr _ _ _ _ -> False
  ILdrd _ _ _ _ -> False
  IStrd _ _ _ _ -> False
  ILdm _ _ -> False
  IStm _ _ -> False
  IPld _ -> False
  IB _ _ -> False
  IBl _ -> False
  IBlxReg _ -> False
  IBxReg _ -> False
  ILdrex _ _ _ _ -> False
  IStrex _ _ _ _ _ -> False
  ILdrexd _ _ _ _ -> False
  IStrexd _ _ _ _ _ -> False
  IClrex -> False
  IDmb -> False
  IVldr _ _ _ _ -> False
  IVstr _ _ _ _ -> False
  IVldrS _ _ _ _ -> False
  IVstrS _ _ _ _ -> False
  IVadd _ _ _ _ _ -> False
  IVsub _ _ _ _ _ -> False
  IVmul _ _ _ _ _ -> False
  IVdiv _ _ _ _ _ -> False
  IVneg _ _ _ _ -> False
  IVabs _ _ _ _ -> False
  IVsqrt _ _ _ _ -> False
  IVcmp _ _ _ _ -> False
  IVcmpe _ _ _ _ -> False
  IVmrs -> False
  IVcvt _ _ _ _ _ -> False
  IVcvtSI _ _ _ _ -> False
  IVcvtSU _ _ _ _ -> False
  IVcvtIS _ _ _ _ -> False
  IVcvtIU _ _ _ _ -> False
  IVmovCS _ _ _ -> False
  IVmovSC _ _ _ -> False
  IVmovD2C _ _ _ _ -> False
  IVmovC2D _ _ _ _ -> False
  IComment _ -> False
  ILabel _ -> False
  IDirective _ -> False

-- | Merge adjacent same-base word loads\/stores at offsets (0,4) into a
-- single ldm\/stm (base must not be in the transfer list).
mergeLdSt :: [Instr] -> [Instr]
mergeLdSt [] = []
mergeLdSt [i] = [i]
mergeLdSt (a : b : rest) = case mergePair a b of
  Just m -> m : mergeLdSt rest
  Nothing -> a : mergeLdSt (b : rest)

-- | Single-pair merge rule shared by 'mergeLdSt' and 'peepholeStep'.
--
-- The pair is matched by one pattern guard per merge shape, with both
-- sides of each shape naming their heads explicitly. Anything else
-- refuses with 'Nothing' (a missed merge only keeps two instructions,
-- never miscompiles), so the fail-closed default is an explicit
-- 'otherwise' rather than a whole-pattern wildcard: a quadratic
-- per-head enumeration of the pair space would add no decision, since
-- only these two adjacent same-base shapes can ever merge.
mergePair :: Instr -> Instr -> Maybe Instr
mergePair x y
  | ILdr MW_Word C_AL d1 (MemAddr b1 0 _) <- x
  , ILdr MW_Word C_AL d2 (MemAddr b2 4 _) <- y
  , b1 == b2 && b1 /= d1 && b1 /= d2 && d1 /= d2 = Just (ILdm b1 [d1, d2])
  | IStr MW_Word C_AL s1 (MemAddr b1 0 _) <- x
  , IStr MW_Word C_AL s2 (MemAddr b2 4 _) <- y
  , b1 == b2 && b1 /= s1 && b1 /= s2 = Just (IStm b1 [s1, s2])
  | otherwise = Nothing

-- | Drop a @cmp@ immediately repeated with identical operands.
dropDupCmp :: [Instr] -> [Instr]
dropDupCmp [] = []
dropDupCmp [i] = [i]
dropDupCmp (a : b : rest)
  | sameCmp a b = a : dropDupCmp rest
  | otherwise = a : dropDupCmp (b : rest)

-- | Duplicate-compare predicate shared by 'dropDupCmp' and 'peepholeStep'.
--
-- Both sides name the 'ICmp' head they compare; anything else is not
-- a duplicate and refuses with 'False' (a missed fusion only keeps a
-- redundant compare, never miscompiles). Same guard-match argument
-- as 'mergePair': only this shape can ever fuse.
sameCmp :: Instr -> Instr -> Bool
sameCmp x y
  | ICmp _ r1 o1 <- x, ICmp _ r2 o2 <- y = r1 == r2 && o1 == o2
  | otherwise = False
