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
      _ -> a : peepholeStep (b : rest)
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
isMovId :: Instr -> Bool
isMovId i = case i of
  IMov _ _ d (OpReg s) -> d == s
  IVmovDD _ d a -> d == a
  IVmovSS _ d a -> d == a
  _ -> False

-- | Merge adjacent same-base word loads\/stores at offsets (0,4) into a
-- single ldm\/stm (base must not be in the transfer list).
mergeLdSt :: [Instr] -> [Instr]
mergeLdSt [] = []
mergeLdSt [i] = [i]
mergeLdSt (a : b : rest) = case mergePair a b of
  Just m -> m : mergeLdSt rest
  Nothing -> a : mergeLdSt (b : rest)

-- | Single-pair merge rule shared by 'mergeLdSt' and 'peepholeStep'.
mergePair :: Instr -> Instr -> Maybe Instr
mergePair x y = case (x, y) of
  (ILdr MW_Word C_AL d1 (MemAddr b1 0 _), ILdr MW_Word C_AL d2 (MemAddr b2 4 _))
    | b1 == b2 && b1 /= d1 && b1 /= d2 && d1 /= d2 -> Just (ILdm b1 [d1, d2])
  (IStr MW_Word C_AL s1 (MemAddr b1 0 _), IStr MW_Word C_AL s2 (MemAddr b2 4 _))
    | b1 == b2 && b1 /= s1 && b1 /= s2 -> Just (IStm b1 [s1, s2])
  _ -> Nothing

-- | Drop a @cmp@ immediately repeated with identical operands.
dropDupCmp :: [Instr] -> [Instr]
dropDupCmp [] = []
dropDupCmp [i] = [i]
dropDupCmp (a : b : rest)
  | sameCmp a b = a : dropDupCmp rest
  | otherwise = a : dropDupCmp (b : rest)

-- | Duplicate-compare predicate shared by 'dropDupCmp' and 'peepholeStep'.
sameCmp :: Instr -> Instr -> Bool
sameCmp x y = case (x, y) of
  (ICmp _ r1 o1, ICmp _ r2 o2) -> r1 == r2 && o1 == o2
  _ -> False
