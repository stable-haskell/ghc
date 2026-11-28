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
import Arm32Regs

-- | Run all passes to fixpoint (bounded: at most 5 rounds).
peephole :: [Instr] -> [Instr]
peephole = go (5 :: Int)
  where
    go 0 is = is
    go n is =
      let is' = dropDupCmp (mergeLdSt (dropMovId is))
      in if is' == is then is else go (n - 1) is'

-- | Eliminate identity moves (@mov rX, rX@ and VFP self-moves).
dropMovId :: [Instr] -> [Instr]
dropMovId = filter (not . isMovId)
  where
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
  where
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
  | isSameCmp a b = a : dropDupCmp rest
  | otherwise = a : dropDupCmp (b : rest)
  where
    isSameCmp x y = case (x, y) of
      (ICmp _ r1 o1, ICmp _ r2 o2) -> r1 == r2 && o1 == o2
      _ -> False
