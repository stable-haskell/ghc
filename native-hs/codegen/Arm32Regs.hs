-- SPDX-License-Identifier: Apache-2.0
-- | ARMv7-A registers: STG register map, operand\/addressing modes.
module Arm32Regs
  ( Gpr (..)
  , DReg (..)
  , SReg (..)
  , regBase, regSp, regHp, regR1, regR2, regR3, regR4, regSpLim
  , regIp, regSpC, regLr, regPc
  , freeGprs
  , freeGprsAudited
  , freeDRegs
  , stgDReserved
  , Shift (..)
  , Operand2 (..)
  , MemWidth (..)
  , MemAddr (..)
  , amodeRange
  , needsIpForOffset
  ) where

import Data.Word (Word32)

import Arm32LrAudit (LrAuditVerdict, lrMayAllocate)

-- | General-purpose register r0..r15.
newtype Gpr = Gpr { gprNum :: Int } deriving (Eq, Ord, Show)

-- | VFP double-precision register d0..d31.
newtype DReg = DReg { dregNum :: Int } deriving (Eq, Ord, Show)

-- | VFP single-precision register s0..s31.
newtype SReg = SReg { sregNum :: Int } deriving (Eq, Ord, Show)

-- STG register map (rts-headers/include/stg/MachRegs/arm32.h).
regBase, regSp, regHp, regR1, regR2, regR3, regR4, regSpLim :: Gpr
regBase = Gpr 4
regSp = Gpr 5
regHp = Gpr 6
regR1 = Gpr 7
regR2 = Gpr 8
regR3 = Gpr 9
regR4 = Gpr 10
regSpLim = Gpr 11

-- | Codegen scratch (reserved, asserted dead across jumps under -dasm-lint).
regIp :: Gpr
regIp = Gpr 12

-- | C stack pointer.
regSpC :: Gpr
regSpC = Gpr 13

-- | Link register: free between calls after the Phase-0 audit.
regLr :: Gpr
regLr = Gpr 14

-- | Program counter.
regPc :: Gpr
regPc = Gpr 15

-- | Allocatable GPRs. @lr@ joins once the caller confirms the RTS audit.
freeGprs :: Bool -> [Gpr]
freeGprs withLr = map Gpr ([0, 1, 2, 3] ++ if withLr then [14] else [])

-- | Phase-0 (Lane B) wiring: @lr@ (r14) joins the caller-saved pool as the
-- 5th GPR exactly when the RTS @lr@ audit permits it. 'LrSafeToAllocate'
-- yields @r0-r3@ plus @r14@; 'LrUnsafe' yields @r0-r3@ alone, so pre-audit
-- callers are unaffected.
freeGprsAudited :: LrAuditVerdict -> [Gpr]
freeGprsAudited = freeGprs . lrMayAllocate

-- | STG-reserved D-registers: F1..F4 live in s16..s19, D1..D2 in d10..d11,
-- i.e. d8..d11 are never allocated.
stgDReserved :: [Int]
stgDReserved = [8, 9, 10, 11]

-- Note [B3 Arch Elf Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 replaces quadratic list scans in the Arm32\/Rv64\/Ppc64\/
-- S390x\/X86_64 ELF and direct-compiler driver modules with strict
-- indexed structures and single-pass folds, keeping every emitted byte
-- and every refusal diagnostic identical:
--
-- * @(++)@-accumulation becomes difference lists or @Builder@
--   single-pass framing;
-- * @nub@\/@elem@\/per-symbol @lookup@ scans become strict @Map@\/@Set@
--   indexes built once per emission;
-- * repeated section\/reloc traversals become one strict fold producing
--   every accumulator together.
--
-- Determinism is untouched: indexes only accelerate lookups, never
-- reorder output. In this module 'freeDRegs' constructs its range
-- directly in one pass: the emitted ranges (@0..7@, @12..15@, @16..31@)
-- are disjoint from 'stgDReserved' (@8..11@) by construction, so the old
-- per-element @notElem@ filter was a no-op scan. See Note
-- [B3 Arch Elf Perf].

-- | Allocatable D-register numbers. D32 gives d0..d7,d12..d31;
-- D16 gives d0..d7,d12..d15. The ranges avoid 'stgDReserved' (@8..11@)
-- by construction, so no filtering pass is needed.
-- See Note [B3 Arch Elf Perf].
freeDRegs :: Bool -> [Int]
freeDRegs isD32 = [0 .. 7] ++ [12 .. 15] ++ if isD32 then [16 .. 31] else []

-- | Barrel-shifter operation on Operand2.
data Shift
  = ShiftLsl Int -- ^ Logical shift left by immediate
  | ShiftLsr Int -- ^ Logical shift right by immediate
  | ShiftAsr Int -- ^ Arithmetic shift right by immediate
  | ShiftRor Int -- ^ Rotate right by immediate
  | ShiftLslReg Gpr -- ^ Shift left by register (low byte)
  | ShiftLsrReg Gpr -- ^ Logical shift right by register (low byte)
  | ShiftAsrReg Gpr -- ^ Arithmetic shift right by register (low byte)
  deriving (Eq, Ord, Show)

-- | Second operand of a data-processing instruction.
data Operand2
  = OpImm Word32 -- ^ Modified immediate (checked by Imm encoder at emit)
  | OpReg Gpr -- ^ Plain register
  | OpShift Gpr Shift -- ^ Shifted register
  deriving (Eq, Ord, Show)

-- | Memory access width.
data MemWidth
  = MW_Word -- ^ 32-bit word
  | MW_Byte -- ^ Unsigned byte
  | MW_Half -- ^ Unsigned halfword
  | MW_SByte -- ^ Signed byte
  | MW_SHalf -- ^ Signed halfword
  | MW_Double -- ^ 64-bit (LDRD\/STRD)
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Immediate-offset addressing mode: base register plus byte offset.
data MemAddr = MemAddr
  { memBase :: !Gpr
  , memOff :: !Int
  , memWidth :: !MemWidth
  } deriving (Eq, Ord, Show)

-- | @(lo, hi)@ inclusive immediate-offset range for a width.
amodeRange :: MemWidth -> (Int, Int)
amodeRange w = case w of
  MW_Word -> (-4095, 4095)
  MW_Byte -> (-4095, 4095)
  MW_Half -> (-255, 255)
  MW_SByte -> (-255, 255)
  MW_SHalf -> (-255, 255)
  MW_Double -> (-255, 255)

-- | 'True' iff the offset is out of range and must go through ip.
needsIpForOffset :: MemWidth -> Int -> Bool
needsIpForOffset w off = let (lo, hi) = amodeRange w in off < lo || off > hi
