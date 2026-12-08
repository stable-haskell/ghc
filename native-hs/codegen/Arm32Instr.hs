-- SPDX-License-Identifier: Apache-2.0
-- | Phase 1: A32 instruction ADT, register usage, and @-dasm-lint@ checks.
module Arm32Instr
  ( RelocKind (..)
  , FpSize (..)
  , FpReg (..)
  , AtomicWidth (..)
  , Operand2 (..)
  , MemWidth (..)
  , MemAddr (..)
  , Instr (..)
  , isControlFlow
  , isCallOrJump
  , instrReadsGpr
  , instrWritesGpr
  , lintIpUsage
  , matConst
  , amodeMem
  ) where

import Data.Bits (complement)
import Data.Word (Word16, Word32)

import Arm32Cond (Cond (..))
import Arm32Imm (ArithSwitch (..), pickArithSwitch, splitMovwt)
import Arm32Regs

-- | ELF32 ARM relocation kinds emitted by the NCG.
data RelocKind
  = RK_ABS32 -- ^ R_ARM_ABS32: @(S + A)@
  | RK_REL32 -- ^ R_ARM_REL32: @((S + A) - P)@
  | RK_CALL -- ^ R_ARM_CALL: @((S + A) - P)@, BL->BLX rewrite for Thumb
  | RK_JUMP24 -- ^ R_ARM_JUMP24: @((S + A) - P)@, veneer for Thumb
  | RK_MOVW_ABS_NC -- ^ R_ARM_MOVW_ABS_NC: @(S + A)@, SIGNED 16-bit addend
  | RK_MOVT_ABS -- ^ R_ARM_MOVT_ABS: @((S + A) >> 16)@, SIGNED 16-bit addend
  | RK_MOVW_PREL_NC -- ^ R_ARM_MOVW_PREL_NC: @((S + A) - P)@, SIGNED addend
  | RK_MOVT_PREL -- ^ R_ARM_MOVT_PREL: @(((S + A) - P) >> 16)@, SIGNED addend
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | VFP operand size.
data FpSize
  = FS32
  | FS64
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | A VFP register of either precision.
data FpReg
  = FpS !SReg
  | FpD !DReg
  deriving (Eq, Ord, Show)

-- | Width of an exclusive access.
data AtomicWidth
  = AW_Word
  | AW_Half
  | AW_Byte
  | AW_Double
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | A32 instruction set covered by the NCG (spec: Instruction set (Instr)).
data Instr
  -- Data processing: S flag, condition, dst, src1, operand2.
  = IAdd !Bool !Cond !Gpr !Gpr !Operand2
  | IAdc !Bool !Cond !Gpr !Gpr !Operand2
  | ISub !Bool !Cond !Gpr !Gpr !Operand2
  | ISbc !Bool !Cond !Gpr !Gpr !Operand2
  | IRsb !Bool !Cond !Gpr !Gpr !Operand2
  | IRsc !Bool !Cond !Gpr !Gpr !Operand2
  | IAnd !Bool !Cond !Gpr !Gpr !Operand2
  | IOrr !Bool !Cond !Gpr !Gpr !Operand2
  | IEor !Bool !Cond !Gpr !Gpr !Operand2
  | IBic !Bool !Cond !Gpr !Gpr !Operand2
  | IMov !Bool !Cond !Gpr !Operand2
  | IMvn !Bool !Cond !Gpr !Operand2
  | IMovw !Gpr !Word16
  | IMovt !Gpr !Word16
  | IMovwSym !Gpr !String !RelocKind
  | IMovtSym !Gpr !String !RelocKind
  | ICmp !Cond !Gpr !Operand2
  | ICmn !Cond !Gpr !Operand2
  | ITst !Cond !Gpr !Operand2
  | ITeq !Cond !Gpr !Operand2
  -- Multiply/divide.
  | IMul !Bool !Cond !Gpr !Gpr !Gpr
  | IMla !Bool !Cond !Gpr !Gpr !Gpr !Gpr
  | IMls !Cond !Gpr !Gpr !Gpr !Gpr
  | IUmull !Bool !Cond !Gpr !Gpr !Gpr !Gpr
  | ISmull !Bool !Cond !Gpr !Gpr !Gpr !Gpr
  | IUmlal !Bool !Cond !Gpr !Gpr !Gpr !Gpr
  | ISdiv !Cond !Gpr !Gpr !Gpr
  | IUdiv !Cond !Gpr !Gpr !Gpr
  -- Bit operations.
  | IClz !Cond !Gpr !Gpr
  | IRbit !Cond !Gpr !Gpr
  | IRev !Cond !Gpr !Gpr
  | IRev16 !Cond !Gpr !Gpr
  | IUxtb !Cond !Gpr !Gpr
  | IUxth !Cond !Gpr !Gpr
  | ISxtb !Cond !Gpr !Gpr
  | ISxth !Cond !Gpr !Gpr
  | IUbfx !Cond !Gpr !Gpr !Int !Int -- ^ dst src lsb width
  | ISbfx !Cond !Gpr !Gpr !Int !Int
  | IBfi !Cond !Gpr !Gpr !Int !Int
  -- Memory.
  | ILdr !MemWidth !Cond !Gpr !MemAddr
  | IStr !MemWidth !Cond !Gpr !MemAddr
  | ILdrd !Cond !Gpr !Gpr !MemAddr -- ^ consecutive pair, first even preferred
  | IStrd !Cond !Gpr !Gpr !MemAddr
  | ILdm !Gpr ![Gpr]
  | IStm !Gpr ![Gpr]
  | IPld !MemAddr
  -- Control flow.
  | IB !Cond !String
  | IBl !String
  | IBlxReg !Gpr
  | IBxReg !Gpr
  -- Atomics.
  | ILdrex !AtomicWidth !Cond !Gpr !Gpr -- ^ dst, addr
  | IStrex !AtomicWidth !Cond !Gpr !Gpr !Gpr -- ^ status, src, addr
  | ILdrexd !Cond !Gpr !Gpr !Gpr -- ^ dstLo, dstHi, addr
  | IStrexd !Cond !Gpr !Gpr !Gpr !Gpr -- ^ status, srcLo, srcHi, addr
  | IClrex
  | IDmb
  -- VFP.
  | IVldr !Cond !DReg !Gpr !Int -- ^ VLDR d, [base, #off] (off in 0..1020)
  | IVstr !Cond !DReg !Gpr !Int
  | IVldrS !Cond !SReg !Gpr !Int
  | IVstrS !Cond !SReg !Gpr !Int
  | IVadd !FpSize !Cond !FpReg !FpReg !FpReg
  | IVsub !FpSize !Cond !FpReg !FpReg !FpReg
  | IVmul !FpSize !Cond !FpReg !FpReg !FpReg
  | IVdiv !FpSize !Cond !FpReg !FpReg !FpReg
  | IVneg !FpSize !Cond !FpReg !FpReg
  | IVabs !FpSize !Cond !FpReg !FpReg
  | IVsqrt !FpSize !Cond !FpReg !FpReg
  | IVcmp !FpSize !Cond !FpReg !FpReg
  | IVcmpe !FpSize !Cond !FpReg !FpReg
  | IVmrs -- ^ VMRS APSR_nzcv, fpscr
  | IVcvt !FpSize !FpSize !Cond !FpReg !FpReg -- ^ to, from, dst, src
  | IVcvtSI !FpSize !Cond !FpReg !SReg -- ^ int in even S-reg -> float
  | IVcvtSU !FpSize !Cond !FpReg !SReg -- ^ unsigned int in even S-reg -> float
  | IVcvtIS !FpSize !Cond !SReg !FpReg -- ^ float -> signed int in even S-reg
  | IVcvtIU !FpSize !Cond !SReg !FpReg -- ^ float -> unsigned int in even S-reg
  | IVmovCS !Cond !SReg !Gpr -- ^ VMOV Sn, Rt (core register -> VFP single)
  | IVmovSC !Cond !Gpr !SReg -- ^ VMOV Rt, Sn (VFP single -> core register)
  | IVmovD2C !Cond !Gpr !Gpr !DReg -- ^ VMOV Rn, Rm, Dm
  | IVmovC2D !Cond !DReg !Gpr !Gpr -- ^ VMOV Dm, Rn, Rm
  | IVmovDD !Cond !DReg !DReg
  | IVmovSS !Cond !SReg !SReg
  -- Meta.
  | IComment !String
  | ILabel !String
  | IDirective !String
  deriving (Eq, Ord, Show)

-- | 'True' for instructions that end a basic block.
isControlFlow :: Instr -> Bool
-- 'Instr' is matched per-head: branches end a block, moves and adds
-- writing @pc@ end a block, and every other head explicitly does not,
-- so a new instruction form cannot silently change block structure.
isControlFlow i = case i of
  IB _ _ -> True
  IBl _ -> True
  IBlxReg _ -> True
  IBxReg _ -> True
  IMov _ _ dst _ -> dst == regPc
  IAdd _ _ dst _ _ -> dst == regPc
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
  IVmovDD _ _ _ -> False
  IVmovSS _ _ _ -> False
  IComment _ -> False
  ILabel _ -> False
  IDirective _ -> False

-- | 'True' for calls and jumps (ip must be dead across all of these).
isCallOrJump :: Instr -> Bool
-- The fallthrough names the whole instruction and forwards it to the
-- exhaustive 'isControlFlow' classifier above: the split here is
-- branch-or-call versus rest, and no per-constructor decision is
-- swallowed.
isCallOrJump i = case i of
  IB _ _ -> True
  IBl _ -> True
  IBlxReg _ -> True
  IBxReg _ -> True
  other -> isControlFlow other

-- | GPRs read through an Operand2 (shift-by-register reads the shift reg).
op2Reads :: Operand2 -> [Gpr]
op2Reads o = case o of
  OpImm _ -> []
  OpReg b -> [b]
  OpShift b (ShiftLslReg r) -> [b, r]
  OpShift b (ShiftLsrReg r) -> [b, r]
  OpShift b (ShiftAsrReg r) -> [b, r]
  OpShift b _ -> [b]

-- | GPRs read by an instruction (pc reads included for PIC sequences).
--
-- 'Instr' is matched per-head in a single exhaustive classifier (the
-- old two-level split is folded in): data-processing and
-- multiply\/bitop\/memory\/atomic forms name their reads, and every
-- remaining head (branches, barriers, VFP arithmetic, meta) reads no
-- GPR, so a new form cannot silently read nothing.
instrReadsGpr :: Instr -> [Gpr]
instrReadsGpr i = case i of
  IAdd _ _ _ a o -> a : op2Reads o
  IAdc _ _ _ a o -> a : op2Reads o
  ISub _ _ _ a o -> a : op2Reads o
  ISbc _ _ _ a o -> a : op2Reads o
  IRsb _ _ _ a o -> a : op2Reads o
  IRsc _ _ _ a o -> a : op2Reads o
  IAnd _ _ _ a o -> a : op2Reads o
  IOrr _ _ _ a o -> a : op2Reads o
  IEor _ _ _ a o -> a : op2Reads o
  IBic _ _ _ a o -> a : op2Reads o
  IMov _ _ _ o -> op2Reads o
  IMvn _ _ _ o -> op2Reads o
  IMovw _ _ -> []
  IMovt _ _ -> []
  IMovwSym _ _ _ -> []
  IMovtSym _ _ _ -> []
  ICmp _ a o -> a : op2Reads o
  ICmn _ a o -> a : op2Reads o
  ITst _ a o -> a : op2Reads o
  ITeq _ a o -> a : op2Reads o
  IMul _ _ _ a b -> [a, b]
  IMla _ _ _ a b c -> [a, b, c]
  IMls _ _ a b c -> [a, b, c]
  IUmull _ _ _ _ a b -> [a, b]
  ISmull _ _ _ _ a b -> [a, b]
  IUmlal _ _ _ _ a b -> [a, b]
  ISdiv _ _ a b -> [a, b]
  IUdiv _ _ a b -> [a, b]
  IClz _ _ a -> [a]
  IRbit _ _ a -> [a]
  IRev _ _ a -> [a]
  IRev16 _ _ a -> [a]
  IUxtb _ _ a -> [a]
  IUxth _ _ a -> [a]
  ISxtb _ _ a -> [a]
  ISxth _ _ a -> [a]
  IUbfx _ _ a _ _ -> [a]
  ISbfx _ _ a _ _ -> [a]
  IBfi _ _ a _ _ -> [a]
  ILdr _ _ _ m -> [memBase m]
  IStr _ _ s m -> [s, memBase m]
  ILdrd _ _ _ m -> [memBase m]
  IStrd _ a b m -> [a, b, memBase m]
  ILdm b _ -> [b]
  IStm b _ -> [b]
  IPld m -> [memBase m]
  IBlxReg r -> [r]
  IBxReg r -> [r]
  ILdrex _ _ _ a -> [a]
  IStrex _ _ _ s a -> [s, a]
  ILdrexd _ _ _ a -> [a]
  IStrexd _ _ s1 s2 a -> [s1, s2, a]
  IVldr _ _ b _ -> [b]
  IVstr _ _ b _ -> [b]
  IVldrS _ _ b _ -> [b]
  IVstrS _ _ b _ -> [b]
  IVmovCS _ _ r -> [r]
  IVmovC2D _ _ a b -> [a, b]
  -- Every remaining head reads no GPR: branches and barriers read
  -- none, VFP arithmetic reads only FP regs, and meta instructions
  -- read nothing. Named per-head so a new form cannot silently read
  -- nothing (or be assumed to).
  IB _ _ -> []
  IBl _ -> []
  IClrex -> []
  IDmb -> []
  IVadd _ _ _ _ _ -> []
  IVsub _ _ _ _ _ -> []
  IVmul _ _ _ _ _ -> []
  IVdiv _ _ _ _ _ -> []
  IVneg _ _ _ _ -> []
  IVabs _ _ _ _ -> []
  IVsqrt _ _ _ _ -> []
  IVcmp _ _ _ _ -> []
  IVcmpe _ _ _ _ -> []
  IVmrs -> []
  IVcvt _ _ _ _ _ -> []
  IVcvtSI _ _ _ _ -> []
  IVcvtSU _ _ _ _ -> []
  IVcvtIS _ _ _ _ -> []
  IVcvtIU _ _ _ _ -> []
  IVmovSC _ _ _ -> []
  IVmovD2C _ _ _ _ -> []
  IVmovDD _ _ _ -> []
  IVmovSS _ _ _ -> []
  IComment _ -> []
  ILabel _ -> []
  IDirective _ -> []

-- | GPRs written by an instruction.
instrWritesGpr :: Instr -> [Gpr]
instrWritesGpr i = case i of
  IAdd _ _ d _ _ -> [d]
  IAdc _ _ d _ _ -> [d]
  ISub _ _ d _ _ -> [d]
  ISbc _ _ d _ _ -> [d]
  IRsb _ _ d _ _ -> [d]
  IRsc _ _ d _ _ -> [d]
  IAnd _ _ d _ _ -> [d]
  IOrr _ _ d _ _ -> [d]
  IEor _ _ d _ _ -> [d]
  IBic _ _ d _ _ -> [d]
  IMov _ _ d _ -> [d]
  IMvn _ _ d _ -> [d]
  IMovw d _ -> [d]
  IMovt d _ -> [d]
  IMovwSym d _ _ -> [d]
  IMovtSym d _ _ -> [d]
  IMul _ _ d _ _ -> [d]
  IMla _ _ d _ _ _ -> [d]
  IMls _ d _ _ _ -> [d]
  IUmull _ _ lo hi _ _ -> [lo, hi]
  ISmull _ _ lo hi _ _ -> [lo, hi]
  IUmlal _ _ lo hi _ _ -> [lo, hi]
  ISdiv _ d _ _ -> [d]
  IUdiv _ d _ _ -> [d]
  IClz _ d _ -> [d]
  IRbit _ d _ -> [d]
  IRev _ d _ -> [d]
  IRev16 _ d _ -> [d]
  IUxtb _ d _ -> [d]
  IUxth _ d _ -> [d]
  ISxtb _ d _ -> [d]
  ISxth _ d _ -> [d]
  IUbfx _ d _ _ _ -> [d]
  ISbfx _ d _ _ _ -> [d]
  IBfi _ d _ _ _ -> [d]
  ILdr _ _ d _ -> [d]
  ILdrd _ d1 d2 _ -> [d1, d2]
  ILdm _ rs -> rs
  IBl _ -> [regLr]
  ILdrex _ _ d _ -> [d]
  IStrex _ _ s _ _ -> [s]
  ILdrexd _ d1 d2 _ -> [d1, d2]
  IStrexd _ s _ _ _ -> [s]
  IVmovSC _ r _ -> [r]
  IVmovD2C _ d1 d2 _ -> [d1, d2]
  -- Every remaining head writes no GPR: flag-only compares, branches,
  -- stores, barriers, VFP loads into FP regs, and meta instructions.
  -- Named per-head so a new form cannot silently write nothing.
  ICmp _ _ _ -> []
  ICmn _ _ _ -> []
  ITst _ _ _ -> []
  ITeq _ _ _ -> []
  IB _ _ -> []
  IBlxReg _ -> []
  IBxReg _ -> []
  IStr _ _ _ _ -> []
  IStrd _ _ _ _ -> []
  IStm _ _ -> []
  IPld _ -> []
  IClrex -> []
  IDmb -> []
  IVldr _ _ _ _ -> []
  IVstr _ _ _ _ -> []
  IVldrS _ _ _ _ -> []
  IVstrS _ _ _ _ -> []
  IVadd _ _ _ _ _ -> []
  IVsub _ _ _ _ _ -> []
  IVmul _ _ _ _ _ -> []
  IVdiv _ _ _ _ _ -> []
  IVneg _ _ _ _ -> []
  IVabs _ _ _ _ -> []
  IVsqrt _ _ _ _ -> []
  IVcmp _ _ _ _ -> []
  IVcmpe _ _ _ _ -> []
  IVmrs -> []
  IVcvt _ _ _ _ _ -> []
  IVcvtSI _ _ _ _ -> []
  IVcvtSU _ _ _ _ -> []
  IVcvtIS _ _ _ _ -> []
  IVcvtIU _ _ _ _ -> []
  IVmovCS _ _ _ -> []
  IVmovC2D _ _ _ _ -> []
  IVmovDD _ _ _ -> []
  IVmovSS _ _ _ -> []
  IComment _ -> []
  ILabel _ -> []
  IDirective _ -> []

-- | Literal-pool-free constant materialisation into a register: a single
-- MOV\/MVN when the value (or its complement\/negation) is a modified
-- immediate, else MOVW (top half zero) or MOVW+MOVT.
matConst :: Gpr -> Word32 -> [Instr]
matConst d w = case pickArithSwitch w of
  (UseOrig, Just _) -> [IMov False C_AL d (OpImm w)]
  (UseCompl, Just _) -> [IMvn False C_AL d (OpImm (complement w))]
  (UseNeg, Just _) ->
    [IMov False C_AL d (OpImm (negate w)), IRsb False C_AL d d (OpImm 0)]
  -- No modified-immediate encoding exists for any switch, so the
  -- value materialises through MOVW (+MOVT): every @(switch, Nothing)@
  -- combination is named, never silently defaulted.
  (UseOrig, Nothing) -> movwtPair
  (UseCompl, Nothing) -> movwtPair
  (UseNeg, Nothing) -> movwtPair
  where
    movwtPair =
      let (lo16, hi16) = splitMovwt w
      in if hi16 == 0
         then [IMovw d lo16]
         else [IMovw d lo16, IMovt d hi16]

-- | Width-aware address mode with ip fallback: returns prefix instructions
-- plus the final address. Out-of-range offsets materialise the full offset
-- in ip and use @[ip]@ (always encodable, unlike @add ip, sp, #big@).
amodeMem :: MemWidth -> Gpr -> Int -> ([Instr], MemAddr)
amodeMem mw base off
  | needsIpForOffset mw off =
      (matConst regIp (fromIntegral off) ++ [IAdd False C_AL regIp base (OpReg regIp)], MemAddr regIp 0 mw)
  | otherwise = ([], MemAddr base off mw)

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
-- reorder output. In this module 'lintIpUsage' accumulates diagnostics
-- on a reversed difference list in one strict pass instead of
-- @(++)@-appending per control-flow boundary. See Note
-- [B3 Arch Elf Perf].

-- | @-dasm-lint@ check: ip (r12) must never be live across a branch, call,
-- jump, or basic-block boundary. A value written to ip must be consumed
-- before any control-flow instruction or label; otherwise the linker
-- veneers and RTS stubs that clobber ip would corrupt Haskell state.
-- See Note [B3 Arch Elf Perf].
lintIpUsage :: [Instr] -> [String]
lintIpUsage = reverse . go False 0 []
  where
    go :: Bool -> Int -> [String] -> [Instr] -> [String]
    go _ _ acc [] = acc
    go pending n acc (i : is)
      | isBoundary i =
          go False (n + 1)
            (if pending then err n : acc else acc) is
      | otherwise =
          let pending' = pending || (regIp `elem` instrWritesGpr i)
              pending'' = if regIp `elem` instrReadsGpr i then False else pending'
          in go pending'' (n + 1) acc is
    err n = "ip (r12) live across control flow at instruction " ++ show n
    -- The fallthrough names the whole instruction and forwards it
    -- to the exhaustive 'isControlFlow' classifier: the split here is
    -- label versus rest, and no per-constructor decision is swallowed.
    isBoundary i = case i of
      ILabel _ -> True
      other -> isControlFlow other
