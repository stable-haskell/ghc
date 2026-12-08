-- SPDX-License-Identifier: Apache-2.0
-- | Phase 1: GNU @as@ unified-syntax printer and ELF header emission.
module Arm32Ppr
  ( pprGpr
  , pprDReg
  , pprSReg
  , pprOperand2
  , pprMemAddr
  , pprInstr
  , pprHeader
  , pprProc
  , hasVfpMnemonic
  ) where

import Data.List (intercalate, isInfixOf)

import Arm32Cond (Cond, condSuffix)
import Arm32Config (ArmTarget (..), FloatMode (..), fpuDirective)
import Arm32Instr
import Arm32Regs

pprGpr :: Gpr -> String
pprGpr (Gpr n) = "r" ++ show n

pprDReg :: DReg -> String
pprDReg (DReg n) = "d" ++ show n

pprSReg :: SReg -> String
pprSReg (SReg n) = "s" ++ show n

pprFpReg :: FpReg -> String
pprFpReg f = case f of
  FpS s -> pprSReg s
  FpD d -> pprDReg d

pprFpSize :: FpSize -> String
pprFpSize s = case s of
  FS32 -> "f32"
  FS64 -> "f64"

convSI, convSU, convIS, convIU :: FpSize -> String
convSI s = case s of
  FS64 -> ".f64.s32"
  FS32 -> ".f32.s32"
convSU s = case s of
  FS64 -> ".f64.u32"
  FS32 -> ".f32.u32"
convIS s = case s of
  FS64 -> ".s32.f64"
  FS32 -> ".s32.f32"
convIU s = case s of
  FS64 -> ".u32.f64"
  FS32 -> ".u32.f32"

pprShift :: Shift -> String
pprShift s = case s of
  ShiftLsl n -> "lsl #" ++ show n
  ShiftLsr n -> "lsr #" ++ show n
  ShiftAsr n -> "asr #" ++ show n
  ShiftRor n -> "ror #" ++ show n
  ShiftLslReg r -> "lsl " ++ pprGpr r
  ShiftLsrReg r -> "lsr " ++ pprGpr r
  ShiftAsrReg r -> "asr " ++ pprGpr r

pprOperand2 :: Operand2 -> String
pprOperand2 o = case o of
  OpImm w -> "#" ++ show w
  OpReg r -> pprGpr r
  OpShift r s -> pprGpr r ++ ", " ++ pprShift s

pprMemAddr :: MemAddr -> String
pprMemAddr m = "[" ++ pprGpr (memBase m) ++ off ++ "]"
  where
    off
      | memOff m == 0 = ""
      | memOff m > 0 = ", #" ++ show (memOff m)
      | otherwise = ", #-" ++ show (negate (memOff m))

pprAW :: AtomicWidth -> String
pprAW w = case w of
  AW_Word -> ""
  AW_Half -> "h"
  AW_Byte -> "b"
  AW_Double -> "d"

pprAlu :: String -> Bool -> Cond -> Gpr -> Gpr -> Operand2 -> String
pprAlu op s c d a o =
  op ++ condSuffix c ++ sflag s ++ " " ++ pprGpr d ++ ", " ++ pprGpr a ++ ", " ++ pprOperand2 o

pprInstr :: Instr -> String
pprInstr i = case i of
  IAdd s c d a o -> pprAlu "add" s c d a o
  IAdc s c d a o -> pprAlu "adc" s c d a o
  ISub s c d a o -> pprAlu "sub" s c d a o
  ISbc s c d a o -> pprAlu "sbc" s c d a o
  IRsb s c d a o -> pprAlu "rsb" s c d a o
  IRsc s c d a o -> pprAlu "rsc" s c d a o
  IAnd s c d a o -> pprAlu "and" s c d a o
  IOrr s c d a o -> pprAlu "orr" s c d a o
  IEor s c d a o -> pprAlu "eor" s c d a o
  IBic s c d a o -> pprAlu "bic" s c d a o
  IMov s c d o -> "mov" ++ condSuffix c ++ (if s then "s" else "") ++ " " ++ pprGpr d ++ ", " ++ pprOperand2 o
  IMvn s c d o -> "mvn" ++ condSuffix c ++ (if s then "s" else "") ++ " " ++ pprGpr d ++ ", " ++ pprOperand2 o
  IMovw d w -> "movw " ++ pprGpr d ++ ", #" ++ show (fromIntegral w :: Int)
  IMovt d w -> "movt " ++ pprGpr d ++ ", #" ++ show (fromIntegral w :: Int)
  IMovwSym d sym k -> "movw " ++ pprGpr d ++ ", #:lower16:" ++ sym ++ relocComment k
  IMovtSym d sym k -> "movt " ++ pprGpr d ++ ", #:upper16:" ++ sym ++ relocComment k
  ICmp c a o -> "cmp" ++ condSuffix c ++ " " ++ pprGpr a ++ ", " ++ pprOperand2 o
  ICmn c a o -> "cmn" ++ condSuffix c ++ " " ++ pprGpr a ++ ", " ++ pprOperand2 o
  ITst c a o -> "tst" ++ condSuffix c ++ " " ++ pprGpr a ++ ", " ++ pprOperand2 o
  ITeq c a o -> "teq" ++ condSuffix c ++ " " ++ pprGpr a ++ ", " ++ pprOperand2 o
  IMul s c d a b -> "mul" ++ condSuffix c ++ sflag s ++ " " ++ unwords (map pprGpr [d, a, b])
  IMla s c d a b acc -> "mla" ++ condSuffix c ++ sflag s ++ " " ++ unwords (map pprGpr [d, a, b, acc])
  IMls c d a b acc -> "mls" ++ condSuffix c ++ " " ++ unwords (map pprGpr [d, a, b, acc])
  IUmull s c lo hi a b -> "umull" ++ condSuffix c ++ sflag s ++ " " ++ unwords (map pprGpr [lo, hi, a, b])
  ISmull s c lo hi a b -> "smull" ++ condSuffix c ++ sflag s ++ " " ++ unwords (map pprGpr [lo, hi, a, b])
  IUmlal s c lo hi a b -> "umlal" ++ condSuffix c ++ sflag s ++ " " ++ unwords (map pprGpr [lo, hi, a, b])
  ISdiv c d a b -> "sdiv" ++ condSuffix c ++ " " ++ unwords (map pprGpr [d, a, b])
  IUdiv c d a b -> "udiv" ++ condSuffix c ++ " " ++ unwords (map pprGpr [d, a, b])
  IClz c d a -> "clz" ++ condSuffix c ++ " " ++ pprGpr d ++ ", " ++ pprGpr a
  IRbit c d a -> "rbit" ++ condSuffix c ++ " " ++ pprGpr d ++ ", " ++ pprGpr a
  IRev c d a -> "rev" ++ condSuffix c ++ " " ++ pprGpr d ++ ", " ++ pprGpr a
  IRev16 c d a -> "rev16" ++ condSuffix c ++ " " ++ pprGpr d ++ ", " ++ pprGpr a
  IUxtb c d a -> "uxtb" ++ condSuffix c ++ " " ++ pprGpr d ++ ", " ++ pprGpr a
  IUxth c d a -> "uxth" ++ condSuffix c ++ " " ++ pprGpr d ++ ", " ++ pprGpr a
  ISxtb c d a -> "sxtb" ++ condSuffix c ++ " " ++ pprGpr d ++ ", " ++ pprGpr a
  ISxth c d a -> "sxth" ++ condSuffix c ++ " " ++ pprGpr d ++ ", " ++ pprGpr a
  IUbfx c d a lsb w -> "ubfx" ++ condSuffix c ++ " " ++ pprGpr d ++ ", " ++ pprGpr a ++ ", #" ++ show lsb ++ ", #" ++ show w
  ISbfx c d a lsb w -> "sbfx" ++ condSuffix c ++ " " ++ pprGpr d ++ ", " ++ pprGpr a ++ ", #" ++ show lsb ++ ", #" ++ show w
  IBfi c d a lsb w -> "bfi" ++ condSuffix c ++ " " ++ pprGpr d ++ ", " ++ pprGpr a ++ ", #" ++ show lsb ++ ", #" ++ show w
  ILdr mw c d m -> "ldr" ++ memSfx mw ++ condSuffix c ++ " " ++ pprGpr d ++ ", " ++ pprMemAddr m
  IStr mw c s m -> "str" ++ memSfx mw ++ condSuffix c ++ " " ++ pprGpr s ++ ", " ++ pprMemAddr m
  ILdrd c d1 d2 m -> "ldrd" ++ condSuffix c ++ " " ++ pprGpr d1 ++ ", " ++ pprGpr d2 ++ ", " ++ pprMemAddr m
  IStrd c s1 s2 m -> "strd" ++ condSuffix c ++ " " ++ pprGpr s1 ++ ", " ++ pprGpr s2 ++ ", " ++ pprMemAddr m
  ILdm b rs -> "ldm " ++ pprGpr b ++ ", {" ++ regs rs ++ "}"
  IStm b rs -> "stm " ++ pprGpr b ++ ", {" ++ regs rs ++ "}"
  IPld m -> "pld " ++ pprMemAddr m
  IB c l -> "b" ++ condSuffix c ++ " " ++ l
  IBl sym -> "bl " ++ sym
  IBlxReg r -> "blx " ++ pprGpr r
  IBxReg r -> "bx " ++ pprGpr r
  ILdrex w c d a -> "ldrex" ++ pprAW w ++ condSuffix c ++ " " ++ pprGpr d ++ ", [" ++ pprGpr a ++ "]"
  IStrex w c s src a -> "strex" ++ pprAW w ++ condSuffix c ++ " " ++ pprGpr s ++ ", " ++ pprGpr src ++ ", [" ++ pprGpr a ++ "]"
  ILdrexd c d1 d2 a -> "ldrexd" ++ condSuffix c ++ " " ++ pprGpr d1 ++ ", " ++ pprGpr d2 ++ ", [" ++ pprGpr a ++ "]"
  IStrexd c s s1 s2 a -> "strexd" ++ condSuffix c ++ " " ++ pprGpr s ++ ", " ++ pprGpr s1 ++ ", " ++ pprGpr s2 ++ ", [" ++ pprGpr a ++ "]"
  IClrex -> "clrex"
  IDmb -> "dmb ish"
  IVldr c d b off -> "vldr" ++ condSuffix c ++ ".64 " ++ pprDReg d ++ ", [" ++ pprGpr b ++ voff off ++ "]"
  IVstr c d b off -> "vstr" ++ condSuffix c ++ ".64 " ++ pprDReg d ++ ", [" ++ pprGpr b ++ voff off ++ "]"
  IVldrS c s b off -> "vldr" ++ condSuffix c ++ ".32 " ++ pprSReg s ++ ", [" ++ pprGpr b ++ voff off ++ "]"
  IVstrS c s b off -> "vstr" ++ condSuffix c ++ ".32 " ++ pprSReg s ++ ", [" ++ pprGpr b ++ voff off ++ "]"
  IVadd sz c d a b -> vf "vadd" sz c d a b
  IVsub sz c d a b -> vf "vsub" sz c d a b
  IVmul sz c d a b -> vf "vmul" sz c d a b
  IVdiv sz c d a b -> vf "vdiv" sz c d a b
  IVneg sz c d a -> "vneg" ++ condSuffix c ++ "." ++ pprFpSize sz ++ " " ++ pprFpReg d ++ ", " ++ pprFpReg a
  IVabs sz c d a -> "vabs" ++ condSuffix c ++ "." ++ pprFpSize sz ++ " " ++ pprFpReg d ++ ", " ++ pprFpReg a
  IVsqrt sz c d a -> "vsqrt" ++ condSuffix c ++ "." ++ pprFpSize sz ++ " " ++ pprFpReg d ++ ", " ++ pprFpReg a
  IVcmp sz c a b -> "vcmp" ++ condSuffix c ++ "." ++ pprFpSize sz ++ " " ++ pprFpReg a ++ ", " ++ pprFpReg b
  IVcmpe sz c a b -> "vcmpe" ++ condSuffix c ++ "." ++ pprFpSize sz ++ " " ++ pprFpReg a ++ ", " ++ pprFpReg b
  IVmrs -> "vmrs APSR_nzcv, fpscr"
  IVcvt to from c d a -> "vcvt" ++ condSuffix c ++ "." ++ pprFpSize to ++ "." ++ pprFpSize from ++ " " ++ pprFpReg d ++ ", " ++ pprFpReg a
  IVcvtSI sz c d s -> "vcvt" ++ condSuffix c ++ convSI sz ++ " " ++ pprFpReg d ++ ", " ++ pprSReg s
  IVcvtSU sz c d s -> "vcvt" ++ condSuffix c ++ convSU sz ++ " " ++ pprFpReg d ++ ", " ++ pprSReg s
  IVcvtIS sz c s a -> "vcvt" ++ condSuffix c ++ convIS sz ++ " " ++ pprSReg s ++ ", " ++ pprFpReg a
  IVcvtIU sz c s a -> "vcvt" ++ condSuffix c ++ convIU sz ++ " " ++ pprSReg s ++ ", " ++ pprFpReg a
  IVmovCS c s r -> "vmov" ++ condSuffix c ++ " " ++ pprSReg s ++ ", " ++ pprGpr r
  IVmovSC c r s -> "vmov" ++ condSuffix c ++ " " ++ pprGpr r ++ ", " ++ pprSReg s
  IVmovD2C c r1 r2 d -> "vmov" ++ condSuffix c ++ " " ++ pprGpr r1 ++ ", " ++ pprGpr r2 ++ ", " ++ pprDReg d
  IVmovC2D c d r1 r2 -> "vmov" ++ condSuffix c ++ " " ++ pprDReg d ++ ", " ++ pprGpr r1 ++ ", " ++ pprGpr r2
  IVmovDD c d a -> "vmov" ++ condSuffix c ++ ".f64 " ++ pprDReg d ++ ", " ++ pprDReg a
  IVmovSS c d a -> "vmov" ++ condSuffix c ++ ".f32 " ++ pprSReg d ++ ", " ++ pprSReg a
  IComment s -> "@ " ++ s
  ILabel l -> l ++ ":"
  IDirective s -> s

sflag :: Bool -> String
sflag s = if s then "s" else ""

-- | Render a register list for @ldm@\/@stm@.
--
-- See Note [B3 Arm32 NCG Perf]: the pre-B3 recursion concatenated with
-- left-nested @(++)@, re-traversing the built prefix per register
-- (O(n^2) on the transfer list). 'intercalate' is a single fused pass.
regs :: [Gpr] -> String
regs rs = intercalate ", " (map pprGpr rs)

memSfx :: MemWidth -> String
memSfx w = case w of
  MW_Word -> ""
  MW_Byte -> "b"
  MW_Half -> "h"
  MW_SByte -> "sb"
  MW_SHalf -> "sh"
  MW_Double -> "d"

voff :: Int -> String
voff off
  | off == 0 = ""
  | otherwise = ", #" ++ show off

vf :: String -> FpSize -> Cond -> FpReg -> FpReg -> FpReg -> String
vf op sz c d a b =
  op ++ condSuffix c ++ "." ++ pprFpSize sz ++ " " ++ pprFpReg d ++ ", " ++ pprFpReg a ++ ", " ++ pprFpReg b

relocComment :: RelocKind -> String
relocComment k = " @ " ++ show k

-- | File header: unified syntax, ARM state, arch, FPU, EABI attributes.
--
-- See Note [B3 Arm32 NCG Perf]: the optional VFP attribute segment is
-- associated to the right, so the fixed 7-line prologue is traversed
-- once instead of twice by a left-nested @(++)@ chain.
pprHeader :: ArmTarget -> String -> String
pprHeader t modName =
  unlines $
    [ "@ Generated by GHC ARM32 NCG for " ++ modName
    , ".syntax unified"
    , ".arch armv7-a"
    , ".arm"
    , fpuDirective t
    , ".eabi_attribute 6, 10 @ Tag_CPU_arch = ARMv7-A"
    , ".eabi_attribute 8, 1 @ Tag_ARM_ISA_use"
    ]
      ++ (vfpAttr
         ++ [ ".eabi_attribute 24, 1 @ Tag_ABI_align_needed"
            , ".text"
            ])
  where
    -- 'FloatMode' is matched per-head: only hard-float targets
    -- carry @Tag_ABI_VFP_args@, so a new mode cannot silently gain it.
    vfpAttr = case atFloat t of
      FPHard -> [".eabi_attribute 28, 1 @ Tag_ABI_VFP_args"]
      FPSoftFP -> []
      FPSoft -> []

-- | Print a whole procedure with @%function@ type marking (T bit = 0).
pprProc :: ArmTarget -> String -> [Instr] -> String
pprProc _ name is =
  unlines $
    [ ".global " ++ name
    , ".type " ++ name ++ ", %function"
    , name ++ ":"
    ]
      ++ (map (("    " ++) . pprInstr) is
         ++ [".size " ++ name ++ ", .-" ++ name])

-- | 'True' iff printed assembly contains any VFP mnemonic. Used by the
-- SOFT no-VFP check: disassembling every object of a SOFT build must
-- find no VFP opcode.
hasVfpMnemonic :: String -> Bool
hasVfpMnemonic asm = any (`isInfixOf` asm) vfpWords
  where
    vfpWords =
      [ "vldr", "vstr", "vadd", "vsub", "vmul", "vdiv", "vneg", "vabs"
      , "vsqrt", "vcmp", "vcmpe", "vmrs", "vcvt", "vmov", ".fpu vfp", ".fpu neon"
      ]
