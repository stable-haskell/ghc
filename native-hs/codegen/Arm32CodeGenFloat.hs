-- SPDX-License-Identifier: Apache-2.0
-- | Phase 3: VFP lowering for HARD\/SOFTFP and GPR-pair SOFT lowering via
-- @__aeabi_*@ libcalls, verified free of VFP encodings.
module Arm32CodeGenFloat
  ( genFAdd
  , genFSub
  , genFMul
  , genFDiv
  , genFNeg
  , genFAbs
  , genFSqrt
  , genFCmp
  , genFConv
  , genIntToFloat
  , genFloatToInt
  , genSoftBin
  , genSoftBin32
  , genSoftCmp
  , genSoftCmp32
  , genSoftIntToFloat
  , genSoftFloatToInt
  , usesVfp
  ) where

import Arm32CodeGen64 (Reg64 (..))
import Arm32CodeGenCall (parallelGprMoves)
import Arm32Cond (Cond (..))
import Arm32Instr
import Arm32Regs

-- Note [B3 Arm32 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- B3 single-pass optimisation slice: fragment concatenations in this
-- module associate to the right (or cons directly) so each prologue is
-- traversed once; 'usesVfp' is already a single 'any' pass. Order,
-- helpers called and words are unchanged.
--
-- VFP lanes. SOFT mode never calls these; see the @genSoft*@ builders.

genFAdd, genFSub, genFMul, genFDiv :: FpSize -> FpReg -> FpReg -> FpReg -> [Instr]
genFAdd sz d a b = [IVadd sz C_AL d a b]
genFSub sz d a b = [IVsub sz C_AL d a b]
genFMul sz d a b = [IVmul sz C_AL d a b]
genFDiv sz d a b = [IVdiv sz C_AL d a b]

genFNeg, genFAbs, genFSqrt :: FpSize -> FpReg -> FpReg -> [Instr]
genFNeg sz d a = [IVneg sz C_AL d a]
genFAbs sz d a = [IVabs sz C_AL d a]
genFSqrt sz d a = [IVsqrt sz C_AL d a]

-- | Float compare: @vcmp@ + @vmrs APSR_nzcv, fpscr@. Flags read with the
-- usual unsigned conditions (HI\/LS\/EQ\/NE) or signed GT\/GE\/LT\/LE.
genFCmp :: FpSize -> FpReg -> FpReg -> [Instr]
genFCmp sz a b = [IVcmp sz C_AL a b, IVmrs]

-- | Precision conversion between F32 and F64.
genFConv :: FpSize -> FpSize -> FpReg -> FpReg -> [Instr]
genFConv to from d a = [IVcvt to from C_AL d a]

-- | Integer in a GPR to float. The int is bounced through an even
-- single-precision scratch (VCVT integer forms address @Sm>>1@).
genIntToFloat :: FpSize -> FpReg -> SReg -> Gpr -> Bool -> [Instr]
genIntToFloat sz dst scratch src isSigned =
  IVmovCS C_AL scratch src : case (sz, isSigned) of
    (FS64, True) -> [IVcvtSI FS64 C_AL dst scratch]
    (FS64, False) -> [IVcvtSU FS64 C_AL dst scratch]
    (FS32, True) -> [IVcvtSI FS32 C_AL dst scratch]
    (FS32, False) -> [IVcvtSU FS32 C_AL dst scratch]

-- | Float to integer in a GPR via an even single-precision scratch.
genFloatToInt :: FpSize -> Gpr -> SReg -> FpReg -> Bool -> [Instr]
genFloatToInt sz dst scratch src isSigned =
  case (sz, isSigned) of
    (FS64, True) -> [IVcvtIS FS64 C_AL scratch src, IVmovSC C_AL dst scratch]
    (FS64, False) -> [IVcvtIU FS64 C_AL scratch src, IVmovSC C_AL dst scratch]
    (FS32, True) -> [IVcvtIS FS32 C_AL scratch src, IVmovSC C_AL dst scratch]
    (FS32, False) -> [IVcvtIU FS32 C_AL scratch src, IVmovSC C_AL dst scratch]

-- SOFT lane: GPR-pair doubles, AAPCS soft marshalling (r0:r1, r2:r3).

-- | SOFT binary op: @bl __aeabi_dadd@ etc. Result in the @dst@ pair.
-- Uses cycle-safe parallel GPR marshalling so @blo:bhi = r0:r1@ or swapped
-- destination pairs (@dlo = r1, dhi = r0@) never clobber live operands.
genSoftBin :: String -> Reg64 -> Reg64 -> Reg64 -> [Instr]
genSoftBin helper (Reg64 dlo dhi) (Reg64 alo ahi) (Reg64 blo bhi) =
  parallelGprMoves
    [ (Gpr 0, alo)
    , (Gpr 1, ahi)
    , (Gpr 2, blo)
    , (Gpr 3, bhi)
    ]
    ++ ([IBl helper]
       ++ parallelGprMoves [(dlo, Gpr 0), (dhi, Gpr 1)])

-- | SOFT binary op on floats (single GPR each): @bl __aeabi_fadd@ etc.
genSoftBin32 :: String -> Gpr -> Gpr -> Gpr -> [Instr]
genSoftBin32 helper dst a b =
  parallelGprMoves [(Gpr 0, a), (Gpr 1, b)]
    ++ ([IBl helper]
       ++ parallelGprMoves [(dst, Gpr 0)])

-- | SOFT compare: @bl __aeabi_dcmplt@ etc. Integer result in r0; the caller
-- compares r0 against zero (the helpers return -1\/0\/1 or 0\/1).
genSoftCmp :: String -> Reg64 -> Reg64 -> [Instr]
genSoftCmp helper (Reg64 alo ahi) (Reg64 blo bhi) =
  parallelGprMoves
    [ (Gpr 0, alo)
    , (Gpr 1, ahi)
    , (Gpr 2, blo)
    , (Gpr 3, bhi)
    ]
    ++ [IBl helper]

-- | SOFT float compare: @bl __aeabi_fcmplt@ etc. Result in r0.
genSoftCmp32 :: String -> Gpr -> Gpr -> [Instr]
genSoftCmp32 helper a b =
  parallelGprMoves [(Gpr 0, a), (Gpr 1, b)]
    ++ [IBl helper]

-- | SOFT int\/word to double: @__aeabi_i2d@ (r0 -> r0:r1).
genSoftIntToFloat :: Reg64 -> Gpr -> Bool -> [Instr]
genSoftIntToFloat (Reg64 dlo dhi) src isSigned =
  [ IMov False C_AL (Gpr 0) (OpReg src)
  , IBl (if isSigned then "__aeabi_i2d" else "__aeabi_ui2d")
  , IMov False C_AL dlo (OpReg (Gpr 0))
  , IMov False C_AL dhi (OpReg (Gpr 1))
  ]

-- | SOFT double to int: @__aeabi_d2iz@ \/ @__aeabi_d2uiz@ (r0:r1 -> r0).
genSoftFloatToInt :: Gpr -> Reg64 -> Bool -> [Instr]
genSoftFloatToInt dst (Reg64 alo ahi) isSigned =
  [ IMov False C_AL (Gpr 0) (OpReg alo)
  , IMov False C_AL (Gpr 1) (OpReg ahi)
  , IBl (if isSigned then "__aeabi_d2iz" else "__aeabi_d2uiz")
  , IMov False C_AL dst (OpReg (Gpr 0))
  ]

-- | 'True' iff any instruction uses a VFP encoding or mnemonic class.
-- The SOFT no-VFP check (spec tier 4) runs this over all SOFT output,
-- over both assembly text and machine-code words.
-- | 'True' iff any instruction uses a VFP encoding or mnemonic class.
-- The SOFT no-VFP check (spec tier 4) runs this over all SOFT output,
-- over both assembly text and machine-code words.
--
-- Every 'Instr' constructor is named: the 25 VFP ('IV'-family)
-- constructors map to 'True', the other 59 map to 'False'. A new VFP
-- instruction therefore defaults to non-VFP unless it is listed here,
-- and GHC's exhaustiveness check fires if a constructor is missed.
usesVfp :: [Instr] -> Bool
usesVfp = any isVfp
  where
    isVfp i = case i of
      IVldr {} -> True
      IVstr {} -> True
      IVldrS {} -> True
      IVstrS {} -> True
      IVadd {} -> True
      IVsub {} -> True
      IVmul {} -> True
      IVdiv {} -> True
      IVneg {} -> True
      IVabs {} -> True
      IVsqrt {} -> True
      IVcmp {} -> True
      IVcmpe {} -> True
      IVmrs {} -> True
      IVcvt {} -> True
      IVcvtSI {} -> True
      IVcvtSU {} -> True
      IVcvtIS {} -> True
      IVcvtIU {} -> True
      IVmovCS {} -> True
      IVmovSC {} -> True
      IVmovD2C {} -> True
      IVmovC2D {} -> True
      IVmovDD {} -> True
      IVmovSS {} -> True
      IAdd {} -> False
      IAdc {} -> False
      ISub {} -> False
      ISbc {} -> False
      IRsb {} -> False
      IRsc {} -> False
      IAnd {} -> False
      IOrr {} -> False
      IEor {} -> False
      IBic {} -> False
      IMov {} -> False
      IMvn {} -> False
      IMovw {} -> False
      IMovt {} -> False
      IMovwSym {} -> False
      IMovtSym {} -> False
      ICmp {} -> False
      ICmn {} -> False
      ITst {} -> False
      ITeq {} -> False
      IMul {} -> False
      IMla {} -> False
      IMls {} -> False
      IUmull {} -> False
      ISmull {} -> False
      IUmlal {} -> False
      ISdiv {} -> False
      IUdiv {} -> False
      IClz {} -> False
      IRbit {} -> False
      IRev {} -> False
      IRev16 {} -> False
      IUxtb {} -> False
      IUxth {} -> False
      ISxtb {} -> False
      ISxth {} -> False
      IUbfx {} -> False
      ISbfx {} -> False
      IBfi {} -> False
      ILdr {} -> False
      IStr {} -> False
      ILdrd {} -> False
      IStrd {} -> False
      ILdm {} -> False
      IStm {} -> False
      IPld {} -> False
      IB {} -> False
      IBl {} -> False
      IBlxReg {} -> False
      IBxReg {} -> False
      ILdrex {} -> False
      IStrex {} -> False
      ILdrexd {} -> False
      IStrexd {} -> False
      IClrex {} -> False
      IDmb {} -> False
      IComment {} -> False
      ILabel {} -> False
      IDirective {} -> False
