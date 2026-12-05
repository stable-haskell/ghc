-- SPDX-License-Identifier: Apache-2.0
-- | ARMv6 32-bit (@armv6l-linux-gnueabihf@) NCG target descriptor,
-- legality guard, and ARMv6-legal lowering helpers.
--
-- The ARMv7-A pipeline in this directory unconditionally emits
-- @MOVW@\/@MOVT@ (constant materialisation, PIC GOT sequences) and
-- gates @SDIV@\/@UDIV@ behind @atIdiv@; 'Arm32Config.detectTarget'
-- hardcodes @atMovwt = True@, so no expressible target describes an
-- ARMv6 core. This module closes that gap (regression): it names the
-- ARMv6 target, refuses the ARMv7-only opcodes, and supplies
-- Thumb-2-free lowering replacements that stay inside the ARMv6 ISA.
--
-- With no arguments the companion check suite runs the internal @+@
-- \/ @-@ \/ regression triad: the exact pre-fix refusal cases that
-- failed before this module existed (regression), valid boundary and
-- corpus constants executing on the oracle (positive @+@), and
-- corrupt \/ out-of-range \/ ARMv7-only inputs that must fail closed
-- deterministically (negative @-@).
module Armv6Config
  ( armv6Triple
  , armv6ArchName
  , armv6EFlags
  , armv6EMachine
  , armv6Target
  , armv6Refuses
  , armv6Legal
  , lowerConstV6
  , lowerDivV6
  ) where

import Data.Bits ((.&.), shiftL, shiftR)
import Data.Maybe (isNothing)
import Data.Word (Word32)

import Arm32Cond (Cond (..))
import Arm32Config (ArmTarget (..), FloatMode (..))
import Arm32Instr (Instr (..))
import Arm32Regs (Gpr (..), Operand2 (..))

-- Note [B3 Codegen Atoms Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- O(N log N) slice (@perf/native-codegen-atoms-b3@): this descriptor
-- was audited and needs no complexity change. 'armv6Refuses' is a
-- total constant-time pattern match per instruction; 'lowerConstV6'
-- emits at most four instructions by cons and one bounded list
-- comprehension; 'lowerDivV6' splices fixed fragments. No 'nub', no
-- membership scan, and no append-in-a-loop appear on any path.
-- See Note [B3 Codegen Atoms Perf].

-- | Canonical target triple for this slice.
armv6Triple :: String
armv6Triple = "armv6l-linux-gnueabihf"

-- | Architecture name as used by toolchain probes.
armv6ArchName :: String
armv6ArchName = "armv6"

-- | @EF_ARM_EABI_VER5@: the only @e_flags@ value the ELF32 images
-- carry (matches 'Elf32Writer.efArmEabiVer5').
armv6EFlags :: Word32
armv6EFlags = 0x05000000

-- | @EM_ARM@ machine number (matches 'Elf32Writer.emArm').
armv6EMachine :: Word32
armv6EMachine = 40

-- Note [ARMv6 32-bit legality]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The ARMv6 core modelled here is the ARM1176JZF-S class:
-- pure ARM state (no Thumb-2; every lane ends in @BX lr@, never a
-- Thumb interworking veneer), VFPv2 with 16 double registers
-- (D0-D15, no NEON, no D32), and @EF_ARM_EABI_VER5@ objects.
-- Three ISA boundaries separate it from the ARMv7-A pipeline:
--
-- * @MOVW@\/@MOVT@ (including the @R_ARM_MOVW_*@\/@R_ARM_MOVT_*@
--   symbolic forms) are ARMv6T2\/ARMv7 extensions, absent on ARMv6.
--   Constants lower through 'lowerConstV6' (MOV\/MVN\/ORR with
--   rotated-byte immediates, every operand accepted by
--   'Arm32Imm.encodeModImm') and PIC sequences must not use the
--   @IMovwSym@\/@IMovtSym@ pair.
-- * @SDIV@\/@UDIV@ in ARM state need the ARMv7 IDIV extension
--   (ARMv7-R\/M, or ARMv7-A with the Virtualization Extensions).
--   ARMv6 division always lowers through 'lowerDivV6' to the
--   @__aeabi_idiv@\/@__aeabi_uidiv@ (and @*mod@) RTABI helpers.
-- * The VFP programs are the VFPv2 subset only: single\/double
--   arithmetic, moves between core and VFP registers, and
--   conversions over D0-D15. The 16-register bound is a property of
--   'armv6Target' ('atDRegs'); there are no NEON constructors in
--   'Arm32Instr.Instr', so no per-opcode NEON refusal is needed.
--
-- See Note [ARMv6 32-bit legality] for the rule; each refusal reason
-- below cites the opcode family it rejects.

-- | The ARMv6 NCG target: hard-float EABI over VFPv2 with 16
-- D-registers, no IDIV division, and no MOVW\/MOVT materialisation.
-- 'Arm32Config.targetFromArch' cannot express this combination (it
-- inherits @atMovwt = True@ from detection), hence the dedicated
-- constructor.
armv6Target :: ArmTarget
armv6Target = ArmTarget FPHard 16 False False

-- | 'Just' a refusal reason when the instruction uses an
-- ARMv7-only opcode that has no ARMv6 encoding; 'Nothing' when the
-- instruction is inside the ARMv6 subset. The guard is total over
-- 'Arm32Instr.Instr': every constructor is classified.
armv6Refuses :: Instr -> Maybe String
armv6Refuses i = case i of
  IMovw _ _ -> Just "ARMv6 refuses MOVW (ARMv6T2/ARMv7+ only, no ARMv6 encoding)"
  IMovt _ _ -> Just "ARMv6 refuses MOVT (ARMv6T2/ARMv7+ only, no ARMv6 encoding)"
  IMovwSym _ _ _ -> Just "ARMv6 refuses MOVW+reloc (ARMv6T2/ARMv7+ only)"
  IMovtSym _ _ _ -> Just "ARMv6 refuses MOVT+reloc (ARMv6T2/ARMv7+ only)"
  ISdiv _ _ _ _ -> Just "ARMv6 refuses SDIV (no IDIV in ARMv6 ARM state)"
  IUdiv _ _ _ _ -> Just "ARMv6 refuses UDIV (no IDIV in ARMv6 ARM state)"
  _ -> Nothing

-- | 'True' iff the instruction is inside the ARMv6 subset.
armv6Legal :: Instr -> Bool
armv6Legal = isNothing . armv6Refuses

-- | ARMv6-legal constant materialisation: @MOV d, #b0@ then one
-- @ORR d, d, #bi@ per nonzero higher byte. Every emitted operand is
-- a single byte at a byte lane, hence accepted by
-- 'Arm32Imm.encodeModImm' (byte @i@ rotates with field @(16-4*i)@
-- mod 16); the sequence is at most 4 instructions, uses no
-- @MOVW@\/@MOVT@, and needs no literal pool. @0@ maps to a single
-- @MOV d, #0@.
lowerConstV6 :: Gpr -> Word32 -> [Instr]
lowerConstV6 d w =
  let byte i = (w `shiftR` (8 * i)) .&. 0xFF
      orr i = IOrr False C_AL d d (OpImm (byte i `shiftL` (8 * i)))
  in IMov False C_AL d (OpImm (byte 0)) : [orr i | i <- [1 .. 3], byte i /= 0]

-- | ARMv6 division: unconditional @__aeabi_*@ RTABI libcalls (the
-- quotient-only helpers when no remainder is wanted, the @*mod@
-- helpers returning @(quot, rem)@ in @(r0, r1)@ otherwise), mirroring
-- the no-IDIV branch of 'Arm32CodeGen.genDivMod'. Never emits
-- @SDIV@\/@UDIV@.
lowerDivV6 :: Bool -> Gpr -> Maybe Gpr -> Gpr -> Gpr -> [Instr]
lowerDivV6 isSigned q mr a b =
  let helper = case (isSigned, mr) of
        (True, Nothing) -> "__aeabi_idiv"
        (True, Just _) -> "__aeabi_idivmod"
        (False, Nothing) -> "__aeabi_uidiv"
        (False, Just _) -> "__aeabi_uidivmod"
  in [ IMov False C_AL (Gpr 0) (OpReg a)
     , IMov False C_AL (Gpr 1) (OpReg b)
     , IBl helper
     , IMov False C_AL q (OpReg (Gpr 0))
     ]
     ++ case mr of
          Nothing -> []
          Just r -> [IMov False C_AL r (OpReg (Gpr 1))]
