-- SPDX-License-Identifier: Apache-2.0
-- | Slices 1-2: z/Architecture (@s390x@) NCG binary encoder.
--
-- Slice 1 covers the literal-pool-free integer subset: 16x64-bit GPRs
-- (@%r0@..@%r15@), @IIHF@\/@IILF@\/@LGFI@ immediate materialisation,
-- PC-relative @LARL@\/@BRASL@, @BRC@\/@BCR@ branches, RRE arithmetic
-- (@AGR@\/@SGR@\/@LGR@\/@CGR@\/@MSGR@), RI-a halfword immediates
-- (@LGHI@\/@AGHI@\/@CGHI@\/@MGHI@), @SRLG@ shifts, RXY @STG@\/@LG@
-- spills and RS-a @CSG@ atomics with the @BCR 14,0@ serialization
-- idiom. All multi-byte fields are big-endian.
--
-- Slice 2 adds IEEE-754 double-precision BFP: RX-a @LD@\/@STD@ loads
-- and stores, RXE @ADB@\/@SDB@\/@MDB@\/@DDB@ memory arithmetic, RRE
-- @CDBR@ compare, @CDGBR@ (fixed-to-BFP) and RRF @CGDBR@ (BFP-to-fixed
-- with @M3@ rounding) conversions, the RIL @BRCL@ long branch for
-- tail calls, and the multi-argument stack-spill calling convention
-- (@%r2@..@%r6@ + @%f0@,@%f2@,@%f4@,@%f6@ + 160-byte save area).
--
-- Slice 3 adds the atomic, thread-local-storage and Vector Facility
-- subset: word compare-and-swap (@CS@, RS-a @BA@) and double-wide
-- compare-and-swap (@CDSG@, RSY-a @EB..3E@, even register pairs only)
-- with the @BCR 14,0@\/@BCR 15,0@ serialization idiom, Initial-Exec
-- and Local-Exec TLS access (@EAR %r,%a0@, RRE @B2 4F@; @LGRL@
-- @R_390_TLS_IEENT@ via the GOT entry; @AGFI@ @R_390_TLS_LE64@ adding
-- the linker-computed TP-relative addend to the thread pointer), and
-- Vector Facility SIMD (@VLEIB@\/@VLEIG@ byte\/doubleword element
-- insert, VRI-a @E7..40@\/@E7..42@; @VFA@-family FP add, VRR-c
-- @E7..E3@, with @VFADB@ pinning @M6=3@ for BFP-long lanes).
-- See Note [s390x relocation numbers] for the TLS pair (@49@, @51@).
--
-- Slice 4 adds the register BFP subset: double arithmetic
-- (@ADBR@\/@SDBR@\/@MDBR@\/@DDBR@, RRE @B3 1A@-@1D@), short arithmetic
-- (@AEBR@\/@SEBR@\/@MEBR@\/@DEBR@, RRE @B3 0A@-@0D@, short datum in
-- FPR bits 0-31 with bits 32-63 preserved), conversions (@CDFBR@
-- fixed-32 to long @B3 95@, @CFDBR@ long to fixed-32 @B3 99@ with an
-- RRF-e @M3@ rounding field fail-closed above 7), bit moves (@LDGR@
-- @B3 C1@ GPR-to-FPR, @LGDR@ @B3 CD@ FPR-to-GPR), the register-save
-- frame prologue pair (@STMG@\/@LMG@, RSY-a @EB 24@\/@EB 04@; the
-- canonical prologue stores @%r6..%r15@ at @48(%r15)@ and the
-- callee-saved @%f8..%f15@ in the frame extension), and dynamic
-- shared-library dispatch (@BRASL@ via @R_390_PLT32DBL@,
-- @LARL@ via @R_390_GOTENT@).
--
-- Slice 5 adds the 128-bit extended-integer pair: @MLG@ (RXY-a
-- @E3..86@, 64x64-to-128 unsigned multiply into an even-odd pair) and
-- @DLG@ (RXY-a @E3..87@, 128-by-64 unsigned divide with the quotient
-- in the odd register and the remainder in the even register), plus
-- the sibling tail-call relaxation check ('checkSiblingTailCall'):
-- a cross-object tail call is exactly a full frame tear-down followed
-- by an unconditional @BRCL@, so the callee reuses the caller's frame
-- with the stack alignment and register invariants intact.
--
-- Slice 6 adds the z15 128-bit SIMD vector save\/restore and integer
-- and FP arithmetic subset: @VLM@\/@VSTM@ (VRS-b @E7..96@\/@E7..9E@,
-- 16-byte-aligned vector spill), @VAB@\/@VAF@\/@VAG@ byte\/word\/
-- doubleword lane adds (VRR-c @E7..F8@\/@FA@\/@FB@, @M6=0@) and
-- @VFMDB@ BFP-double lane multiply (VRR-c @E7..E7@, @M6=3@ like
-- @VFADB@), all 6-byte forms with the RXB extension byte in the fifth
-- byte (bits 3, 2, 1 carry @v1x@, @v2x@, @v3x@; bit 0 is reserved and
-- fails closed), plus the @CDSG@ CAS-loop primitive ('casLoop128':
-- even-pair @CDSG@, retry-on-@CC1@ @BRC@, @BCR 14,0@ serialization
-- fence) and the @.got.plt@ lazy-binding relocation
-- @R_390_JMP_SLOT@ (See Note [s390x relocation numbers]).
--
-- Slice 7 adds the access-register thread-pointer TLS pair, the
-- conditional load\/store pair, and the PC-relative literal pool: the
-- @EAR %rN,%a0@\/@EAR %rN,%a1@ thread-pointer combine (TP is
-- @(%a0 << 32) | %a1@, built with @SLLG@; See Note [s390x
-- access-register thread pointer]), @LOCG@\/@STOCG@ (RSY-b @EB..E2@\/
-- @EB..E3@, the 6-byte memory\/displacement conditional forms with the
-- @M3@ mask in the low nibble of the second byte; See Note [s390x
-- conditional load and store]), @LRL@\/@STRL@ (RIL-b @C4 0D@\/@C4 0F@,
-- 32-bit PC-relative pool access via @R_390_PC32DBL@; See Note [s390x
-- literal pool]), and the @R_390_TLS_IE64@ absolute-64 GOT-entry
-- Initial-Exec relocation (See Note [s390x relocation numbers]).
--
-- Slice 8 adds the variadic-ABI register-save prologue, the
-- execute-relative hint, and the compact compare-and-branch pair: the
-- @STMG %r2,%r6,8(%r15)@ + @STD %f0\/%f2\/%f4\/%f6@ incoming-argument
-- spill ('variadicPrologue', valid only for frames covering the 160-byte
-- backchain save area; See Note [s390x variadic prologue and compact
-- sequences]), @EXRL@ (RIL-b @C6 0D@ via @R_390_PC32DBL@, executing one
-- target instruction inline), @AGSI@ (SIY @EB..7A@, 64-bit memory add of
-- a signed-8 immediate), and @CGIJ@ (RIE @EC..7C@, compare-GPR-with-
-- signed-8-and-branch via @R_390_PC16DBL@ patched into the middle
-- halfword field with 'SRelocAt'; the 16-bit halfword offset shares the
-- 'halfwordReloc' range choke point with @BRC@).
--
-- Slice 9 adds the z/Architecture vector packed\/SIMD extension and the
-- scalar BFP FMA\/conversion subset: @VLR@\/@VZERO@ register moves (VRR-a
-- @E7..24@\/@E7..65@), @VPDI@ doubleword permute (VRR-c @E7..84@ with
-- the @ES@ element-size selector 0..3), @VPERM@ byte permute (VRR-b
-- @E7..8C@, four vector operands), @VLL@\/@VSTL@ length-directed vector
-- load\/store (VRX @E7..12@\/@E7..13@, length in a GPR, accesses pinned
-- inside one 16-byte line), scalar BFP-double add and
-- multiply-subtract @WFADB@ (VRR-c @E7..E5@) and @WFMSB@ (VRR-b
-- @E7..E2@, four vector operands), and the rounding-mode @CDFBRA@\/
-- @CGDBRA@ conversions (RRF @B3 95@\/@B3 A9@ with @M3@ 0..7 and the
-- @M4@ mask pinned to zero). See Note [s390x Slice 9 vector packed
-- extension] for the formats, the explicit RXB extension-bit
-- computation, and the fail-closed bounds.
--
-- Slice 10 adds the 4KiB stack-clash probe subset and the TLS
-- General\/Local-Dynamic call relaxation: @LAY@ (RXY-a @E3..71@, the
-- 20-bit load-address form the probe loop uses to snapshot @%r15@),
-- @BRCT@ (RI-b @A7..6@, the decrement-and-branch loop close), @XC@
-- (SS-a @D7@, the byte-wise exclusive-or probe the guard store
-- alternates with), the inline and loop probe generators
-- ('stackClashProbes', 'stackProbeLoop') that touch one guard word per
-- 4096-byte page of a large Haskell STG\/FFI frame, and the
-- General-Dynamic\/Local-Dynamic call markers (@STLS_GDCall@,
-- @STLS_LDCall@: @BRASL@ via @R_390_TLS_GDCALL@\/@R_390_TLS_LDCALL@)
-- with the Local-Exec relaxation ('relaxTlsCallToLE': @BRASL@ to a
-- @BCR 0,0@ nop sled, @LARL@ to @LGFI@ with the TP-relative offset).
-- See Note [s390x Slice 10 stack clash probes] and Note [s390x Slice 10
-- TLS GD/LD relaxation] for the stride invariants and the relaxation
-- shape.
--
-- Slice 11 adds the @>= 4GB@ long-branch island planner and the
-- large-TOC GOT spill sequences: 'needsBranchIsland' decides whether a
-- @PC32DBL@ site reaches its target directly or needs the
-- @LARL %r1,.Lgot_stub ; LG %r1,0(%r1) ; BR %r1@ island
-- ('branchIsland'), the @R_390_GOT20@ (@SLGRL20@, RIL-b @C4 08@, 20-bit
-- GOT-offset field) and @R_390_GOT64@ (@SGOT64Slot@, absolute 64-bit
-- GOT-entry slot) relocation kinds join @R_390_GOTENT@, and the ELF64
-- @.init_array@\/@.fini_array@ constructor sections with their
-- @DT_INIT_ARRAY@\/@DT_INIT_ARRAYSZ@ dynamic entries are emitted and
-- executed in order (See Note [s390x Slice 11 long-branch islands and
-- large TOC] and Note [s390x Slice 11 constructors and dynamic
-- tags]).
--
-- Opcode provenance: IBM z/Architecture Principles of Operation,
-- RIL-a\/RIL-b (@C0@ group: @LARL=0@, @LGFI=1@, @BRCL=4@, @BRASL=5@,
-- @IIHF=8@, @IILF=9@), RI-a (@A7@ group: @BRC=4@, @LGHI=9@,
-- @AGHI=11@, @MGHI=13@, @CGHI=15@), RRE (@B9@: @LGR=4@, @AGR=8@,
-- @SGR=9@, @MSGR=12@, @CGR=32@; @B3@: @CDBR=25@, @CDGBR=A5@),
-- RRF-e (@B3@: @CGDBR=A9@ with @M3@ rounding), RX-a float
-- (@LD=104@, @STD=96@), RXE (@ED@: @ADB=26@, @SDB=27@, @MDB=28@,
-- @DDB=29@), RXY-a (@E3@: @LG=4@, @STG=36@), RSY-a (@EB@:
-- @SRLG=13@), RS-a (@EB@: @CSG=48@), RR (@07@: @BCR@).
-- Cross-corroborated against GNU @binutils@ @s390-opc.txt@
-- (@b31a adbr@, @b319 cdbr@, @ed..1a adb@, @b3a5 cdgbr RRE_RR@,
-- @b3a9 cgdbr RRF_U0RF@, @c004 brcl RIL_UP@), LLVM
-- @SystemZInstrFP.td@ (@MDBR 0xB31C@, @DDBR 0xB31D@), QEMU
-- @target-s390x@ (@F(0xb31c, MDBR, RRE)@, @C(0xc004, BRCL, RIL_c)@),
-- the V8 @constants-s390.h@ table (@CDBR = 0xB319@, @CDFBR = 0xB395@),
-- the Linux @arch/s390/kernel/traps.c@ decoder (@STD=0x60@,
-- @LD=0x68@), and the GAS @opcode64.d@ goldens
-- (@b3 a5 00 69 cdgbr@, @b3 a9 f0 69 cgdbr@). Slice 4 reuses the same
-- sources: register BFP arithmetic (@ADBR=0xB31A@-@DDBR=0xB31D@ and
-- @AEBR=0xB30A@-@DEBR=0xB30D@ per LLVM @SystemZInstrFP.td@),
-- @CFDBR=0xB399@ (RRF-e sibling of @CGDBR@), @LDGR=0xB3C1@ and
-- @LGDR=0xB3CD@ bit moves, @STMG=0xEB24@\/@LMG=0xEB04@ (RSY-a, same
-- skeleton as @CSG@\/@CDSG@), and the RIL dispatch pair (@BRASL@ via
-- @PLT32DBL@, @LARL@ via @GOTENT@).
-- Relocation numbers are the System V values corroborated against
-- @musl@ @elf.h@: @R_390_PC16DBL=17@, @R_390_PC32DBL=19@,
-- @R_390_64=22@. The PIC pair added here (@R_390_PLT32DBL=20@,
-- @R_390_GOTENT=26@) fills the two position-independent slots of the
-- same System V s390x supplement table run (@17@-@26@: @PC16DBL@,
-- @PLT16DBL@, @PC32DBL@, @PLT32DBL@, @GOTPCDBL@, @64@, @PC64@,
-- @GOT64@, @PLT64@, @GOTENT@); See Note [s390x relocation numbers].
module S390xBinaryEncode
  ( Reg (..)
  , mkReg
  , r0, r1, r2, r3, r4, r5, r6, r7
  , r8, r9, r10, r11, r12, r13, r14, r15
  , regLink
  , regSP
  , FReg (..)
  , mkFReg
  , f0, f2, f4, f6
  , VReg (..)
  , mkVReg
  , v0, v1, v2, v3, v4, v5, v6, v7
  , v8, v9, v10, v11, v12, v13, v14, v15
  , v16, v17, v18, v19, v20, v21, v22, v23
  , v24, v25, v26, v27, v28, v29, v30, v31
  , S390xInstr (..)
  , SEnc (..)
  , SRelocKind (..)
  , encodeInstr
  , encodeProc
  , collectLabels
  , instrLen
  , matConst
  , emS390
  , elfDataMSB
  , elfClass64
  , relocNumber
  , resolveReloc
  , halfwordReloc
  , saveAreaBytes
  , slotBackChain
  , slotArgGPR
  , slotArgFPR
  , slotSavedGPR
  , slotSavedFPR
  , slotStackArg
  , argGPRs
  , argFPRs
  , mkFrame
  , dropFrame
  , mkPrologue
  , mkEpilogue
  , tailCall
  , checkSiblingTailCall
  , casLoop128
  , checkLiteralAlign
  , rxbFor
  , checkRxbParity
  , checkVllLine
  , tlsLETemplate
  , tlsIE64Template
  , variadicFrameMin
  , checkVariadicFrame
  , checkStmgRange
  , variadicPrologue
  , checkExrlTarget
  , probeStrideBytes
  , stackProbePages
  , stackClashProbes
  , stackProbeLoop
  , relaxTlsCallToLE
  , relaxTlsGdToLE
  , relaxTlsLdToLE
  , needsBranchIsland
  , branchIsland
  , checkBranchAlign
  , got20Range
  ) where

import Data.Bits (shiftL, shiftR, testBit, xor, (.&.))
import Data.Int (Int32, Int64)
import Data.Word (Word8, Word16, Word32, Word64)

-- | A z/Architecture general-purpose register @%r0@..@%r15@.
newtype Reg = Reg { regNum :: Int } deriving (Eq, Ord, Show)

-- | Fail-closed register construction: only @0..15@ are valid.
mkReg :: Int -> Maybe Reg
mkReg n
  | n >= 0 && n <= 15 = Just (Reg n)
  | otherwise = Nothing

r0, r1, r2, r3, r4, r5, r6, r7 :: Reg
r0 = Reg 0
r1 = Reg 1
r2 = Reg 2
r3 = Reg 3
r4 = Reg 4
r5 = Reg 5
r6 = Reg 6
r7 = Reg 7

r8, r9, r10, r11, r12, r13, r14, r15 :: Reg
r8 = Reg 8
r9 = Reg 9
r10 = Reg 10
r11 = Reg 11
r12 = Reg 12
r13 = Reg 13
r14 = Reg 14
r15 = Reg 15

-- | Link register (return address for @BRASL@).
regLink :: Reg
regLink = r14

-- | Stack pointer (callee kernels spill against @%r15@).
regSP :: Reg
regSP = r15

-- | A z/Architecture binary-floating-point register @%f0@..@%f15@.
-- Doubles live in any FPR; the ELF ABI passes them in the even
-- registers @%f0@,@%f2@,@%f4@,@%f6@.
newtype FReg = FReg { fRegNum :: Int } deriving (Eq, Ord, Show)

-- | Fail-closed FPR construction: only @0..15@ are valid.
mkFReg :: Int -> Maybe FReg
mkFReg n
  | n >= 0 && n <= 15 = Just (FReg n)
  | otherwise = Nothing

-- | ABI floating-point argument registers (even only, per the ELF
-- psABI: the first four double arguments arrive here).
f0, f2, f4, f6 :: FReg
f0 = FReg 0
f2 = FReg 2
f4 = FReg 4
f6 = FReg 6

-- | A Vector Facility register @%v0@..@%v31@. Each holds 128 bits
-- (sixteen bytes, eight halfwords, four words, two doublewords, or
-- two BFP-long lanes); the fifth address bit travels in the RXB
-- nibble (see 'encVRIa' and 'encVRRc').
newtype VReg = VReg { vRegNum :: Int } deriving (Eq, Ord, Show)

-- | Fail-closed vector register construction: only @0..31@ are valid.
mkVReg :: Int -> Maybe VReg
mkVReg n
  | n >= 0 && n <= 31 = Just (VReg n)
  | otherwise = Nothing

v0, v1, v2, v3, v4, v5, v6, v7 :: VReg
v0 = VReg 0
v1 = VReg 1
v2 = VReg 2
v3 = VReg 3
v4 = VReg 4
v5 = VReg 5
v6 = VReg 6
v7 = VReg 7

v8, v9, v10, v11, v12, v13, v14, v15 :: VReg
v8 = VReg 8
v9 = VReg 9
v10 = VReg 10
v11 = VReg 11
v12 = VReg 12
v13 = VReg 13
v14 = VReg 14
v15 = VReg 15

v16, v17, v18, v19, v20, v21, v22, v23 :: VReg
v16 = VReg 16
v17 = VReg 17
v18 = VReg 18
v19 = VReg 19
v20 = VReg 20
v21 = VReg 21
v22 = VReg 22
v23 = VReg 23

v24, v25, v26, v27, v28, v29, v30, v31 :: VReg
v24 = VReg 24
v25 = VReg 25
v26 = VReg 26
v27 = VReg 27
v28 = VReg 28
v29 = VReg 29
v30 = VReg 30
v31 = VReg 31

-- | Slice 1 integer subset plus the Slice 2 BFP, @BRCL@ and
-- calling-convention subset.
data S390xInstr
  = SIIHF !Reg !Word32 -- ^ insert high 32 bits, low half preserved
  | SIILF !Reg !Word32 -- ^ insert low 32 bits, high half preserved
  | SLGFI !Reg !Int32 -- ^ sign-extended 32-bit load
  | SLGHI !Reg !Int -- ^ sign-extended 16-bit load (-32768..32767)
  | SLARL !Reg !String -- ^ PC-relative address of a label
  | SBRASL !Reg !String -- ^ call a label (link = PC+6)
  | SBRC !Int !String -- ^ branch on mask (0..15) to a label
  | SBR !Reg -- ^ unconditional register branch (@BCR 15,r@)
  | SBCR !Int !Reg -- ^ branch on mask (0..15); @R2=0@ serializes
  | SAGR !Reg !Reg -- ^ 64-bit add
  | SSGR !Reg !Reg -- ^ 64-bit subtract
  | SLGR !Reg !Reg -- ^ 64-bit copy
  | SCGR !Reg !Reg -- ^ 64-bit signed compare (sets CC)
  | SMSGR !Reg !Reg -- ^ 64-bit signed multiply, low 64 kept
  | SAGHI !Reg !Int -- ^ add sign-extended 16-bit immediate
  | SCGHI !Reg !Int -- ^ compare against sign-extended 16-bit
  | SMGHI !Reg !Int -- ^ multiply by sign-extended 16-bit
  | SSRLG !Reg !Int -- ^ in-place logical right shift by 0..63
  | SSTG !Reg !Int !Reg -- ^ spill: @STG src,disp(base)@, disp 0..4095
  | SLG !Reg !Int !Reg -- ^ reload: @LG dst,disp(base)@, disp 0..4095
  | SCSG !Reg !Reg !Int !Reg -- ^ @CSG r1,r3,disp(base)@, disp 0..4095
  | SLD !FReg !Int !Reg -- ^ BFP load: @LD f,disp(base)@, disp 0..4095
  | SSTD !FReg !Int !Reg -- ^ BFP store: @STD f,disp(base)@, disp 0..4095
  | SADB !FReg !Int !Reg -- ^ BFP add: @ADB f,disp(base)@, 20-bit disp
  | SSDB !FReg !Int !Reg -- ^ BFP subtract: @SDB f,disp(base)@
  | SMDB !FReg !Int !Reg -- ^ BFP multiply: @MDB f,disp(base)@
  | SDDB !FReg !Int !Reg -- ^ BFP divide: @DDB f,disp(base)@
  | SCDBR !FReg !FReg -- ^ BFP compare: @CDBR a,b@, sets CC (3 = unordered)
  | SCDGBR !FReg !Reg -- ^ fixed-to-BFP: @CDGBR f,r@ (signed 64-bit to double)
  | SCGDBR !Reg !FReg !Int -- ^ BFP-to-fixed: @CGDBR r,f,m3@, @M3@ rounding 0..15
  | SBRCL !Int !String -- ^ long branch on mask (0..15) to a label
  | SJG !String -- ^ unconditional long jump (@JG@ = @BRCL 15@, RIL-c)
  | SCS !Reg !Reg !Int !Reg -- ^ @CS r1,r3,disp(base)@, disp 0..4095
  | SCDSG !Reg !Reg !Int !Reg -- ^ @CDSG r1,r3,disp(base)@, even pairs only
  | SEAR !Reg !Int -- ^ @EAR r,a@: copy access register @a@ (0..15) to @r@
  | SAGFI !Reg !Int -- ^ @AGFI r,i@: add signed-32 immediate, RIL-a @C2 8@
  | STLS_IE !Reg !String -- ^ @LGRL r,sym\@indntpoff@: IE GOT entry (RK_TLS_IEENT)
  | STLS_LE !Reg !String -- ^ @AGFI r,sym\@tpoff@: LE TP-relative addend (RK_TLS_LE64)
  | SVLEIB !VReg !Int !Int -- ^ @VLEIB v1,i2,m3@: insert byte, i2 signed-16, m3 0..15
  | SVLEIG !VReg !Int !Int -- ^ @VLEIG v1,i2,m3@: insert doubleword, m3 0..15 (lanes 0..1)
  | SVFA !VReg !VReg !VReg !Int -- ^ @VFA v1,v2,v3,m6@: FP add, @M6@ size 0..15
  | SVFADB !VReg !VReg !VReg -- ^ @VFADB v1,v2,v3@: BFP-long add (@M6=3@)
  | SADBR !FReg !FReg -- ^ BFP-double add: @ADBR a,b@, RRE @B3 1A@
  | SSDBR !FReg !FReg -- ^ BFP-double subtract: @SDBR a,b@, RRE @B3 1B@
  | SMDBR !FReg !FReg -- ^ BFP-double multiply: @MDBR a,b@, RRE @B3 1C@
  | SDDBR !FReg !FReg -- ^ BFP-double divide: @DDBR a,b@, RRE @B3 1D@
  | SAEBR !FReg !FReg -- ^ BFP-short add: @AEBR a,b@, RRE @B3 0A@
  | SSEBR !FReg !FReg -- ^ BFP-short subtract: @SEBR a,b@, RRE @B3 0B@
  | SMEBR !FReg !FReg -- ^ BFP-short multiply: @MEBR a,b@, RRE @B3 0C@
  | SDEBR !FReg !FReg -- ^ BFP-short divide: @DEBR a,b@, RRE @B3 0D@
  | SCDFBR !FReg !Reg -- ^ fixed-32 to BFP-long: @CDFBR f,r@, RRE @B3 95@
  | SCFDBR !Reg !FReg !Int -- ^ BFP-long to fixed-32: @CFDBR r,f,m3@, RRF-e @B3 99@, @M3@ 0..7
  | SLDGR !FReg !Reg -- ^ GPR-to-FPR bit move: @LDGR f,r@, RRE @B3 C1@
  | SLGDR !Reg !FReg -- ^ FPR-to-GPR bit move: @LGDR r,f@, RRE @B3 CD@
  | SSTMG !Reg !Reg !Int !Reg -- ^ @STMG r1,r3,disp(base)@, disp 0..4095 (range wraps through @%r0@)
  | SLMG !Reg !Reg !Int !Reg -- ^ @LMG r1,r3,disp(base)@, disp 0..4095 (range wraps through @%r0@)
  | SPLTCall !Reg !String -- ^ @BRASL r,plt@: dynamic call via @R_390_PLT32DBL@
  | SGOTAddr !Reg !String -- ^ @LARL r,got@: GOT-entry address via @R_390_GOTENT@
  | SMLG !Reg !Int !Reg -- ^ @MLG r,disp(base)@: 64x64-to-128 multiply, even pair only
  | SDLG !Reg !Int !Reg -- ^ @DLG r,disp(base)@: 128-by-64 divide, even pair only
  | SVLM !VReg !Int !Reg -- ^ @VLM v1,disp(base)@: load one vector, 16-aligned disp
  | SVSTM !VReg !Int !Reg -- ^ @VSTM v1,disp(base)@: store one vector, 16-aligned disp
  | SVAB !VReg !VReg !VReg -- ^ @VAB v1,v2,v3@: byte-lane add, VRR-c @E7..F8@
  | SVAF !VReg !VReg !VReg -- ^ @VAF v1,v2,v3@: word-lane add, VRR-c @E7..FA@
  | SVAG !VReg !VReg !VReg -- ^ @VAG v1,v2,v3@: doubleword-lane add, VRR-c @E7..FB@
  | SVFMDB !VReg !VReg !VReg -- ^ @VFMDB v1,v2,v3@: BFP-double multiply (@M6=3@)
  | SSLLG !Reg !Int -- ^ @SLLG d,amt@: shift left by 0..63 (RSY-a @EB..0D@)
  | SLOCG !Reg !Int !Reg !Int -- ^ @LOCG r1,disp(base),mask@: 64-bit load if CC in mask (RSY-b @EB..E2@), disp 0..4095, mask 0..15
  | SSTOCG !Reg !Int !Reg !Int -- ^ @STOCG r1,disp(base),mask@: 64-bit store if CC in mask (RSY-b @EB..E3@), disp 0..4095, mask 0..15
  | SLRL !Reg !String -- ^ @LRL r,pool@: 32-bit PC-relative pool load (RIL-b @C4 0D@ via @R_390_PC32DBL@)
  | SSTRL !Reg !String -- ^ @STRL r,pool@: 32-bit PC-relative pool store (RIL-b @C4 0F@ via @R_390_PC32DBL@)
  | SEXRL !Reg !String -- ^ @EXRL r,target@: execute one target instruction (RIL-b @C6 0D@ via @R_390_PC32DBL@)
  | SAGSI !Int !Reg !Int -- ^ @AGSI disp(base),imm@: 64-bit memory add of signed-8 (SIY @EB..7A@), disp 0..4095, imm -128..127
  | SCGIJ !Reg !Int !Int !String -- ^ @CGIJ r,imm,mask,label@: compare GPR with signed-8 and branch (RIE @EC..7C@ via @R_390_PC16DBL@ middle field), imm -128..127, mask 0..15
  | SVLR !VReg !VReg -- ^ @VLR d,a@: vector register copy, VRR-a @E7..24@
  | SVZERO !VReg -- ^ @VZERO d@: zero a vector register, VRR-a @E7..65@
  | SVPDI !VReg !VReg !VReg !Int -- ^ @VPDI d,a,b,es@: doubleword permute, VRR-c @E7..84@, @ES@ 0..3
  | SVPERM !VReg !VReg !VReg !VReg -- ^ @VPERM d,a,b,c@: byte permute by @c@, VRR-b @E7..8C@
  | SVLL !VReg !Reg !Int !Reg -- ^ @VLL v,len,disp(base)@: load @len@ bytes, VRX @E7..12@, length in a GPR
  | SVSTL !VReg !Reg !Int !Reg -- ^ @VSTL v,len,disp(base)@: store @len@ bytes, VRX @E7..13@, length in a GPR
  | SWFADB !VReg !VReg !VReg !Int -- ^ @WFADB d,a,b,m@: scalar BFP-double add, VRR-c @E7..E5@, @M@ 0..7
  | SWFMSB !VReg !VReg !VReg !VReg !Int -- ^ @WFMSB d,a,b,c,m@: scalar BFP-double multiply-subtract, VRR-b @E7..E2@, @M@ 0..7
  | SCDFBRA !FReg !Reg !Int -- ^ fixed-32 to BFP-long with rounding: @CDFBRA f,r,m3@, RRF @B3 95@, @M3@ 0..7
  | SCGDBRA !Reg !FReg !Int -- ^ BFP-long to fixed-64 with rounding: @CGDBRA r,f,m3@, RRF @B3 A9@, @M3@ 0..7
  | SLAY !Reg !Int !Reg -- ^ @LAY d,disp(base)@: load address, RXY-a @E3..71@, disp 0..4095
  | SBRCT !Reg !String -- ^ @BRCT r,label@: decrement low 32 bits, branch unless zero (RI-b @A7..6@ via @R_390_PC16DBL@)
  | SXC !Int !Int !Reg !Int !Reg -- ^ @XC len,disp1(base1),disp2(base2)@: 1..256-byte exclusive-or, SS-a @D7@, disps 0..4095
  | STLS_GDCall !Reg !String -- ^ @BRASL r,__tls_get_offset@: General-Dynamic resolver call via @R_390_TLS_GDCALL@
  | STLS_LDCall !Reg !String -- ^ @BRASL r,__tls_get_offset@: Local-Dynamic resolver call via @R_390_TLS_LDCALL@
  | SLGRL20 !Reg !String -- ^ @LGRL r,got\@GOT20@: large-TOC GOT load via @R_390_GOT20@
  | SGOT64Slot !String -- ^ 8-byte absolute GOT-entry slot via @R_390_GOT64@
  | SLabel !String
  | SComment !String
  deriving (Eq, Ord, Show)

-- | An encoded instruction: raw big-endian bytes, a placeholder
-- plus a PC-relative relocation resolved by the oracle\/linker, or a
-- placeholder with a relocation patched into a middle field. 'SReloc'
-- splices the resolved field over the placeholder tail (every RIL and
-- RSY-b field is trailing); 'SRelocAt' splices it at the given byte
-- offset instead (the 'SCGIJ' @RI4@ halfword lives in bytes 2-3 with
-- the @I2@ immediate and @0x7C@ opcode after it). The offset must land
-- the whole patch inside the placeholder; anything else fails closed
-- at link time.
data SEnc
  = SWord ![Word8]
  | SReloc !SRelocKind !String ![Word8]
  | SRelocAt !SRelocKind !String !Int ![Word8]
  deriving (Eq, Ord, Show)

-- | ELF64 s390x relocation kinds: the Slice 1 static trio, the PIC
-- pair, and the Slice 3 TLS pair. See Note [s390x relocation numbers]
-- for the numbering provenance and the per-kind resolution domains.
data SRelocKind
  = RK_PC16DBL -- ^ @R_390_PC16DBL@: @(S+A-P)>>1@ for @BRC@
  | RK_PC32DBL -- ^ @R_390_PC32DBL@: @(S+A-P)>>1@ for @LARL@\/@BRASL@
  | RK_PLT32DBL -- ^ @R_390_PLT32DBL@: @(L+A-P)>>1@, @L@ = PLT slot
  | RK_GOTENT -- ^ @R_390_GOTENT@: @(G+A-P)>>1@, @G@ = GOT entry address
  | RK_ABS64 -- ^ @R_390_64@: absolute 64-bit (info-table slots)
  | RK_TLS_IEENT -- ^ @R_390_TLS_IEENT@: @(G+A-P)>>1@, @G@ = IE GOT entry
  | RK_TLS_LE64 -- ^ @R_390_TLS_LE64@: signed-32 TP-relative addend
  | RK_TLS_IE64 -- ^ @R_390_TLS_IE64@: absolute-64 GOT-entry address for Initial-Exec
  | RK_JMPSLOT -- ^ @R_390_JMP_SLOT@: absolute 64-bit @.got.plt@ slot (@L@ = PLT slot)
  | RK_TLS_GDCALL -- ^ @R_390_TLS_GDCALL@: @(L+A-P)>>1@, @L@ = resolver PLT slot
  | RK_TLS_LDCALL -- ^ @R_390_TLS_LDCALL@: @(L+A-P)>>1@, @L@ = resolver PLT slot
  | RK_GOT20 -- ^ @R_390_GOT20@: 20-bit GOT-offset field, even displacement only
  | RK_GOT64 -- ^ @R_390_GOT64@: absolute 64-bit GOT-entry address
  deriving (Eq, Ord, Show, Enum, Bounded)

-- Note [s390x relocation numbers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The numbers come from the System V s390x ABI supplement relocation
-- table, the same source (via @musl@ @elf.h@) that pinned Slice 1's
-- @R_390_PC16DBL=17@, @R_390_PC32DBL=19@ and @R_390_64=22@. The PIC
-- pair added here sits in the same contiguous table run:
--
-- @
-- 17 R_390_PC16DBL    18 R_390_PLT16DBL
-- 19 R_390_PC32DBL    20 R_390_PLT32DBL
-- 21 R_390_GOTPCDBL   22 R_390_64
-- 23 R_390_PC64       24 R_390_GOT64
-- 25 R_390_PLT64      26 R_390_GOTENT
-- @
--
-- Every @*DBL@ computation halves a byte delta, so the assembler and
-- the linker alike must reject odd (halfword-misaligned) deltas; the
-- shared 'halfwordReloc' check enforces that plus the signed-32-bit
-- halfword range for all three 32-bit @*DBL@ kinds. @R_390_PLT32DBL@
-- resolves against the PLT slot address (@L@), @R_390_GOTENT@ against
-- the GOT entry address (@G@): passing a direct symbol address to
-- either is a caller bug the verifier cannot see, so the check suite
-- pins each kind's number and domain separately.
--
-- The Slice 6 @.got.plt@ lazy-binding kind @R_390_JMP_SLOT=11@
-- ("Create PLT entry") lives in the older ESA half of the same table,
-- corroborated against @binutils@ @include\/elf\/s390.h@
-- (@RELOC_NUMBER (R_390_JMP_SLOT, 11)@), Linux UAPI
-- @arch\/s390\/include\/uapi\/asm\/elf.h@ (@#define R_390_JMP_SLOT 11@),
-- and elfcpp @s390.h@. Its HOWTO patches an absolute 64-bit @.got.plt@
-- slot against the PLT slot address (@L@): unlike the halved @*DBL@
-- kinds it carries no shift and no PC-relativity (like @R_390_64@),
-- but the slot address must be 8-aligned and the @RELA@ addend must be
-- zero (lazy entries resolve at bind time, never by static addend), so
-- 'checkRelaAddend' and 'resolveReloc' fail both closed.
--
-- The Slice 3 TLS pair lives further along the same System V table:
-- @R_390_TLS_IEENT=49@ and @R_390_TLS_LE64=51@ (numbers corroborated
-- against @binutils@ @include\/elf\/s390.h@ @RELOC_NUMBER@ lines, the
-- @glibc@ @readelf@ output @000a00000031 R_390_TLS_IEENT@ \/
-- @000a00000033 R_390_TLS_LE64@, and Linux UAPI
-- @arch\/s390\/include\/uapi\/asm\/elf.h@; the abandoned 2015 elfcpp
-- draft numbering is superseded and not used). Their HOWTO shapes
-- come from @bfd\/elf64-s390.c@: @IEENT@ is @(G+A-P)>>1@ into a
-- 32-bit field exactly like @GOTENT@ (rightshift 1, pc-relative, so
-- it rides the same 'halfwordReloc' choke point with its own domain
-- name), while @LE64@ patches a 32-bit absolute field with no shift
-- and no PC-relativity (the linker-computed signed TP-relative
-- addend the @AGFI@ in the LE sequence adds to the thread pointer
-- from @EAR %r,%a0@). This Note is referenced by the matching
-- verifier Note in @S390xElfReloc@.
--
-- The Slice 7 @R_390_TLS_IE64=48@ ("64 bit address of GOT entry for
-- initial-exec") sits two slots before that pair in the same table
-- (@R_390_TLS_IE32=47@, @R_390_TLS_IE64=48@, @R_390_TLS_IEENT=49@;
-- corroborated against @binutils@ @include\/elf\/s390.h@
-- @RELOC_NUMBER@ lines and Linux UAPI
-- @arch\/s390\/include\/uapi\/asm\/elf.h@). Its HOWTO patches an
-- absolute 64-bit field with no shift and no PC-relativity (like
-- @R_390_64@ and @R_390_JMP_SLOT@): the value is the GOT entry address
-- (@G@), so the slot must be 8-aligned and 'resolveReloc' fails a
-- misaligned target closed. The neighbouring @R_390_TLS_GOTIE12=42@,
-- @R_390_TLS_GOTIE32=43@ and @R_390_TLS_GOTIE64=44@ ("GOT offset for
-- static TLS") are the displacement-field siblings the NCG does not
-- emit: its GOT-relative loads address the entry address, never a
-- folded offset. This Note is referenced by the matching verifier
-- Note in @S390xElfReloc@.
--
-- The Slice 10 General\/Local-Dynamic call tags sit earlier in the same
-- table: @R_390_TLS_GDCALL=38@ ("Tag for function call in general
-- dynamic TLS code") and @R_390_TLS_LDCALL=39@ ("Tag for function call
-- in local dynamic TLS code"; both corroborated against @binutils@
-- @include\/elf\/s390.h@ @RELOC_NUMBER@ lines, @elfcpp\/s390.h@, and
-- Linux UAPI @arch\/s390\/include\/uapi\/asm\/elf.h@). Their HOWTO
-- shapes follow @R_390_PLT32DBL@: the tagged @BRASL@ call resolves
-- @(L+A-P)>>1@ against the resolver PLT slot (@L@), so both ride the
-- shared 'halfwordReloc' choke point, and the static addend must be
-- zero (the tag marks the call for GD-to-LE\/LD-to-LE relaxation, like
-- the zero addend of @R_390_JMP_SLOT@; 'checkRelaAddend' and
-- 'resolveReloc' fail both closed). See Note [s390x Slice 10 TLS GD/LD
-- relaxation] for the relaxation shape.
--
-- The Slice 11 large-TOC pair sits further along the same System V
-- table: @R_390_GOT64=24@ ("64 bit GOT offset", corroborated against
-- @binutils@ @include\/elf\/s390.h@ @RELOC_NUMBER (R_390_GOT64, 24)@ and
-- Linux UAPI @arch\/s390\/include\/uapi\/asm\/elf.h@) and
-- @R_390_GOT20=58@ ("20 bit GOT offset", corroborated against the same
-- @binutils@ table @RELOC_NUMBER (R_390_GOT20, 58)@). Their HOWTO
-- shapes follow the GOT-entry domain (@G@): @GOT64@ patches an absolute
-- 64-bit field with no shift and no PC-relativity (like @R_390_64@, so
-- the slot must be 8-aligned), while @GOT20@ patches a 4-byte
-- even-displacement field whose half must fit the signed 20-bit GOT
-- offset (an odd long displacement has no exact encoding, so
-- 'got20Range' and 'resolveReloc' fail it closed the way
-- 'halfwordReloc' fails odd @*DBL@ deltas). See Note [s390x Slice 11
-- long-branch islands and large TOC].
--
-- Note [s390x Slice 10 stack clash probes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A Haskell STG or FFI frame of 4KiB or more must touch every page it
-- claims, otherwise a guard-page-less stack lets the frame leap over
-- the red zone ('stack clash'). The Slice 10 generators allocate the
-- frame one 4096-byte stride at a time and store a guard word after
-- every step, so no 4KiB page between the old and the new @%r15@
-- escapes a touch: 'stackClashProbes' unrolls the
-- @AGHI %r15,-4096@\/@STG %r0,0(%r15)@ pair per full page plus one
-- @AGHI@\/@STG@ pair for a short remainder, while 'stackProbeLoop'
-- closes the same shape as a counted loop (@LGHI@ count, @CGHI@\/@BRC@
-- zero-trip guard, @LAY@ entry-SP snapshot, @BRCT@ back edge, remainder
-- after the done label). The stride is exactly 'probeStrideBytes'
-- (4096): a shorter step would skip pages, a longer step is not a page
-- probe, so both generators fail closed below 4096 bytes, on
-- non-8-aligned frames, and on a counter that cannot hold the page
-- count; the oracle executes the loop shape with 32-bit @BRCT@ wrap
-- semantics. This Note is referenced by the matching oracle Note in
-- S390xSimOracle and by the Slice 10 checks in S390xRelocUnwindCheck.
--
-- Note [s390x Slice 10 TLS GD/LD relaxation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A General-Dynamic (or Local-Dynamic) TLS access links as a GOT load
-- plus a resolver call: @LARL r,got@ (via @R_390_GOTENT@) followed by
-- @BRASL %r14,__tls_get_offset@ tagged with @R_390_TLS_GDCALL@ (or
-- @R_390_TLS_LDCALL@). When the link is static — every TLS symbol
-- defined locally — the linker relaxes the pair to Local-Exec:
-- 'relaxTlsCallToLE' rewrites the 12-byte @LARL@+@BRASL@ window to
-- @LGFI r,tpoff@ (the TP-relative offset, which must fit signed-32)
-- followed by three @BCR 0,0@ nops (the call unwinds to a nop sled,
-- keeping the 12-byte window size so later sites keep their offsets).
-- The rewrite is only sound for a genuine call pair (a 6-byte @LARL@
-- plus a 6-byte link-setting @BRASL %r14@); anything else, a
-- destination that would clobber @%r14@\/@%r15@, or an out-of-range
-- offset fails closed instead of emitting a crashing sequence. The
-- relaxed bytes execute in the oracle to exactly the loaded offset
-- (simulator execution parity). This Note is referenced by the matching
-- linker checks in S390xRelocUnwindCheck.
--
-- Note [s390x Slice 11 long-branch islands and large TOC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A @R_390_PC32DBL@ site reaches @(S+A-P)>>1@ halfwords: the signed-32
-- @i2@ field spans @+/- 4GiB@ of byte delta, so a cross-DSO call or a
-- @>= 4GB@ text segment that lands outside that window cannot use a
-- direct @BRCL@\/@BRASL@\/@LARL@ and must bounce through a long-branch
-- island. 'needsBranchIsland' is the single decision point: an odd
-- delta fails closed (a halfword-misaligned target has no exact
-- encoding, like every other @*DBL@ kind), an out-of-range delta
-- reports @True@, and anything else reports @False@. 'branchIsland'
-- emits the island for register @r@ and stub label @stub@: @LARL
-- r,stub@ (via @R_390_GOTENT@) loads the stub address, @LG r,0(r)@
-- loads the absolute target through the stub GOT slot, and @BR r@
-- transfers control, so the island is position-independent and the
-- stub slot is the only absolute datum. The island register must be a
-- caller-scratch register (never @%r14@, the link register a call
-- would clobber, nor @%r15@, the stack pointer): anything else fails
-- closed at island-build time instead of emitting a crashing trampoline.
--
-- The large TOC adds two GOT spill sequences next to @GOTENT@. A
-- small-TOC @LARL@ reaches @+/- 4GiB@ of GOT entries; past that the
-- load goes through @R_390_GOT20@ ('SLGRL20': @LGRL r,got\@GOT20@,
-- RIL-b @C4 08@, a 20-bit GOT-offset field that must be even — an
-- unaligned long displacement is a malformed table, not a truncatable
-- value, so 'got20Range' and 'resolveReloc' fail it closed) or through
-- an absolute @R_390_GOT64@ slot ('SGOT64Slot': 8 bytes, 8-aligned,
-- resolved like @R_390_TLS_IE64@ against the GOT entry address @G@).
-- See Note [s390x relocation numbers] for the number provenance.
-- This Note is referenced by the matching oracle Note in
-- S390xSimOracle, the linker checks in S390xRelocUnwindCheck, and the
-- Slice 11 python triad.
--
-- Note [s390x Slice 11 constructors and dynamic tags]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A linked @ET_EXEC@ image runs its Haskell RTS initialisers before
-- @main@ through the ELF64 @.init_array@ section (@SHT_INIT_ARRAY@):
-- an array of @R_390_64@ function addresses the dynamic loader calls
-- in index order, mirrored at shutdown by @.fini_array@
-- (@SHT_FINI_ARRAY@). The @.dynamic@ table names them with
-- @DT_INIT_ARRAY@ (address), @DT_INIT_ARRAYSZ@ (byte size),
-- @DT_FINI_ARRAY@ and @DT_FINI_ARRAYSZ@; 'checkInitArray' pins the
-- size contract (@DT_INIT_ARRAYSZ@ must equal @8 * entry count@, so a
-- @DT_INIT_ARRAYSZ % 8 /= 0@ table fails closed as an entry-count
-- mismatch instead of running a torn finaliser) and 'checkDynTable'
-- fails a length that is not a multiple of the 16-byte @Elf64_Dyn@
-- entry closed as a truncated dynamic tag table (a short read is a
-- corrupt link, not an empty table). 'S390xSimOracle.runInitArray'
-- executes the constructor addresses in order and collects each
-- result, so the check suite verifies ordered execution end to end.
-- This Note is referenced by the matching oracle Note in
-- S390xSimOracle, the emitter checks in S390xElfReloc, and the Slice
-- 11 checks in S390xRelocUnwindCheck.
--
-- Note [s390x access-register thread pointer]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- On s390 Linux the thread pointer is not a general register: it is
-- the 64-bit concatenation of access registers @%a0@ (high word) and
-- @%a1@ (low word). The NCG reads it with two @EAR@ instructions
-- (@B2 4F@, Slice 3), combines the halves with @SLLG@ by 32 and @AGR@,
-- and adds the model offset: the Local-Exec template ('tlsLETemplate')
-- adds the linker-computed TP-relative addend with @AGFI@ (patched by
-- @R_390_TLS_LE64@), while the Initial-Exec template
-- ('tlsIE64Template') loads the TP-relative offset through the GOT
-- entry whose address travels in an 8-byte literal-pool slot (patched
-- by @R_390_TLS_IE64@) and adds it the same way. Both templates leave
-- the variable address in a GPR, ready for @LG@\/@STG@. The oracle
-- executes the combine with full 64-bit wrap semantics, so a TP near
-- @2^64@ still resolves exactly. See Note [s390x relocation numbers]
-- for the relocation domains.
--
-- Note [s390x conditional load and store]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @LOCG@ (load on condition, 64-bit) and @STOCG@ (store on condition,
-- 64-bit) are the memory\/displacement conditional forms that replace
-- a compare-plus-branch skeleton: the second operand address is an
-- ordinary @D2(B2)@ and the @M3@ mask tests the current condition code
-- with the same bit rule as @BRC@ (bit @(3-CC)@ set means take), while
-- the condition code itself is left unchanged. Their format is RSY-b
-- (@EB@ ... @E2@ for @LOCG@, @EB@ ... @E3@ for @STOCG@; corroborated
-- against @binutils@ @opcodes\/s390-opc.txt@ @RSY_RURD2@ rows and the
-- @gas\/testsuite\/gas\/s390\/zarch-z196.d@ goldens @eb 61 7a 4d fe e2
-- locgo@ and @eb 61 7a 4d fe f3 stoco@): the @M3@ mask rides in the low
-- nibble of the second byte (where RSY-a carries @R3@), the fifth byte
-- is the @DH@ high byte of the 20-bit displacement (the NCG subset
-- emits 12-bit displacements, so @DH@ is @0x00@ exactly like the @STG@
-- family), and the sixth byte is the opcode. The 4-byte RRF register
-- forms (@LOCR@\/@LOCGR@, @B9 F2@\/@B9 E3@) have no store sibling, so
-- the NCG only emits the RSY-b pair: @STOCG@ exists in no other form.
-- A zero mask is encodable (never takes); the oracle traps neither the
-- taken nor the skipped path and preserves CC on both.
--
-- Note [s390x literal pool]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- 32-bit constants that do not fit @LGFI@ live in a PC-relative literal
-- pool addressed by @LRL@ (load relative long, RIL-b @C4 0D@) and
-- @STRL@ (store relative long, RIL-b @C4 0F@; opcodes corroborated
-- against @binutils@ @opcodes\/s390-opc.txt@ @RIL_RP@ rows). Both ride
-- @R_390_PC32DBL@, so the shared 'halfwordReloc' choke point covers
-- their range; on top of that every pool entry must be 4-byte aligned
-- ('checkLiteralAlign'): a 32-bit datum at an odd-halfword address
-- cannot be addressed exactly through the halved @PC32DBL@ field, so an
-- odd entry fails closed at emission time instead of loading a rotated
-- word at link time. Like @L@, @LRL@ replaces only bits 32-63 of the
-- destination (bits 0-31 survive) and @STRL@ stores only bits 32-63;
-- neither touches the condition code.

-- Note [s390x Slice 9 vector packed extension]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 9 covers the z/Architecture vector packed\/SIMD extension inside
-- the @E7@ opcode space with the VRR-a, VRR-b, VRR-c and VRX skeletons
-- (first byte @E7@, six bytes total, big-endian; the skeleton shapes
-- follow the Principles of Operation vector-instruction formats and the
-- @binutils@ @opcodes\/s390-opc.txt@ VRR\/VRX rows, corroborated against
-- the Slice 3\/6 @E7@ goldens already pinned in the check suite):
--
-- * VRR-a (register moves): @E7@ + @(v1, v2)@ + @0x00@ + @0x00@ (M5) +
--   @RXB@ + @op2@. @VLR@ (@op2=0x24@) copies @a@ to @d@; @VZERO@
--   (@op2=0x65@) zeroes @d@ and pins the second nibble to zero (a
--   nonzero second operand fails closed in the oracle as a malformed
--   zeroing form). Both bytes 2-3 are zero; anything else is a
--   specification violation, not a truncatable mask.
-- * VRR-c (three vector operands): @E7@ + @(v1, v2)@ + @(v3, M5)@ +
--   @00@ + @(M6, RXB)@ + @op2@, the same skeleton 'encVRRc' emits for
--   the Slice 3\/6 family. @VPDI@ (@op2=0x84@) carries the @ES@
--   element-size selector in the M5 slot: @0..3@ (byte, halfword, word,
--   doubleword); @ES >= 4@ has no defined lane width and fails closed at
--   encode time. @WFADB@ (@op2=0xE5@) carries the BFP rounding mode in
--   M6 (@0..7@, like 'encCFDBR'; @M > 7@ fails closed).
-- * VRR-b (four vector operands): @E7@ + @(v1, v2)@ + @(v3, v4)@ +
--   @M@ + @RXB@ + @op2@. @VPERM@ (@op2=0x8C@) pins @M@ to zero (a
--   nonzero mask fails closed in the oracle); @WFMSB@ (@op2=0xE2@)
--   carries the BFP rounding mode in @M@ (@0..7@).
-- * VRX (length-directed memory): @E7@ + @(v1, lenReg)@ +
--   @(b2, dl)@ + @dh@ + @RXB@ + @op2@. @VLL@ (@op2=0x12@) and @VSTL@
--   (@op2=0x13@) move @0..16@ bytes (the length lives in the @lenReg@
--   GPR, so any 64-bit value is encodable and the bound is enforced at
--   execution: longer lengths trap). The high nibble of the RXB byte is
--   zero (the oracle rejects it as a mask the subset never emits).
--
-- The fifth vector bit (@%v16@..@%v31@) travels in the RXB nibble
-- ('rxbFor': @v1@ in bit 3, @v2@ in bit 2, @v3@ in bit 1, @v4@ in bit 0)
-- for every family; the one-operand VRR-a form and the VRI-a\/VRR-c\/
-- VRS-b families reject RXB bit 0 as reserved (only the four-operand
-- VRR-b form legitimately sets it, carrying @v4x@). 'checkRxbParity'
-- pins the computation bit by bit: a set bit for @v0@..@v15@, a clear
-- bit for @v16@..@v31@, or a set reserved bit each fail closed.
--
-- The @CDFBRA@\/@CGDBRA@ pair reuses the @B3@ RRF skeleton with the
-- @M3@ rounding field in the third byte's high nibble and the @M4@
-- exception mask pinned to zero (a nonzero @M4@ fails closed in the
-- oracle); @M3 > 7@ fails closed at encode time, exactly like
-- 'encCFDBR'. A zero third byte keeps the legacy @CDFBR@\/@CGDBR@
-- decode, so the Slice 4 byte goldens are unchanged.
--
-- This Note is referenced by the matching oracle Note in
-- S390xSimOracle and by the Slice 9 checks in S390xRelocUnwindCheck.
--
-- | 'True' for hardware-valid register numbers.
validReg :: Reg -> Bool
validReg (Reg n) = n >= 0 && n <= 15

-- | Big-endian bytes of a 32-bit word.
be32 :: Word32 -> [Word8]
be32 w =
  [ fromIntegral (w `shiftR` 24)
  , fromIntegral ((w `shiftR` 16) .&. 0xFF)
  , fromIntegral ((w `shiftR` 8) .&. 0xFF)
  , fromIntegral (w .&. 0xFF)
  ]

-- | Big-endian bytes of a 16-bit halfword.
be16 :: Word16 -> [Word8]
be16 w =
  [ fromIntegral (w `shiftR` 8)
  , fromIntegral (w .&. 0xFF)
  ]

-- | RIL skeleton with an explicit group byte: @C0@ for the classic
-- group (@LARL@\/@LGFI@\/@BRCL@\/@BRASL@\/@IIHF@\/@IILF@), @C2@ for
-- @AGFI@ (op2 @8@), @C4@ for @LGRL@ (op2 @C@). The immediate is always
-- big-endian @i2@.
encRILg :: Word8 -> Word8 -> Reg -> Word32 -> Maybe SEnc
encRILg grp op2 reg imm
  | not (validReg reg) = Nothing
  | otherwise = Just (SWord ([grp, fromIntegral (regNum reg `shiftL` 4) + op2] ++ be32 imm))

-- | RIL-a skeleton: @C0@ + @(reg, op2)@ + big-endian @i2@.
encRIL :: Word8 -> Reg -> Word32 -> Maybe SEnc
encRIL = encRILg 0xC0

-- | RI-a skeleton: @A7@ + @(reg, op)@ + big-endian @i2@.
encRIA :: Word8 -> Reg -> Int -> Maybe SEnc
encRIA op reg i
  | not (validReg reg) = Nothing
  | i < -32768 || i > 32767 = Nothing
  | otherwise =
      let u = fromIntegral i :: Word16
      in Just (SWord ([0xA7, fromIntegral (regNum reg `shiftL` 4) + op] ++ be16 u))

-- | RS-a skeleton (4 bytes): @op@ + @(r1, r3)@ + @(b2, dl)@ +
-- @dh@. Covers @CS@ (@op=0xBA@) with a 12-bit displacement.
encRS :: Word8 -> Reg -> Reg -> Int -> Reg -> Maybe SEnc
encRS op q1 q3 disp b
  | not (validReg q1) || not (validReg q3) || not (validReg b) = Nothing
  | disp < 0 || disp > 4095 = Nothing
  | otherwise =
      Just (SWord
        [ op
        , fromIntegral (regNum q1 `shiftL` 4 + regNum q3)
        , fromIntegral (regNum b `shiftL` 4 + ((disp `shiftR` 8) .&. 0xF))
        , fromIntegral (disp .&. 0xFF)
        ])

-- | RSY-a skeleton (6 bytes): @EB@ + @(r1, r3)@ + @(b2, dl)@ + @dh@
-- + @m3=0@ + @op@. Covers @CSG@ (@op=0x30@) and @CDSG@ (@op=0x3E@)
-- with a 12-bit displacement; the CDSG even-pair check lives in
-- 'encodeInstr' (an odd pair is a specification exception, not an
-- encodable address).
encRSYa :: Word8 -> Reg -> Reg -> Int -> Reg -> Maybe SEnc
encRSYa op q1 q3 disp b
  | not (validReg q1) || not (validReg q3) || not (validReg b) = Nothing
  | disp < 0 || disp > 4095 = Nothing
  | otherwise =
      Just (SWord
        [ 0xEB
        , fromIntegral (regNum q1 `shiftL` 4 + regNum q3)
        , fromIntegral (regNum b `shiftL` 4 + ((disp `shiftR` 8) .&. 0xF))
        , fromIntegral (disp .&. 0xFF), 0x00, op
        ])

-- | SS-a skeleton (6 bytes): @op@ + @L@ + @(b1, dl1)@ + @dl1'@
-- + @(b2, dl2)@ + @dl2'@. Covers @XC@ (@op=0xD7@) with two 12-bit
-- displacements; the length byte holds @len - 1@ for a 1..256-byte
-- exclusive-or (See Note [s390x Slice 10 stack clash probes]).
encSS :: Word8 -> Int -> Int -> Reg -> Int -> Reg -> Maybe SEnc
encSS op len d1 b1 d2 b2
  | not (validReg b1) || not (validReg b2) = Nothing
  | len < 1 || len > 256 = Nothing
  | d1 < 0 || d1 > 4095 = Nothing
  | d2 < 0 || d2 > 4095 = Nothing
  | otherwise =
      Just (SWord
        [ op
        , fromIntegral (len - 1)
        , fromIntegral (regNum b1 `shiftL` 4 + ((d1 `shiftR` 8) .&. 0xF))
        , fromIntegral (d1 .&. 0xFF)
        , fromIntegral (regNum b2 `shiftL` 4 + ((d2 `shiftR` 8) .&. 0xF))
        , fromIntegral (d2 .&. 0xFF)
        ])

-- | RSY-b skeleton (6 bytes): @EB@ + @(r1, m3)@ + @(b2, dl)@ +
-- @dh@ + @00@ + @op@. Covers @SLLG@ (@op=0x0D@, mask nibble 0),
-- @LOCG@ (@op=0xE2@) and @STOCG@ (@op=0xE3@) with the @M3@ condition
-- mask in the low nibble of the second byte (see Note [s390x
-- conditional load and store]). The subset emits 12-bit
-- displacements, so @DH@ is @0x00@; the oracle decodes the full
-- 20-bit field.
encRSYb :: Word8 -> Reg -> Int -> Int -> Reg -> Maybe SEnc
encRSYb op dst m3 disp base
  | not (validReg dst) || not (validReg base) = Nothing
  | m3 < 0 || m3 > 15 = Nothing
  | disp < 0 || disp > 4095 = Nothing
  | otherwise =
      Just (SWord
        [ 0xEB
        , fromIntegral (regNum dst `shiftL` 4 + m3)
        , fromIntegral (regNum base `shiftL` 4 + ((disp `shiftR` 8) .&. 0xF))
        , fromIntegral (disp .&. 0xFF), 0x00, op
        ])

-- | @B2@-group RRE skeleton: @B2@ + @op2@ + @00@ + @(r1, r2)@.
-- Covers @EAR@ (@op2=0x4F@); the second operand is an access
-- register, range-checked by the caller.
encB2 :: Word8 -> Int -> Int -> Maybe SEnc
encB2 op2 a b
  | a < 0 || a > 15 || b < 0 || b > 15 = Nothing
  | otherwise =
      Just (SWord [0xB2, op2, 0x00, fromIntegral (a `shiftL` 4 + b)])

-- | 'True' for hardware-valid vector register numbers.
validVReg :: VReg -> Bool
validVReg (VReg n) = n >= 0 && n <= 31

-- | VRI-a skeleton (6 bytes): @E7@ + @(v1, 0)@ + @i2@ BE16 +
-- @(m3, v1x)@ + @op2@. Covers @VLEIB@ (@op2=0x40@) and @VLEIG@
-- (@op2=0x42@); the fifth vector bit (@v16@..@v31@) travels as
-- @v1x@ in bit 3 of the fifth byte (see the @v20@ golden in the
-- check suite). Corroborated against the GAS goldens
-- @e7 f0 80 03 c0 40 vleib %v15,-32765,12@ and
-- @e7 f0 80 03 c0 42 vleig %v15,-32765,12@.
encVRIa :: Word8 -> VReg -> Word16 -> Int -> Maybe SEnc
encVRIa op2 v i2 m3
  | not (validVReg v) = Nothing
  | m3 < 0 || m3 > 15 = Nothing
  | otherwise =
      Just (SWord
        [ 0xE7
        , fromIntegral ((vRegNum v .&. 0xF) `shiftL` 4)
        , fromIntegral (i2 `shiftR` 8)
        , fromIntegral (i2 .&. 0xFF)
        , fromIntegral (m3 `shiftL` 4 + v1x)
        , op2
        ])
  where
    v1x :: Int
    v1x = if vRegNum v >= 16 then 8 else 0

-- | VRR-c skeleton (6 bytes): @E7@ + @(v1, v2)@ + @(v3, m5=0)@ +
-- @00@ + @(m6, rxb)@ + @op2@. Covers the @VFA@ FP-add family
-- (@op2=0xE3@); @M5@ is 0 (no condition code) and @M6@ carries the
-- element-size selector (@3@ = BFP long, per the
-- @e7 f1 40 00 36 e3 vfadb %v15,%v17,%v20@ GAS golden). The RXB
-- nibble carries @(v1x, v2x, v3x)@ in bits 3, 2, 1 (see the same
-- golden: @RXB=6@ for @v15\/v17\/v20@).
encVRRc :: Word8 -> VReg -> VReg -> VReg -> Int -> Maybe SEnc
encVRRc op2 d a b m6
  | not (validVReg d) || not (validVReg a) || not (validVReg b) = Nothing
  | m6 < 0 || m6 > 15 = Nothing
  | otherwise =
      Just (SWord
        [ 0xE7
        , fromIntegral ((vRegNum d .&. 0xF) `shiftL` 4 + (vRegNum a .&. 0xF))
        , fromIntegral ((vRegNum b .&. 0xF) `shiftL` 4)
        , 0x00
        , fromIntegral (m6 `shiftL` 4 + rxb)
        , op2
        ])
  where
    rxb :: Int
    rxb = ext d `shiftL` 3 + ext a `shiftL` 2 + ext b `shiftL` 1
    ext :: VReg -> Int
    ext v = if vRegNum v >= 16 then 1 else 0

-- | VRS-b skeleton (6 bytes): @E7@ + @(v1, 0)@ + @(b2, dl)@ + @dh@ +
-- @rxb@ + @op2@. Covers @VLM@ (@op2=0x96@) and @VSTM@ (@op2=0x9E@);
-- the second-operand nibble (@R3@) is unused by the single-register
-- form and must be zero (the oracle rejects it the same way). The
-- spill displacement must be 16-aligned: a vector register holds 16
-- bytes, so an unaligned spill address is a specification violation,
-- not a truncatable value. The fifth byte carries only the RXB nibble
-- (high nibble zero); RXB bit 0 is reserved and fails closed in both
-- the encoder (never emitted) and the oracle.
encVRSb :: Word8 -> VReg -> Int -> Reg -> Maybe SEnc
encVRSb op2 v disp b
  | not (validVReg v) || not (validReg b) = Nothing
  | disp < 0 || disp > 4095 = Nothing
  | disp `mod` 16 /= 0 = Nothing
  | otherwise =
      Just (SWord
        [ 0xE7
        , fromIntegral ((vRegNum v .&. 0xF) `shiftL` 4)
        , fromIntegral (regNum b `shiftL` 4 + ((disp `shiftR` 8) .&. 0xF))
        , fromIntegral (disp .&. 0xFF)
        , fromIntegral rxb
        , op2
        ])
  where
    rxb :: Int
    rxb = if vRegNum v >= 16 then 8 else 0

-- | RXB extension bits for one to four vector registers: @v1@
-- travels in bit 3, @v2@ in bit 2, @v3@ in bit 1 and @v4@ in bit 0 (a
-- set bit means the register is @%v16@..@%v31@). Shorter operand lists
-- leave the low bits zero, so the same computation serves the VRR-a
-- (two operands), VRR-c (three) and VRR-b (four) forms; the decoders
-- for the shorter forms reject a set bit 0 as reserved. See Note
-- [s390x Slice 9 vector packed extension].
rxbFor :: [VReg] -> Int
rxbFor vs = sum (zipWith bit vs [3, 2, 1, 0])
  where
    bit :: VReg -> Int -> Int
    bit v p = if vRegNum v >= 16 then shiftL 1 p else 0

-- | Pin an RXB nibble against its vector operands bit by bit. Fails
-- closed on more than four operands, on out-of-range nibbles, on a
-- set bit for @v0@..@v15@, on a clear bit for @v16@..@v31@, and on a
-- set reserved bit (bit 0 with fewer than four operands, or any bit
-- past the operand list). See Note [s390x Slice 9 vector packed
-- extension].
checkRxbParity :: [VReg] -> Int -> Either String ()
checkRxbParity vs rxb
  | length vs > 4 =
      Left "s390x: too many vector operands for RXB parity"
  | rxb < 0 || rxb > 15 =
      Left "s390x: RXB extension bits out of range"
  | expected == rxb = Right ()
  | otherwise = Left ("s390x: wrong RXB bit " ++ show p ++ rest)
  where
    expected = rxbFor vs
    diff = expected `xor` rxb
    -- 'diff' is a nonzero 4-bit value here, so the list below always
    -- yields a bit; the empty case is unreachable but keeps the match
    -- total.
    p = case [b | b <- [3, 2, 1, 0], diff `testBit` b] of
      (b : _) -> b
      [] -> 0
    rest = case drop (3 - p) vs of
      (v : _) -> " for %v" ++ show (vRegNum v)
      [] -> " (reserved)"

-- | VRR-a skeleton (6 bytes): @E7@ + @(v1, v2)@ + @0x00@ + @0x00@
-- (M5) + @RXB@ + @op2@. Covers @VLR@ (@op2=0x24@, two vector operands)
-- and the single-operand zeroing form below. See Note [s390x Slice 9
-- vector packed extension].
encVRRa :: Word8 -> VReg -> VReg -> Maybe SEnc
encVRRa op2 d a
  | not (validVReg d) || not (validVReg a) = Nothing
  | otherwise =
      Just (SWord
        [ 0xE7
        , fromIntegral ((vRegNum d .&. 0xF) `shiftL` 4 + (vRegNum a .&. 0xF))
        , 0x00, 0x00
        , fromIntegral (rxbFor [d, a])
        , op2
        ])

-- | Single-operand VRR-a skeleton: @VZERO@ (@op2=0x65@) zeroes @d@;
-- the second operand nibble is pinned to zero.
encVRRa0 :: Word8 -> VReg -> Maybe SEnc
encVRRa0 op2 d
  | not (validVReg d) = Nothing
  | otherwise =
      Just (SWord
        [ 0xE7
        , fromIntegral ((vRegNum d .&. 0xF) `shiftL` 4)
        , 0x00, 0x00
        , fromIntegral (rxbFor [d])
        , op2
        ])

-- | VRR-c skeleton with the element-size selector in the M5 slot
-- (6 bytes): @E7@ + @(v1, v2)@ + @(v3, es)@ + @00@ + @(0, RXB)@ +
-- @op2@. Covers @VPDI@ (@op2=0x84@); the M6 nibble is pinned to zero.
-- See Note [s390x Slice 9 vector packed extension].
encVRRcEs :: Word8 -> VReg -> VReg -> VReg -> Int -> Maybe SEnc
encVRRcEs op2 d a b es
  | not (validVReg d) || not (validVReg a) || not (validVReg b) = Nothing
  | es < 0 || es > 3 = Nothing
  | otherwise =
      Just (SWord
        [ 0xE7
        , fromIntegral ((vRegNum d .&. 0xF) `shiftL` 4 + (vRegNum a .&. 0xF))
        , fromIntegral ((vRegNum b .&. 0xF) `shiftL` 4 + es)
        , 0x00
        , fromIntegral (rxbFor [d, a, b])
        , op2
        ])

-- | VRR-b skeleton (6 bytes): @E7@ + @(v1, v2)@ + @(v3, v4)@ + @M@ +
-- @RXB@ + @op2@. Covers @VPERM@ (@op2=0x8C@, @M@ pinned to zero) and
-- @WFMSB@ (@op2=0xE2@, @M@ rounding 0..7). RXB bit 0 legitimately
-- carries @v4x@ here. See Note [s390x Slice 9 vector packed extension].
encVRRb :: Word8 -> VReg -> VReg -> VReg -> VReg -> Int -> Maybe SEnc
encVRRb op2 d a b c m
  | not (validVReg d) || not (validVReg a)
      || not (validVReg b) || not (validVReg c) = Nothing
  | m < 0 || m > 7 = Nothing
  | otherwise =
      Just (SWord
        [ 0xE7
        , fromIntegral ((vRegNum d .&. 0xF) `shiftL` 4 + (vRegNum a .&. 0xF))
        , fromIntegral ((vRegNum b .&. 0xF) `shiftL` 4 + (vRegNum c .&. 0xF))
        , fromIntegral m
        , fromIntegral (rxbFor [d, a, b, c])
        , op2
        ])

-- | VRX skeleton (6 bytes): @E7@ + @(v1, lenReg)@ + @(b2, dl)@ + @dh@
-- + @RXB@ + @op2@. Covers @VLL@ (@op2=0x12@) and @VSTL@
-- (@op2=0x13@); the length travels in a GPR and the 12-bit
-- displacement shares the spill range. The RXB high nibble is zero.
-- See Note [s390x Slice 9 vector packed extension].
encVRX :: Word8 -> VReg -> Reg -> Int -> Reg -> Maybe SEnc
encVRX op2 v l disp b
  | not (validVReg v) || not (validReg l) || not (validReg b) = Nothing
  | disp < 0 || disp > 4095 = Nothing
  | otherwise =
      Just (SWord
        [ 0xE7
        , fromIntegral ((vRegNum v .&. 0xF) `shiftL` 4 + regNum l)
        , fromIntegral (regNum b `shiftL` 4 + ((disp `shiftR` 8) .&. 0xF))
        , fromIntegral (disp .&. 0xFF)
        , fromIntegral (rxbFor [v])
        , op2
        ])

-- | @B3@-group RRF skeleton with rounding: @B3@ + @op@ + @(m3, 0)@ +
-- @(a, b)@. Covers @CDFBRA@ (@op=0x95@) and @CGDBRA@ (@op=0xA9@) with
-- the @M3@ rounding field 0..7 and the @M4@ exception mask pinned to
-- zero, exactly like 'encCFDBR'. See Note [s390x Slice 9 vector packed
-- extension].
encBRA :: Word8 -> Int -> Int -> Int -> Maybe (Maybe SEnc)
encBRA op a b m3
  | a < 0 || a > 15 || b < 0 || b > 15 = Nothing
  | m3 < 0 || m3 > 7 = Nothing
  | otherwise =
      Just (Just (SWord
        [0xB3, op
        , fromIntegral (m3 `shiftL` 4)
        , fromIntegral (a `shiftL` 4 + b)]))

-- | Gate a length-directed vector access: the @len@-byte access at
-- @addr@ must stay inside one 16-byte vector line, so a slice-9
-- @VLL@\/@VSTL@ never straddles a line boundary (the oracle enforces
-- the same gate at execution; the static half is 'checkVllLine').
-- Fails closed on lengths above 16 bytes and on line-straddling
-- accesses.
checkVllLine :: String -> Word64 -> Word64 -> Either String ()
checkVllLine name addr len
  | len > 16 = Left ("s390x: bad " ++ name ++ " length")
  | (addr `mod` 16) + len > 16 =
      Left ("s390x: misaligned " ++ name ++ " access")
  | otherwise = Right ()

-- | RRE skeleton: @B9@ + @op@ + @00@ + @(r1, r2)@ (4 bytes;
-- corroborated with @llvm-mc@: @agr %r1,%r2@ = @b9 08 00 12@).
encRRE :: Word8 -> Reg -> Reg -> Maybe SEnc
encRRE op a b
  | not (validReg a) || not (validReg b) = Nothing
  | otherwise =
      Just (SWord [0xB9, op, 0x00, fromIntegral (regNum a `shiftL` 4 + regNum b)])

-- | Encode one instruction. 'Nothing' means out of contract
-- (bad register, out-of-range immediate\/displacement\/mask).
encodeInstr :: S390xInstr -> Maybe (Maybe SEnc)
encodeInstr i = case i of
  SIIHF r w -> fmap Just (encRIL 8 r w)
  SIILF r w -> fmap Just (encRIL 9 r w)
  SLGFI r n -> fmap Just (encRIL 1 r (fromIntegral n))
  SLGHI r n -> fmap Just (encRIA 9 r n)
  SLARL r l
    | not (validReg r) -> Nothing
    | otherwise ->
        Just (Just (SReloc RK_PC32DBL l
          ([0xC0, fromIntegral (regNum r `shiftL` 4)] ++ be32 0)))
  SBRASL r l
    | not (validReg r) -> Nothing
    | otherwise ->
        Just (Just (SReloc RK_PC32DBL l
          ([0xC0, fromIntegral (regNum r `shiftL` 4) + 5] ++ be32 0)))
  SBRC m l
    | m < 0 || m > 15 -> Nothing
    | otherwise ->
        Just (Just (SReloc RK_PC16DBL l
          [0xA7, fromIntegral (m `shiftL` 4) + 4, 0, 0]))
  SBR r -> encodeInstr (SBCR 15 r)
  SBCR m r
    | m < 0 || m > 15 -> Nothing
    | not (validReg r) -> Nothing
    | otherwise ->
        Just (Just (SWord [0x07, fromIntegral (m `shiftL` 4 + regNum r)]))
  SAGR a b -> fmap Just (encRRE 8 a b)
  SSGR a b -> fmap Just (encRRE 9 a b)
  SLGR a b -> fmap Just (encRRE 4 a b)
  SCGR a b -> fmap Just (encRRE 0x20 a b)
  SMSGR a b -> fmap Just (encRRE 0x0C a b)
  SAGHI r n -> fmap Just (encRIA 11 r n)
  SCGHI r n -> fmap Just (encRIA 15 r n)
  SMGHI r n -> fmap Just (encRIA 13 r n)
  SSRLG d amt
    | not (validReg d) -> Nothing
    | amt < 0 || amt > 63 -> Nothing
    | otherwise ->
        -- RSY-a @SRLG R1,0,D(0)@: @R1@ shifted right by @D@.
        -- @R3=0, B2=0, DH=0@, so the amount is the 12-bit @DL@.
        Just (Just (SWord
          [ 0xEB, fromIntegral (regNum d `shiftL` 4)
          , fromIntegral ((amt `shiftR` 8) .&. 0xF)
          , fromIntegral (amt .&. 0xFF), 0x00, 0x0C
          ]))
  SSTG s disp b -> encRXY 0x24 s disp b
  SLG d disp b -> encRXY 0x04 d disp b
  SMLG r disp b
    | odd (regNum r) -> Nothing
    | otherwise -> encRXY 0x86 r disp b
  SDLG r disp b
    | odd (regNum r) -> Nothing
    | otherwise -> encRXY 0x87 r disp b
  SLD f disp b -> encRXA 0x68 f disp b
  SSTD f disp b -> encRXA 0x60 f disp b
  SADB f disp b -> encRXE 0x1A f disp b
  SSDB f disp b -> encRXE 0x1B f disp b
  SMDB f disp b -> encRXE 0x1C f disp b
  SDDB f disp b -> encRXE 0x1D f disp b
  SCDBR a b -> encB3 0x19 (fRegNum a) (fRegNum b)
  SCDGBR f r -> encB3 0xA5 (fRegNum f) (regNum r)
  SCGDBR r f m3 -> encCGDBR r f m3
  SADBR a b -> encB3 0x1A (fRegNum a) (fRegNum b)
  SSDBR a b -> encB3 0x1B (fRegNum a) (fRegNum b)
  SMDBR a b -> encB3 0x1C (fRegNum a) (fRegNum b)
  SDDBR a b -> encB3 0x1D (fRegNum a) (fRegNum b)
  SAEBR a b -> encB3 0x0A (fRegNum a) (fRegNum b)
  SSEBR a b -> encB3 0x0B (fRegNum a) (fRegNum b)
  SMEBR a b -> encB3 0x0C (fRegNum a) (fRegNum b)
  SDEBR a b -> encB3 0x0D (fRegNum a) (fRegNum b)
  SCDFBR f r -> encB3 0x95 (fRegNum f) (regNum r)
  SCFDBR r f m3 -> encCFDBR r f m3
  SLDGR f r -> encB3 0xC1 (fRegNum f) (regNum r)
  SLGDR r f -> encB3 0xCD (regNum r) (fRegNum f)
  SSTMG q1 q3 disp b -> fmap Just (encRSYa 0x24 q1 q3 disp b)
  SLMG q1 q3 disp b -> fmap Just (encRSYa 0x04 q1 q3 disp b)
  SPLTCall r l
    | not (validReg r) -> Nothing
    | otherwise ->
        Just (Just (SReloc RK_PLT32DBL l
          ([0xC0, fromIntegral (regNum r `shiftL` 4) + 5] ++ be32 0)))
  SGOTAddr r l
    | not (validReg r) -> Nothing
    | otherwise ->
        Just (Just (SReloc RK_GOTENT l
          ([0xC0, fromIntegral (regNum r `shiftL` 4)] ++ be32 0)))
  SBRCL m l
    | m < 0 || m > 15 -> Nothing
    | otherwise ->
        Just (Just (SReloc RK_PC32DBL l
          ([0xC0, fromIntegral (m `shiftL` 4) + 4] ++ be32 0)))
  SJG l ->
    -- @JG label@ is the unconditional extended mnemonic for
    -- @BRCL 15,label@ (RIL-c @C0 F4@); it assembles — and simulates,
    -- via the oracle's @MBRCL 15@ path — exactly like one.
    Just (Just (SReloc RK_PC32DBL l ([0xC0, 0xF4] ++ be32 0)))
  SCSG q1 q3 disp b -> fmap Just (encRSYa 0x30 q1 q3 disp b)
  SCS q1 q3 disp b -> fmap Just (encRS 0xBA q1 q3 disp b)
  SCDSG q1 q3 disp b
    | odd (regNum q1) || odd (regNum q3) -> Nothing
    | otherwise -> fmap Just (encRSYa 0x3E q1 q3 disp b)
  SEAR r a
    | not (validReg r) -> Nothing
    | a < 0 || a > 15 -> Nothing
    | otherwise -> fmap Just (encB2 0x4F (regNum r) a)
  SAGFI r n
    | not (validReg r) -> Nothing
    | n < -2147483648 || n > 2147483647 -> Nothing
    | otherwise -> fmap Just (encRILg 0xC2 8 r (fromIntegral n))
  STLS_IE r l
    | not (validReg r) -> Nothing
    | otherwise ->
        Just (Just (SReloc RK_TLS_IEENT l
          ([0xC4, fromIntegral (regNum r `shiftL` 4) + 0x0C] ++ be32 0)))
  STLS_LE r l
    | not (validReg r) -> Nothing
    | otherwise ->
        Just (Just (SReloc RK_TLS_LE64 l
          ([0xC2, fromIntegral (regNum r `shiftL` 4) + 8] ++ be32 0)))
  SVLEIB v i2 m3
    | i2 < -32768 || i2 > 32767 -> Nothing
    | m3 < 0 || m3 > 15 -> Nothing
    | otherwise -> fmap Just (encVRIa 0x40 v (fromIntegral i2) m3)
  SVLEIG v i2 m3
    -- The assembler accepts any 4-bit @M3@ (the GAS golden assembles
    -- @vleig %v15,-32765,12@); only lanes 0..1 exist, so the
    -- simulator traps @M3 > 1@ instead (see 'MVLEIG').
    | i2 < -32768 || i2 > 32767 -> Nothing
    | m3 < 0 || m3 > 15 -> Nothing
    | otherwise -> fmap Just (encVRIa 0x42 v (fromIntegral i2) m3)
  SVFA d a b m6 -> fmap Just (encVRRc 0xE3 d a b m6)
  SVFADB d a b -> fmap Just (encVRRc 0xE3 d a b 3)
  SVLM v disp b -> fmap Just (encVRSb 0x96 v disp b)
  SVSTM v disp b -> fmap Just (encVRSb 0x9E v disp b)
  SVAB d a b -> fmap Just (encVRRc 0xF8 d a b 0)
  SVAF d a b -> fmap Just (encVRRc 0xFA d a b 0)
  SVAG d a b -> fmap Just (encVRRc 0xFB d a b 0)
  SVFMDB d a b -> fmap Just (encVRRc 0xE7 d a b 3)
  SSLLG d amt
    | amt < 0 || amt > 63 -> Nothing
    | otherwise -> fmap Just (encRSYa 0x0D d (Reg 0) amt (Reg 0))
  SLOCG dst disp base m
    | m < 0 || m > 15 -> Nothing
    | otherwise -> fmap Just (encRSYb 0xE2 dst m disp base)
  SSTOCG src disp base m
    | m < 0 || m > 15 -> Nothing
    | otherwise -> fmap Just (encRSYb 0xE3 src m disp base)
  SLRL r l
    | not (validReg r) -> Nothing
    | otherwise ->
        Just (Just (SReloc RK_PC32DBL l
          ([0xC4, fromIntegral (regNum r `shiftL` 4) + 0x0D] ++ be32 0)))
  SSTRL r l
    | not (validReg r) -> Nothing
    | otherwise ->
        Just (Just (SReloc RK_PC32DBL l
          ([0xC4, fromIntegral (regNum r `shiftL` 4) + 0x0F] ++ be32 0)))
  SEXRL r l
    | not (validReg r) -> Nothing
    | otherwise ->
        Just (Just (SReloc RK_PC32DBL l
          ([0xC6, fromIntegral (regNum r `shiftL` 4) + 0x0D] ++ be32 0)))
  SAGSI disp b imm
    | not (validReg b) -> Nothing
    | disp < 0 || disp > 4095 -> Nothing
    | imm < -128 || imm > 127 -> Nothing
    | otherwise ->
        -- SIY @AGSI D(B),I@: @EB@ + @I2@ + @(B1, DL)@ + @DH=0@ + @7A@
        -- (See Note [s390x variadic prologue and compact sequences]).
        Just (Just (SWord
          [ 0xEB, fromIntegral (imm .&. 0xFF)
          , fromIntegral (regNum b `shiftL` 4 + ((disp `shiftR` 8) .&. 0xF))
          , fromIntegral (disp .&. 0xFF), 0x00, 0x7A
          ]))
  SCGIJ r imm m l
    | not (validReg r) -> Nothing
    | imm < -128 || imm > 127 -> Nothing
    | m < 0 || m > 15 -> Nothing
    | otherwise ->
        -- RIE @CGIJ R1,I2,M3,RI4@: @EC@ + @(R1, M3)@ + @RI4@ (patched
        -- in place at offset 2) + @I2@ + @7C@ (See Note [s390x
        -- variadic prologue and compact sequences]).
        Just (Just (SRelocAt RK_PC16DBL l 2
          [ 0xEC, fromIntegral (regNum r `shiftL` 4 + m), 0, 0
          , fromIntegral (imm .&. 0xFF), 0x7C
          ]))
  SVLR d a -> fmap Just (encVRRa 0x24 d a)
  SVZERO d -> fmap Just (encVRRa0 0x65 d)
  SVPDI d a b es -> fmap Just (encVRRcEs 0x84 d a b es)
  SVPERM d a b c -> fmap Just (encVRRb 0x8C d a b c 0)
  SVLL v l disp b -> fmap Just (encVRX 0x12 v l disp b)
  SVSTL v l disp b -> fmap Just (encVRX 0x13 v l disp b)
  SWFADB d a b m
    | m < 0 || m > 7 -> Nothing
    | otherwise -> fmap Just (encVRRc 0xE5 d a b m)
  SWFMSB d a b c m -> fmap Just (encVRRb 0xE2 d a b c m)
  SCDFBRA f r m3 -> encBRA 0x95 (fRegNum f) (regNum r) m3
  SCGDBRA r f m3 -> encBRA 0xA9 (fRegNum f) (regNum r) m3
  SLAY d disp b -> encRXY 0x71 d disp b
  SBRCT r l
    | not (validReg r) -> Nothing
    | otherwise ->
        Just (Just (SReloc RK_PC16DBL l
          [0xA7, fromIntegral (regNum r `shiftL` 4) + 6, 0, 0]))
  SXC len d1 b1 d2 b2 -> fmap Just (encSS 0xD7 len d1 b1 d2 b2)
  STLS_GDCall r l
    | not (validReg r) -> Nothing
    | otherwise ->
        Just (Just (SReloc RK_TLS_GDCALL l
          ([0xC0, fromIntegral (regNum r `shiftL` 4) + 5] ++ be32 0)))
  STLS_LDCall r l
    | not (validReg r) -> Nothing
    | otherwise ->
        Just (Just (SReloc RK_TLS_LDCALL l
          ([0xC0, fromIntegral (regNum r `shiftL` 4) + 5] ++ be32 0)))
  SLGRL20 r l
    | not (validReg r) -> Nothing
    | otherwise ->
        Just (Just (SReloc RK_GOT20 l
          ([0xC4, fromIntegral (regNum r `shiftL` 4) + 0x08] ++ be32 0)))
  SGOT64Slot l ->
    Just (Just (SReloc RK_GOT64 l (replicate 8 0)))
  SLabel _ -> Just Nothing
  SComment _ -> Just Nothing

-- | 'True' for hardware-valid floating-point register numbers.
validFReg :: FReg -> Bool
validFReg (FReg n) = n >= 0 && n <= 15

-- | RX-a float skeleton: @op@ + @(f, x2=0)@ + @(b2, dl)@ + @dh@.
-- Shares the RXY-a address halfwords with a 12-bit displacement.
encRXA :: Word8 -> FReg -> Int -> Reg -> Maybe (Maybe SEnc)
encRXA op f disp b
  | not (validFReg f) || not (validReg b) = Nothing
  | disp < 0 || disp > 4095 = Nothing
  | otherwise =
      Just (Just (SWord
        [ op
        , fromIntegral (fRegNum f `shiftL` 4)
        , fromIntegral (regNum b `shiftL` 4 + ((disp `shiftR` 8) .&. 0xF))
        , fromIntegral (disp .&. 0xFF)
        ]))

-- | RXE skeleton: @ED@ + @(r1, x2=0)@ + @(b2, dl)@ + @dh@ + @op2@.
-- Carries an unsigned 20-bit displacement for the BFP memory ops.
encRXE :: Word8 -> FReg -> Int -> Reg -> Maybe (Maybe SEnc)
encRXE op2 f disp b
  | not (validFReg f) || not (validReg b) = Nothing
  | disp < 0 || disp > 1048575 = Nothing
  | otherwise =
      Just (Just (SWord
        [ 0xED
        , fromIntegral (fRegNum f `shiftL` 4)
        , fromIntegral (regNum b `shiftL` 4 + ((disp `shiftR` 8) .&. 0xF))
        , fromIntegral (disp .&. 0xFF)
        , fromIntegral ((disp `shiftR` 12) .&. 0xFF)
        , op2
        ]))

-- | @B3@-group RRE skeleton: @B3@ + @op@ + @00@ + @(r1, r2)@.
-- Third byte is @0x00@ (matches the @b3 a5 00 69 cdgbr@ GAS golden).
encB3 :: Word8 -> Int -> Int -> Maybe (Maybe SEnc)
encB3 op a b
  | a < 0 || a > 15 || b < 0 || b > 15 = Nothing
  | otherwise =
      Just (Just (SWord
        [0xB3, op, 0x00, fromIntegral (a `shiftL` 4 + b)]))

-- | RRF-e @CGDBR@ skeleton: @B3 A9@ + @(m3, 0)@ + @(srcF, dstR)@.
-- Byte 3 packs the FPR source first (matches the
-- @b3 a9 f0 69 cgdbr %f6,15,%r9@ GAS golden).
encCGDBR :: Reg -> FReg -> Int -> Maybe (Maybe SEnc)
encCGDBR r f m3
  | not (validReg r) || not (validFReg f) = Nothing
  | m3 < 0 || m3 > 15 = Nothing
  | otherwise =
      Just (Just (SWord
        [ 0xB3, 0xA9
        , fromIntegral (m3 `shiftL` 4)
        , fromIntegral (fRegNum f `shiftL` 4 + regNum r)
        ]))

-- | RRF-e @CFDBR@ skeleton: @B3 99@ + @(m3, 0)@ + @(srcF, dstR)@,
-- the 32-bit-destination sibling of 'encCGDBR'. Unlike @CGDBR@ the
-- @M3@ rounding field is fail-closed above 7 at encode time: the
-- fourth @M3@ bit is reserved by the architecture, so @M3 > 7@ is a
-- specification violation, not a truncatable value.
encCFDBR :: Reg -> FReg -> Int -> Maybe (Maybe SEnc)
encCFDBR r f m3
  | not (validReg r) || not (validFReg f) = Nothing
  | m3 < 0 || m3 > 7 = Nothing
  | otherwise =
      Just (Just (SWord
        [ 0xB3, 0x99
        , fromIntegral (m3 `shiftL` 4)
        , fromIntegral (fRegNum f `shiftL` 4 + regNum r)
        ]))

-- | RXY-a skeleton: @E3@ + @(r, x2=0)@ + @(b2, dl)@ + @dh=0@ + @op@.
encRXY :: Word8 -> Reg -> Int -> Reg -> Maybe (Maybe SEnc)
encRXY op r disp b
  | not (validReg r) || not (validReg b) = Nothing
  | disp < 0 || disp > 4095 = Nothing
  | otherwise =
      Just (Just (SWord
        [ 0xE3
        , fromIntegral (regNum r `shiftL` 4)
        , fromIntegral (regNum b `shiftL` 4 + ((disp `shiftR` 8) .&. 0xF))
        , fromIntegral (disp .&. 0xFF), 0x00, op
        ]))

-- | Length of an encoded instruction in bytes. Meta instructions
-- contribute no bytes.
instrLen :: S390xInstr -> Int
instrLen i = case i of
  SLabel _ -> 0
  SComment _ -> 0
  SBCR _ _ -> 2
  SBR _ -> 2
  SBRC _ _ -> 4
  SLGHI _ _ -> 4
  SAGHI _ _ -> 4
  SCGHI _ _ -> 4
  SMGHI _ _ -> 4
  SAGR _ _ -> 4
  SSGR _ _ -> 4
  SLGR _ _ -> 4
  SCGR _ _ -> 4
  SMSGR _ _ -> 4
  SIIHF _ _ -> 6
  SIILF _ _ -> 6
  SLGFI _ _ -> 6
  SLARL _ _ -> 6
  SBRASL _ _ -> 6
  SSRLG _ _ -> 6
  SSTG _ _ _ -> 6
  SLG _ _ _ -> 6
  SMLG _ _ _ -> 6
  SDLG _ _ _ -> 6
  SCSG _ _ _ _ -> 6
  SLD _ _ _ -> 4
  SSTD _ _ _ -> 4
  SADB _ _ _ -> 6
  SSDB _ _ _ -> 6
  SMDB _ _ _ -> 6
  SDDB _ _ _ -> 6
  SCDBR _ _ -> 4
  SCDGBR _ _ -> 4
  SCGDBR _ _ _ -> 4
  SADBR _ _ -> 4
  SSDBR _ _ -> 4
  SMDBR _ _ -> 4
  SDDBR _ _ -> 4
  SAEBR _ _ -> 4
  SSEBR _ _ -> 4
  SMEBR _ _ -> 4
  SDEBR _ _ -> 4
  SCDFBR _ _ -> 4
  SCFDBR _ _ _ -> 4
  SLDGR _ _ -> 4
  SLGDR _ _ -> 4
  SSTMG _ _ _ _ -> 6
  SLMG _ _ _ _ -> 6
  SPLTCall _ _ -> 6
  SGOTAddr _ _ -> 6
  SBRCL _ _ -> 6
  SJG _ -> 6
  SCS _ _ _ _ -> 4
  SCDSG _ _ _ _ -> 6
  SEAR _ _ -> 4
  SAGFI _ _ -> 6
  STLS_IE _ _ -> 6
  STLS_LE _ _ -> 6
  SVLEIB _ _ _ -> 6
  SVLEIG _ _ _ -> 6
  SVFA _ _ _ _ -> 6
  SVFADB _ _ _ -> 6
  SVLM _ _ _ -> 6
  SVSTM _ _ _ -> 6
  SVAB _ _ _ -> 6
  SVAF _ _ _ -> 6
  SVAG _ _ _ -> 6
  SVFMDB _ _ _ -> 6
  SSLLG _ _ -> 6
  SLOCG _ _ _ _ -> 6
  SSTOCG _ _ _ _ -> 6
  SLRL _ _ -> 6
  SSTRL _ _ -> 6
  SEXRL _ _ -> 6
  SAGSI _ _ _ -> 6
  SCGIJ _ _ _ _ -> 6
  SVLR _ _ -> 6
  SVZERO _ -> 6
  SVPDI _ _ _ _ -> 6
  SVPERM _ _ _ _ -> 6
  SVLL _ _ _ _ -> 6
  SVSTL _ _ _ _ -> 6
  SWFADB _ _ _ _ -> 6
  SWFMSB _ _ _ _ _ -> 6
  SCDFBRA _ _ _ -> 4
  SCGDBRA _ _ _ -> 4
  SLAY _ _ _ -> 6
  SBRCT _ _ -> 4
  SXC _ _ _ _ _ -> 6
  STLS_GDCall _ _ -> 6
  STLS_LDCall _ _ -> 6
  SLGRL20 _ _ -> 6
  SGOT64Slot _ -> 8
-- Note [B3 Multi-Arch NCG Perf]
-- Single-pass O(N log N) multi-arch NCG emission: every encoder in this
-- slice replaces quadratic @(++)@\/'nub'\/'elem' scans and repeated chunk
-- copying with 'Data.ByteString.Builder' single-pass folds and strict
-- 'Map'\/'IntMap'\/'Set' indexes. Here 'encodeProc' and 'collectLabels'
-- use a strict tail-recursive accumulator (constant stack, one final
-- 'reverse') instead of the right-nested @fmap ((n, w) :)@ \/ @(:)@
-- shape, which holds O(N) stack and O(N) pending thunks on large
-- procedures.
--
-- | Encode a procedure: byte-offset stream with relocations.
-- Meta instructions contribute no bytes.
encodeProc :: [S390xInstr] -> Maybe [(Int, SEnc)]
encodeProc = go 0 []
  where
    go :: Int -> [(Int, SEnc)] -> [S390xInstr] -> Maybe [(Int, SEnc)]
    go _ acc [] = Just (reverse acc)
    go n acc (i : is) = case encodeInstr i of
      Nothing -> Nothing
      Just Nothing -> go n acc is
      Just (Just w) -> go (n + instrLen i) ((n, w) : acc) is

-- | Map code labels to byte offsets. Mirrors 'encodeProc': an
-- instruction contributes bytes exactly when 'encodeInstr' yields
-- 'Just (Just _)'.
collectLabels :: [S390xInstr] -> [(String, Int)]
collectLabels = go 0 []
  where
    go :: Int -> [(String, Int)] -> [S390xInstr] -> [(String, Int)]
    go _ acc [] = reverse acc
    -- The fallthrough names the whole instruction and forwards it to
    -- the total classifier 'encodeInstr' (exhaustively matched, fail
    -- closed with 'Nothing'): the split here is label versus rest, and
    -- no per-constructor decision is swallowed. The inner 'Maybe'
    -- layer is fully enumerated.
    go n acc (i : is) = case i of
      SLabel l -> go n ((l, n) : acc) is
      other -> case encodeInstr other of
        Just (Just _) -> go (n + instrLen other) acc is
        Just Nothing -> go n acc is
        Nothing -> go n acc is

-- | Literal-pool-free 64-bit materialisation: @LGHI@ for signed-16,
-- @LGFI@ for signed-32, otherwise an @IIHF@+@IILF@ pair (disjoint
-- halves, so the pair is correct for any prior register content).
matConst :: Reg -> Word64 -> [S390xInstr]
matConst r w
  | s >= -32768 && s <= 32767 = [SLGHI r (fromIntegral s)]
  | s >= -2147483648 && s <= 2147483647 = [SLGFI r (fromIntegral s)]
  | otherwise = [SIIHF r hi, SIILF r lo]
  where
    s :: Int64
    s = fromIntegral w
    hi :: Word32
    hi = fromIntegral (w `shiftR` 32)
    lo :: Word32
    lo = fromIntegral (w .&. 0xFFFFFFFF)

-- ---------------------------------------------------------------------------
-- Slice 2 calling convention: @r2@..@r6@ + @f0@,@f2@,@f4@,@f6@
-- + 160-byte save area.
-- ---------------------------------------------------------------------------
--
-- The NCG follows the 64-bit ELF psABI shape: the first five integer
-- arguments arrive in @%r2@..@%r6@, the first four doubles in the even
-- registers @%f0@,@%f2@,@%f4@,@%f6@, further arguments live in the
-- caller parameter area at @160(%r15)@ and above, and every frame
-- reserves the ABI-mandated 160-byte register save area. Inside the
-- save area the NCG pins back chain at @+0@, the incoming integer
-- arguments spill at @+8@..@+40@, the saved @%r6@..@%r15@ live at the
-- ABI position @+48@..@+127@, and the incoming doubles spill at
-- @+128@..@+152@. Callee-saved @%f8@..@%f15@ (when used) spill into
-- the frame extension above @+160@. Offsets corroborated against the
-- Go runtime (@asm_s390x.s@: @STMG R6,R15,48(R15)@, 160-byte
-- reservation), @purego@ (@48(R15)@ save area, @160(R15)@ parameter
-- area) and @wasmtime@'s @s390x@ ABI lowering.

-- | ABI-mandated register save area reservation, in bytes.
saveAreaBytes :: Int
saveAreaBytes = 160

-- | Back-chain slot: @0(%r15)@.
slotBackChain :: Int
slotBackChain = 0

-- | Spill slot of the @k@-th integer argument (@k@ = 0..4 for
-- @%r2@..@%r6@): @8+8k@. 'Nothing' for out-of-range @k@.
slotArgGPR :: Int -> Maybe Int
slotArgGPR k
  | k >= 0 && k <= 4 = Just (8 + 8 * k)
  | otherwise = Nothing

-- | Spill slot of the @k@-th double argument (@k@ = 0..3 for
-- @%f0@,@%f2@,@%f4@,@%f6@): @128+8k@. 'Nothing' for out-of-range @k@.
slotArgFPR :: Int -> Maybe Int
slotArgFPR k
  | k >= 0 && k <= 3 = Just (128 + 8 * k)
  | otherwise = Nothing

-- | ABI save slot of a saved register @%r6@..@%r15@: @48+8(n-6)@.
-- 'Nothing' for registers the ABI does not save here.
slotSavedGPR :: Reg -> Maybe Int
slotSavedGPR r
  | n >= 6 && n <= 15 = Just (48 + 8 * (n - 6))
  | otherwise = Nothing
  where
    n :: Int
    n = regNum r

-- | ABI save slot of a callee-saved @%f8@..@%f15@: @160+8(n-8)@ in the
-- frame extension past the 160-byte save area. 'Nothing' for the
-- caller-saved @%f0@..@%f7@, which the ABI never spills here.
slotSavedFPR :: FReg -> Maybe Int
slotSavedFPR f
  | n >= 8 && n <= 15 = Just (160 + 8 * (n - 8))
  | otherwise = Nothing
  where
    n :: Int
    n = fRegNum f

-- | Caller parameter-area slot of the @k@-th outgoing stack argument
-- (@k@ = 0-based): @160+8k@, addressed against the callee @%r15@.
slotStackArg :: Int -> Int
slotStackArg k = saveAreaBytes + 8 * k

-- | Integer argument registers in ABI order.
argGPRs :: [Reg]
argGPRs = [r2, r3, r4, r5, r6]

-- | Double argument registers in ABI order.
argFPRs :: [FReg]
argFPRs = [f0, f2, f4, f6]

-- | Build a frame of @n@ bytes (@n@ must be a positive multiple of 8
-- and cover the save area): @AGHI %r15,-n@.
mkFrame :: Int -> [S390xInstr]
mkFrame n = [SAGHI regSP (negate n)]

-- | Tear down a frame built by 'mkFrame': @AGHI %r15,n@.
dropFrame :: Int -> [S390xInstr]
dropFrame n = [SAGHI regSP n]

-- | Canonical register-save prologue for a frame of @n@ bytes:
-- @STMG %r6,%r15,48(%r15)@, one @STD %fN@ per callee-saved FPR into
-- its 'slotSavedFPR' extension slot, then @AGHI %r15,-n@ to allocate.
-- The frame must cover the extension (@n >= 224@); the matching
-- 'S390xDwarf.prologueProgram' fails closed when it does not.
mkPrologue :: Int -> [S390xInstr]
mkPrologue n =
  [SSTMG r6 r15 48 r15]
  ++ [SSTD (FReg k) (160 + 8 * (k - 8)) r15 | k <- [8 .. 15]]
  ++ [SAGHI regSP (negate n)]

-- | Canonical epilogue mirroring 'mkPrologue': reload the saved GPRs
-- and FPRs from the still-allocated frame, then @AGHI %r15,n@.
mkEpilogue :: Int -> [S390xInstr]
mkEpilogue n =
  [SLMG r6 r15 48 r15]
  ++ [SLD (FReg k) (160 + 8 * (k - 8)) r15 | k <- [8 .. 15]]
  ++ [SAGHI regSP n]

-- | Tail call with full frame tear-down: drop @n@ frame bytes, then a
-- long unconditional branch (never a link-setting call, so the
-- callee returns straight to our caller with constant stack use).
tailCall :: Int -> String -> [S390xInstr]
tailCall n target = dropFrame n ++ [SBRCL 15 target]

-- Note [s390x sibling tail-call relaxation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A cross-object tail call links as a sibling jump: the linker (or
-- the NCG relaxation pass) replaces a call-then-return with the
-- 'tailCall' shape, so the callee reuses the caller's frame and stack
-- slot layout. That replacement is only sound when the caller's frame
-- is fully torn down first: @%r15@ must be restored by exactly the
-- frame it allocated (an 8-byte-aligned positive size, keeping the
-- ABI stack alignment), no argument register may be clobbered between
-- the tear-down and the branch, and the branch must be unconditional
-- (@BRCL 15@, never a link-setting @BRASL@, so no return address is
-- consumed). 'checkSiblingTailCall' pins that shape exactly: anything
-- else — a partial tear-down, a conditional mask, a missing branch —
-- fails closed instead of silently mis-linking a cross-object call.

-- | Check that a linked tail-call site is a relaxed sibling: exactly
-- @dropFrame n ++ [SBRCL 15 _]@ for a positive 8-aligned frame @n@.
-- Fails closed on zero or misaligned frames, partial tear-downs,
-- conditional masks, and non-branch tails.
checkSiblingTailCall :: Int -> [S390xInstr] -> Either String ()
checkSiblingTailCall n is = do
  if n <= 0 || n `mod` 8 /= 0
    then Left "s390x: sibling tail call needs a positive 8-aligned frame"
    else Right ()
  -- Lists are unbounded, so every length class is named: the exact
  -- two-instruction relaxed-sibling shape above, then the empty,
  -- single, and three-or-longer classes, all fail closed.
  case is of
    [SAGHI sp m, SBRCL 15 _] | sp == regSP && m == n -> Right ()
    [] -> Left "s390x: tail-call site is not a relaxed sibling"
    [_] -> Left "s390x: tail-call site is not a relaxed sibling"
    (_ : _ : _) -> Left "s390x: tail-call site is not a relaxed sibling"

-- Note [s390x CDSG CAS loop]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A 128-bit compare-and-swap is an even-pair @CDSG@, a retry on
-- mismatch, and a serialization fence. @CDSG@ sets CC 0 when the swap
-- is taken and CC 1 (reloading the comparands into the first pair)
-- when it is not, so the retry is a @BRC@ on mask 4 (bit @(3-1)@ =
-- mismatch only) back to the @CDSG@. The fence is @BCR 14,0@: the
-- serialization idiom that orders the swap against later accesses
-- (the same idiom Slice 3 pins for @CS@\/@CDSG@ single shots; @BCR@
-- with @R2=0@ is a no-op in the oracle and a fence on hardware).
-- 'casLoop128' pins that exact three-instruction shape: anything else
-- — a missing fence, a wrong mask, a link-setting call — is not the
-- loop and fails closed at the use site instead of emitting a racy
-- primitive.

-- | 128-bit @CDSG@ CAS-loop primitive: an even-pair @CDSG@ at
-- @retry@, a retry-on-mismatch @BRC@ (mask 4 = CC 1 only), and the
-- @BCR 14,0@ serialization fence. Fails closed on odd register pairs
-- at encode time (via 'SCDSG'); the oracle fails the same shape
-- closed on a hand-assembled odd pair.
casLoop128 :: String -> Reg -> Reg -> Int -> Reg -> [S390xInstr]
casLoop128 retry q1 q3 disp b =
  [ SLabel retry, SCDSG q1 q3 disp b, SBRC 4 retry, SBCR 14 r0 ]

-- Note [s390x TLS code templates]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The two templates below are the NCG's only Thread-Local Storage
-- access sequences (See Note [s390x access-register thread pointer]):
-- both read the thread pointer from @%a0@\/@%a1@, combine it with
-- @SLLG@\/@AGR@, and add the model offset, leaving the variable address
-- in @t@. The Local-Exec form adds the linker-computed TP-relative
-- addend in place (@AGFI@ patched by @R_390_TLS_LE64@); the
-- Initial-Exec form loads the TP-relative offset through the GOT entry
-- whose 8-byte address travels in the literal-pool slot at @pool@
-- (patched by @R_390_TLS_IE64@, 8-aligned like every absolute-64
-- slot). The caller owns @t@, @t2@ (and @t3@) across the sequence and
-- appends the terminating branch plus the @pool@ label: the pool slot
-- itself is data memory seeded at @pool@, never code (the oracle keeps
-- code and data memories separate).

-- | Local-Exec TLS template: @t = TP + sym\@tpoff@, where @TP@ is
-- @(%a0 << 32) | %a1@. The @STLS_LE@ tail carries the @R_390_TLS_LE64@
-- relocation, so the sequence resolves exactly once the linker folds
-- the TP-relative addend in.
tlsLETemplate :: Reg -> Reg -> String -> [S390xInstr]
tlsLETemplate t t2 sym =
  [ SEAR t 0, SEAR t2 1, SSLLG t 32, SAGR t t2, STLS_LE t sym ]

-- | Initial-Exec TLS template: @t = TP + mem64[mem64[pool]]@, where
-- @pool@ holds the @R_390_TLS_IE64@-patched GOT-entry address and the
-- GOT entry holds the TP-relative offset. Two @LG@ hops separate the
-- pool indirection from the GOT indirection, so each hop resolves
-- against its own domain.
tlsIE64Template :: Reg -> Reg -> Reg -> String -> [S390xInstr]
tlsIE64Template t t2 t3 pool =
  [ SEAR t 0, SEAR t2 1, SSLLG t 32, SAGR t t2
  , SLARL t3 pool, SLG t3 0 t3, SLG t3 0 t3, SAGR t t3 ]

-- Note [s390x variadic prologue and compact sequences]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A variadic callee cannot trust the register state its caller left:
-- the ELF psABI therefore requires it to spill the whole incoming
-- argument-register file — @%r2@..@%r6@ at @8(%r15)@..@40(%r15)@ (see
-- 'slotArgGPR') and @%f0@, @%f2@, @%f4@, @%f6@ at @128(%r15)@..@152(%r15)@
-- (see 'slotArgFPR') — so @va_arg@ can walk the stack image. The spill
-- sits inside the mandatory 160-byte register save area (back chain at
-- @+0@, see 'saveAreaBytes'), so 'variadicPrologue' fails closed unless
-- the frame covers it: a smaller frame would alias the back chain or
-- the incoming-argument slots. Unlike the callee-saved @STMG@ ranges
-- (which wrap through @%r0@), the variadic spill is strictly ascending
-- (@%r2@..@%r6@), so 'checkStmgRange' pins that order: a reversed range
-- is a caller bug, not an encodable spill.
--
-- The compact sequences shorten the call-heavy paths around that
-- prologue. @EXRL@ (RIL-b @C6 0D@, corroborated against QEMU
-- @target-s390x@ @C(0xc600, EXRL, RIL_b, ...)@ and the KVM
-- @guestdbg.c@ decoder) executes the single instruction at @P+2*RI4@
-- inline and continues past the @EXRL@: the NCG uses it to plant a
-- two-byte-effect hint (a single @LGHI@\/@AGHI@ constant probe) without
-- paying a branch. Its target rides @R_390_PC32DBL@, so the shared
-- 'halfwordReloc' choke point covers the range and 'checkExrlTarget'
-- pins the halfword alignment up front. @AGSI@ (SIY @EB..7A@,
-- corroborated against @binutils@ @opcodes\/s390-opc.txt@
-- @eb000000007a agsi SIY_IRD@, the IBM Reference Summary @SIY EB7A@,
-- QEMU @C(0xeb7a, AGSI, SIY, ...)@, and V8 @constants-s390.h@
-- @AGSI = 0xEB7A@) adds a signed-8 immediate straight into a 64-bit
-- memory word — the counter bump in a call loop with no register
-- traffic. @CGIJ@ (RIE @EC..7C@, @cgij R1,I2,M3,RI4@ "compare immediate
-- and branch relative (64<8)", corroborated against @binutils@
-- @opcodes\/s390-opc.txt@ @ec000000007c cgij RIE_RUPI@ and the GAS
-- disassembly @ec 18 00 04 00 7c cgije %r1,0,...@: byte 0 @EC@, byte 1
-- @(R1, M3)@, bytes 2-3 @RI4@ halfwords, byte 4 @I2@, byte 5 @7C@)
-- folds a signed compare against an 8-bit immediate and a masked
-- branch into one 6-byte instruction, replacing the @CGR@+@BRC@
-- skeleton on loop-trip and argument-count checks. Its @RI4@ field is
-- a 16-bit halfword offset in the middle of the instruction, so it
-- rides @R_390_PC16DBL@ patched in place with 'SRelocAt' at offset 2
-- (the only non-trailing PC-relative field in the subset) and shares
-- the 'halfwordReloc' 16-bit range choke point with @BRC@.

-- | Minimum frame for a variadic prologue: the ABI-mandated 160-byte
-- register save area (back chain plus incoming-argument slots).
variadicFrameMin :: Int
variadicFrameMin = 160

-- | Gate a variadic frame size: it must cover the 160-byte backchain
-- ABI minimum ('saveAreaBytes') and stay 8-aligned. Fails closed on
-- smaller or misaligned frames instead of aliasing the back chain or
-- the incoming-argument spill slots.
checkVariadicFrame :: Int -> Either String ()
checkVariadicFrame n
  | n < saveAreaBytes =
      Left "s390x: variadic frame below 160B backchain ABI minimum"
  | n `mod` 8 /= 0 =
      Left "s390x: variadic frame must be a positive multiple of 8"
  | otherwise = Right ()

-- | Gate a variadic spill range: the incoming-argument save is strictly
-- ascending (@%r2@..@%r6@). A reversed range is a caller bug, not an
-- encodable spill (the wrapping @%r0@ order belongs to the
-- callee-saved restore path only).
checkStmgRange :: Reg -> Reg -> Either String ()
checkStmgRange q1 q3
  | regNum q1 <= regNum q3 = Right ()
  | otherwise = Left "s390x: invalid STMG register range order"

-- | Canonical variadic-ABI register-save prologue for a frame of @n@
-- bytes: @STMG %r2,%r6,8(%r15)@ spills the incoming integer registers,
-- one @STD@ per incoming double register spills @%f0@, @%f2@, @%f4@,
-- @%f6@ into its 'slotArgFPR' slot, then @AGHI %r15,-n@ allocates.
-- 'Nothing' when the frame fails 'checkVariadicFrame'.
variadicPrologue :: Int -> Maybe [S390xInstr]
variadicPrologue n = case checkVariadicFrame n of
  Left _ -> Nothing
  -- Slot literals mirror 'slotArgFPR' (like 'mkPrologue' mirrors
  -- 'slotSavedGPR'\/'slotSavedFPR'); the check suite pins each one
  -- against its slot function, so drift fails closed there.
  Right () -> Just
    [ SSTMG r2 r6 8 r15
    , SSTD f0 128 r15, SSTD f2 136 r15, SSTD f4 144 r15, SSTD f6 152 r15
    , SAGHI regSP (negate n)
    ]

-- | Gate an @EXRL@ site against its target: the target must be
-- halfword-aligned (an odd target has no exact @RI4@ encoding), and
-- the halved delta must fit the 32-bit @RI4@ field. Fails closed on
-- unaligned targets and out-of-range sites.
checkExrlTarget :: Word64 -> Word64 -> Either String ()
checkExrlTarget site target
  | target `mod` 2 /= 0 =
      Left "s390x: unaligned EXRL halfword target"
  | otherwise = case halfwordReloc "EXRL" site target of
      Left err -> Left err
      Right _ -> Right ()

-- | @EM_S390@ machine number.
emS390 :: Word32
emS390 = 22

-- | @ELFDATA2MSB@: big-endian object.
elfDataMSB :: Word8
elfDataMSB = 2

-- | @ELFCLASS64@: 64-bit object.
elfClass64 :: Word8
elfClass64 = 2

-- | System V relocation numbers (See Note [s390x relocation numbers];
-- corroborated against @musl@ @elf.h@).
relocNumber :: SRelocKind -> Word32
relocNumber k = case k of
  RK_PC16DBL -> 17
  RK_PC32DBL -> 19
  RK_PLT32DBL -> 20
  RK_GOTENT -> 26
  RK_ABS64 -> 22
  RK_TLS_IEENT -> 49
  RK_TLS_LE64 -> 51
  RK_TLS_IE64 -> 48
  RK_JMPSLOT -> 11
  RK_TLS_GDCALL -> 38
  RK_TLS_LDCALL -> 39
  RK_GOT20 -> 58
  RK_GOT64 -> 24

-- | Shared halfword PC-relative check for the 32-bit @*DBL@ branch and
-- load kinds (@LARL@, @BRASL@, @BRCL@, @JG@): the byte delta between
-- the referencing instruction (@P@ = @site@) and the resolved address
-- (@S@, @L@ or @G@ = @target@, addend already folded in) must be even
-- — an odd delta is a halfword-misaligned target, not a truncatable
-- value — and the halved delta must fit the signed 32-bit @i2@
-- field. Returns the @i2@ halfword count. This is the single choke
-- point for all long relative branch\/load range checks.
halfwordReloc :: String -> Word64 -> Word64 -> Either String Word32
halfwordReloc name site target = do
  let d = toInteger target - toInteger site
  if d `mod` 2 /= 0
    then Left ("s390x: odd " ++ name ++ " delta " ++ show d)
    else Right ()
  let h = d `div` 2
  if h < -2147483648 || h > 2147483647
    then Left ("s390x: " ++ name ++ " target out of range")
    else Right (fromIntegral h)

-- | A literal-pool entry address must be 4-byte aligned: @LRL@ and
-- @STRL@ move a 32-bit datum through the halved @PC32DBL@ field, so an
-- entry at an odd-halfword address has no exact encoding (See Note
-- [s390x literal pool]). Fails closed on any other alignment.
checkLiteralAlign :: String -> Word64 -> Either String ()
checkLiteralAlign name addr
  | addr `mod` 4 == 0 = Right ()
  | otherwise = Left ("s390x: misaligned " ++ name ++ " literal pool entry "
      ++ show addr)

-- | Resolve a relocation to its big-endian field bytes. @site@ is @P@,
-- the address of the referencing instruction; @target@ is the
-- addend-folded resolution address whose domain depends on the kind:
-- the symbol address (@S@) for @PC16DBL@\/@PC32DBL@\/@ABS64@, the PLT
-- slot address (@L@) for @PLT32DBL@\/@JMPSLOT@, the GOT entry address
-- (@G@) for @GOTENT@\/@TLS_IE64@. Fails closed on odd
-- (halfword-misaligned) deltas, misaligned @.got.plt@ slots and GOT
-- entries, and out-of-range targets.
resolveReloc :: SRelocKind -> Word64 -> Word64 -> Either String [Word8]
resolveReloc kind site target = case kind of
  RK_PC16DBL -> do
    let d = toInteger target - toInteger site
    if d `mod` 2 /= 0
      then Left ("s390x: odd PC16DBL delta " ++ show d)
      else Right ()
    let h = d `div` 2
    if h < -32768 || h > 32767
      then Left "s390x: PC16DBL target out of range"
      else Right (be16 (fromIntegral h :: Word16))
  RK_PC32DBL -> do
    h <- halfwordReloc "PC32DBL" site target
    Right (be32 h)
  RK_PLT32DBL -> do
    h <- halfwordReloc "PLT32DBL" site target
    Right (be32 h)
  RK_GOTENT -> do
    h <- halfwordReloc "GOTENT" site target
    Right (be32 h)
  RK_TLS_IEENT -> do
    h <- halfwordReloc "TLS_IEENT" site target
    Right (be32 h)
  RK_TLS_LE64 -> do
    -- Absolute signed-32 TP-relative addend (no halving, no
    -- PC-relativity, per the LE64 HOWTO): reinterpret the Word64
    -- target as signed so linker-computed negative static-TLS-block
    -- offsets survive the trip.
    let s = toInteger (fromIntegral target :: Int64)
    if s < -2147483648 || s > 2147483647
      then Left "s390x: TLS_LE64 target out of range"
      else Right (be32 (fromIntegral s :: Word32))
  RK_ABS64 -> Right (be64 target)
  RK_JMPSLOT -> do
    -- A @.got.plt@ slot is an 8-byte aligned absolute address: an
    -- unaligned slot is a malformed dynamic table, not a truncatable
    -- value. Eager binding resolves @L@ absolutely here; lazy binding
    -- leaves the zero addend for the dynamic linker (see
    -- 'S390xElfReloc.checkRelaAddend').
    if target `mod` 8 /= 0
      then Left "s390x: misaligned JMP_SLOT target"
      else Right (be64 target)
  RK_TLS_IE64 -> do
    -- The GOT entry address (@G@) is an 8-byte aligned absolute
    -- address, resolved exactly like @R_390_64@: an unaligned entry is
    -- a malformed dynamic table, not a truncatable value.
    if target `mod` 8 /= 0
      then Left "s390x: misaligned TLS_IE64 target"
      else Right (be64 target)
  RK_TLS_GDCALL -> do
    -- The tagged resolver call resolves like @R_390_PLT32DBL@
    -- (against the resolver PLT slot @L@); See Note [s390x Slice 10
    -- TLS GD/LD relaxation].
    h <- halfwordReloc "TLS_GDCALL" site target
    Right (be32 h)
  RK_TLS_LDCALL -> do
    h <- halfwordReloc "TLS_LDCALL" site target
    Right (be32 h)
  RK_GOT20 -> do
    h <- got20Range site target
    Right (be32 h)
  RK_GOT64 -> do
    -- The GOT entry address (@G@) is an 8-byte aligned absolute
    -- address, resolved exactly like @R_390_64@: an unaligned entry is
    -- a malformed dynamic table, not a truncatable value.
    if target `mod` 8 /= 0
      then Left "s390x: misaligned GOT64 target"
      else Right (be64 target)
  where
    be64 :: Word64 -> [Word8]
    be64 v = [ fromIntegral (v `shiftR` n) | n <- [56, 48, 40, 32, 24, 16, 8, 0] ]

-- ---------------------------------------------------------------------------
-- Slice 10 stack-clash probes and TLS GD/LD relaxation.
-- ---------------------------------------------------------------------------

-- | Stack-clash probe stride in bytes: one guard probe per 4KiB page.
-- See Note [s390x Slice 10 stack clash probes].
probeStrideBytes :: Int
probeStrideBytes = 4096

-- | Number of guard-probe pages a frame of @frameSize@ bytes needs:
-- one probe per 4096-byte page, rounding a short remainder up to a
-- final probe. Fails closed below the probe threshold ('probeStrideBytes')
-- and on frames the ABI cannot align (not a multiple of 8).
stackProbePages :: Int -> Either String Int
stackProbePages frameSize = do
  if frameSize < probeStrideBytes
    then Left "s390x: frame below stack-probe threshold"
    else Right ()
  if frameSize `mod` 8 /= 0
    then Left "s390x: probe frame must be a multiple of 8"
    else Right ()
  Right ((frameSize + probeStrideBytes - 1) `div` probeStrideBytes)

-- | Inline probe allocation for a frame of @frameSize@ bytes: one
-- @AGHI %r15,-4096@\/@STG %r0,0(%r15)@ pair per full page plus one
-- pair for a short remainder, so every claimed page takes a guard
-- store. The emitted @AGHI@ steps sum to exactly @-frameSize@.
-- See Note [s390x Slice 10 stack clash probes].
stackClashProbes :: Int -> Either String [S390xInstr]
stackClashProbes frameSize = do
  _ <- stackProbePages frameSize
  let full = frameSize `div` probeStrideBytes
      rest = frameSize `mod` probeStrideBytes
      page = [SAGHI regSP (negate probeStrideBytes), SSTG r0 0 r15]
      tailStep =
        if rest == 0
          then []
          else [SAGHI regSP (negate rest), SSTG r0 0 r15]
  Right (concat (replicate full page) ++ tailStep)

-- | Counted probe loop for a frame of @frameSize@ bytes: @LGHI@
-- loads the full-page count, @CGHI@\/@BRC@ skips a zero trip, @LAY@
-- snapshots the entry @%r15@, and each iteration steps @%r15@ down one
-- stride with a guard store before the @BRCT@ back edge; a short
-- remainder probes after the done label. The counter must be a
-- writable register (never @%r15@, which the loop steps), the address
-- temporary must differ from both, and the page count must fit the
-- @LGHI@ signed-16 field. Labels derive from @prefix@, which must be
-- nonempty. See Note [s390x Slice 10 stack clash probes].
stackProbeLoop :: String -> Reg -> Reg -> Int -> Either String [S390xInstr]
stackProbeLoop prefix cnt tmp frameSize = do
  _ <- stackProbePages frameSize
  if null prefix
    then Left "s390x: probe loop needs a nonempty label prefix"
    else Right ()
  if not (validReg cnt) || cnt == regSP
    then Left "s390x: probe loop counter must avoid %r15"
    else Right ()
  if not (validReg tmp) || tmp == regSP || tmp == cnt
    then Left "s390x: probe loop temporary must avoid %r15 and the counter"
    else Right ()
  let full = frameSize `div` probeStrideBytes
      rest = frameSize `mod` probeStrideBytes
  if full > 32767
    then Left "s390x: probe loop count outside LGHI range"
    else Right ()
  let loop = prefix ++ "_probe"
      done = prefix ++ "_probed"
      tailStep =
        if rest == 0
          then []
          else [SAGHI regSP (negate rest), SSTG r0 0 r15]
  Right
    ( [ SLGHI cnt full
      , SCGHI cnt 0
      , SBRC 8 done
      , SLAY tmp 0 r15
      , SLabel loop
      , SAGHI regSP (negate probeStrideBytes)
      , SSTG r0 0 r15
      , SBRCT cnt loop
      , SLabel done
      ]
      ++ tailStep
    )

-- | Relax one 12-byte General\/Local-Dynamic call window to Local-Exec:
-- @LARL r,@ + @BRASL %r14,@ becomes @LGFI r,tpoff@ plus three
-- @BCR 0,0@ nops, keeping the 12-byte window so later sites keep
-- their offsets. @kind@ must be the matching call tag
-- (@RK_TLS_GDCALL@ or @RK_TLS_LDCALL@); @tpOff@ is the TP-relative
-- offset and must fit signed-32. Fails closed on non-call windows, on
-- destinations that would clobber @%r14@ (the call link) or @%r15@
-- (the stack pointer), and on out-of-range offsets.
-- See Note [s390x Slice 10 TLS GD/LD relaxation].
relaxTlsCallToLE :: SRelocKind -> [Word8] -> Word64 -> Either String [Word8]
relaxTlsCallToLE kind bytes tpOff = do
  -- All thirteen 'SRelocKind' constructors are named: only the two
  -- call tags relax, the other eleven fail closed, so a new
  -- relocation kind cannot silently become a Local-Exec rewrite.
  case kind of
    RK_TLS_GDCALL -> Right ()
    RK_TLS_LDCALL -> Right ()
    RK_PC16DBL -> Left "s390x: TLS relaxation needs a GD or LD call tag"
    RK_PC32DBL -> Left "s390x: TLS relaxation needs a GD or LD call tag"
    RK_PLT32DBL -> Left "s390x: TLS relaxation needs a GD or LD call tag"
    RK_GOTENT -> Left "s390x: TLS relaxation needs a GD or LD call tag"
    RK_ABS64 -> Left "s390x: TLS relaxation needs a GD or LD call tag"
    RK_TLS_IEENT -> Left "s390x: TLS relaxation needs a GD or LD call tag"
    RK_TLS_LE64 -> Left "s390x: TLS relaxation needs a GD or LD call tag"
    RK_TLS_IE64 -> Left "s390x: TLS relaxation needs a GD or LD call tag"
    RK_JMPSLOT -> Left "s390x: TLS relaxation needs a GD or LD call tag"
    RK_GOT20 -> Left "s390x: TLS relaxation needs a GD or LD call tag"
    RK_GOT64 -> Left "s390x: TLS relaxation needs a GD or LD call tag"
  -- The window domain (byte lists) is unbounded, so the non-window
  -- shape is bound as '_other' (a named fallthrough, never a silent
  -- lone-'_' default) and fails closed like every other refusal here.
  case bytes of
    [0xC0, larlOp2, _, _, _, _, 0xC0, 0xE5, _, _, _, _] -> do
      if larlOp2 .&. 0x0F /= 0
        then Left "s390x: TLS call window is not LARL+BRASL"
        else Right ()
      let dst = fromIntegral (larlOp2 `shiftR` 4) :: Int
      if dst == regNum regLink || dst == regNum regSP
        then Left "s390x: TLS relaxation clobbers call or stack state"
        else Right ()
      let s = toInteger (fromIntegral tpOff :: Int64)
      if s < -2147483648 || s > 2147483647
        then Left "s390x: TLS LE offset out of range"
        else Right ()
      let lo = be32 (fromIntegral s :: Word32)
      Right
        ([0xC0, fromIntegral (dst * 16 + 1)] ++ lo
          ++ [0x07, 0x00, 0x07, 0x00, 0x07, 0x00])
    _other -> Left "s390x: TLS call window is not LARL+BRASL"

-- | Relax a General-Dynamic call window to Local-Exec.
-- See Note [s390x Slice 10 TLS GD/LD relaxation].
relaxTlsGdToLE :: [Word8] -> Word64 -> Either String [Word8]
relaxTlsGdToLE = relaxTlsCallToLE RK_TLS_GDCALL

-- | Relax a Local-Dynamic call window to Local-Exec.
-- See Note [s390x Slice 10 TLS GD/LD relaxation].
relaxTlsLdToLE :: [Word8] -> Word64 -> Either String [Word8]
relaxTlsLdToLE = relaxTlsCallToLE RK_TLS_LDCALL

-- ---------------------------------------------------------------------------
-- Slice 11 long-branch islands, large-TOC ranges and branch alignment.
-- ---------------------------------------------------------------------------
--
-- See Note [s390x Slice 11 long-branch islands and large TOC].

-- | The signed-20-bit GOT-offset window of @R_390_GOT20@: halves
-- @-524288..524287@ (about @+/- 1MiB@ of byte delta). Anything outside
-- is a large-TOC spill the small GOT load cannot address.
got20HalfMin :: Integer
got20HalfMin = -524288

-- | The signed-20-bit GOT-offset window of @R_390_GOT20@: halves
-- @-524288..524287@ (about @+/- 1MiB@ of byte delta). Anything outside
-- is a large-TOC spill the small GOT load cannot address.
got20HalfMax :: Integer
got20HalfMax = 524287

-- | Range-check one @R_390_GOT20@ site against its GOT entry: the byte
-- delta must be even (an unaligned long displacement has no exact
-- encoding) and the half must fit the signed 20-bit GOT offset.
-- Returns the @i2@ halfword count.
-- See Note [s390x Slice 11 long-branch islands and large TOC].
got20Range :: Word64 -> Word64 -> Either String Word32
got20Range site target = do
  let d = toInteger target - toInteger site
  if d `mod` 2 /= 0
    then Left ("s390x: misaligned GOT20 long-displacement " ++ show d)
    else Right ()
  let h = d `div` 2
  if h < got20HalfMin || h > got20HalfMax
    then Left "s390x: GOT20 target out of range"
    else Right (fromIntegral h)

-- | Gate a branch stub symbol: @LARL@\/@LGRL@ address their target
-- through the halved @*DBL@ field, so an odd symbol address has no
-- exact encoding and fails closed here instead of loading a rotated
-- word at link time.
-- See Note [s390x Slice 11 long-branch islands and large TOC].
checkBranchAlign :: String -> Word64 -> Either String ()
checkBranchAlign name addr
  | addr `mod` 2 == 0 = Right ()
  | otherwise = Left ("s390x: odd " ++ name ++ " symbol alignment "
      ++ show addr)

-- | Decide whether a @PC32DBL@ site needs a long-branch island to
-- reach @target@: an odd delta fails closed (halfword-misaligned, no
-- exact encoding), an out-of-range delta needs the island (@True@),
-- and anything else branches directly (@False@). A direct far branch
-- attempted without consulting the planner fails closed in
-- 'halfwordReloc'\/'resolveReloc' instead.
-- See Note [s390x Slice 11 long-branch islands and large TOC].
needsBranchIsland :: Word64 -> Word64 -> Either String Bool
needsBranchIsland site target = do
  checkBranchAlign "LARL/LGRL" target
  let d = toInteger target - toInteger site
  if d `mod` 2 /= 0
    then Left ("s390x: odd PC32DBL delta " ++ show d)
    else Right ()
  let h = d `div` 2
  if h < -2147483648 || h > 2147483647
    then Right True
    else Right False

-- | Emit the long-branch island for register @r@ and stub label
-- @stub@: @LARL r,stub@ (via @R_390_GOTENT@) loads the stub slot
-- address, @LG r,0(r)@ loads the absolute target through it, and
-- @BR r@ transfers control. The register must be caller-scratch:
-- @%r14@ (the link register) and @%r15@ (the stack pointer) fail
-- closed instead of emitting a trampoline that clobbers live state.
-- See Note [s390x Slice 11 long-branch islands and large TOC].
branchIsland :: Reg -> String -> Either String [S390xInstr]
branchIsland r stub
  | r == regLink = Left "s390x: branch island clobbers the link register"
  | r == regSP = Left "s390x: branch island clobbers the stack pointer"
  | otherwise = Right [SLARL r stub, SLG r 0 r, SBR r]
