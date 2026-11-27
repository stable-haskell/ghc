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
-- (@b3 a5 00 69 cdgbr@, @b3 a9 f0 69 cgdbr@).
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
  , slotStackArg
  , argGPRs
  , argFPRs
  , mkFrame
  , dropFrame
  , tailCall
  ) where

import Data.Bits (shiftL, shiftR, (.&.))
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
  | SLabel !String
  | SComment !String
  deriving (Eq, Ord, Show)

-- | An encoded instruction: raw big-endian bytes, or a placeholder
-- plus a PC-relative relocation resolved by the oracle\/linker.
data SEnc
  = SWord ![Word8]
  | SReloc !SRelocKind !String ![Word8]
  deriving (Eq, Ord, Show)

-- | ELF64 s390x relocation kinds: the Slice 1 static trio plus the
-- PIC pair. See Note [s390x relocation numbers] for the numbering
-- provenance and the per-kind resolution domains.
data SRelocKind
  = RK_PC16DBL -- ^ @R_390_PC16DBL@: @(S+A-P)>>1@ for @BRC@
  | RK_PC32DBL -- ^ @R_390_PC32DBL@: @(S+A-P)>>1@ for @LARL@\/@BRASL@
  | RK_PLT32DBL -- ^ @R_390_PLT32DBL@: @(L+A-P)>>1@, @L@ = PLT slot
  | RK_GOTENT -- ^ @R_390_GOTENT@: @(G+A-P)>>1@, @G@ = GOT entry address
  | RK_ABS64 -- ^ @R_390_64@: absolute 64-bit (info-table slots)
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
-- pins each kind's number and domain separately. This Note is
-- referenced by the matching verifier Note in @S390xElfReloc@.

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

-- | RIL-a skeleton: @C0@ + @(reg, op2)@ + big-endian @i2@.
encRIL :: Word8 -> Reg -> Word32 -> Maybe SEnc
encRIL op2 reg imm
  | not (validReg reg) = Nothing
  | otherwise = Just (SWord ([0xC0, fromIntegral (regNum reg `shiftL` 4) + op2] ++ be32 imm))

-- | RI-a skeleton: @A7@ + @(reg, op)@ + big-endian @i2@.
encRIA :: Word8 -> Reg -> Int -> Maybe SEnc
encRIA op reg i
  | not (validReg reg) = Nothing
  | i < -32768 || i > 32767 = Nothing
  | otherwise =
      let u = fromIntegral i :: Word16
      in Just (SWord ([0xA7, fromIntegral (regNum reg `shiftL` 4) + op] ++ be16 u))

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
  SLD f disp b -> encRXA 0x68 f disp b
  SSTD f disp b -> encRXA 0x60 f disp b
  SADB f disp b -> encRXE 0x1A f disp b
  SSDB f disp b -> encRXE 0x1B f disp b
  SMDB f disp b -> encRXE 0x1C f disp b
  SDDB f disp b -> encRXE 0x1D f disp b
  SCDBR a b -> encB3 0x19 (fRegNum a) (fRegNum b)
  SCDGBR f r -> encB3 0xA5 (fRegNum f) (regNum r)
  SCGDBR r f m3 -> encCGDBR r f m3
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
  SCSG q1 q3 disp b
    | not (validReg q1) || not (validReg q3) || not (validReg b) -> Nothing
    | disp < 0 || disp > 4095 -> Nothing
    | otherwise ->
        -- RS-a @EB R1 R3 B2 DL DH M3 OP@ with @DH=0, M3=0, OP=0x30@.
        Just (Just (SWord
          [ 0xEB
          , fromIntegral (regNum q1 `shiftL` 4 + regNum q3)
          , fromIntegral (regNum b `shiftL` 4 + ((disp `shiftR` 8) .&. 0xF))
          , fromIntegral (disp .&. 0xFF), 0x00, 0x30
          ]))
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
  SBRCL _ _ -> 6
  SJG _ -> 6

-- | Encode a procedure: byte-offset stream with relocations.
-- Meta instructions contribute no bytes.
encodeProc :: [S390xInstr] -> Maybe [(Int, SEnc)]
encodeProc = go 0
  where
    go :: Int -> [S390xInstr] -> Maybe [(Int, SEnc)]
    go _ [] = Just []
    go n (i : is) = case encodeInstr i of
      Nothing -> Nothing
      Just Nothing -> go n is
      Just (Just w) -> fmap ((n, w) :) (go (n + instrLen i) is)

-- | Map code labels to byte offsets. Mirrors 'encodeProc': an
-- instruction contributes bytes exactly when 'encodeInstr' yields
-- 'Just (Just _)'.
collectLabels :: [S390xInstr] -> [(String, Int)]
collectLabels = go 0
  where
    go :: Int -> [S390xInstr] -> [(String, Int)]
    go _ [] = []
    go n (i : is) = case i of
      SLabel l -> (l, n) : go n is
      _ -> case encodeInstr i of
        Just (Just _) -> go (n + instrLen i) is
        _ -> go n is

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

-- | Tail call with full frame tear-down: drop @n@ frame bytes, then a
-- long unconditional branch (never a link-setting call, so the
-- callee returns straight to our caller with constant stack use).
tailCall :: Int -> String -> [S390xInstr]
tailCall n target = dropFrame n ++ [SBRCL 15 target]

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

-- | Resolve a relocation to its big-endian field bytes. @site@ is @P@,
-- the address of the referencing instruction; @target@ is the
-- addend-folded resolution address whose domain depends on the kind:
-- the symbol address (@S@) for @PC16DBL@\/@PC32DBL@\/@ABS64@, the PLT
-- slot address (@L@) for @PLT32DBL@, the GOT entry address (@G@) for
-- @GOTENT@. Fails closed on odd (halfword-misaligned) deltas and
-- out-of-range targets.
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
  RK_ABS64 -> Right (be64 target)
  where
    be64 :: Word64 -> [Word8]
    be64 v = [ fromIntegral (v `shiftR` n) | n <- [56, 48, 40, 32, 24, 16, 8, 0] ]
