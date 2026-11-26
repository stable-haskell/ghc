-- SPDX-License-Identifier: Apache-2.0
-- | Slice 1: z/Architecture (@s390x@) NCG binary encoder.
--
-- Covers the literal-pool-free Slice 1 subset: 16x64-bit GPRs
-- (@%r0@..@%r15@), @IIHF@\/@IILF@\/@LGFI@ immediate materialisation,
-- PC-relative @LARL@\/@BRASL@, @BRC@\/@BCR@ branches, RRE arithmetic
-- (@AGR@\/@SGR@\/@LGR@\/@CGR@\/@MSGR@), RI-a halfword immediates
-- (@LGHI@\/@AGHI@\/@CGHI@\/@MGHI@), @SRLG@ shifts, RXY @STG@\/@LG@
-- spills and RS-a @CSG@ atomics with the @BCR 14,0@ serialization
-- idiom. All multi-byte fields are big-endian.
--
-- Opcode provenance: IBM z/Architecture Principles of Operation,
-- RIL-a (@C0@ group: @LARL=0@, @LGFI=1@, @BRASL=5@, @IIHF=8@,
-- @IILF=9@), RI-a (@A7@ group: @BRC=4@, @LGHI=9@, @AGHI=@11@,
-- @MGHI=13@, @CGHI=15@), RRE (@B9@: @LGR=4@, @AGR=8@, @SGR=9@,
-- @MSGR=12@, @CGR=32@), RXY-a (@E3@: @LG=4@, @STG=36@), RSY-a
-- (@EB@: @SRLG=13@), RS-a (@EB@: @CSG=48@), RR (@07@: @BCR@).
-- Relocation numbers are the System V values corroborated against
-- @musl@ @elf.h@: @R_390_PC16DBL=17@, @R_390_PC32DBL=19@,
-- @R_390_64=22@.
module S390xBinaryEncode
  ( Reg (..)
  , mkReg
  , r0, r1, r2, r3, r4, r5, r6, r7
  , r8, r9, r10, r11, r12, r13, r14, r15
  , regLink
  , regSP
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

-- | Slice 1 instruction subset.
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
  | SLabel !String
  | SComment !String
  deriving (Eq, Ord, Show)

-- | An encoded instruction: raw big-endian bytes, or a placeholder
-- plus a PC-relative relocation resolved by the oracle\/linker.
data SEnc
  = SWord ![Word8]
  | SReloc !SRelocKind !String ![Word8]
  deriving (Eq, Ord, Show)

-- | ELF64 s390x relocation kinds used by Slice 1.
data SRelocKind
  = RK_PC16DBL -- ^ @R_390_PC16DBL@: @(S+A-P)>>1@ for @BRC@
  | RK_PC32DBL -- ^ @R_390_PC32DBL@: @(S+A-P)>>1@ for @LARL@\/@BRASL@
  | RK_ABS64 -- ^ @R_390_64@: absolute 64-bit (info-table slots)
  deriving (Eq, Ord, Show, Enum, Bounded)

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
      let u = fromIntegral (fromIntegral i :: Word16) :: Word16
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

-- | @EM_S390@ machine number.
emS390 :: Word32
emS390 = 22

-- | @ELFDATA2MSB@: big-endian object.
elfDataMSB :: Word8
elfDataMSB = 2

-- | @ELFCLASS64@: 64-bit object.
elfClass64 :: Word8
elfClass64 = 2

-- | System V relocation numbers (corroborated against @musl@ @elf.h@).
relocNumber :: SRelocKind -> Word32
relocNumber k = case k of
  RK_PC16DBL -> 17
  RK_PC32DBL -> 19
  RK_ABS64 -> 22

-- | Resolve a PC-relative relocation: @i2 = (S - P) >> 1@ where @P@
-- is the address of the referencing instruction. Fails closed on odd
-- (halfword-misaligned) deltas and out-of-range targets.
resolveReloc :: SRelocKind -> Word64 -> Word64 -> Either String [Word8]
resolveReloc kind site target = case kind of
  RK_PC16DBL -> do
    h <- halfDelta site target (-32768) 32767 "PC16DBL"
    Right (be16 (fromIntegral h :: Word16))
  RK_PC32DBL -> do
    h <- halfDelta site target (-2147483648) 2147483647 "PC32DBL"
    Right (be32 (fromIntegral h :: Word32))
  RK_ABS64 -> Right (be64 target)
  where
    halfDelta :: Word64 -> Word64 -> Integer -> Integer -> String -> Either String Integer
    halfDelta p s lo hi name = do
      let d = toInteger s - toInteger p
      if d `mod` 2 /= 0
        then Left ("s390x: odd " ++ name ++ " delta " ++ show d)
        else Right ()
      let h = d `div` 2
      if h < lo || h > hi
        then Left ("s390x: " ++ name ++ " target out of range")
        else Right h
    be64 :: Word64 -> [Word8]
    be64 v = [ fromIntegral (v `shiftR` n) | n <- [56, 48, 40, 32, 24, 16, 8, 0] ]
