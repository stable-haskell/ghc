-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell variable-length x86-64 machine-code encoder.
--
-- Each encoder produces the exact byte sequence of one x86-64 instruction
-- (opcode, ModRM\/SIB, immediates and displacements), with no assembler
-- involved. All functions are total and return strict
-- 'Data.ByteString.ByteString' values.
--
-- Conventions shared by every encoder:
--
-- * The REX prefix byte is @0x40 .|. (W\<\<3) .|. (R\<\<2) .|. (X\<\<1) .|. B@.
--   It is emitted whenever W is set or any extension bit is set, and
--   otherwise omitted — except that 'encStoreM8' and 'encSetCC' also emit
--   a bare @0x40@ REX when the byte register is one of @SPL@, @BPL@,
--   @SIL@ or @DIL@, which are unreachable without a REX prefix
--   (without REX those ModRM codes address @AH@, @CH@, @DH@, @BH@).
-- * 32-bit immediates, relative offsets and RIP-relative displacements
--   ('Int32') are caller-fitted and stored little-endian verbatim.
-- * Memory displacements ('Int') use the smallest encoding: no bytes when
--   the displacement is @0@, one byte when it fits in @[-128,127]@, else
--   four bytes. The @disp == 0@ \/ mod @00@ form is skipped when the base
--   register has low 3 bits @101@ (@RBP@ or @R13@), where it would mean
--   RIP-relative addressing; a @0@ disp8 is emitted instead. The plain
--   encoders store only the low 32 bits, so data-derived displacements
--   must use the checked forms (See Note [Checked disp32 and branches]),
--   which refuse out-of-'Int32' values instead of wrapping.
-- * 'encMovSIBLoad' masks the scale exponent with @.&. 3@; callers pass
--   @0..3@. Its base must not be @RBP@\/@R13@ and its index must not be
--   @RSP@\/@R12@ (those fields have special ModRM\/SIB meanings under
--   mod @00@), which holds for every indexed access this backend emits.
module X86_64BinaryEncode
  ( Reg (..)
  , regCode
  , needsRexLow8
  , Cond (..)
  , condJccCode
  , condSetccCode
  , encPush
  , encPop
  , encMovRR
  , encMovAbs64
  , encMovRI32
  , encLeaRip
  , encMovLoad
  , encMovStore
  , encMovSIBLoad
  , encStoreM8
  , encAddRR
  , encSubRR
  , encImulRR
  , encCqo
  , encIdivR
  , encDivR
  , encNegR
  , encXorRR
  , encAndRR
  , encOrRR
  , encAddRI32
  , encSubRI32
  , encCmpRI32
  , encCmpRI8
  , encAndRI32
  , encOrRI32
  , encXorRI32
  , encCmpRR
  , encTestRR
  , encShlRI8
  , encSarRI8
  , encShrRI8
  , encShlByCL
  , encSarByCL
  , encShrByCL
  , encPopcntRR
  , encLzcntRR
  , encTzcntRR
  , encBswapR
  , encAddsdRR
  , encSubsdRR
  , encMulsdRR
  , encDivsdRR
  , encSqrtsdR
  , encMovqToXmm
  , encMovqFromXmm
  , encXorpdRR
  , encUcomisdRR
  , encCvtsi2sdR64
  , encCvttsd2siR64
  , encSetCC
  , encMovzx8
  , encMovzx8Mem
  , encJmpRel32
  , encJccRel32
  , encJmpRel8
  , encJccRel8
  , encCallRel32
  , encCallR
  , encCallMemRip
  , encRet
  , encSyscall
    -- * Checked (refusing) forms: see Note [Checked disp32 and branches]
  , checkDisp32
  , encMovLoadChecked
  , encMovStoreChecked
  , encStoreM8Checked
  , encMovzx8MemChecked
  , encMovSIBLoadChecked
  , encLeaRipChecked
  , encJmpRel32Checked
  , encJccRel32Checked
  , encCallRel32Checked
  , encCallMemRipChecked
  , encJmpRel8Checked
  , encJccRel8Checked
  ) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.ByteString as B
import Data.Int (Int32, Int64)
import Data.Word (Word8, Word32, Word64)

-- ------------------------------------------------------------ registers

-- | General-purpose 64-bit registers, in AMD64 numeric code order.
data Reg
  = RAX
  | RCX
  | RDX
  | RBX
  | RSP
  | RBP
  | RSI
  | RDI
  | R8
  | R9
  | R10
  | R11
  | R12
  | R13
  | R14
  | R15
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Numeric register code, @0..15@ (@RAX = 0@ through @R15 = 15@).
regCode :: Reg -> Int
regCode = fromEnum

-- | Low 3 bits of a register code (ModRM\/SIB\/opcode field).
low3 :: Reg -> Int
low3 r = regCode r .&. 7

-- | Extension (high) bit of a register code (REX R\/X\/B field).
extBit :: Reg -> Int
extBit r = (regCode r `shiftR` 3) .&. 1

-- Note [B3 Multi-Arch NCG Perf]
-- Single-pass O(N log N) multi-arch NCG emission: every encoder in this
-- slice replaces quadratic @(++)@\/'nub'\/'elem' scans and repeated chunk
-- copying with 'Data.ByteString.Builder' single-pass folds and strict
-- 'Map'\/'IntMap'\/'Set' indexes. Here 'needsRexLow8' replaces the
-- per-encoding @`elem` [RSP, RBP, RSI, RDI]@ list scan (a linear walk on
-- every byte-store and @setcc@ encoding) with one constant-time
-- comparison chain over the four legacy low-byte registers.
needsRexLow8 :: Reg -> Bool
needsRexLow8 r = r == RSP || r == RBP || r == RSI || r == RDI

-- ------------------------------------------------------------ conditions

-- | Branch\/set conditions: unsigned below\/above plus signed
-- less\/greater plus equal\/not-equal.
data Cond
  = CE
  | CNE
  | CB
  | CAE
  | CBE
  | CA
  | CL
  | CGE
  | CLE
  | CG
  | CS
  | CP
  | CNP
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | @Jcc@ opcode-extension byte (@0x80 | n@) for a condition.
condJccCode :: Cond -> Word8
condJccCode c = case c of
  CB -> 0x82
  CAE -> 0x83
  CBE -> 0x86
  CA -> 0x87
  CL -> 0x8C
  CGE -> 0x8D
  CLE -> 0x8E
  CG -> 0x8F
  CE -> 0x84
  CNE -> 0x85
  CS -> 0x88
  CP -> 0x8A
  CNP -> 0x8B

-- | @SETcc@ opcode-extension byte (@0x90 | n@) for a condition.
condSetccCode :: Cond -> Word8
condSetccCode c = case c of
  CB -> 0x92
  CAE -> 0x93
  CBE -> 0x96
  CA -> 0x97
  CL -> 0x9C
  CGE -> 0x9D
  CLE -> 0x9E
  CG -> 0x9F
  CE -> 0x94
  CNE -> 0x95
  CS -> 0x98
  CP -> 0x9A
  CNP -> 0x9B

-- ------------------------------------------------------------ primitives

-- | REX prefix byte from W\/R\/X\/B bits.
rexByte :: Bool -> Int -> Int -> Int -> Word8
rexByte w r x b =
  0x40
    .|. (if w then 0x08 else 0x00)
    .|. (fromIntegral (r .&. 1) `shiftL` 2)
    .|. (fromIntegral (x .&. 1) `shiftL` 1)
    .|. fromIntegral (b .&. 1)

-- | REX prefix: empty unless W or an extension bit is set.
rex :: Bool -> Int -> Int -> Int -> B.ByteString
rex w r x b
  | w || r /= 0 || x /= 0 || b /= 0 = B.singleton (rexByte w r x b)
  | otherwise = B.empty

-- | ModRM byte from 2-bit mode, 3-bit reg and 3-bit r\/m fields.
modRM :: Int -> Int -> Int -> Word8
modRM md reg rm =
  fromIntegral ((md .&. 3) `shiftL` 6 .|. (reg .&. 7) `shiftL` 3 .|. (rm .&. 7))

-- | SIB byte from 2-bit scale and 3-bit index\/base fields.
sib :: Int -> Int -> Int -> Word8
sib ss idx base =
  fromIntegral ((ss .&. 3) `shiftL` 6 .|. (idx .&. 7) `shiftL` 3 .|. (base .&. 7))

-- | 32-bit value stored little-endian verbatim.
le32 :: Int32 -> B.ByteString
le32 v = B.pack [byte 0, byte 8, byte 16, byte 24]
  where
    w :: Word32
    w = fromIntegral v
    byte :: Int -> Word8
    byte s = fromIntegral (w `shiftR` s)

-- | 32-bit unsigned value stored little-endian verbatim.
le32W :: Word32 -> B.ByteString
le32W w = B.pack [byte 0, byte 8, byte 16, byte 24]
  where
    byte :: Int -> Word8
    byte s = fromIntegral (w `shiftR` s)

-- | 64-bit value stored little-endian verbatim.
le64 :: Word64 -> B.ByteString
le64 v = B.pack [byte s | s <- [0, 8, 16, 24, 32, 40, 48, 56]]
  where
    byte :: Int -> Word8
    byte s = fromIntegral (v `shiftR` s)

-- | Displacement mode for a @[base+disp]@ operand. An explicit sum type
-- (rather than a bare 'Int') keeps every use total under
-- @-Wincomplete-patterns@: callers cannot invent a fourth mode, so no
-- silent catch-all branch is needed.
data DispMode = NoDisp | Disp8 | Disp32
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Mod choice for a @[base+disp]@ operand: 'NoDisp' when the displacement
-- is @0@ and the base is addressable that way, 'Disp8' for an 8-bit
-- displacement, else 'Disp32' for a 32-bit displacement.
dispMod :: Reg -> Int -> DispMode
dispMod base disp
  | disp == 0 && low3 base /= 5 = NoDisp
  | disp >= -128 && disp <= 127 = Disp8
  | otherwise = Disp32

-- | Displacement bytes for a mode chosen by 'dispMod': none, one
-- two's-complement byte, or the low 32 bits little-endian.
dispBytes :: DispMode -> Int -> B.ByteString
dispBytes NoDisp _ = B.empty
dispBytes Disp8 disp = B.singleton (fromIntegral disp)
dispBytes Disp32 disp = le32 (fromIntegral disp)

-- | ModRM mode bits for a 'DispMode'.
dispModeBits :: DispMode -> Int
dispModeBits NoDisp = 0
dispModeBits Disp8 = 1
dispModeBits Disp32 = 2

-- | @(modrm, suffix)@ for a @[base+disp]@ operand with @regField@ in the
-- ModRM reg field; @suffix@ is the optional SIB plus displacement bytes.
-- A base with low 3 bits @100@ (@RSP@\/@R12@) gets a no-index SIB byte.
memEnc :: Int -> Reg -> Int -> (Word8, B.ByteString)
memEnc regField base disp
  | low3 base == 4 =
      (modRM (dispModeBits md) regField 4, B.singleton (sib 0 4 4) <> dispBytes md disp)
  | otherwise =
      (modRM (dispModeBits md) regField (low3 base), dispBytes md disp)
  where
    md = dispMod base disp

-- ------------------------------------------------------------ push / pop

-- | @push r64@: @0x50+rd@ with @REX.B@ iff the code is @>= 8@ (no REX.W).
encPush :: Reg -> B.ByteString
encPush r =
  rex False 0 0 (extBit r) <> B.singleton (0x50 + fromIntegral (low3 r))

-- | @pop r64@: @0x58+rd@ with @REX.B@ iff the code is @>= 8@ (no REX.W).
encPop :: Reg -> B.ByteString
encPop r =
  rex False 0 0 (extBit r) <> B.singleton (0x58 + fromIntegral (low3 r))

-- ------------------------------------------------------------ moves

-- | @mov dst,src@ (64-bit register to register).
encMovRR :: Reg -> Reg -> B.ByteString
encMovRR dst src =
  rex True (extBit dst) 0 (extBit src)
    <> B.pack [0x8B, modRM 3 (low3 dst) (low3 src)]

-- | @mov dst,imm64@ (full 64-bit absolute immediate).
encMovAbs64 :: Reg -> Word64 -> B.ByteString
encMovAbs64 dst w =
  rex True 0 0 (extBit dst)
    <> B.singleton (0xB8 + fromIntegral (low3 dst))
    <> le64 w

-- | @mov dst,imm32@ (32-bit immediate, zero-extends; never sets REX.W).
encMovRI32 :: Reg -> Word32 -> B.ByteString
encMovRI32 dst w =
  rex False 0 0 (extBit dst)
    <> B.singleton (0xB8 + fromIntegral (low3 dst))
    <> le32W w

-- | @lea dst,[rip+rel32]@ (RIP-relative load-effective-address).
encLeaRip :: Reg -> Int32 -> B.ByteString
encLeaRip dst d32 =
  rex True (extBit dst) 0 0
    <> B.pack [0x8D, modRM 0 (low3 dst) 5]
    <> le32 d32

-- | @mov dst,[base+disp]@ (64-bit load with smallest disp encoding).
encMovLoad :: Reg -> Reg -> Int -> B.ByteString
encMovLoad dst base disp =
  rex True (extBit dst) 0 (extBit base)
    <> B.pack [0x8B, mrm]
    <> suffix
  where
    (mrm, suffix) = memEnc (low3 dst) base disp

-- | @mov [base+disp],src@ (64-bit store with smallest disp encoding).
encMovStore :: Reg -> Reg -> Int -> B.ByteString
encMovStore src base disp =
  rex True (extBit src) 0 (extBit base)
    <> B.pack [0x89, mrm]
    <> suffix
  where
    (mrm, suffix) = memEnc (low3 src) base disp

-- | @mov dst,[base+index*2^scaleExp]@ (indexed load, no displacement;
-- the scale exponent is masked with @.&. 3@, callers pass @0..3@).
encMovSIBLoad :: Reg -> Reg -> Reg -> Int -> B.ByteString
encMovSIBLoad dst base index scaleExp =
  rex True (extBit dst) (extBit index) (extBit base)
    <> B.pack
      [ 0x8B
      , modRM 0 (low3 dst) 4
      , sib (scaleExp .&. 3) (low3 index) (low3 base)
      ]

-- | @mov [base+disp],srcLowByte@ (@0x88@ byte store of @AL@\/@CL@\/…;
-- emits a W-less REX whenever the source needs one for low-byte access
-- or either register needs an extension bit).
encStoreM8 :: Reg -> Reg -> Int -> B.ByteString
encStoreM8 src base disp =
  prefix <> B.pack [0x88, mrm] <> suffix
  where
    (mrm, suffix) = memEnc (low3 src) base disp
    needRex =
      extBit src == 1
        || needsRexLow8 src
        || extBit base == 1
    prefix
      | needRex = B.singleton (rexByte False (extBit src) 0 (extBit base))
      | otherwise = B.empty

-- ------------------------------------------------------------ ALU reg-reg

-- | Shared @op dst,src@ reg-reg form: @REX.W@ plus @/r@ with the source
-- in the ModRM reg field and the destination in the r\/m field.
aluRR :: Word8 -> Reg -> Reg -> B.ByteString
aluRR op dst src =
  rex True (extBit src) 0 (extBit dst)
    <> B.pack [op, modRM 3 (low3 src) (low3 dst)]

-- | @add dst,src@ (64-bit): @REX.W + 0x01 + ModRM(11,src,dst)@.
encAddRR :: Reg -> Reg -> B.ByteString
encAddRR = aluRR 0x01

-- | @sub dst,src@ (64-bit): @REX.W + 0x29 + ModRM(11,src,dst)@.
encSubRR :: Reg -> Reg -> B.ByteString
encSubRR = aluRR 0x29

-- | @imul dst,src@ (64-bit): @REX.W + 0x0F 0xAF + ModRM(11,dst,src)@.
encImulRR :: Reg -> Reg -> B.ByteString
encImulRR dst src =
  rex True (extBit dst) 0 (extBit src)
    <> B.pack [0x0F, 0xAF, modRM 3 (low3 dst) (low3 src)]

-- | @cqo@ (sign-extend @RAX@ into @RDX:RAX@): @[0x48,0x99]@.
encCqo :: B.ByteString
encCqo = B.pack [0x48, 0x99]

-- | Shared @0xF7 \/digit@ group form (64-bit, register direct).
f7r :: Int -> Reg -> B.ByteString
f7r digit r =
  rex True 0 0 (extBit r) <> B.pack [0xF7, modRM 3 digit (low3 r)]

-- | @idiv r@ (signed divide @RDX:RAX@ by @r@): @\/7@.
encIdivR :: Reg -> B.ByteString
encIdivR = f7r 7

-- | @div r@ (unsigned divide @RDX:RAX@ by @r@): @\/6@.
encDivR :: Reg -> B.ByteString
encDivR = f7r 6

-- | @neg r@ (two's-complement negate): @\/3@.
encNegR :: Reg -> B.ByteString
encNegR = f7r 3

-- | @xor dst,src@ (64-bit): @REX.W + 0x31 + ModRM(11,src,dst)@.
encXorRR :: Reg -> Reg -> B.ByteString
encXorRR = aluRR 0x31

-- | @and dst,src@ (64-bit): @REX.W + 0x21 + ModRM(11,src,dst)@.
encAndRR :: Reg -> Reg -> B.ByteString
encAndRR = aluRR 0x21

-- | @or dst,src@ (64-bit): @REX.W + 0x09 + ModRM(11,src,dst)@.
encOrRR :: Reg -> Reg -> B.ByteString
encOrRR = aluRR 0x09

-- ------------------------------------------------------------ ALU reg-imm

-- | Shared @0x81 \/digit@ group form (64-bit with 32-bit immediate).
aluRI32 :: Int -> Reg -> Int32 -> B.ByteString
aluRI32 digit dst imm =
  rex True 0 0 (extBit dst)
    <> B.pack [0x81, modRM 3 digit (low3 dst)]
    <> le32 imm

-- | @add dst,imm32@ (64-bit): @\/0@.
encAddRI32 :: Reg -> Int32 -> B.ByteString
encAddRI32 = aluRI32 0

-- | @sub dst,imm32@ (64-bit): @\/5@.
encSubRI32 :: Reg -> Int32 -> B.ByteString
encSubRI32 = aluRI32 5

-- | @cmp dst,imm32@ (64-bit): @\/7@.
encCmpRI32 :: Reg -> Int32 -> B.ByteString
encCmpRI32 = aluRI32 7

-- | @cmp dst,imm8@ (64-bit sign-extended 8-bit immediate): @\/7@.
encCmpRI8 :: Reg -> Word8 -> B.ByteString
encCmpRI8 dst imm8 =
  rex True 0 0 (extBit dst)
    <> B.pack [0x83, modRM 3 7 (low3 dst), imm8]

-- | @and dst,imm32@ (64-bit): @\/4@.
encAndRI32 :: Reg -> Int32 -> B.ByteString
encAndRI32 = aluRI32 4

-- | @or dst,imm32@ (64-bit): @\/1@.
encOrRI32 :: Reg -> Int32 -> B.ByteString
encOrRI32 = aluRI32 1

-- | @xor dst,imm32@ (64-bit): @\/6@.
encXorRI32 :: Reg -> Int32 -> B.ByteString
encXorRI32 = aluRI32 6

-- | @cmp dst,src@ (64-bit): @REX.W + 0x39 + ModRM(11,src,dst)@.
encCmpRR :: Reg -> Reg -> B.ByteString
encCmpRR = aluRR 0x39

-- | @test dst,src@ (64-bit): @REX.W + 0x85 + ModRM(11,src,dst)@.
encTestRR :: Reg -> Reg -> B.ByteString
encTestRR = aluRR 0x85

-- | Shared @0xC1 \/digit@ shift-by-immediate form (64-bit).
shiftRI8 :: Int -> Reg -> Word8 -> B.ByteString
shiftRI8 digit dst imm8 =
  rex True 0 0 (extBit dst)
    <> B.pack [0xC1, modRM 3 digit (low3 dst), imm8]

-- | @shl dst,imm8@ (logical shift left): @\/4@.
encShlRI8 :: Reg -> Word8 -> B.ByteString
encShlRI8 = shiftRI8 4

-- | @sar dst,imm8@ (arithmetic shift right): @\/7@.
encSarRI8 :: Reg -> Word8 -> B.ByteString
encSarRI8 = shiftRI8 7

-- | @shr dst,imm8@ (logical shift right): @\/5@.
encShrRI8 :: Reg -> Word8 -> B.ByteString
encShrRI8 = shiftRI8 5

-- Note [General variable shifts]
-- The count operand of @D3 \/digit@ is always @CL@; the caller stages
-- the variable count there (see @MstgToX86_64Atoms.shiftOp@). Counts
-- are the low 6 bits -- the same mod-64 masking as WasmGC @i64.shl@
-- (INV-TEST-004 parity).
--
-- | Shared @0xD3 \/digit@ shift-by-CL form (64-bit).
shiftByCL :: Int -> Reg -> B.ByteString
shiftByCL digit dst =
  rex True 0 0 (extBit dst)
    <> B.pack [0xD3, modRM 3 digit (low3 dst)]

-- | @shl dst,%cl@ (logical shift left by CL): @\/4@.
encShlByCL :: Reg -> B.ByteString
encShlByCL = shiftByCL 4

-- | @sar dst,%cl@ (arithmetic shift right by CL): @\/7@.
encSarByCL :: Reg -> B.ByteString
encSarByCL = shiftByCL 7

-- | @shr dst,%cl@ (logical shift right by CL): @\/5@.
encShrByCL :: Reg -> B.ByteString
encShrByCL = shiftByCL 5

-- Note [Word bit-count and byteswap]
-- The @tier2\/word-bitops@ direct primops lower to the BMI bit-count
-- forms and @BSWAP@: @POPCNT r64, r64@ (@F3 + REX.W + 0F B8 \/r@),
-- @LZCNT r64, r64@ (@F3 + REX.W + 0F BD \/r@), @TZCNT r64, r64@
-- (@F3 + REX.W + 0F BC \/r@) and @BSWAP r64@ (@REX.W + 0F C8+rd@).
-- @LZCNT@\/@TZCNT@ of zero yield 64 (the same fail-closed value as
-- WasmGC @i64.clz@\/@i64.ctz@ and GHC's lowering); @POPCNT@ of zero
-- yields 0. All four bases are verified against @llvm-mc@ goldens in
-- 'X86_64CodegenCheck' and executed by the 'X86_64SimOracle' (which
-- decodes the @F3@ prefix and @0F C8..CF@ arms) on both slides by
-- @progBitCount@.
--
-- | Shared @F3 + REX.W + 0F op \/r@ bit-count form (64-bit).
bitOpRR :: Word8 -> Reg -> Reg -> B.ByteString
bitOpRR op dst src =
  B.singleton 0xF3 <> rex True (extBit dst) 0 (extBit src)
    <> B.pack [0x0F, op, modRM 3 (low3 dst) (low3 src)]

-- | @popcnt dst,src@ (population count): @F3 + REX.W + 0F B8 \/r@.
encPopcntRR :: Reg -> Reg -> B.ByteString
encPopcntRR = bitOpRR 0xB8

-- | @lzcnt dst,src@ (leading zeros; zero yields 64): @F3 + REX.W + 0F BD \/r@.
encLzcntRR :: Reg -> Reg -> B.ByteString
encLzcntRR = bitOpRR 0xBD

-- | @tzcnt dst,src@ (trailing zeros; zero yields 64): @F3 + REX.W + 0F BC \/r@.
encTzcntRR :: Reg -> Reg -> B.ByteString
encTzcntRR = bitOpRR 0xBC

-- | @bswap r64@ (byte-reverse): @REX.W + 0F C8+rd@ (no ModRM; the
-- register rides in the opcode byte, @REX.B@ extends it).
encBswapR :: Reg -> B.ByteString
encBswapR r =
  rex True 0 0 (extBit r) <> B.pack [0x0F, 0xC8 + fromIntegral (low3 r)]

-- Note [Double-precision floating point]
-- The @tier2@ @Double#@ family lowers to scalar-double SSE2 with the
-- value riding a GPR as its @u64@ bit pattern (the 64-bit machine
-- model, INV-COMP-003): @MOVQ@ stages bits into @XMM0@\/@XMM1@, the
-- scalar op runs, and @MOVQ@ stages the result bits back. @WasmGC@
-- already accepts the whole family on its @f64@ lane ('MstgToWasmGc');
-- this is the native lane that agrees with it bit-for-bit.
-- @+##@\/@-##@\/@*##@\/@/##@ are @ADDSD@\/@SUBSD@\/@MULSD@\/@DIVSD@
-- (@F2 + 0F 58\/5C\/59\/5E \/r@, never @REX.W@), @negateDouble#@ zeroes
-- @XMM0@ (@XORPD@) then subtracts, @sqrtDouble#@ is @SQRTSD@ (@F2 + 0F
-- 51 \/r@), @int2Double#@ is @CVTSI2SD r64@ (@F2 + REX.W + 0F 2A\/r@,
-- signed, exact for the loop indices the spectral kernel uses),
-- @double2Int#@ is @CVTTSD2SI r64@ (@F2 + REX.W + 0F 2C\/r@; out of
-- range yields the @0x8000000000000000@ indefinite value on every lane,
-- out of contract like GHC), and @word2Double#@ is the compiler
-- expansion GHC itself emits: @TEST@ the sign bit, @JNS@ past the
-- correction, else subtract @2^63@, convert signed, and add @2^63@
-- (materialized from its @u64@ bits through @MOVQ@ so no FP constant
-- pool is needed). @XMM0@\/@XMM1@ are caller scratch: no FP state
-- lives across primops.
-- Comparisons are @UCOMISD@ (@66 + 0F 2E \/r@: unordered sets
-- @ZF=PF=CF=1@) plus @SETcc@: @==##@ is @SETE@ and'ed with @SETNP@
-- (unordered would otherwise read equal), @\/=##@ is @SETNE@ or'ed with
-- @SETP@, @<##@\/@<=##@ are @SETB@\/@SETBE@ and'ed with @SETNP@, while
-- @>##@\/@>=##@ are single @SETA@\/@SETAE@ (unordered already reads
-- false there). Every base is verified against @llvm-mc@ goldens in
-- 'X86_64CodegenCheck' and executed by the 'X86_64SimOracle' (which
-- decodes the @F2@\/@66@ prefixes) on both slides by @progDoubleSpectral@
-- and @progDoubleStraight@. The narrow @Float#@ spellings stay refused
-- (the documented next gap).
--
-- | XMM index helpers (only @XMM0@\/@XMM1@ are used; the high-bit form
-- keeps @XMM8+@ encodable for future slices).
xmmLow :: Word8 -> Int
xmmLow x = fromIntegral (x .&. 7)

xmmExt :: Word8 -> Int
xmmExt x = fromIntegral ((x `shiftR` 3) .&. 1)

-- | Shared @F2 0F op \/r@ scalar-double form (never @REX.W@; @REX.R@\/@B@
-- extend the XMM ids, mirroring 'bitOpRR').
sseF2 :: Word8 -> Word8 -> Word8 -> B.ByteString
sseF2 op xd xn =
  B.singleton 0xF2 <> rex False (xmmExt xd) 0 (xmmExt xn)
    <> B.pack [0x0F, op, modRM 3 (xmmLow xd) (xmmLow xn)]

-- | @addsd xd,xn@: @F2 + 0F 58 \/r@.
encAddsdRR :: Word8 -> Word8 -> B.ByteString
encAddsdRR = sseF2 0x58

-- | @subsd xd,xn@: @F2 + 0F 5C \/r@.
encSubsdRR :: Word8 -> Word8 -> B.ByteString
encSubsdRR = sseF2 0x5C

-- | @mulsd xd,xn@: @F2 + 0F 59 \/r@.
encMulsdRR :: Word8 -> Word8 -> B.ByteString
encMulsdRR = sseF2 0x59

-- | @divsd xd,xn@: @F2 + 0F 5E \/r@ (@0x5D@ would be @MINSD@).
encDivsdRR :: Word8 -> Word8 -> B.ByteString
encDivsdRR = sseF2 0x5E

-- | @sqrtsd xd,xn@: @F2 + 0F 51 \/r@.
encSqrtsdR :: Word8 -> Word8 -> B.ByteString
encSqrtsdR = sseF2 0x51

-- | @movq xd,rn@ (GPR bits into XMM): @66 + REX.W + 0F 6E \/r@.
encMovqToXmm :: Word8 -> Reg -> B.ByteString
encMovqToXmm xd rn =
  B.singleton 0x66 <> rex True (xmmExt xd) 0 (extBit rn)
    <> B.pack [0x0F, 0x6E, modRM 3 (xmmLow xd) (low3 rn)]

-- | @movq rn,xd@ (XMM bits into a GPR): @66 + REX.W + 0F 7E \/r@
-- (@REX.R@ extends the XMM source in the reg field, @REX.B@ the GPR
-- destination in the r\/m field).
encMovqFromXmm :: Reg -> Word8 -> B.ByteString
encMovqFromXmm rn xd =
  B.singleton 0x66 <> rex True (xmmExt xd) 0 (extBit rn)
    <> B.pack [0x0F, 0x7E, modRM 3 (xmmLow xd) (low3 rn)]

-- | @xorpd xd,xn@ (packed xor; @XORPD XMM0,XMM0@ zeroes): @66 + 0F
-- 57 \/r@, never @REX.W@.
encXorpdRR :: Word8 -> Word8 -> B.ByteString
encXorpdRR xd xn =
  B.singleton 0x66 <> rex False (xmmExt xd) 0 (xmmExt xn)
    <> B.pack [0x0F, 0x57, modRM 3 (xmmLow xd) (xmmLow xn)]

-- | @ucomisd xd,xn@ (unordered compare, sets @ZF@\/@PF@\/@CF@):
-- @66 + 0F 2E \/r@, never @REX.W@.
encUcomisdRR :: Word8 -> Word8 -> B.ByteString
encUcomisdRR xd xn =
  B.singleton 0x66 <> rex False (xmmExt xd) 0 (xmmExt xn)
    <> B.pack [0x0F, 0x2E, modRM 3 (xmmLow xd) (xmmLow xn)]

-- | @cvtsi2sd xd,rn@ (signed 64-bit integer to double):
-- @F2 + REX.W + 0F 2A \/r@.
encCvtsi2sdR64 :: Word8 -> Reg -> B.ByteString
encCvtsi2sdR64 xd rn =
  B.singleton 0xF2 <> rex True (xmmExt xd) 0 (extBit rn)
    <> B.pack [0x0F, 0x2A, modRM 3 (xmmLow xd) (low3 rn)]

-- | @cvttsd2si rd,xn@ (double truncated to signed 64-bit):
-- @F2 + REX.W + 0F 2C \/r@.
encCvttsd2siR64 :: Reg -> Word8 -> B.ByteString
encCvttsd2siR64 rd xn =
  B.singleton 0xF2 <> rex True (extBit rd) 0 (xmmExt xn)
    <> B.pack [0x0F, 0x2C, modRM 3 (low3 rd) (xmmLow xn)]

-- ------------------------------------------------------------ byte ops

-- | @setcc@ into the low byte of @r@: @0x0F + setcc code@ with
-- @ModRM(11,000,r)@; never sets REX.W, sets REX.B iff @r >= R8@
-- (plus a bare REX for @SPL@\/@BPL@\/@SIL@\/@DIL@, as for 'encStoreM8').
encSetCC :: Cond -> Reg -> B.ByteString
encSetCC cc r = prefix <> B.pack [0x0F, condSetccCode cc, modRM 3 0 (low3 r)]
  where
    needRex = extBit r == 1 || needsRexLow8 r
    prefix
      | needRex = B.singleton (rexByte False 0 0 (extBit r))
      | otherwise = B.empty

-- | @movzx dst,srcLowByte@ (zero-extend a low byte to 64 bits).
encMovzx8 :: Reg -> Reg -> B.ByteString
encMovzx8 dst src =
  rex True (extBit dst) 0 (extBit src)
    <> B.pack [0x0F, 0xB6, modRM 3 (low3 dst) (low3 src)]

-- | @movzx dst64,BYTE [base+disp]@ (zero-extending byte load from
-- memory; the @memEnc@ form covers @[base]@, @[base+disp8]@ and
-- @[base+disp32]@ including the @RSP@\/@RBP@\/@R12@\/@R13@ SIB rows).
-- Verified against @clang -target x86_64-unknown-linux-gnu@:
-- @movzbq (%rsi), %rax@ is @48 0f b6 06@ and
-- @movzbq (%r9), %r10@ is @4d 0f b6 11@ (@objdump -d@).
encMovzx8Mem :: Reg -> Reg -> Int -> B.ByteString
encMovzx8Mem dst base disp =
  rex True (extBit dst) 0 (extBit base)
    <> B.pack [0x0F, 0xB6, mrm]
    <> suffix
  where
    (mrm, suffix) = memEnc (low3 dst) base disp

-- ------------------------------------------------------------ checked forms

-- Note [Checked disp32 and branches]
-- The plain encoders above are total by truncation: a displacement or
-- relative offset outside 'Int32' (resp. 'Int8') wraps silently
-- (@disp = 2^31@ encoded as @-2^31@). Callers deriving offsets from data
-- (VMA differences, frame sizes, section spans) must use these checked
-- forms, which refuse with a @refuse-x86:@ diagnostic instead. SIB loads
-- additionally refuse scale exponents outside @0..3@, a @RBP@\/@R13@ base
-- (mod @00@ would mean RIP-relative) and a @RSP@\/@R12@ index (mod @00@
-- would mean no index), which the plain form silently reinterprets.
refuseX86 :: String -> Bool -> Either String ()
refuseX86 what ok
  | ok = Right ()
  | otherwise = Left ("refuse-x86: " ++ what)

checkInt32Value :: String -> Integer -> Either String Int32
checkInt32Value what v
  | v >= -2147483648 && v <= 2147483647 = Right (fromIntegral v)
  | otherwise = Left ("refuse-x86: " ++ what)

-- | Refuse a memory displacement outside the 'Int32' range.
checkDisp32 :: Int -> Either String Int32
checkDisp32 disp = checkInt32Value "displacement out of Int32 range" (toInteger disp)

-- | 'encMovLoad' refusing out-of-'Int32' displacements.
encMovLoadChecked :: Reg -> Reg -> Int -> Either String B.ByteString
encMovLoadChecked dst base disp = encMovLoad dst base disp <$ checkDisp32 disp

-- | 'encMovStore' refusing out-of-'Int32' displacements.
encMovStoreChecked :: Reg -> Reg -> Int -> Either String B.ByteString
encMovStoreChecked src base disp = encMovStore src base disp <$ checkDisp32 disp

-- | 'encStoreM8' refusing out-of-'Int32' displacements.
encStoreM8Checked :: Reg -> Reg -> Int -> Either String B.ByteString
encStoreM8Checked src base disp = encStoreM8 src base disp <$ checkDisp32 disp

-- | 'encMovzx8Mem' refusing out-of-'Int32' displacements.
encMovzx8MemChecked :: Reg -> Reg -> Int -> Either String B.ByteString
encMovzx8MemChecked dst base disp = encMovzx8Mem dst base disp <$ checkDisp32 disp

-- | 'encMovSIBLoad' refusing bad scale, @RBP@\/@R13@ base, @RSP@\/@R12@ index.
encMovSIBLoadChecked :: Reg -> Reg -> Reg -> Int -> Either String B.ByteString
encMovSIBLoadChecked dst base index scaleExp =
  encMovSIBLoad dst base index scaleExp
    <$ refuseX86 "SIB scale exponent outside 0..3" (scaleExp >= 0 && scaleExp <= 3)
    <* refuseX86 "SIB base RBP/R13 needs a displacement form" (low3 base /= 5)
    <* refuseX86 "SIB index RSP/R12 encodes no index" (low3 index /= 4)

rel32Checked :: String -> Int64 -> Either String Int32
rel32Checked what v = checkInt32Value what (toInteger v)

-- | 'encLeaRip' refusing a RIP-relative offset outside 'Int32'.
encLeaRipChecked :: Reg -> Int64 -> Either String B.ByteString
encLeaRipChecked dst v = (\d -> encLeaRip dst d) <$> rel32Checked "lea rip-relative offset out of Int32 range" v

-- | 'encJmpRel32' refusing an out-of-'Int32' relative offset.
encJmpRel32Checked :: Int64 -> Either String B.ByteString
encJmpRel32Checked v = (\d -> encJmpRel32 d) <$> rel32Checked "jmp rel32 offset out of Int32 range" v

-- | 'encJccRel32' refusing an out-of-'Int32' relative offset.
encJccRel32Checked :: Cond -> Int64 -> Either String B.ByteString
encJccRel32Checked cc v = (\d -> encJccRel32 cc d) <$> rel32Checked "jcc rel32 offset out of Int32 range" v

-- | 'encCallRel32' refusing an out-of-'Int32' relative offset.
encCallRel32Checked :: Int64 -> Either String B.ByteString
encCallRel32Checked v = (\d -> encCallRel32 d) <$> rel32Checked "call rel32 offset out of Int32 range" v

-- | 'encCallMemRip' refusing an out-of-'Int32' RIP-relative offset.
encCallMemRipChecked :: Int64 -> Either String B.ByteString
encCallMemRipChecked v = (\d -> encCallMemRip d) <$> rel32Checked "call [rip+rel32] offset out of Int32 range" v

checkInt8Value :: Int -> Either String Word8
checkInt8Value v
  | v >= -128 && v <= 127 = Right (fromIntegral v)
  | otherwise = Left "refuse-x86: rel8 offset out of Int8 range"

-- | 'encJmpRel8' refusing an out-of-'Int8' relative offset.
encJmpRel8Checked :: Int -> Either String B.ByteString
encJmpRel8Checked v = (\d -> encJmpRel8 d) <$> checkInt8Value v

-- | 'encJccRel8' refusing an out-of-'Int8' relative offset.
encJccRel8Checked :: Cond -> Int -> Either String B.ByteString
encJccRel8Checked cc v = (\d -> encJccRel8 cc d) <$> checkInt8Value v

-- ------------------------------------------------------------ branches

-- | @jmp rel32@ (32-bit PC-relative jump).
encJmpRel32 :: Int32 -> B.ByteString
encJmpRel32 d32 = B.singleton 0xE9 <> le32 d32

-- | @jcc rel32@ (32-bit PC-relative conditional jump).
encJccRel32 :: Cond -> Int32 -> B.ByteString
encJccRel32 cc d32 = B.pack [0x0F, condJccCode cc] <> le32 d32

-- | @jmp rel8@ (8-bit PC-relative jump, offset stored verbatim).
encJmpRel8 :: Word8 -> B.ByteString
encJmpRel8 d8 = B.pack [0xEB, d8]

-- | @jcc rel8@ (8-bit PC-relative conditional jump, offset verbatim;
-- short opcode @0x70 + (code - 0x80)@).
encJccRel8 :: Cond -> Word8 -> B.ByteString
encJccRel8 cc d8 = B.pack [0x70 + (condJccCode cc - 0x80), d8]

-- ------------------------------------------------------------ calls

-- | @call rel32@ (32-bit PC-relative call).
encCallRel32 :: Int32 -> B.ByteString
encCallRel32 d32 = B.singleton 0xE8 <> le32 d32

-- | @call r@ (indirect call through a register, @0xFF \/2@; default
-- 64-bit so no REX.W, REX.B iff @r >= R8@).
encCallR :: Reg -> B.ByteString
encCallR r =
  rex False 0 0 (extBit r) <> B.pack [0xFF, modRM 3 2 (low3 r)]

-- | @call [rip+rel32]@ (indirect call through a RIP-relative slot).
encCallMemRip :: Int32 -> B.ByteString
encCallMemRip d32 = B.pack [0xFF, modRM 0 2 5] <> le32 d32

-- ------------------------------------------------------------ misc

-- | @ret@ (near return): @[0xC3]@.
encRet :: B.ByteString
encRet = B.singleton 0xC3

-- | @syscall@: @[0x0F,0x05]@.
encSyscall :: B.ByteString
encSyscall = B.pack [0x0F, 0x05]
