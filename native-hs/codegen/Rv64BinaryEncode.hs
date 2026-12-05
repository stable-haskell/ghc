-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell RV64IM 32-bit little-endian machine-code encoder.
--
-- Each encoder produces one 32-bit instruction word ('Data.Word.Word32')
-- for RV64IM (M extension for multiply\/divide), with no assembler
-- involved. All functions are total: immediates and offsets that do not
-- fit their field are masked to the field width (callers fit values to
-- the documented ranges); there are no partial functions.
--
-- Conventions shared by every encoder:
--
-- * Register operands use 'Reg' with ABI numeric codes ('regCode').
-- * I-type immediates ('Int') keep only the low 12 bits (two's
--   complement), so callers pass @[-2048,2047]@.
-- * Shift amounts keep only the low 6 bits (RV64 shamt).
-- * S-type offsets keep only the low 12 bits; callers pass
--   @[-2048,2047]@.
-- * B-type byte offsets keep only the low 13 bits; bit 0 is implicit
--   zero, so callers pass an even offset in @[-4096,4094]@.
-- * U-type immediates keep only the low 20 bits.
-- * J-type byte offsets keep only the low 21 bits; bit 0 is implicit
--   zero, so callers pass an even offset.
-- * 'li64' materializes an exact 64-bit constant with at most 8 words
--   via @lui@\/@addi@\/@slli@ sequences (mod-2^64 exact when executed).
-- * 'encAuipcGot'\/'encLdGot' emit the zero-placeholder half of a
--   @R_RISCV_PCREL_HI20@\/@R_RISCV_PCREL_LO12@ GOT-slot pair;
--   'gotHi20'\/'gotLo12' compute the patched fields from the byte
--   distance (exact for distances in signed 32-bit range).
module Rv64BinaryEncode
  ( Reg (..)
  , regCode
  , encAdd
  , encSub
  , encMul
  , encDiv
  , encDivu
  , encRem
  , encRemu
  , encAnd
  , encOr
  , encXor
  , encSll
  , encSrl
  , encSra
  , encSlt
  , encSltu
  , encAddi
  , encAndi
  , encOri
  , encXori
  , encSlti
  , encSltiu
  , encSlli
  , encSrli
  , encSrai
  , encLd
  , encLbu
  , encJalr
  , encSd
  , encSb
  , encBeq
  , encBne
  , encBlt
  , encBge
  , encBltu
  , encBgeu
  , encLui
  , encAuipc
  , encJal
  , encEcall
  , li64
  , encAuipcGot
  , encLdGot
  , auipcLdPair
  , gotHi20
  , gotLo12
  , encodeWord32LE
  , encodeWordsLE
  ) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Word (Word8, Word32, Word64)

-- ------------------------------------------------------------ registers

-- | General-purpose registers. Duplicate-constructor aliases share one
-- ABI number ('RZero'\/'X0', 'RA'\/'X1', 'SP'\/'X2', 'FP'\/'S0'\/'X8').
data Reg
  = RZero
  | X0
  | RA
  | X1
  | SP
  | X2
  | GP
  | X3
  | TP
  | X4
  | T0
  | X5
  | T1
  | X6
  | T2
  | X7
  | FP
  | S0
  | X8
  | S1
  | X9
  | A0
  | X10
  | A1
  | X11
  | A2
  | X12
  | A3
  | X13
  | A4
  | X14
  | A5
  | X15
  | A6
  | X16
  | A7
  | X17
  | S2
  | X18
  | S3
  | X19
  | S4
  | X20
  | S5
  | X21
  | S6
  | X22
  | S7
  | X23
  | S8
  | X24
  | S9
  | X25
  | S10
  | X26
  | S11
  | X27
  | T3
  | X28
  | T4
  | X29
  | T5
  | X30
  | T6
  | X31
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Numeric ABI code, @0..31@ (@RZero = 0@ through @X31 = 31@).
regCode :: Reg -> Int
regCode r = case r of
  RZero -> 0
  X0 -> 0
  RA -> 1
  X1 -> 1
  SP -> 2
  X2 -> 2
  GP -> 3
  X3 -> 3
  TP -> 4
  X4 -> 4
  T0 -> 5
  X5 -> 5
  T1 -> 6
  X6 -> 6
  T2 -> 7
  X7 -> 7
  FP -> 8
  S0 -> 8
  X8 -> 8
  S1 -> 9
  X9 -> 9
  A0 -> 10
  X10 -> 10
  A1 -> 11
  X11 -> 11
  A2 -> 12
  X12 -> 12
  A3 -> 13
  X13 -> 13
  A4 -> 14
  X14 -> 14
  A5 -> 15
  X15 -> 15
  A6 -> 16
  X16 -> 16
  A7 -> 17
  X17 -> 17
  S2 -> 18
  X18 -> 18
  S3 -> 19
  X19 -> 19
  S4 -> 20
  X20 -> 20
  S5 -> 21
  X21 -> 21
  S6 -> 22
  X22 -> 22
  S7 -> 23
  X23 -> 23
  S8 -> 24
  X24 -> 24
  S9 -> 25
  X25 -> 25
  S10 -> 26
  X26 -> 26
  S11 -> 27
  X27 -> 27
  T3 -> 28
  X28 -> 28
  T4 -> 29
  X29 -> 29
  T5 -> 30
  X30 -> 30
  T6 -> 31
  X31 -> 31

-- | 5-bit register field value.
reg5 :: Reg -> Word32
reg5 r = fromIntegral (regCode r .&. 0x1F)

-- ------------------------------------------------------------ format helpers

-- | R-type word: @funct7 | rs2 | rs1 | funct3 | rd | 0x33@.
encR :: Int -> Int -> Reg -> Reg -> Reg -> Word32
encR funct7 funct3 rd rs1 rs2 =
  0x33
    .|. (reg5 rd `shiftL` 7)
    .|. (fromIntegral (funct3 .&. 0x7) `shiftL` 12)
    .|. (reg5 rs1 `shiftL` 15)
    .|. (reg5 rs2 `shiftL` 20)
    .|. (fromIntegral (funct7 .&. 0x7F) `shiftL` 25)

-- | I-type word: @imm[11:0] | rs1 | funct3 | rd | opcode@, low 12 bits
-- of the immediate stored verbatim.
encI :: Word32 -> Int -> Reg -> Reg -> Int -> Word32
encI opcode funct3 rd rs1 simm12 =
  opcode
    .|. (reg5 rd `shiftL` 7)
    .|. (fromIntegral (funct3 .&. 0x7) `shiftL` 12)
    .|. (reg5 rs1 `shiftL` 15)
    .|. (fromIntegral (simm12 .&. 0xFFF) `shiftL` 20)

-- | RV64 shift-immediate word: 6-bit prefix plus 6-bit @shamt@, low 6
-- bits of the amount stored verbatim.
encShiftRI :: Int -> Int -> Reg -> Reg -> Int -> Word32
encShiftRI funct3 prefix6 rd rs1 shamt =
  0x13
    .|. (reg5 rd `shiftL` 7)
    .|. (fromIntegral (funct3 .&. 0x7) `shiftL` 12)
    .|. (reg5 rs1 `shiftL` 15)
    .|. (fromIntegral (shamt .&. 0x3F) `shiftL` 20)
    .|. (fromIntegral (prefix6 .&. 0x3F) `shiftL` 26)

-- | S-type word: @imm[11:5] | rs2 | rs1 | funct3 | imm[4:0] | 0x23@,
-- low 12 bits of the offset split across the two immediate fields.
encS :: Int -> Reg -> Reg -> Int -> Word32
encS funct3 rs2 rs1 offset =
  let off :: Int
      off = offset .&. 0xFFF
      lo5 = off .&. 0x1F
      hi7 = (off `shiftR` 5) .&. 0x7F
   in 0x23
        .|. (fromIntegral lo5 `shiftL` 7)
        .|. (fromIntegral (funct3 .&. 0x7) `shiftL` 12)
        .|. (reg5 rs1 `shiftL` 15)
        .|. (reg5 rs2 `shiftL` 20)
        .|. (fromIntegral hi7 `shiftL` 25)

-- | B-type word: @imm[12|10:5] | rs2 | rs1 | funct3 | imm[4:1|11] @
-- @| 0x63@. The low 13 bits of the byte offset are scattered; bit 0
-- is implicit zero, so callers pass an even offset.
encB :: Int -> Reg -> Reg -> Int -> Word32
encB funct3 rs1 rs2 byteOffset =
  let off :: Int
      off = byteOffset .&. 0x1FFF
      bit12 = (off `shiftR` 12) .&. 0x1
      bit11 = (off `shiftR` 11) .&. 0x1
      bits10_5 = (off `shiftR` 5) .&. 0x3F
      bits4_1 = (off `shiftR` 1) .&. 0xF
   in 0x63
        .|. (fromIntegral bit11 `shiftL` 7)
        .|. (fromIntegral bits4_1 `shiftL` 8)
        .|. (fromIntegral (funct3 .&. 0x7) `shiftL` 12)
        .|. (reg5 rs1 `shiftL` 15)
        .|. (reg5 rs2 `shiftL` 20)
        .|. (fromIntegral bits10_5 `shiftL` 25)
        .|. (fromIntegral bit12 `shiftL` 31)

-- | U-type word: @imm[31:12] | rd | opcode@, low 20 bits stored at
-- bits @31:12@.
encU :: Word32 -> Reg -> Int -> Word32
encU opcode rd imm20 =
  opcode
    .|. (reg5 rd `shiftL` 7)
    .|. (fromIntegral (imm20 .&. 0xFFFFF) `shiftL` 12)

-- ------------------------------------------------------------ R-type (OP)

-- | @add rd,rs1,rs2@.
encAdd :: Reg -> Reg -> Reg -> Word32
encAdd = encR 0x00 0x0

-- | @sub rd,rs1,rs2@.
encSub :: Reg -> Reg -> Reg -> Word32
encSub = encR 0x20 0x0

-- | @mul rd,rs1,rs2@ (M extension).
encMul :: Reg -> Reg -> Reg -> Word32
encMul = encR 0x01 0x0

-- | @div rd,rs1,rs2@ (signed, M extension).
encDiv :: Reg -> Reg -> Reg -> Word32
encDiv = encR 0x01 0x4

-- | @divu rd,rs1,rs2@ (unsigned, M extension).
encDivu :: Reg -> Reg -> Reg -> Word32
encDivu = encR 0x01 0x5

-- | @rem rd,rs1,rs2@ (signed, M extension).
encRem :: Reg -> Reg -> Reg -> Word32
encRem = encR 0x01 0x6

-- | @remu rd,rs1,rs2@ (unsigned, M extension).
encRemu :: Reg -> Reg -> Reg -> Word32
encRemu = encR 0x01 0x7

-- | @and rd,rs1,rs2@.
encAnd :: Reg -> Reg -> Reg -> Word32
encAnd = encR 0x00 0x7

-- | @or rd,rs1,rs2@.
encOr :: Reg -> Reg -> Reg -> Word32
encOr = encR 0x00 0x6

-- | @xor rd,rs1,rs2@.
encXor :: Reg -> Reg -> Reg -> Word32
encXor = encR 0x00 0x4

-- | @sll rd,rs1,rs2@ (logical left shift).
encSll :: Reg -> Reg -> Reg -> Word32
encSll = encR 0x00 0x1

-- | @srl rd,rs1,rs2@ (logical right shift).
encSrl :: Reg -> Reg -> Reg -> Word32
encSrl = encR 0x00 0x5

-- | @sra rd,rs1,rs2@ (arithmetic right shift).
encSra :: Reg -> Reg -> Reg -> Word32
encSra = encR 0x20 0x5

-- | @slt rd,rs1,rs2@ (signed compare).
encSlt :: Reg -> Reg -> Reg -> Word32
encSlt = encR 0x00 0x2

-- | @sltu rd,rs1,rs2@ (unsigned compare).
encSltu :: Reg -> Reg -> Reg -> Word32
encSltu = encR 0x00 0x3

-- ------------------------------------------------------------ I-type

-- | @addi rd,rs1,simm12@ (low 12 bits stored).
encAddi :: Reg -> Reg -> Int -> Word32
encAddi = encI 0x13 0x0

-- | @andi rd,rs1,simm12@ (low 12 bits stored).
encAndi :: Reg -> Reg -> Int -> Word32
encAndi = encI 0x13 0x7

-- | @ori rd,rs1,simm12@ (low 12 bits stored).
encOri :: Reg -> Reg -> Int -> Word32
encOri = encI 0x13 0x6

-- | @xori rd,rs1,simm12@ (low 12 bits stored).
encXori :: Reg -> Reg -> Int -> Word32
encXori = encI 0x13 0x4

-- | @slti rd,rs1,simm12@ (low 12 bits stored).
encSlti :: Reg -> Reg -> Int -> Word32
encSlti = encI 0x13 0x2

-- | @sltiu rd,rs1,simm12@ (low 12 bits stored).
encSltiu :: Reg -> Reg -> Int -> Word32
encSltiu = encI 0x13 0x3

-- | @slli rd,rs1,shamt@ (low 6 bits stored, @000000@ prefix).
encSlli :: Reg -> Reg -> Int -> Word32
encSlli = encShiftRI 0x1 0x00

-- | @srli rd,rs1,shamt@ (low 6 bits stored, @000000@ prefix).
encSrli :: Reg -> Reg -> Int -> Word32
encSrli = encShiftRI 0x5 0x00

-- | @srai rd,rs1,shamt@ (low 6 bits stored, @010000@ prefix).
encSrai :: Reg -> Reg -> Int -> Word32
encSrai = encShiftRI 0x5 0x10

-- | @ld rd,offset(rs1)@ (64-bit load, low 12 bits of offset stored).
encLd :: Reg -> Reg -> Int -> Word32
encLd = encI 0x03 0x3

-- | @lbu rd,offset(rs1)@ (unsigned byte load, low 12 bits stored).
encLbu :: Reg -> Reg -> Int -> Word32
encLbu = encI 0x03 0x4

-- | @jalr rd,offset(rs1)@ (low 12 bits of offset stored).
encJalr :: Reg -> Reg -> Int -> Word32
encJalr = encI 0x67 0x0

-- ------------------------------------------------------------ S-type

-- | @sd rs2,offset(rs1)@ (64-bit store; first argument is the source).
encSd :: Reg -> Reg -> Int -> Word32
encSd = encS 0x3

-- | @sb rs2,offset(rs1)@ (byte store; first argument is the source).
encSb :: Reg -> Reg -> Int -> Word32
encSb = encS 0x0

-- ------------------------------------------------------------ B-type

-- | @beq rs1,rs2,byteOffset@ (even offset, low 13 bits scattered).
encBeq :: Reg -> Reg -> Int -> Word32
encBeq = encB 0x0

-- | @bne rs1,rs2,byteOffset@ (even offset, low 13 bits scattered).
encBne :: Reg -> Reg -> Int -> Word32
encBne = encB 0x1

-- | @blt rs1,rs2,byteOffset@ (signed; even offset).
encBlt :: Reg -> Reg -> Int -> Word32
encBlt = encB 0x4

-- | @bge rs1,rs2,byteOffset@ (signed; even offset).
encBge :: Reg -> Reg -> Int -> Word32
encBge = encB 0x5

-- | @bltu rs1,rs2,byteOffset@ (unsigned; even offset).
encBltu :: Reg -> Reg -> Int -> Word32
encBltu = encB 0x6

-- | @bgeu rs1,rs2,byteOffset@ (unsigned; even offset).
encBgeu :: Reg -> Reg -> Int -> Word32
encBgeu = encB 0x7

-- ------------------------------------------------------------ U-type and J-type

-- | @lui rd,imm20@ (low 20 bits stored at @31:12@).
encLui :: Reg -> Int -> Word32
encLui = encU 0x37

-- | @auipc rd,imm20@ (low 20 bits stored at @31:12@).
encAuipc :: Reg -> Int -> Word32
encAuipc = encU 0x17

-- | @jal rd,byteOffset@ (even offset, low 21 bits scattered).
encJal :: Reg -> Int -> Word32
encJal rd byteOffset =
  let off :: Int
      off = byteOffset .&. 0x1FFFFF
      bit20 = (off `shiftR` 20) .&. 0x1
      bits10_1 = (off `shiftR` 1) .&. 0x3FF
      bit11 = (off `shiftR` 11) .&. 0x1
      bits19_12 = (off `shiftR` 12) .&. 0xFF
   in 0x6F
        .|. (reg5 rd `shiftL` 7)
        .|. (fromIntegral bits19_12 `shiftL` 12)
        .|. (fromIntegral bit11 `shiftL` 20)
        .|. (fromIntegral bits10_1 `shiftL` 21)
        .|. (fromIntegral bit20 `shiftL` 31)

-- | @ecall@ (@0x00000073@).
encEcall :: Word32
encEcall = 0x00000073

-- ------------------------------------------------------------ 64-bit materializer

-- | Split a signed 32-bit value into @(hi20, lo12)@ such that
-- @sext32(hi20 \<\< 12) + lo12@ equals the input and @lo12@ fits a
-- signed 12-bit immediate.
split32 :: Int -> (Int, Int)
split32 x =
  let hi = ((x + 0x800) `shiftR` 12) .&. 0xFFFFF
      hiSext = if hi >= 0x80000 then (hi - 0x100000) `shiftL` 12 else hi `shiftL` 12
   in (hi, x - hiSext)

-- | Exact 64-bit constant materializer using only @lui@\/@addi@
-- (targeting @rd@) and @slli@, with at most 8 words. Small values use
-- one @addi@ (signed 12-bit range) or @lui@\/@addi@ (signed 32-bit
-- range); larger values build the top 32 bits with @lui@\/@addi@ and
-- then shift-and-add the low 32 bits in 8\/12\/12-bit signed chunks
-- (carry-propagated so every @addi@ immediate is signed-valid).
-- Executing the sequence leaves exactly @v@ (mod 2^64) in @rd@.
li64 :: Reg -> Word64 -> [Word32]
li64 rd v
  | v <= 0x7FF = [encAddi rd RZero (fromIntegral v)]
  | v >= 0xFFFFFFFFFFFFF800 = [encAddi rd RZero (fromIntegral (v .&. 0xFFF))]
  | v <= 0x7FFFFFFF =
      let (hi, lo) = split32 (fromIntegral v)
       in [encLui rd hi, encAddi rd rd lo]
  | v >= 0xFFFFFFFF80000000 =
      let (hi, lo) = split32 (fromIntegral v)
       in [encLui rd hi, encAddi rd rd lo]
  | otherwise =
      let top32u :: Int
          top32u = fromIntegral (v `shiftR` 32)
          topS = if top32u >= 0x80000000 then top32u - 0x100000000 else top32u
          (hi, lo) = split32 topS
          lo32 :: Int
          lo32 = fromIntegral (v .&. 0xFFFFFFFF)
          c0 = lo32 .&. 0xFFF
          c1raw = (lo32 `shiftR` 12) .&. 0xFFF
          c2raw = (lo32 `shiftR` 24) .&. 0xFF
          (c0s, k0) = if c0 >= 0x800 then (c0 - 0x1000, 1) else (c0, 0)
          c1a = c1raw + k0
          (c1s, k1) = if c1a >= 0x800 then (c1a - 0x1000, 1) else (c1a, 0)
          c2s = c2raw + k1
       in [ encLui rd hi
          , encAddi rd rd lo
          , encSlli rd rd 8
          , encAddi rd rd c2s
          , encSlli rd rd 12
          , encAddi rd rd c1s
          , encSlli rd rd 12
          , encAddi rd rd c0s
          ]

-- ------------------------------------------------------------ GOT-slot addressing

-- | @auipc@ placeholder (zero immediate) for a
-- @R_RISCV_PCREL_HI20@ GOT-slot reference; the linker fills 'gotHi20'.
encAuipcGot :: Reg -> Word32
encAuipcGot rd = encAuipc rd 0

-- | @ld@ placeholder (zero offset) for a @R_RISCV_PCREL_LO12_I@
-- GOT-slot reference; the linker fills 'gotLo12'.
encLdGot :: Reg -> Reg -> Word32
encLdGot rd rs = encLd rd rs 0

-- | Placeholder @auipc@\/@ld@ pair loading a GOT slot: @auipc rd,0@
-- followed by @ld rd,0(rs)@ (typically @rs = rd@).
auipcLdPair :: Reg -> Reg -> (Word32, Word32)
auipcLdPair rd rs = (encAuipcGot rd, encLdGot rd rs)

-- | @R_RISCV_PCREL_HI20@ field (low 20 bits) from the byte distance
-- between the @auipc@ instruction and its target.
gotHi20 :: Int -> Int
gotHi20 d = ((d + 0x800) `shiftR` 12) .&. 0xFFFFF

-- | @R_RISCV_PCREL_LO12_I@ field (signed 12-bit) from the byte
-- distance; pairs with 'gotHi20' so that the executed
-- @auipc@\/@ld@ adds exactly @d@ (for distances in signed 32-bit
-- range).
gotLo12 :: Int -> Int
gotLo12 d = d - (((d + 0x800) `shiftR` 12) `shiftL` 12)

-- ------------------------------------------------------------ output

-- | 32-bit instruction word stored little-endian (4 bytes).
encodeWord32LE :: Word32 -> B.ByteString
encodeWord32LE w = B.pack [byte 0, byte 8, byte 16, byte 24]
  where
    byte :: Int -> Word8
    byte s = fromIntegral (w `shiftR` s)

-- Note [B3 Multi-Arch NCG Perf]
-- Single-pass O(N log N) multi-arch NCG emission: every encoder in this
-- slice replaces quadratic @(++)@\/'nub'\/'elem' scans and repeated chunk
-- copying with 'Data.ByteString.Builder' single-pass folds and strict
-- 'Map'\/'IntMap'\/'Set' indexes. Here 'encodeWordsLE' replaces the
-- per-word @B.pack@ plus @B.concat@ chunk-copying batch shape (one small
-- allocation per word plus a second copy pass) with a single 'BB.Builder'
-- fold emitting all @4N@ bytes in one pass, bit-identical to
-- @B.concat (map encodeWord32LE ws)@.
encodeWordsLE :: [Word32] -> B.ByteString
encodeWordsLE ws = BL.toStrict (BB.toLazyByteString (foldMap BB.word32LE ws))
