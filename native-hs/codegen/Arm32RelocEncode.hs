-- SPDX-License-Identifier: Apache-2.0
-- | Real ARMv7-A (A32) ELF relocation word encoding per AAELF32 and the
-- ARM ARM, plus literal-pool PC-relative bounds checking.
--
-- 'encodeBranchReloc' implements @R_ARM_CALL@ (28) and @R_ARM_JUMP24@
-- (29): @((S + A) - P)@ must be word-aligned and fit the signed 24-bit
-- word offset (@+/-32MB@); anything else fails closed with a 'Left'
-- naming the relocation, so callers emit a linker veneer instead of
-- silently truncating (see @Arm32ElfInterwork.branchPatch@ for the
-- matching link-time check). 'encodeMovAbs' \/ 'encodeMovPrel' implement
-- @R_ARM_MOVW_ABS_NC@ (43), @R_ARM_MOVT_ABS@ (44), @R_ARM_MOVW_PREL_NC@
-- (45) and @R_ARM_MOVT_PREL@ (46) with the SIGNED 16-bit addend split of
-- AAELF32 S5.6.1.1. 'litPoolOffset' checks an @LDR [pc, #off]@
-- literal-pool reference against the real immediate ranges and the
-- ARM PC+8 bias.
--
-- Note [ARM32 relocation bounds]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every bound here is a hard architectural limit, not a tunable: the
-- branch range comes from the 24-bit immediate field (@2^25@ bytes each
-- way), the MOVW\/MOVT split from the imm4:imm12 field layout, and the
-- literal-pool ranges from the addressing-mode immediate sizes. Widening
-- any of them would emit words the silicon (or the independent Capstone
-- decoder used for the goldens) rejects. See Note [ARM32 relocation
-- bounds] in @Arm32RelocUnwindCheck@ for the counter-case tests.
module Arm32RelocEncode
  ( branchRangeBytes
  , encodeBranchReloc
  , decodeBranchOffset
  , encodeMovAbs
  , encodeMovPrel
  , LitPoolWidth (..)
  , litPoolRange
  , litPoolOffset
  , LitPoolEntry (..)
  , planLiteralPool
  ) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Word (Word16, Word32)

import Arm32Instr (RelocKind (..))
import Arm32Regs (Gpr (..))

-- | Signed word-offset range of B\/BL: @2^25@ bytes each way (@+/-32MB@).
branchRangeBytes :: Int
branchRangeBytes = 33554432

-- | Encode the final word of an @R_ARM_CALL@ or @R_ARM_JUMP24@ relocation.
-- @condBits@ holds the already-shifted condition field (bits 31-28);
-- @place@ is P, @target@ is S and @addend@ is the SIGNED addend A.
-- Fails closed on: wrong kind, stray low bits in @condBits@, misaligned
-- result, or an out-of-range offset (caller must emit a veneer).
encodeBranchReloc :: RelocKind -> Word32 -> Word32 -> Word32 -> Int -> Either String Word32
encodeBranchReloc kind condBits place target addend =
  case kind of
    RK_CALL -> branch 0x0B000000
    RK_JUMP24 -> branch 0x0A000000
    RK_ABS32 -> err
    RK_REL32 -> err
    RK_MOVW_ABS_NC -> err
    RK_MOVT_ABS -> err
    RK_MOVW_PREL_NC -> err
    RK_MOVT_PREL -> err
  where
    err = Left ("encodeBranchReloc: not a branch relocation: " ++ show kind)
    branch :: Word32 -> Either String Word32
    branch op = do
      if condBits .&. 0x0FFFFFFF /= 0
        then Left "encodeBranchReloc: condBits carry low bits"
        else Right ()
      -- See Note [ARM32 relocation bounds]: signed 64-bit math so the
      -- (S + A - P) distance of a slid 32-bit image never wraps.
      let dist :: Integer
          dist = toInteger target + toInteger addend - toInteger place
      if dist `mod` 4 /= 0
        then Left "encodeBranchReloc: branch target not word-aligned"
        else Right ()
      let off :: Integer
          off = dist `div` 4
      if off < -8388608 || off > 8388607
        then Left "encodeBranchReloc: branch out of range (linker veneer required)"
        else Right (condBits .|. op .|. (fromIntegral off .&. 0x00FFFFFF))

-- | Decode the SIGNED byte distance of a linked B\/BL word
-- (@imm24 << 2@, sign-extended from bit 23).
decodeBranchOffset :: Word32 -> Int
decodeBranchOffset w =
  let imm = fromIntegral (w .&. 0x00FFFFFF) :: Int
      signed = if imm .&. 0x800000 /= 0 then imm - 0x1000000 else imm
  in signed * 4

-- | Validate a MOVW\/MOVT destination: r0-r14 only (r15 is UNPREDICTABLE
-- as a MOVW\/MOVT destination per ARM ARM A8.8.531\/533).
checkMovDst :: Gpr -> Either String Word32
checkMovDst (Gpr n)
  | n >= 0 && n <= 14 = Right (fromIntegral n)
  | otherwise = Left ("encodeMov: invalid destination register r" ++ show n)

-- | Encode @R_ARM_MOVW_ABS_NC@ ('False', @(S + A) impi low half@) or
-- @R_ARM_MOVT_ABS@ ('True', @(S + A) >> 16@) as a final word.
encodeMovAbs :: Bool -> Gpr -> Word32 -> Either String Word32
encodeMovAbs isTop dst value = do
  rd <- checkMovDst dst
  let half :: Word16
      half = if isTop
             then fromIntegral ((value `shiftR` 16) .&. 0xFFFF)
             else fromIntegral (value .&. 0xFFFF)
      base = if isTop then 0xE3400000 else 0xE3000000
      imm = fromIntegral half :: Word32
  Right (base .|. ((imm `shiftR` 12) .&. 0xF) `shiftL` 16 .|. (rd `shiftL` 12) .|. (imm .&. 0xFFF))

-- | Encode @R_ARM_MOVW_PREL_NC@\/@R_ARM_MOVT_PREL@: the value is
-- @(S + A - P)@; the stored half is the same 16-bit slice. There is no
-- range failure (any 32-bit difference splits), but the destination and
-- arithmetic still fail closed on invalid registers.
encodeMovPrel :: Bool -> Gpr -> Word32 -> Word32 -> Int -> Either String Word32
encodeMovPrel isTop dst sym place addend = do
  let diff :: Word32
      diff = sym + fromIntegral addend - place
  encodeMovAbs isTop dst diff

-- | Literal-pool reference width.
data LitPoolWidth
  = LP_Word -- ^ @LDR [pc, #off]@: signed 12-bit (@+/-4095@)
  | LP_Half -- ^ @LDRH\/LDRSH [pc, #off]@: signed 8-bit (@+/-255@)
  | LP_Vfp -- ^ @VLDR [pc, #off]@: @+/-1020@, multiple of 4
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | @(lo, hi)@ inclusive PC-relative offset range for a pool width.
litPoolRange :: LitPoolWidth -> (Int, Int)
litPoolRange w = case w of
  LP_Word -> (-4095, 4095)
  LP_Half -> (-255, 255)
  LP_Vfp -> (-1020, 1020)

-- | Check an @LDR [pc, #off]@ literal-pool reference. @place@ is the
-- address of the LDR itself; the ARM PC reads 8 ahead, so
-- @off = litAddr - (place + 8)@. Fails closed on out-of-range offsets
-- and on misaligned VFP references (the @imm8:@ field of @VLDR@ counts
-- words, so a non-multiple-of-4 offset is unencodable).
litPoolOffset :: LitPoolWidth -> Word32 -> Word32 -> Either String Int
litPoolOffset w place litAddr = do
  let off :: Int
      off = fromIntegral litAddr - (fromIntegral place + 8)
      (lo, hi) = litPoolRange w
  if off < lo || off > hi
    then Left ("litPoolOffset: literal pool out of range: offset " ++ show off)
    else Right ()
  case w of
    LP_Vfp ->
      if off `mod` 4 /= 0
        then Left "litPoolOffset: misaligned PC-relative VLDR offset"
        else Right off
    LP_Word -> Right off
    LP_Half -> Right off

-- | One literal-pool slot: file value plus its runtime address.
data LitPoolEntry = LitPoolEntry
  { lpeAddr :: !Word32
  , lpeValue :: !Word32
  } deriving (Eq, Ord, Show)

-- | Lay out @n@ consecutive 4-byte pool slots from @poolBase@. Fails
-- closed on a misaligned base or a 32-bit address-space overflow.
--
-- See Note [B3 Arm32 NCG Perf]: this layout is already a single fused
-- pass ('zip [0 ..]' streams indices alongside values with no
-- re-traversal, 'length' runs once for the bounds check); the B3 audit
-- keeps it as is for byte-identity.
planLiteralPool :: Word32 -> [Word32] -> Either String [LitPoolEntry]
planLiteralPool poolBase vals = do
  if poolBase `mod` 4 /= 0
    then Left "planLiteralPool: misaligned pool base"
    else Right ()
  let top :: Integer
      top = toInteger poolBase + toInteger (length vals) * 4
  if top > toInteger (maxBound :: Word32)
    then Left "planLiteralPool: pool overflows 32-bit address space"
    else Right [LitPoolEntry (poolBase + fromIntegral (i * 4)) v | (i, v) <- zip [0 :: Int ..] vals]
