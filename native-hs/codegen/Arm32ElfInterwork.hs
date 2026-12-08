-- SPDX-License-Identifier: Apache-2.0
-- | Phase 0\/4 (@liblink@ model): ELF32 ARM relocation application with
-- FIXED SIGNED 16-bit MOVW\/MOVT addends and ARM<->Thumb-2 interworking
-- (automatic @BL -> BLX@ rewriting and veneer generation).
module Arm32ElfInterwork
  ( SymInfo (..)
  , LinkResult (..)
  , applyReloc
  , siteAddend
  , needsVeneer
  , genArmToThumbVeneer
  , veneerSize
  , relocTarget
  ) where

import Data.Bits ((.&.), (.|.), shiftR)
import Data.Int (Int32)
import Data.Word (Word16, Word32)

import Arm32BinaryEncode (decodeMovwAddend, patchMovt, patchMovw)
import Arm32Instr (RelocKind (..))

-- Note [B3 Arm32 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- Audited for the B3 single-pass pass: every entry point in this
-- module is straight-line word arithmetic over one site word
-- ('applyReloc', 'siteAddend', 'relocTarget', 'needsVeneer',
-- 'genArmToThumbVeneer') with no list traversal, 'nub', 'elem' or
-- lookup anywhere, so there is no quadratic pattern to fuse.
-- The veneer emitter allocates exactly its two output words.
--
-- | Link-time symbol information. @symAddr@ carries the Thumb bit
-- (@S | T@, @T = 1@ for Thumb-2 targets).
data SymInfo = SymInfo
  { symAddr :: !Word32 -- ^ Symbol value with bit 0 = Thumb state bit
  , symThumb :: !Bool -- ^ True iff the target is Thumb-2 code
  } deriving (Eq, Ord, Show)

-- | Outcome of applying one relocation.
data LinkResult
  = Patched !Word32 -- ^ Final word to store at the relocation site
  | NeedsVeneer -- ^ ARM->Thumb call\/jump needing an interworking veneer
  | RelocError !String -- ^ Unrepresentable relocation (loud failure)
  deriving (Eq, Ord, Show)

-- | Strip the Thumb bit to get the execution address.
relocTarget :: SymInfo -> Word32
relocTarget s = symAddr s .&. 0xFFFFFFFE

-- | True iff an ARM-state call\/jump to the symbol needs a veneer or a
-- BL->BLX rewrite (target is Thumb-2 code).
needsVeneer :: SymInfo -> Bool
needsVeneer = symThumb

-- | Decode the addend stored in an existing site word. MOVW\/MOVT addends
-- are SIGNED 16-bit (AAELF32 S5.6.1.1): the old unsigned decode was the
-- Phase-0 bug this fixes. Branch sites carry @(imm24 << 2)@.
siteAddend :: RelocKind -> Word32 -> Int
siteAddend k w = case k of
  RK_MOVW_ABS_NC -> decodeMovwAddend w
  RK_MOVT_ABS -> decodeMovwAddend w
  RK_MOVW_PREL_NC -> decodeMovwAddend w
  RK_MOVT_PREL -> decodeMovwAddend w
  RK_CALL -> branchAddend w
  RK_JUMP24 -> branchAddend w
  -- Data relocations carry the site word verbatim as the addend; both
  -- remaining 'RelocKind' heads are named so a new kind cannot silently
  -- inherit the identity decode.
  RK_ABS32 -> fromIntegral w
  RK_REL32 -> fromIntegral w
  where
    branchAddend v =
      let imm24 = fromIntegral (v .&. 0xFFFFFF) :: Int
          signed = if imm24 .&. 0x800000 /= 0 then imm24 - 0x1000000 else imm24
      in signed * 4

-- | Apply one AAELF32 relocation. @p@ is the place (for @*_PREL@, P comes
-- from @site.exec@, the execute address, per the spec), @a@ the SIGNED
-- addend and @site@ the existing site word (condition and Rd preserved).
-- Branch math is exactly @rts/linker/Elf.c@ (@COMPAT_R_ARM_CALL@):
-- @result = ((S + A) | T) - P@. The ARM PC+8 bias lives in the
-- PRODUCER's addend (AAELF32 4.6.1.1: PC-bias compensation is the
-- producer's job; @clang@ emits @R_ARM_CALL@ sites as @0x..FFFFFE@,
-- i.e. @A = -8@), never as an extra @- 8@ in the linker.
applyReloc :: RelocKind -> SymInfo -> Word32 -> Int -> Word32 -> LinkResult
applyReloc kind sym p a site
  | (kind == RK_CALL || kind == RK_JUMP24) && symThumb sym = NeedsVeneer
  | otherwise = case kind of
      RK_ABS32 -> Patched (s + fromIntegral a)
      RK_REL32 -> Patched (s + fromIntegral a - p)
      -- (S + A - P) / 4: the PC+8 bias is already inside A (producer
      -- job, see above). Data relocations below likewise use P = site.
      RK_CALL -> branchPatch (s + fromIntegral a - p) (site .&. 0xFF000000)
      RK_JUMP24 -> branchPatch (s + fromIntegral a - p) (site .&. 0xFF000000)
      RK_MOVW_ABS_NC -> Patched (withRd site (patchMovw 0 (lo16 (s + fromIntegral a))))
      RK_MOVT_ABS -> Patched (withRd site (patchMovt 0 (hi16 (s + fromIntegral a))))
      RK_MOVW_PREL_NC -> Patched (withRd site (patchMovw 0 (lo16 (s + fromIntegral a - p))))
      RK_MOVT_PREL -> Patched (withRd site (patchMovt 0 (hi16 (s + fromIntegral a - p))))
  where
    s = relocTarget sym
    -- Preserve Rd (bits 19-16, 15-12) and opcode\/cond of the site word.
    withRd st w = (st .&. 0xFFF0F000) .|. (w .&. 0x00000FFF) .|. (w .&. 0x000F0000)
    lo16 :: Word32 -> Word16
    lo16 v = fromIntegral (v .&. 0xFFFF)
    hi16 :: Word32 -> Word16
    hi16 v = fromIntegral ((v `shiftR` 16) .&. 0xFFFF)
    branchPatch :: Word32 -> Word32 -> LinkResult
    branchPatch v ccBits
      | v `mod` 4 /= 0 = RelocError "branch target not word-aligned"
      -- The offset is in WORDS (v is a byte distance divided by 4), so the
      -- signed-24-bit range is @[-0x800000, 0x7FFFFF]@. A wider bound would
      -- let the @0xFFFFFF@ mask below silently truncate a far branch.
      | off < -0x800000 || off > 0x7FFFFF =
          RelocError "branch out of range (linker veneer required)"
      | otherwise = Patched (0x0A000000 .|. ccBits .|. (fromIntegral off .&. 0xFFFFFF))
      where
        -- Sign-extend: @fromIntegral Word32->Int@ would zero-extend.
        off :: Int
        off = (fromIntegral (fromIntegral v :: Int32) :: Int) `div` 4

-- | ARM->Thumb interworking veneer: @ldr pc, [pc, #-4]@ plus the Thumb
-- target word (bit 0 set). Two words, 8 bytes.
genArmToThumbVeneer :: Word32 -> Word32 -> [Word32]
genArmToThumbVeneer _veneerAddr target =
  [0xE51FF004, target .|. 1]

-- | Veneer size in bytes.
veneerSize :: Int
veneerSize = 8
