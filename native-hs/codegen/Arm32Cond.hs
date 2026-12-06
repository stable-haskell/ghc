-- SPDX-License-Identifier: Apache-2.0
-- | ARMv7-A condition codes.
module Arm32Cond
  ( Cond (..)
  , condCode
  , condSuffix
  , condInvert
  , condNegate
  , allConds
  , condTableB3
  , condFromCodeB3
  ) where

import qualified Data.Map.Strict as Map
import Data.Word (Word8)

-- Note [B3 Arch Elf Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 replaces quadratic list scans in the Arm32\/Rv64\/Ppc64\/
-- S390x\/X86_64 ELF and direct-compiler driver modules with strict
-- indexed structures and single-pass folds, keeping every emitted byte
-- and every refusal diagnostic identical:
--
-- * @(++)@-accumulation becomes difference lists or @Builder@
--   single-pass framing;
-- * @nub@\/@elem@\/per-symbol @lookup@ scans become strict @Map@\/@Set@
--   indexes built once per emission;
-- * repeated section\/reloc traversals become one strict fold producing
--   every accumulator together.
--
-- Determinism is untouched: indexes only accelerate lookups, never
-- reorder output. In this module the reverse code lookup is a single
-- strict 'Map' built once ('condTableB3'), replacing a linear scan over
-- all constructors per query. See Note [B3 Arch Elf Perf].

-- | A32 condition field values (ARM ARM A8.3).
data Cond
  = C_EQ -- ^ Equal / Z set
  | C_NE -- ^ Not equal / Z clear
  | C_CS -- ^ Carry set / unsigned higher-or-same
  | C_CC -- ^ Carry clear / unsigned lower
  | C_MI -- ^ Negative / N set
  | C_PL -- ^ Positive or zero / N clear
  | C_VS -- ^ Overflow / V set
  | C_VC -- ^ No overflow / V clear
  | C_HI -- ^ Unsigned higher
  | C_LS -- ^ Unsigned lower-or-same
  | C_GE -- ^ Signed greater-or-equal
  | C_LT -- ^ Signed less-than
  | C_GT -- ^ Signed greater-than
  | C_LE -- ^ Signed less-or-equal
  | C_AL -- ^ Always (unconditional)
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 4-bit condition field encoding.
condCode :: Cond -> Word8
condCode c = case c of
  C_EQ -> 0x0
  C_NE -> 0x1
  C_CS -> 0x2
  C_CC -> 0x3
  C_MI -> 0x4
  C_PL -> 0x5
  C_VS -> 0x6
  C_VC -> 0x7
  C_HI -> 0x8
  C_LS -> 0x9
  C_GE -> 0xA
  C_LT -> 0xB
  C_GT -> 0xC
  C_LE -> 0xD
  C_AL -> 0xE

-- | Assembly suffix ("" for AL).
condSuffix :: Cond -> String
condSuffix c = case c of
  C_EQ -> "eq"
  C_NE -> "ne"
  C_CS -> "cs"
  C_CC -> "cc"
  C_MI -> "mi"
  C_PL -> "pl"
  C_VS -> "vs"
  C_VC -> "vc"
  C_HI -> "hi"
  C_LS -> "ls"
  C_GE -> "ge"
  C_LT -> "lt"
  C_GT -> "gt"
  C_LE -> "le"
  C_AL -> ""

-- | Logical inversion, used for branch fusion and De Morgan transforms.
condInvert :: Cond -> Cond
condInvert c = case c of
  C_EQ -> C_NE
  C_NE -> C_EQ
  C_CS -> C_CC
  C_CC -> C_CS
  C_MI -> C_PL
  C_PL -> C_MI
  C_VS -> C_VC
  C_VC -> C_VS
  C_HI -> C_LS
  C_LS -> C_HI
  C_GE -> C_LT
  C_LT -> C_GE
  C_GT -> C_LE
  C_LE -> C_GT
  C_AL -> C_AL

-- | Swap the sense of a signed/unsigned comparison by swapping operands.
condNegate :: Cond -> Cond
condNegate = condInvert

-- | Every condition code, in 'Enum' order (single-pass enumerator for
-- audit harnesses; See Note [B3 Arch Elf Perf]).
allConds :: [Cond]
allConds = [minBound .. maxBound]

-- | Reverse encoding index: 4-bit field value to condition, built once
-- in a single pass (See Note [B3 Arch Elf Perf]).
condTableB3 :: Map.Map Word8 Cond
condTableB3 = Map.fromList [(condCode c, c) | c <- allConds]

-- | Total reverse lookup of a 4-bit condition field.
-- See Note [B3 Arch Elf Perf].
condFromCodeB3 :: Word8 -> Maybe Cond
condFromCodeB3 = flip Map.lookup condTableB3
