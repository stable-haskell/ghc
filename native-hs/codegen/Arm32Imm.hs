-- SPDX-License-Identifier: Apache-2.0
-- | ARM modified-immediate encoder and literal-pool-free constant materialisation.
--
-- An A32 data-processing immediate is an 8-bit value rotated right by an
-- even amount @2*r@ (@r@ in 0..15). Anything else is materialised with
-- @MOVW@ (top half zero) or @MOVW@+@MOVT@. No literal pools in v1.
module Arm32Imm
  ( encodeModImm
  , isModImm
  , ArithSwitch (..)
  , pickArithSwitch
  , needsMovt
  , splitMovwt
  , rotR
  ) where

import Data.Bits ((.&.), (.|.), complement, shiftL, shiftR)
import Data.Word (Word16, Word32, Word8)

-- | Rotate right a 32-bit word by the given amount (mod 32).
rotR :: Word32 -> Int -> Word32
rotR w n =
  let k = n `mod` 32
  in if k == 0 then w else (w `shiftR` k) .|. (w `shiftL` (32 - k))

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
-- reorder output. In this module the rotation search threads one
-- strictly-evaluated rotated value through a single pass instead of
-- recomputing @rotR@ twice per step. See Note [B3 Arch Elf Perf].

-- | Encode a word as @(imm8, rot4)@ such that @ROR(imm8, 2*rot4) == w@.
-- Tries all 16 rotations; 'Nothing' means unencodable.
-- See Note [B3 Arch Elf Perf].
encodeModImm :: Word32 -> Maybe (Word8, Word8)
encodeModImm w = go 0 w
  where
    -- The search rotates @w@ right, but the ARM field rotates the byte
    -- right: a match at search step @r@ means the byte must rotate right
    -- by @32 - 2*r@, i.e. the field holds @(16 - r) mod 16@. The
    -- current rotation @v = rotR w (2*r)@ is threaded through, so each
    -- step costs one 2-bit rotation instead of two full recomputations.
    go :: Int -> Word32 -> Maybe (Word8, Word8)
    go r v
      | r > 15 = Nothing
      | v <= 0xFF = Just (fromIntegral v, fromIntegral ((16 - r) `mod` 16))
      | otherwise = let v' = rotR v 2 in v' `seq` go (r + 1) v'

-- | 'True' iff the word fits a modified immediate.
isModImm :: Word32 -> Bool
isModImm w = case encodeModImm w of
  Just _ -> True
  Nothing -> False

-- | Which complement/negation-switched form to emit.
data ArithSwitch
  = UseOrig -- ^ Emit the value as-is
  | UseCompl -- ^ Emit @complement@ value, switching MOV<->MVN or AND<->BIC
  | UseNeg -- ^ Emit negated value, switching ADD<->SUB or CMP<->CMN
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Try the value, then its bitwise complement, then its negation.
-- Returns the chosen switch and the encoding of the value to actually emit.
pickArithSwitch :: Word32 -> (ArithSwitch, Maybe (Word8, Word8))
pickArithSwitch w = case encodeModImm w of
  Just e -> (UseOrig, Just e)
  Nothing -> case encodeModImm (complement w) of
    Just e -> (UseCompl, Just e)
    Nothing -> case encodeModImm (negate w) of
      Just e -> (UseNeg, Just e)
      Nothing -> (UseOrig, Nothing)

-- | 'True' iff materialisation needs both MOVW and MOVT.
needsMovt :: Word32 -> Bool
needsMovt w = (w `shiftR` 16) /= 0

-- | Split a word into @(low16, high16)@ for MOVW\/MOVT emission.
splitMovwt :: Word32 -> (Word16, Word16)
splitMovwt w = (fromIntegral (w .&. 0xFFFF), fromIntegral ((w `shiftR` 16) .&. 0xFFFF))
