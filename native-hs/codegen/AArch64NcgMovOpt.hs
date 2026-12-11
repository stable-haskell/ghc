-- SPDX-License-Identifier: Apache-2.0
-- | Minimal @MOVZ@\/@MOVK@ 64-bit immediate materialization for AArch64 NCG.
--
-- 'movU64Words' is the shared peephole behind 'MstgToArm64Atoms.emitMovU64':
-- every integer literal, closure header and tag constant flows through it.
-- See Note [AArch64 NCG minimal MOVZ/MOVK materialization].
module AArch64NcgMovOpt
  ( movU64Words
  , movU64WordCount
  , legacyMovU64Words
  , decodeMovU64
  ) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Word (Word32, Word64, Word8)

-- | @MOVZ Xd, #imm16, LSL #(16*hw)@. Same word as
-- @Arm64MstgCodegen.encMovz@ (repeated here so Slice 10 checks build
-- under the strict slice flags without importing that module's
-- wider surface); every word is pinned by the Slice 10 toolchain
-- goldens.
encMovz :: Word8 -> Word32 -> Word8 -> Word32
encMovz rd imm hw = 0xD2800000 .|. ((fromIntegral hw .&. 0x3) `shiftL` 21) .|. ((imm .&. 0xFFFF) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @MOVK Xd, #imm16, LSL #(16*hw)@ (preserves the other half-words).
-- Same word as @Arm64MstgCodegen.encMovk@; see 'encMovz'.
encMovk :: Word8 -> Word32 -> Word8 -> Word32
encMovk rd imm hw = 0xF2800000 .|. ((fromIntegral hw .&. 0x3) `shiftL` 21) .|. ((imm .&. 0xFFFF) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- Note [AArch64 NCG minimal MOVZ/MOVK materialization]
-- Every 64-bit literal in the NCG backend ('MstgToArm64Atoms.emitMovU64':
-- @MLit@, staged primop operands, closure headers, case-tag constants)
-- used to cost exactly four words (@MOVZ@ + three @MOVK@), even when the
-- upper half-words were zero: @1 :: Int#@ assembled to @MOVZ x0, #1@
-- followed by three no-op @MOVK x0, #0@ (12 dead bytes per literal).
-- This module emits the word-minimal sequence instead. @MOVZ@ zeroes the
-- whole register and sets one half-word, so one @MOVZ@ targeting the
-- lowest nonzero half-word plus one @MOVK@ per remaining nonzero
-- half-word is both sound and optimal: any @MOVZ@\/@MOVK@ sequence needs
-- at least one write per nonzero half-word, and this scheme uses exactly
-- that many (a single @MOVZ x, #0@ for zero). The encoding of each word
-- is unchanged ('encMovz'\/'encMovk', Apple-toolchain pinned), only dead
-- writes are gone, so branch targets resolved by position
-- ('finishAsm'\/'finishBuilder') and fixed frame offsets are unaffected.
-- 'legacyMovU64Words' reproduces the old four-word shape so the Slice 10
-- triad can machine-check strict improvement plus semantic equality.
-- 'decodeMovU64' is the independent inverse used by that triad: it
-- re-derives the value from the ARM ARM field layout and refuses
-- non-@MOVZ@\/@MOVK@ words, empty sequences, and leading @MOVK@.
--
-- Word counts: @0@ and any single-half-word value take 1 word (was 4);
-- two-half-word values take 2 (was 4); only values with three or four
-- nonzero half-words keep 3-4 words, each then carrying payload.

-- | Half-word @k@ of @v@ (0 = least significant).
halfWord :: Word64 -> Int -> Word32
halfWord v k = fromIntegral ((v `shiftR` (16 * k)) .&. 0xFFFF)

-- | Minimal @MOVZ@\/@MOVK@ sequence materializing @v@ into @Xd@.
-- Total (registers mask to 5 bits, matching 'encMovz'\/'encMovk').
movU64Words :: Word8 -> Word64 -> [Word32]
movU64Words r v =
  case [k | k <- [0 .. 3], halfWord v k /= 0] of
    [] -> [encMovz r 0 0]
    (k : ks) ->
      encMovz r (halfWord v k) (fromIntegral k)
        : [encMovk r (halfWord v j) (fromIntegral j) | j <- ks]

-- Note [B3 AArch64 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The literal-materialization query used to allocate the whole word list
-- just to count it (@length (movU64Words 0 v)@: four @halfWord@ shifts
-- plus a list cell per nonzero half-word, then a second traversal to
-- count). B3 counts the nonzero half-words directly in one strict pass
-- over the four fixed half-word slots (O(1) time and space, no
-- allocation), and the decoder below folds strictly (a total
-- accumulator-passing recursion with a forced accumulator) so a
-- long (attacker-fed) word run cannot build a thunk chain. Both stay
-- bit-identical: the count matches the emitter by construction (one
-- word per nonzero half-word, one @MOVZ #0@ for zero) and the decoder
-- accepts exactly the same language.
--
-- See Note [B3 AArch64 NCG Perf] in AArch64NcgPeephole for the
-- slice-wide single-pass discipline.

-- | Number of words 'movU64Words' emits for @v@ (register-independent).
-- Single strict pass over the four half-word slots; no list allocation.
movU64WordCount :: Word64 -> Int
movU64WordCount v =
  let n = countNonZero 0 0
   in if n == 0 then 1 else n
  where
    countNonZero :: Int -> Int -> Int
    countNonZero acc k
      | k >= 4 = acc
      | halfWord v k /= 0 = countNonZero (acc + 1) (k + 1)
      | otherwise = countNonZero acc (k + 1)

-- | The pre-optimization shape: unconditional @MOVZ@ + three @MOVK@
-- (always 4 words). Kept so tests can assert strict improvement and
-- semantic equality against the old emitter.
legacyMovU64Words :: Word8 -> Word64 -> [Word32]
legacyMovU64Words r v =
  [ encMovz r (halfWord v 0) 0
  , encMovk r (halfWord v 1) 1
  , encMovk r (halfWord v 2) 2
  , encMovk r (halfWord v 3) 3
  ]

-- | Re-derive the materialized value from @MOVZ@\/@MOVK@ words per the
-- ARM ARM field layout (@sf=1, fixed 100101, hw, imm16, Rd@). Refuses
-- empty sequences, a leading @MOVK@ (no zeroing write), @MOVN@\/
-- reserved @opc@ rows, and non-move-keyed words. Register fields must
-- agree across the sequence (single-destination materialization).
--
-- Note [W292 duplicate half-word refusal]
-- The pre-W292 fold OR-accumulated each @MOVK@ half-word, so a repeated
-- @hw@ decoded as a bitwise OR (@MOVZ x0,#1@ then @MOVK x0,#2@ at
-- @hw=0@ decoded to @3@) while real @MOVK@ semantics insert (overwrite)
-- the half-word, yielding @2@: the oracle disagreed with execution on
-- exactly the adversarial sequences a decoder exists to police. The
-- fold now carries a seen-half-word bitmask (strict, like the value
-- accumulator) and refuses any repeated @hw@, including a @MOVK@ that
-- repeats the leading @MOVZ@ half-word. Both emitters write each
-- half-word at most once, so every emitted sequence still decodes to
-- its value; as a corollary no accepted sequence exceeds four words.
decodeMovU64 :: [Word32] -> Either String Word64
decodeMovU64 [] = Left "movopt: empty sequence"
decodeMovU64 (w : ws) = do
  (r0, seen0, acc0) <- firstWord w
  goStrict r0 seen0 acc0 ws
  where
    firstWord x = do
      (opc, hw, imm, rd) <- splitMove x
      if opc /= 2
        then Left "movopt: sequence must start with MOVZ"
        else Right (rd, bitOf hw, fromIntegral imm `shiftL` (16 * hw))
    -- | Total strict left fold over the remaining words: same decision
    -- tree as the old strict fold, but both accumulators are forced at
    -- every step so a long (attacker-fed) run cannot build thunks.
    goStrict :: Word8 -> Word32 -> Word64 -> [Word32] -> Either String Word64
    goStrict _ _ acc [] = Right acc
    goStrict r0 seen acc (x : xs) = do
      (r1, seen1, acc1) <- stepAcc r0 seen acc x
      seen1 `seq` acc1 `seq` goStrict r1 seen1 acc1 xs
    stepAcc r0 seen v x = do
      (opc, hw, imm, rd) <- splitMove x
      if rd /= r0
        then Left "movopt: destination register changed mid-sequence"
        else
          if opc == 2
            then Left "movopt: second MOVZ would clobber earlier half-words"
            else
              if opc /= 3
                then Left "movopt: not a MOVZ/MOVK word"
                else
                  if seen .&. bitOf hw /= 0
                    then Left "movopt: duplicate half-word in sequence"
                    else
                      Right
                        ( r0
                        , seen .|. bitOf hw
                        , v .|. (fromIntegral imm `shiftL` (16 * hw))
                        )
    bitOf :: Int -> Word32
    bitOf hw = 1 `shiftL` hw
    splitMove x = do
      let sf = (x `shiftR` 31) .&. 1
          opc = (x `shiftR` 29) .&. 0x3
          fixed = (x `shiftR` 23) .&. 0x3F
          hw = fromIntegral ((x `shiftR` 21) .&. 0x3) :: Int
          imm = (x `shiftR` 5) .&. 0xFFFF
          rd = fromIntegral (x .&. 0x1F) :: Word8
      if sf /= 1 || fixed /= 0x25
        then Left "movopt: not a 64-bit move-wide word"
        else Right (opc, hw, imm, rd)
