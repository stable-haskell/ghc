-- SPDX-License-Identifier: Apache-2.0
-- | General word-level peephole selection for the AArch64 NCG backend.
--
-- Three backend-observed shapes fold to shorter equivalents: redundant
-- @MOV@ self-moves drop out, @CMP Rn, #0@ followed by @B.EQ@\/@B.NE@
-- fuses to @CBZ@\/@CBNZ@, and adjacent same-base @STR@\/@LDR@ pairs with
-- ascending 8-apart offsets fuse to one @STP@\/@LDP@. The decision
-- functions are total and refuse every non-matching shape, so the
-- callers in 'MstgToArm64Atoms' (See Note [AArch64 NCG general peephole
-- selection]) keep fail-closed behavior.
-- See Note [AArch64 NCG general peephole selection].
module AArch64NcgPeephole
  ( isNopMove
  , dropNopMoves
  , fuseCmpZeroBranch
  , encStpOff64
  , encLdpOff64
  , encStpOff64Checked
  , encLdpOff64Checked
  , fuseStpPair
  , fuseLdpPair
  , peepholeWords
  , peepholeSavings
  , decodeStpOff
  , decodeLdpOff
  ) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Word (Word32, Word8)

-- | @ORR Xd, Xn, Xm@ (shifted register, no shift). Same word as
-- @Arm64MstgCodegen.encOrr64@ (repeated here so Slice 11 checks build
-- under the strict slice flags without importing that module's wider
-- surface); every word is pinned by the Slice 11 toolchain goldens.
encOrr :: Word8 -> Word8 -> Word8 -> Word32
encOrr rd rn rm = 0xAA000000 .|. ((fromIntegral rm .&. 0x1F) `shiftL` 16) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @CMP Xn, #imm12@ (@SUBS XZR, Xn, #imm12@). Same word as
-- @Arm64MstgCodegen.encCmpImm64@; see 'encOrr'.
encCmpImm :: Word8 -> Word32 -> Word32
encCmpImm rn imm = 0xF1000000 .|. ((imm .&. 0xFFF) `shiftL` 10) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. 0x1F

-- | @B.cond@ placeholder (offset patched by the linker). Same word as
-- @Arm64MstgCodegen.encBCond@ for the two fused conditions; see 'encOrr'.
encBCondEq :: Word32
encBCondEq = 0x54000000

-- | @B.NE@ placeholder. See 'encBCondEq'.
encBCondNe :: Word32
encBCondNe = 0x54000001

-- | @CBZ Xt, .@ placeholder. Same word as
-- @Arm64MstgCodegen.encCbz64@; see 'encOrr'.
encCbz :: Word8 -> Word32
encCbz rt = 0xB4000000 .|. (fromIntegral rt .&. 0x1F)

-- | @CBNZ Xt, .@ placeholder. Same word as
-- @Arm64MstgCodegen.encCbnz64@; see 'encOrr'.
encCbnz :: Word8 -> Word32
encCbnz rt = 0xB5000000 .|. (fromIntegral rt .&. 0x1F)

-- Note [AArch64 NCG general peephole selection]
-- The backend stages most values through short straight-line runs
-- ('MstgToArm64Atoms': argument reloads, spill slots, tag-dispatch
-- compares), and three shapes in those runs carry dead weight:
--
-- 1. Redundant moves. @ORR Xd, XZR, Xd@ (the @MOV Xd, Xd@ alias) reads
--    @XZR@ (zero) ORed with @Xd@ and writes @Xd@ back: no register
--    changes and the non-flag-setting @ORR@ leaves @NZCV@ alone, so the
--    word is a semantic nop under every machine state. 'isNopMove'
--    recognizes exactly this shape (shift-free, single-register) and
--    'dropNopMoves' removes it; 'MstgToArm64Atoms.emitW' applies the same
--    predicate at the single word-emission choke point, so future
--    emitters cannot reintroduce self-moves either.
-- 2. Zero-compare branches. @CMP Xn, #0@ sets @Z@ iff @Xn == 0@, and the
--    immediately following @B.EQ@\/@B.NE@ reads only @Z@; @CBZ@\/@CBNZ@
--    tests the same register for zero directly with identical
--    branch-taken behavior. Fusion is sound only when the flags the
--    @CMP@ sets are dead after the pair: the backend applies it at sites
--    where the compare result is consumed solely by that branch
--    ('MstgToArm64Atoms' tag dispatch for a @0@ literal\/tag), never
--    across a live-flags span. 'fuseCmpZeroBranch' additionally demands
--    placeholder (offset-0) branch words, so it can never silently drop
--    a linked displacement; the fused placeholder carries offset 0 and
--    is patched by the same linker fixup as the word it replaces.
-- 3. Spill\/reload pairs. Two @STR Xt1, [Xn, #off]@ \/
--    @STR Xt2, [Xn, #off+8]@ (same base, ascending, 8 apart) access
--    exactly the two doublewords one @STP Xt1, Xt2, [Xn, #off]@ writes,
--    in the same order with the same fault set (either address faulting
--    faults the sequence on both shapes); likewise @LDR@ pairs and
--    @LDP@. The fused offset must fit the 7-bit signed scaled field
--    (@off@ in @[0,496]@, so @off+8 <= 504@); the refusal legs pin every
--    out-of-range, misaligned-impossible, base-mismatch, gap, same-
--    register (@Rt1 == Rt2@ is constrained-unpredictable on loads) and
--    base-overlap (@Rt == Rn@ outside @SP@) shape. @STP@\/@LDP@ use no
--    writeback here, so the base stays valid for the fused access.
--
-- 'peepholeWords' composes all three rules in one left-to-right pass
-- over straight-line (fixup-free) words: it is the audited decision
-- procedure the Slice 11 triad checks, while the backend wires each
-- rule through its per-site constructor (same predicate, labels and
-- relocs recorded once at emission, so linker offsets stay consistent).
-- Every fused word reuses the Apple-toolchain-pinned encoding; only dead
-- or redundant words disappear, so branch targets resolved by position
-- and fixed frame offsets are unaffected.

-- | True iff @w@ is the redundant @ORR Xd, XZR, Xd@ self-move. The
-- equality is against the word rebuilt from @w@'s own @Rd@ field, so
-- only the exact shift-free single-register shape matches.
isNopMove :: Word32 -> Bool
isNopMove w = w == encOrr rd 31 rd
  where
    rd = fromIntegral (w .&. 0x1F) :: Word8

-- | Remove every redundant self-move (@isNopMove@) from a word run.
dropNopMoves :: [Word32] -> [Word32]
dropNopMoves = filter (not . isNopMove)

-- | Fuse @CMP Rn, #0@ followed by a placeholder @B.EQ@\/@B.NE@ into the
-- equivalent @CBZ@\/@CBNZ@ placeholder. Refuses any nonzero immediate,
-- any other condition, any nonzero branch offset, and any non-compare
-- first word.
fuseCmpZeroBranch :: Word32 -> Word32 -> Either String Word32
fuseCmpZeroBranch cmp br
  | cmp == encCmpImm rn 0 && br == encBCondEq = Right (encCbz rn)
  | cmp == encCmpImm rn 0 && br == encBCondNe = Right (encCbnz rn)
  | otherwise = Left "peephole: not a fusable CMP-#0 + B.EQ/B.NE pair"
  where
    rn = fromIntegral ((cmp `shiftR` 5) .&. 0x1F) :: Word8

-- | @STP Xt1, Xt2, [Xn, #off]@ (signed offset, no writeback). Same word
-- as the toolchain reference (@clang -arch arm64@: @stp x0, x1, [sp,
-- #16]@ is @0xA90107E0@); @off@ is masked to the 7-bit scaled field
-- exactly like the existing unsigned-offset encoders.
encStpOff64 :: Word8 -> Word8 -> Word8 -> Int -> Word32
encStpOff64 rt1 rt2 rn off =
  0xA9000000
    .|. ((fromIntegral (off `div` 8) .&. 0x7F) `shiftL` 15)
    .|. ((fromIntegral rt2 .&. 0x1F) `shiftL` 10)
    .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5)
    .|. (fromIntegral rt1 .&. 0x1F)

-- | @LDP Xt1, Xt2, [Xn, #off]@ (signed offset, no writeback). Same word
-- as the toolchain reference (@ldp x2, x3, [sp, #32]@ is @0xA9420FE2@);
-- see 'encStpOff64'.
encLdpOff64 :: Word8 -> Word8 -> Word8 -> Int -> Word32
encLdpOff64 rt1 rt2 rn off =
  0xA9400000
    .|. ((fromIntegral (off `div` 8) .&. 0x7F) `shiftL` 15)
    .|. ((fromIntegral rt2 .&. 0x1F) `shiftL` 10)
    .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5)
    .|. (fromIntegral rt1 .&. 0x1F)

-- Note [W292 checked pair encoders]
-- 'encStpOff64'\/'encLdpOff64' mask their inputs to the field widths,
-- so a direct call with an out-of-range offset silently wraps
-- (@off=512@ encodes as @-512@) and an over-wide register truncates.
-- The fusion path was safe only because 'checkPair' pre-validated the
-- split fields -- an invariant invisible at the encoder boundary. The
-- checked variants validate registers (<= 31) and the scaled offset
-- (multiple of 8 in -512..504) before delegating, so the masking in
-- the unchecked encoders is unreachable on the checked path, and
-- 'fuseStpPair'\/'fuseLdpPair' now emit through them. The unchecked
-- encoders keep their pinned words for existing callers whose inputs
-- are already split fields of decoded words.
--
-- See Note [W292 checked pair encoders].
--
-- | Checked 'encStpOff64': refuses over-wide registers and any offset
-- that is not a multiple of 8 in -512..504.
encStpOff64Checked :: Word8 -> Word8 -> Word8 -> Int -> Either String Word32
encStpOff64Checked rt1 rt2 rn off = do
  _ <- checkReg64 rt1
  _ <- checkReg64 rt2
  _ <- checkReg64 rn
  _ <- checkOff64 off
  Right (encStpOff64 rt1 rt2 rn off)

-- | Checked 'encLdpOff64': same refusals as 'encStpOff64Checked'.
encLdpOff64Checked :: Word8 -> Word8 -> Word8 -> Int -> Either String Word32
encLdpOff64Checked rt1 rt2 rn off = do
  _ <- checkReg64 rt1
  _ <- checkReg64 rt2
  _ <- checkReg64 rn
  _ <- checkOff64 off
  Right (encLdpOff64 rt1 rt2 rn off)

-- | Fail unless the register fits the 5-bit field (no truncation).
checkReg64 :: Word8 -> Either String ()
checkReg64 r =
  if r > 31
    then Left "peephole: pair register out of range"
    else Right ()

-- | Fail unless the offset is a multiple of 8 in the signed 7-bit
-- scaled range -512..504 (no wrap).
checkOff64 :: Int -> Either String ()
checkOff64 off =
  if off `mod` 8 /= 0
    then Left "peephole: pair offset is not a multiple of 8"
    else
      if off < -512 || off > 504
        then Left "peephole: pair offset out of signed range (-512..504)"
        else Right ()

-- | Split an @STR Xt, [Xn, #off]@ (unsigned offset, 64-bit) word.
splitStr :: Word32 -> Either String (Word8, Word8, Int)
splitStr w
  | w .&. 0xFFC00000 /= 0xF9000000 = Left "peephole: not an STR (immediate, 64-bit) word"
  | otherwise = Right (rt, rn, off)
  where
    rt = fromIntegral (w .&. 0x1F) :: Word8
    rn = fromIntegral ((w `shiftR` 5) .&. 0x1F) :: Word8
    off = fromIntegral (((w `shiftR` 10) .&. 0xFFF) * 8) :: Int

-- | Split an @LDR Xt, [Xn, #off]@ (unsigned offset, 64-bit) word.
splitLdr :: Word32 -> Either String (Word8, Word8, Int)
splitLdr w
  | w .&. 0xFFC00000 /= 0xF9400000 = Left "peephole: not an LDR (immediate, 64-bit) word"
  | otherwise = Right (rt, rn, off)
  where
    rt = fromIntegral (w .&. 0x1F) :: Word8
    rn = fromIntegral ((w `shiftR` 5) .&. 0x1F) :: Word8
    off = fromIntegral (((w `shiftR` 10) .&. 0xFFF) * 8) :: Int

-- | Shared ascending-pair check behind 'fuseStpPair'\/'fuseLdpPair':
-- same base, @off2 == off1 + 8@, fused offset inside the signed 7-bit
-- scaled field, distinct transfer registers, no base overlap outside
-- @SP@.
checkPair :: (Word8, Word8, Int) -> (Word8, Word8, Int) -> Either String (Word8, Word8, Word8, Int)
checkPair (rt1, rn1, off1) (rt2, rn2, off2)
  | rn1 /= rn2 = Left "peephole: pair base registers differ"
  | off2 /= off1 + 8 = Left "peephole: pair offsets are not adjacent ascending"
  | off1 > 496 = Left "peephole: pair offset out of STP/LDP signed range"
  | rt1 == rt2 = Left "peephole: pair transfer registers coincide"
  | rn1 /= 31 && (rt1 == rn1 || rt2 == rn1) = Left "peephole: pair transfer overlaps base"
  | otherwise = Right (rt1, rt2, rn1, off1)

-- | Fuse two adjacent @STR@ words into one @STP@. Refuses non-@STR@
-- words and every shape listed in 'checkPair'.
fuseStpPair :: Word32 -> Word32 -> Either String Word32
fuseStpPair w1 w2 = do
  p1 <- splitStr w1
  p2 <- splitStr w2
  (rt1, rt2, rn, off) <- checkPair p1 p2
  encStpOff64Checked rt1 rt2 rn off

-- | Fuse two adjacent @LDR@ words into one @LDP@. Refuses non-@LDR@
-- words and every shape listed in 'checkPair'.
fuseLdpPair :: Word32 -> Word32 -> Either String Word32
fuseLdpPair w1 w2 = do
  p1 <- splitLdr w1
  p2 <- splitLdr w2
  (rt1, rt2, rn, off) <- checkPair p1 p2
  encLdpOff64Checked rt1 rt2 rn off

-- | One left-to-right peephole pass over straight-line (fixup-free)
-- words: drop redundant moves, fuse zero-compare branches, fuse
-- spill\/reload pairs. Idempotent: fused words match no rule input.
-- Callers must apply it before recording branch fixups (the backend
-- wires each rule through its per-site constructor instead; see the
-- Note above).
peepholeWords :: [Word32] -> [Word32]
peepholeWords [] = []
peepholeWords [w] = dropNopMoves [w]
peepholeWords (w1 : w2 : ws) =
  case fuseCmpZeroBranch w1 w2 of
    Right fused -> fused : peepholeWords ws
    Left _ ->
      case fuseStpPair w1 w2 of
        Right fused -> fused : peepholeWords ws
        Left _ ->
          case fuseLdpPair w1 w2 of
            Right fused -> fused : peepholeWords ws
            Left _
              | isNopMove w1 -> peepholeWords (w2 : ws)
              | otherwise -> w1 : peepholeWords (w2 : ws)

-- Note [B3 AArch64 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The instruction/reloc lowerings in this slice run on hot straight-line
-- word runs (spill fills, tag dispatches, table bases). The pre-B3 shape
-- re-walked those runs once per rule and once more per length query:
-- @dropNopMoves@ then @peepholeWords@ then @length@\/@length@ inside
-- 'peepholeSavings' (three traversals plus an allocated output list just
-- to count saved words). B3 fuses the counting leg into the same
-- single left-to-right decision pass: 'peepholeSavings' replays exactly
-- the 'peepholeWords' decision tree (same predicates, same order) while
-- carrying only an @Int@ accumulator, so the savings query is O(N) time
-- with O(1) extra space and stays bit-identical by construction (it
-- shares every predicate with the emitting pass). The same
-- difference-list \/ strict-accumulator discipline applies across the
-- slice: no @++@-in-a-loop, no @elem@ over a growing list, no @length@
-- of an about-to-be-consumed list. Every fused pass below names the
-- original multi-pass shape it replaces so the triad can pin agreement.

-- | Words saved by 'peepholeWords' (never negative). Single fused
-- left-to-right pass: replays the 'peepholeWords' decision tree with an
-- @Int@ accumulator instead of allocating the rewritten list, so this
-- is O(N) time and O(1) space rather than a second full rewrite plus
-- two @length@ traversals.
peepholeSavings :: [Word32] -> Int
peepholeSavings = go 0
  where
    go :: Int -> [Word32] -> Int
    go acc [] = acc
    go acc [w] = if isNopMove w then acc + 1 else acc
    go acc (w1 : rest@(w2 : ws)) =
      case fuseCmpZeroBranch w1 w2 of
        Right _ -> go (acc + 1) ws
        Left _ ->
          case fuseStpPair w1 w2 of
            Right _ -> go (acc + 1) ws
            Left _ ->
              case fuseLdpPair w1 w2 of
                Right _ -> go (acc + 1) ws
                Left _
                  | isNopMove w1 -> go (acc + 1) rest
                  | otherwise -> go acc rest

-- | Re-derive @(Rt1, Rt2, Rn, offset)@ from an @STP@ (signed offset)
-- word per the ARM ARM field layout. Refuses non-@STP@ words.
decodeStpOff :: Word32 -> Either String (Word8, Word8, Word8, Int)
decodeStpOff w
  | w .&. 0xFFC00000 /= 0xA9000000 = Left "peephole: not an STP (signed offset) word"
  | otherwise = Right (rt1, rt2, rn, off)
  where
    rt1 = fromIntegral (w .&. 0x1F) :: Word8
    rt2 = fromIntegral ((w `shiftR` 10) .&. 0x1F) :: Word8
    rn = fromIntegral ((w `shiftR` 5) .&. 0x1F) :: Word8
    raw = fromIntegral ((w `shiftR` 15) .&. 0x7F) :: Int
    off = (if raw >= 64 then raw - 128 else raw) * 8

-- | Re-derive @(Rt1, Rt2, Rn, offset)@ from an @LDP@ (signed offset)
-- word. Refuses non-@LDP@ words.
decodeLdpOff :: Word32 -> Either String (Word8, Word8, Word8, Int)
decodeLdpOff w
  | w .&. 0xFFC00000 /= 0xA9400000 = Left "peephole: not an LDP (signed offset) word"
  | otherwise = Right (rt1, rt2, rn, off)
  where
    rt1 = fromIntegral (w .&. 0x1F) :: Word8
    rt2 = fromIntegral ((w `shiftR` 10) .&. 0x1F) :: Word8
    rn = fromIntegral ((w `shiftR` 5) .&. 0x1F) :: Word8
    raw = fromIntegral ((w `shiftR` 15) .&. 0x7F) :: Int
    off = (if raw >= 64 then raw - 128 else raw) * 8
