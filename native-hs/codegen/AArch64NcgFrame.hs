-- SPDX-License-Identifier: Apache-2.0
-- | AAPCS64 frame prologues\/epilogues, pointer authentication and NEON
-- vector encoders for the direct native code generator.
--
-- Covers the canonical callee frame shape (Darwin macOS and Linux ELF64
-- share AAPCS64, so one layout serves both object formats), the
-- @STP@\/@LDP@ (X and D) save\/restore forms, @SUB@\/@ADD @SP@ adjustments,
-- @PACIASP@\/@PACIBSP@\/@AUTIASP@\/@AUTIBSP@ signing, and the 128-bit NEON
-- lane operations the NCG emits for vectorised loops (@FADD@, integer
-- @ADD@, @DUP@ from GPRs, single-register @LD1@\/@ST1@).
--
-- Every encoder is total-and-checked: non-16-byte frame sizes, out-of-range
-- or misaligned pair offsets, illegal arrangement specifiers, and
-- wrong-class @DUP@ sources all fail closed with a @Left@ reason, so a bad
-- layout can never silently emit a corrupt prologue. Field layouts are
-- re-derived from the ARM ARM and pinned against the Apple toolchain
-- (@clang -arch arm64@ + @objdump@\/@otool@) rather than copied from any
-- existing emitter, so this module stays an independent differential
-- oracle for the linker.
--
-- See Note [AArch64 NCG frame layout].
module AArch64NcgFrame
  ( -- * Frame sizes and SP alignment
    frameAlignBytes
  , maxFrameBytes
  , maxCompactFrame
  , checkSpOffset16
  , checkFrameBytes
  , planFrameBytes
    -- * Callee-saved sets
  , checkGpPair
  , checkDpPair
  , checkAscending
    -- * Checked pair encoders (X registers)
  , encStpX
  , encStpXPre
  , encStpXPost
  , encLdpX
  , encLdpXPre
  , encLdpXPost
    -- * Checked pair encoders (D registers)
  , encStpD
  , encStpDPre
  , encStpDPost
  , encLdpD
  , encLdpDPre
  , encLdpDPost
    -- * SP adjustment and FP setup
  , encSubSp
  , encAddSp
  , encMovFpSp
    -- * Pointer authentication (hints, no operands)
  , pacIasp
  , pacIbsp
  , autIasp
  , autIbsp
    -- * NEON arrangements
  , VecArr (..)
  , vecArrQ
  , vecArrEsz
  , checkFaddArr
  , checkAddArr
  , checkDupArr
  , checkDupSource
    -- * NEON encoders
  , encFaddVec
  , encAddVec
  , encDupGpr
  , encLd1
  , encSt1
    -- * Frame descriptors and emission
  , FrameDesc (..)
  , checkFrameDesc
  , emitPrologue
  , emitEpilogue
  , prologueLength
  , frameCfaSaves
  ) where

import Data.Bits ((.&.), (.|.), shiftL)
import Data.Word (Word8, Word32)

-- Note [AArch64 NCG frame layout]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The NCG emits exactly two canonical frame shapes. Both keep the frame
-- pointer (@x29@) ABI-conformant (CFA = @x29 + frameBytes@) and both keep
-- every @SP@ value 16-byte aligned at all times:
--
-- * Compact (16 <= N <= 504 bytes): @STP x29, x30, [SP, #-N]!@ allocates
--   the whole frame in one instruction; @FP@\/@LR@ live at @[SP, #0]@,
--   callee-saved pairs ascend from offset 16, locals fill the remainder.
--   CFA = @x29 + N@.
-- * Large (N > 504 bytes): @STP x29, x30, [SP, #-S]!@ saves @FP@\/@LR@
--   and reserves the @S = 16*(1+nGp+nDp)@-byte save chunk (which always
--   fits the pre-index range); @MOV x29, SP@ anchors the frame pointer;
--   callee-saved pairs ascend from offset 16 exactly as in the compact
--   shape; @SUB SP, SP, #(N-S)@ allocates the locals below. CFA =
--   @x29 + S@; every pair offset stays inside -512..504.
--
-- In both shapes @MOV x29, SP@ follows the allocation, @PACIASP@ (when
-- signing) precedes it, and the epilogue mirrors the prologue with a
-- trailing @AUTIASP@ and @RET x30@ (the large epilogue restores @SP@ with
-- @ADD@ before the post-indexed @LDP@, since @(N-S)@ can exceed the pair
-- range). 'checkFrameDesc' pins the shape invariants;
-- 'emitPrologue'\/'emitEpilogue' render the word sequences;
-- 'frameCfaSaves' renders the same layout as CFA-relative offsets for the
-- unwinder, so prologue and CFI can never disagree about where a register
-- was saved.

-- ------------------------------------------------------------ sizes

-- | AAPCS64 frame granularity: every frame and every @SP@ adjustment is a
-- multiple of 16 bytes.
frameAlignBytes :: Int
frameAlignBytes = 16

-- | Largest frame the @SUB@\/@ADD SP, SP, #N@ encoder can express:
-- @4095 @@ LSL #12@.
maxFrameBytes :: Word32
maxFrameBytes = 4095 * 4096

-- | Largest frame the compact @STP x29, x30, [SP, #-N]!@ shape covers:
-- the pre-indexed pair offset spans -512..504 bytes.
maxCompactFrame :: Int
maxCompactFrame = 504

-- | Fail unless the offset keeps @SP@ 16-byte aligned.
checkSpOffset16 :: Int -> Either String Int
checkSpOffset16 off =
  if off `mod` 16 == 0
    then Right off
    else Left "frame: SP offset is not a multiple of 16"

-- | Fail unless @N@ is a well-formed frame size (at least one 16-byte
-- slot, 16-aligned, expressible by the @SUB@\/@ADD@ encoder).
checkFrameBytes :: Word32 -> Either String Word32
checkFrameBytes n =
  if n < 16
    then Left "frame: frame size below one 16-byte slot"
    else
      if n `mod` 16 /= 0
        then Left "frame: frame size is not a multiple of 16"
        else
          if n > maxFrameBytes
            then Left "frame: frame size exceeds SUB/ADD range"
            else Right n

-- | Total frame for a callee: one 16-byte @FP@\/@LR@ slot, one slot per
-- callee-saved pair, plus @localBytes@ rounded up to 16.
--
-- Note [W292 overflow-safe frame planning]
-- The pre-W292 shape computed the total in machine 'Int' and narrowed
-- with 'fromIntegral' to 'Word32' before range-checking, so counts near
-- @2^60@ pairs (or near-'Word32'-max locals plus any pair) wrapped
-- modulo the machine word and planned as a tiny valid frame
-- (@planFrameBytes (2^60) 0 0 == Right 16@ pre-fix): a fail-open on
-- attacker-sized counts. The total is now formed in 'Integer' (pair
-- counts are non-negative here, locals are a 'Word32', so the exact sum
-- is well-defined) and range-checked against 'maxFrameBytes' before
-- narrowing, so every oversized plan fails closed with the same
-- exceeds-range refusal 'checkFrameBytes' already used. Plans that fit
-- are bit-identical to the old computation.
planFrameBytes :: Int -> Int -> Word32 -> Either String Word32
planFrameBytes nGpPairs nDpPairs localBytes =
  if nGpPairs < 0 || nDpPairs < 0
    then Left "frame: negative pair count"
    else
      let need :: Integer
          need =
            16 * (1 + fromIntegral nGpPairs + fromIntegral nDpPairs)
              + align16 (fromIntegral localBytes)
       in if need > fromIntegral maxFrameBytes
            then Left "frame: frame size exceeds SUB/ADD range"
            else checkFrameBytes (fromIntegral need)
  where
    align16 :: Integer -> Integer
    align16 l = 16 * ((l + 15) `div` 16)

-- ------------------------------------------------------------ register sets

-- | Fail unless @(a, b)@ is an ascending callee-saved X pair (@x19@--@x28@).
checkGpPair :: Word8 -> Word8 -> Either String ()
checkGpPair a b =
  if a < 19 || b > 28
    then Left "frame: X pair outside x19..x28"
    else
      if a >= b
        then Left "frame: X pair is not strictly ascending"
        else Right ()

-- | Fail unless @(a, b)@ is an ascending callee-saved D pair (@d8@--@d15@).
checkDpPair :: Word8 -> Word8 -> Either String ()
checkDpPair a b =
  if a < 8 || b > 15
    then Left "frame: D pair outside d8..d15"
    else
      if a >= b
        then Left "frame: D pair is not strictly ascending"
        else Right ()

-- | Fail unless the register list is strictly ascending (used on the
-- flattened pair lists so pairs are ordered and disjoint).
checkAscending :: [Word8] -> Either String ()
checkAscending regs =
  case regs of
    [] -> Right ()
    [_] -> Right ()
    (a : b : rest) ->
      if a < b
        then checkAscending (b : rest)
        else Left "frame: callee-saved regs are not strictly ascending"

-- Note [B3 AArch64 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The frame lowering used to walk the callee-saved pair lists once per
-- query: @flattenPairs@ built an intermediate register list, then
-- 'checkAscending' walked it; @slotSaves@ built an intermediate
-- @(reg, reg, offset)@ tuple list that @renderSaves@ walked again and
-- @renderRestores@ walked a third time after @reverse@; the emitters
-- chained left-nested @(++)@ over the chunks and called @length@ once
-- per chunk. B3 fuses each lowering into a single strict traversal:
-- 'checkPairsAsc' checks pair order directly on the pair lists (no
-- flattened intermediate), 'renderSavesFrom' renders ascending slots in
-- one recursion (no tuple list), 'renderRestoresFrom' renders
-- descending slots in one recursion (no @reverse@, no tuple list;
-- errors surface in the same descending-offset order as the old
-- @mapM ... . reverse@), and the emitters count each pair list once
-- and concatenate chunks once. All offsets, words, and refusal reasons
-- are unchanged.
--
-- See Note [B3 AArch64 NCG Perf] in AArch64NcgPeephole for the
-- slice-wide single-pass discipline.

-- | Strict pair count in one traversal (replaces repeated @length@ over
-- the same pair list).
countPairs :: [(Word8, Word8)] -> Int
countPairs = go 0
  where
    go :: Int -> [(Word8, Word8)] -> Int
    go acc [] = acc
    go acc (_ : rest) = go (acc + 1) rest

-- | Fail unless pair lists are ordered and disjoint, checked directly
-- on the pairs (no flattened intermediate): each pair must ascend and
-- each pair must start above the previous pair's end. Reports the same
-- refusal as 'checkAscending' over the flattened list.
checkPairsAsc :: [(Word8, Word8)] -> Either String ()
checkPairsAsc = go Nothing
  where
    go :: Maybe Word8 -> [(Word8, Word8)] -> Either String ()
    go _ [] = Right ()
    go prev ((a, b) : rest) =
      case prev of
        Nothing ->
          if a < b
            then go (Just b) rest
            else Left "frame: callee-saved regs are not strictly ascending"
        Just p ->
          if p < a && a < b
            then go (Just b) rest
            else Left "frame: callee-saved regs are not strictly ascending"

-- ------------------------------------------------------------ pair encoders

-- | A 5-bit register field; anything wider cannot occur in an encoding.
checkReg5 :: String -> Word8 -> Either String Word32
checkReg5 what r =
  if r > 31
    then Left (what ++ ": register out of range")
    else Right (fromIntegral r)

-- | Signed-offset pair immediate: @off@ must be a multiple of 8 in
-- -512..504 (scaled @imm7@ in -64..63).
checkPairOff :: String -> Int -> Either String Word32
checkPairOff what off =
  if off `mod` 8 /= 0
    then Left (what ++ ": pair offset is not a multiple of 8")
    else
      if off < -512 || off > 504
        then Left (what ++ ": pair offset out of range (-512..504)")
        else Right (fromIntegral (off `div` 8) .&. 0x7F)

-- | @STP Xt1, Xt2, [Xn, #off]@ (signed-offset, 64-bit).
encStpX :: Word8 -> Word8 -> Word8 -> Int -> Either String Word32
encStpX rt1 rt2 rn off = do
  t1 <- checkReg5 "STP" rt1
  t2 <- checkReg5 "STP" rt2
  n <- checkReg5 "STP" rn
  imm <- checkPairOff "STP" off
  Right (0xA9000000 .|. (imm `shiftL` 15) .|. (t2 `shiftL` 10) .|. (n `shiftL` 5) .|. t1)

-- | @STP Xt1, Xt2, [Xn, #off]!@ (pre-indexed, 64-bit).
encStpXPre :: Word8 -> Word8 -> Word8 -> Int -> Either String Word32
encStpXPre rt1 rt2 rn off = do
  t1 <- checkReg5 "STP!" rt1
  t2 <- checkReg5 "STP!" rt2
  n <- checkReg5 "STP!" rn
  imm <- checkPairOff "STP!" off
  Right (0xA9800000 .|. (imm `shiftL` 15) .|. (t2 `shiftL` 10) .|. (n `shiftL` 5) .|. t1)

-- | @STP Xt1, Xt2, [Xn], #off@ (post-indexed, 64-bit).
encStpXPost :: Word8 -> Word8 -> Word8 -> Int -> Either String Word32
encStpXPost rt1 rt2 rn off = do
  t1 <- checkReg5 "STP]" rt1
  t2 <- checkReg5 "STP]" rt2
  n <- checkReg5 "STP]" rn
  imm <- checkPairOff "STP]" off
  Right (0xA8800000 .|. (imm `shiftL` 15) .|. (t2 `shiftL` 10) .|. (n `shiftL` 5) .|. t1)

-- | @LDP Xt1, Xt2, [Xn, #off]@ (signed-offset, 64-bit).
encLdpX :: Word8 -> Word8 -> Word8 -> Int -> Either String Word32
encLdpX rt1 rt2 rn off = do
  t1 <- checkReg5 "LDP" rt1
  t2 <- checkReg5 "LDP" rt2
  n <- checkReg5 "LDP" rn
  imm <- checkPairOff "LDP" off
  Right (0xA9400000 .|. (imm `shiftL` 15) .|. (t2 `shiftL` 10) .|. (n `shiftL` 5) .|. t1)

-- | @LDP Xt1, Xt2, [Xn, #off]!@ (pre-indexed, 64-bit).
encLdpXPre :: Word8 -> Word8 -> Word8 -> Int -> Either String Word32
encLdpXPre rt1 rt2 rn off = do
  t1 <- checkReg5 "LDP!" rt1
  t2 <- checkReg5 "LDP!" rt2
  n <- checkReg5 "LDP!" rn
  imm <- checkPairOff "LDP!" off
  Right (0xA9C00000 .|. (imm `shiftL` 15) .|. (t2 `shiftL` 10) .|. (n `shiftL` 5) .|. t1)

-- | @LDP Xt1, Xt2, [Xn], #off@ (post-indexed, 64-bit).
encLdpXPost :: Word8 -> Word8 -> Word8 -> Int -> Either String Word32
encLdpXPost rt1 rt2 rn off = do
  t1 <- checkReg5 "LDP]" rt1
  t2 <- checkReg5 "LDP]" rt2
  n <- checkReg5 "LDP]" rn
  imm <- checkPairOff "LDP]" off
  Right (0xA8C00000 .|. (imm `shiftL` 15) .|. (t2 `shiftL` 10) .|. (n `shiftL` 5) .|. t1)

-- | @STP Dt1, Dt2, [Xn, #off]@ (signed-offset, SIMD&FP).
encStpD :: Word8 -> Word8 -> Word8 -> Int -> Either String Word32
encStpD rt1 rt2 rn off = do
  t1 <- checkReg5 "STP.D" rt1
  t2 <- checkReg5 "STP.D" rt2
  n <- checkReg5 "STP.D" rn
  imm <- checkPairOff "STP.D" off
  Right (0x6D000000 .|. (imm `shiftL` 15) .|. (t2 `shiftL` 10) .|. (n `shiftL` 5) .|. t1)

-- | @STP Dt1, Dt2, [Xn, #off]!@ (pre-indexed, SIMD&FP).
encStpDPre :: Word8 -> Word8 -> Word8 -> Int -> Either String Word32
encStpDPre rt1 rt2 rn off = do
  t1 <- checkReg5 "STP.D!" rt1
  t2 <- checkReg5 "STP.D!" rt2
  n <- checkReg5 "STP.D!" rn
  imm <- checkPairOff "STP.D!" off
  Right (0x6D800000 .|. (imm `shiftL` 15) .|. (t2 `shiftL` 10) .|. (n `shiftL` 5) .|. t1)

-- | @STP Dt1, Dt2, [Xn], #off@ (post-indexed, SIMD&FP).
encStpDPost :: Word8 -> Word8 -> Word8 -> Int -> Either String Word32
encStpDPost rt1 rt2 rn off = do
  t1 <- checkReg5 "STP.D]" rt1
  t2 <- checkReg5 "STP.D]" rt2
  n <- checkReg5 "STP.D]" rn
  imm <- checkPairOff "STP.D]" off
  Right (0x6C800000 .|. (imm `shiftL` 15) .|. (t2 `shiftL` 10) .|. (n `shiftL` 5) .|. t1)

-- | @LDP Dt1, Dt2, [Xn, #off]@ (signed-offset, SIMD&FP).
encLdpD :: Word8 -> Word8 -> Word8 -> Int -> Either String Word32
encLdpD rt1 rt2 rn off = do
  t1 <- checkReg5 "LDP.D" rt1
  t2 <- checkReg5 "LDP.D" rt2
  n <- checkReg5 "LDP.D" rn
  imm <- checkPairOff "LDP.D" off
  Right (0x6D400000 .|. (imm `shiftL` 15) .|. (t2 `shiftL` 10) .|. (n `shiftL` 5) .|. t1)

-- | @LDP Dt1, Dt2, [Xn, #off]!@ (pre-indexed, SIMD&FP).
encLdpDPre :: Word8 -> Word8 -> Word8 -> Int -> Either String Word32
encLdpDPre rt1 rt2 rn off = do
  t1 <- checkReg5 "LDP.D!" rt1
  t2 <- checkReg5 "LDP.D!" rt2
  n <- checkReg5 "LDP.D!" rn
  imm <- checkPairOff "LDP.D!" off
  Right (0x6DC00000 .|. (imm `shiftL` 15) .|. (t2 `shiftL` 10) .|. (n `shiftL` 5) .|. t1)

-- | @LDP Dt1, Dt2, [Xn], #off@ (post-indexed, SIMD&FP).
encLdpDPost :: Word8 -> Word8 -> Word8 -> Int -> Either String Word32
encLdpDPost rt1 rt2 rn off = do
  t1 <- checkReg5 "LDP.D]" rt1
  t2 <- checkReg5 "LDP.D]" rt2
  n <- checkReg5 "LDP.D]" rn
  imm <- checkPairOff "LDP.D]" off
  Right (0x6CC00000 .|. (imm `shiftL` 15) .|. (t2 `shiftL` 10) .|. (n `shiftL` 5) .|. t1)

-- ------------------------------------------------------------ SP and PAC

-- | @SUB SP, SP, #N@: @N@ must be a positive multiple of 16; values above
-- 4095 use @LSL #12@ and must be multiples of 4096.
encSubSp :: Word32 -> Either String Word32
encSubSp n = encSpAdj 0xD1000000 "SUB SP" n

-- | @ADD SP, SP, #N@: same range rules as 'encSubSp'.
encAddSp :: Word32 -> Either String Word32
encAddSp n = encSpAdj 0x91000000 "ADD SP" n

-- | Shared @SUB@\/@ADD SP, SP, #N@ encoder.
encSpAdj :: Word32 -> String -> Word32 -> Either String Word32
encSpAdj base what n =
  if n == 0
    then Left (what ++ ": zero adjustment is not a frame operation")
    else
      if n `mod` 16 /= 0
        then Left (what ++ ": adjustment is not a multiple of 16")
        else
          if n <= 4095
            then Right (base .|. (n `shiftL` 10) .|. 0x3FF)
            else
              if n `mod` 4096 /= 0 || n `div` 4096 > 4095
                then Left (what ++ ": adjustment exceeds SUB/ADD range")
                else Right (base .|. (1 `shiftL` 22) .|. ((n `div` 4096) `shiftL` 10) .|. 0x3FF)

-- | @MOV x29, SP@ (@ADD X29, SP, #0@).
encMovFpSp :: Word32
encMovFpSp = 0x910003FD

-- | @PACIASP@ (@HINT #25@): sign @LR@ with the A key, @SP@ modifier.
pacIasp :: Word32
pacIasp = 0xD503233F

-- | @PACIBSP@ (@HINT #27@): sign @LR@ with the B key, @SP@ modifier.
pacIbsp :: Word32
pacIbsp = 0xD503237F

-- | @AUTIASP@ (@HINT #29@): authenticate @LR@ with the A key.
autIasp :: Word32
autIasp = 0xD50323BF

-- | @AUTIBSP@ (@HINT #31@): authenticate @LR@ with the B key.
autIbsp :: Word32
autIbsp = 0xD50323FF

-- ------------------------------------------------------------ NEON

-- | 128-bit vector arrangement specifier.
data VecArr
  = Arr8B
  | Arr16B
  | Arr4H
  | Arr8H
  | Arr2S
  | Arr4S
  | Arr1D
  | Arr2D
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | @Q@ bit: 0 for 64-bit (@8B@\/@4H@\/@2S@\/@1D@), 1 for 128-bit forms.
vecArrQ :: VecArr -> Word32
vecArrQ arr =
  case arr of
    Arr8B -> 0
    Arr4H -> 0
    Arr2S -> 0
    Arr1D -> 0
    Arr16B -> 1
    Arr8H -> 1
    Arr4S -> 1
    Arr2D -> 1

-- | Element-size code: B=0, H=1, S=2, D=3.
vecArrEsz :: VecArr -> Word32
vecArrEsz arr =
  case arr of
    Arr8B -> 0
    Arr16B -> 0
    Arr4H -> 1
    Arr8H -> 1
    Arr2S -> 2
    Arr4S -> 2
    Arr1D -> 3
    Arr2D -> 3

-- | Floating-point @FADD@ only supports @.2S@\/@.4S@ (@sz@=0) and @.2D@
-- (@sz@=1); every other arrangement (including @.1D@, which is the scalar
-- form, and all integer lanes) is refused.
checkFaddArr :: VecArr -> Either String Word32
checkFaddArr arr =
  case arr of
    Arr2S -> Right 0
    Arr4S -> Right 0
    Arr2D -> Right 1
    Arr8B -> Left "FADD: integer arrangement is not a floating-point form"
    Arr16B -> Left "FADD: integer arrangement is not a floating-point form"
    Arr4H -> Left "FADD: half-precision needs FEAT_FP16, not emitted by the NCG"
    Arr8H -> Left "FADD: half-precision needs FEAT_FP16, not emitted by the NCG"
    Arr1D -> Left "FADD: .1D is the scalar form, not the vector form"

-- | Integer @ADD@ supports every arrangement except @.1D@ (the assembler
-- rejects @ADD v.1D@; there is no 1-lane integer add).
checkAddArr :: VecArr -> Either String ()
checkAddArr arr =
  case arr of
    Arr1D -> Left "ADD: .1D is not a valid integer vector arrangement"
    Arr8B -> Right ()
    Arr16B -> Right ()
    Arr4H -> Right ()
    Arr8H -> Right ()
    Arr2S -> Right ()
    Arr4S -> Right ()
    Arr2D -> Right ()

-- | General @DUP@ supports every arrangement except @.1D@ (rejected by the
-- assembler), with the source-class rule in 'checkDupSource'.
checkDupArr :: VecArr -> Either String ()
checkDupArr arr =
  case arr of
    Arr1D -> Left "DUP: .1D is not a valid general-DUP arrangement"
    Arr8B -> Right ()
    Arr16B -> Right ()
    Arr4H -> Right ()
    Arr8H -> Right ()
    Arr2S -> Right ()
    Arr4S -> Right ()
    Arr2D -> Right ()

-- | @DUP@ source class: 8\/16\/32-bit lanes broadcast a @W@ register
-- (@isX@ must be @False@), 64-bit lanes broadcast an @X@ register
-- (@isX@ must be @True@). @WZR@\/@XZR@ (31) are accepted as sources.
checkDupSource :: VecArr -> Bool -> Either String ()
checkDupSource arr isX =
  case (vecArrEsz arr == 3, isX) of
    (True, True) -> Right ()
    (False, False) -> Right ()
    (True, False) -> Left "DUP: 64-bit lanes need an X source register"
    (False, True) -> Left "DUP: 8/16/32-bit lanes need a W source register"

-- | @FADD Vd.T, Vn.T, Vm.T@ (vector, floating-point).
encFaddVec :: VecArr -> Word8 -> Word8 -> Word8 -> Either String Word32
encFaddVec arr vd vn vm = do
  sz <- checkFaddArr arr
  d <- checkReg5 "FADD" vd
  n <- checkReg5 "FADD" vn
  m <- checkReg5 "FADD" vm
  Right
    ( (vecArrQ arr `shiftL` 30)
        .|. (0x0E `shiftL` 24)
        .|. (sz `shiftL` 22)
        .|. (1 `shiftL` 21)
        .|. (m `shiftL` 16)
        .|. (0x35 `shiftL` 10)
        .|. (n `shiftL` 5)
        .|. d
    )

-- | @ADD Vd.T, Vn.T, Vm.T@ (vector, integer).
encAddVec :: VecArr -> Word8 -> Word8 -> Word8 -> Either String Word32
encAddVec arr vd vn vm = do
  checkAddArr arr
  d <- checkReg5 "ADD" vd
  n <- checkReg5 "ADD" vn
  m <- checkReg5 "ADD" vm
  Right
    ( (vecArrQ arr `shiftL` 30)
        .|. (0x0E `shiftL` 24)
        .|. (vecArrEsz arr `shiftL` 22)
        .|. (1 `shiftL` 21)
        .|. (m `shiftL` 16)
        .|. (0x21 `shiftL` 10)
        .|. (n `shiftL` 5)
        .|. d
    )

-- | @DUP Vd.T, Rn@: broadcast a GPR lane; @isX@ selects the @X@\/@W@
-- source class per 'checkDupSource'.
-- | @DUP@ lane-select immediate for an arrangement: B=1, H=2, S=4, D=8.
-- Total over all arrangements, so no case can fall through.
dupImm5 :: VecArr -> Word32
dupImm5 arr =
  case arr of
    Arr8B -> 1
    Arr16B -> 1
    Arr4H -> 2
    Arr8H -> 2
    Arr2S -> 4
    Arr4S -> 4
    Arr1D -> 8
    Arr2D -> 8

encDupGpr :: VecArr -> Word8 -> Word8 -> Bool -> Either String Word32
encDupGpr arr vd rn isX = do
  checkDupArr arr
  checkDupSource arr isX
  d <- checkReg5 "DUP" vd
  n <- checkReg5 "DUP" rn
  let imm5 = dupImm5 arr
  Right
    ( (vecArrQ arr `shiftL` 30)
        .|. (0x0E `shiftL` 24)
        .|. (imm5 `shiftL` 16)
        .|. (0x03 `shiftL` 10)
        .|. (n `shiftL` 5)
        .|. d
    )

-- | @LD1 {Vt.T}, [Xn]@ (single register, no offset). The base may be @SP@
-- (31); @XZR@ has no addressing meaning here and the assembler rejects it,
-- but it shares the @SP@ encoding, so @SP@ callers must pass 31 knowingly.
encLd1 :: VecArr -> Word8 -> Word8 -> Either String Word32
encLd1 arr vt xn = do
  t <- checkReg5 "LD1" vt
  n <- checkReg5 "LD1" xn
  Right
    ( (vecArrQ arr `shiftL` 30)
        .|. 0x0C400000
        .|. (vecArrEsz arr `shiftL` 10)
        .|. (0x07 `shiftL` 12)
        .|. (n `shiftL` 5)
        .|. t
    )

-- | @ST1 {Vt.T}, [Xn]@ (single register, no offset); base rules as 'encLd1'.
encSt1 :: VecArr -> Word8 -> Word8 -> Either String Word32
encSt1 arr vt xn = do
  t <- checkReg5 "ST1" vt
  n <- checkReg5 "ST1" xn
  Right
    ( (vecArrQ arr `shiftL` 30)
        .|. 0x0C000000
        .|. (vecArrEsz arr `shiftL` 10)
        .|. (0x07 `shiftL` 12)
        .|. (n `shiftL` 5)
        .|. t
    )

-- ------------------------------------------------------------ descriptors

-- | A callee frame: total size, ascending callee-saved pairs, and whether
-- @LR@ is signed with @PACIASP@\/authenticated with @AUTIASP@.
data FrameDesc = FrameDesc
  { fdFrameBytes :: Word32
  , fdGpPairs :: [(Word8, Word8)]
  , fdDpPairs :: [(Word8, Word8)]
  , fdSign :: Bool
  }
  deriving (Eq, Show)

-- | Fail unless a large frame's locals chunk (@frameBytes - saveChunk@)
-- is encodable by the @SUB@\/@ADD SP, SP, #N@ adjustment the large
-- prologue\/epilogue emit (see Note [W292 descriptor\/emitter agreement]
-- below). Compact frames need no adjustment and always pass.
checkLargeLocals :: FrameDesc -> Int -> Either String ()
checkLargeLocals fd need
  | fromIntegral (fdFrameBytes fd) <= maxCompactFrame = Right ()
  | otherwise =
      case encSubSp (fdFrameBytes fd - fromIntegral need) of
        Right _ -> Right ()
        Left _ -> Left "frame: locals size is not encodable by SUB/ADD SP"

-- Note [W292 descriptor\/emitter agreement]
-- 'checkFrameDesc' used to admit every large frame whose save chunk
-- fit the pre-index range, including frames whose locals chunk
-- (@frameBytes - saveChunk@, e.g. 4112 bytes) no @SUB@\/@ADD SP@
-- encoding can express: a 4128-byte pair-free descriptor checked
-- @Right ()@ pre-fix while 'emitPrologue' refused it. The checker now
-- reuses 'encSubSp' itself (the exact predicate the emitter applies)
-- so descriptor acceptance and emission agree by construction: every
-- admitted descriptor emits, and every refusal names the descriptor
-- invariant that failed rather than surfacing mid-emission.
--
-- See Note [W292 descriptor\/emitter agreement] from 'emitPrologue'.
--
-- | Fail unless the descriptor is well-formed: a well-formed size,
-- in-range ascending pairs, every save slot inside the frame, and (for
-- large frames) an encodable locals chunk.
checkFrameDesc :: FrameDesc -> Either String ()
checkFrameDesc fd = do
  _ <- checkFrameBytes (fdFrameBytes fd)
  mapM_ (uncurry checkGpPair) (fdGpPairs fd)
  mapM_ (uncurry checkDpPair) (fdDpPairs fd)
  checkPairsAsc (fdGpPairs fd)
  checkPairsAsc (fdDpPairs fd)
  let need = 16 * (1 + countPairs (fdGpPairs fd) + countPairs (fdDpPairs fd))
  if fromIntegral (fdFrameBytes fd) >= need
    then
      if need > maxCompactFrame
        then Left "frame: save chunk exceeds pre-index range"
        else checkLargeLocals fd need
    else Left "frame: frame too small for its callee-saved pairs"

-- | Fused ascending render directly from pair lists: one strict
-- traversal, no intermediate @(reg, reg, offset)@ tuple list. Same
-- words and same first-failure order as
-- @renderSaves enc (slotSaves pairs base)@.
renderSavesFrom
  :: (Word8 -> Word8 -> Word8 -> Int -> Either String Word32)
  -> [(Word8, Word8)]
  -> Int
  -> Either String [Word32]
renderSavesFrom enc pairs base = go base pairs
  where
    go :: Int -> [(Word8, Word8)] -> Either String [Word32]
    go _ [] = Right []
    go off ((a, b) : rest) = do
      w <- enc a b 31 off
      more <- go (off + 16) rest
      Right (w : more)

-- | Fused descending render directly from pair lists: one traversal,
-- no @reverse@ and no tuple list. The recursion reaches the last pair
-- first and extends a difference list on the way out, so both the word
-- order and the first-failure order match the old
-- @mapM ... . reverse . slotSaves@ exactly (descending offsets).
renderRestoresFrom
  :: (Word8 -> Word8 -> Word8 -> Int -> Either String Word32)
  -> [(Word8, Word8)]
  -> Int
  -> Either String [Word32]
renderRestoresFrom enc pairs base = do
  emit <- go 0 pairs
  Right (emit [])
  where
    go :: Int -> [(Word8, Word8)] -> Either String ([Word32] -> [Word32])
    go _ [] = Right id
    go i ((a, b) : rest) = do
      more <- go (i + 1) rest
      w <- enc a b 31 (base + 16 * i)
      Right (more . (w :))

-- | Emit the canonical prologue word sequence for a descriptor.
emitPrologue :: FrameDesc -> Either String [Word32]
emitPrologue fd = do
  checkFrameDesc fd
  let n = fromIntegral (fdFrameBytes fd) :: Int
      nGp = countPairs (fdGpPairs fd)
      nDp = countPairs (fdDpPairs fd)
      sign = if fdSign fd then [pacIasp] else []
  if n <= maxCompactFrame
    then do
      pre <- encStpXPre 29 30 31 (negate n)
      gp <- renderSavesFrom encStpX (fdGpPairs fd) 16
      dp <- renderSavesFrom encStpD (fdDpPairs fd) (16 + 16 * nGp)
      Right (concat [sign, [pre, encMovFpSp], gp, dp])
    else do
      let s = 16 * (1 + nGp + nDp)
      pre <- encStpXPre 29 30 31 (negate s)
      gp <- renderSavesFrom encStpX (fdGpPairs fd) 16
      dp <- renderSavesFrom encStpD (fdDpPairs fd) (16 + 16 * nGp)
      sub <- encSubSp (fromIntegral (n - s))
      Right (concat [sign, [pre, encMovFpSp], gp, dp, [sub]])

-- | Emit the canonical epilogue word sequence (mirror of 'emitPrologue'
-- with a trailing @RET x30@).
emitEpilogue :: FrameDesc -> Either String [Word32]
emitEpilogue fd = do
  checkFrameDesc fd
  let n = fromIntegral (fdFrameBytes fd) :: Int
      nGp = countPairs (fdGpPairs fd)
      nDp = countPairs (fdDpPairs fd)
      auth = if fdSign fd then [autIasp] else []
  if n <= maxCompactFrame
    then do
      gp <- renderRestoresFrom encLdpX (fdGpPairs fd) 16
      dp <- renderRestoresFrom encLdpD (fdDpPairs fd) (16 + 16 * nGp)
      post <- encLdpXPost 29 30 31 n
      Right (concat [dp, gp, [post], auth, [frameRet]])
    else do
      let s = 16 * (1 + nGp + nDp)
      gp <- renderRestoresFrom encLdpX (fdGpPairs fd) 16
      dp <- renderRestoresFrom encLdpD (fdDpPairs fd) (16 + 16 * nGp)
      add <- encAddSp (fromIntegral (n - s))
      post <- encLdpXPost 29 30 31 s
      Right (concat [dp, gp, [add, post], auth, [frameRet]])

-- | @RET x30@ word terminating every epilogue.
frameRet :: Word32
frameRet = 0xD65F03C0

-- | Prologue length in bytes (the @DW_CFA_advance_loc@ delta covering the
-- allocation and saves).
prologueLength :: FrameDesc -> Either String Word32
prologueLength fd = do
  prog <- emitPrologue fd
  Right (fromIntegral (4 * length prog))

-- | CFA-relative save offsets (@CFA = x29 + frameBytes@, or the save
-- chunk for large frames) for the unwinder: @FP@\/@LR@ first, then each
-- pair in emission order. Every offset is negative and a multiple of 8.
-- Precondition: @checkFrameDesc fd == Right ()@; the offsets of an
-- invalid descriptor are meaningless (they can fall outside the frame),
-- so callers must validate first, as the emitters do.
frameCfaSaves :: FrameDesc -> [(Word8, Int)]
frameCfaSaves fd =
  (29, negate s) : (30, 8 - s) : pairSaves 0 (fdGpPairs fd ++ fdDpPairs fd)
  where
    n = fromIntegral (fdFrameBytes fd) :: Int
    nGp = countPairs (fdGpPairs fd)
    nDp = countPairs (fdDpPairs fd)
    -- CFA base: the whole frame when compact, the save chunk when large.
    s =
      if n <= maxCompactFrame
        then n
        else 16 * (1 + nGp + nDp)
    -- Single fused traversal over both pair lists (one @(++)@ over the
    -- two pair lists, then one recursion): same order and offsets as the
    -- old @concat (zipWith ...) ++ concat (zipWith ...)@.
    pairSaves :: Int -> [(Word8, Word8)] -> [(Word8, Int)]
    pairSaves _ [] = []
    pairSaves i ((a, b) : rest) =
      (a, 16 * (i + 1) - s) : (b, 16 * (i + 1) + 8 - s) : pairSaves (i + 1) rest
