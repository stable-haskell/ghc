-- SPDX-License-Identifier: Apache-2.0
-- | Apple-ARM64 versus AAPCS64 variadic\/sub-64-bit stack ABI rules, NEON
-- byte-permute and shuffle encoders, and Mach-O\/ELF64 object-header
-- classification for the direct native code generator.
--
-- Covers the explicit dual ABI split (Darwin Apple-ARM64 tight packing of
-- sub-64-bit variadic\/anonymous arguments with @x18@ reserved and never
-- touched, versus generic ELF64 AAPCS64 8-byte stack slots with the 32-byte
-- @va_list@ save area), the 128-bit @TBL@\/@ZIP1@\/@UZP1@\/@EXT@ shuffle
-- encoders and the widening multiplies (@UMULL@\/@SMULL@), an independent
-- Haskell simulation oracle for every shuffle\/multiply, and the corrupt
-- object-header classifier. Every entry point is total-and-checked: Darwin
-- @x18@ use, unaligned ELF64 slots, invalid @EXT@ indices, out-of-range
-- @TBL@ lengths, non-@16B@ arrangements, and corrupt Mach-O\/ELF64 headers
-- all fail closed with a @Left@ reason, so a bad layout can never silently
-- emit a corrupt call sequence. Field layouts are re-derived from the ARM
-- ARM and pinned against the Apple toolchain (@clang -arch arm64@ +
-- @otool@\/@llvm-objdump@) rather than copied from any existing emitter,
-- so this module stays an independent differential oracle for the linker.
--
-- See Note [AArch64 NCG Slice 5 ABI split].
-- See Note [AArch64 NCG Slice 5 NEON permutes].
-- See Note [AArch64 NCG Slice 5 object headers].
module AArch64NcgAbiOps
  ( -- * ABI profiles
    NcgAbiProfile (..)
  , profileName
    -- * Platform register
  , platReg
  , checkX18Use
    -- * Stack slots and variadic areas
  , checkArgSize
  , darwinSlotBytes
  , elfSlotBytes
  , stackSlotBytes
  , checkStackOffset
  , layoutVariadicArea
  , variadicAreaBytes
    -- * Frame alignment, spill bounds and ABI registers
  , frameAlignBytes
  , checkFrameAlign
  , checkSpSlot
  , checkArgReg
  , aapcsCalleeSaved
  , isCalleeSavedReg
  , checkScratchReg
    -- * AAPCS64 va_list save area
  , vaListBytes
  , VaField (..)
  , vaFieldOff
  , vaFieldSize
  , checkVaListSize
    -- * NEON widths and checks
  , NeonWidth (..)
  , checkQ128
  , checkVecReg
  , checkTblLen
  , checkExtIndex
    -- * NEON shuffle encoders (16B vectors)
  , encTbl
  , encZip1
  , encUzp1
  , encExt
    -- * NEON widening multiplies
  , WidenSize (..)
  , widenSrcEsz
  , encUmull
  , encSmull
    -- * Simulation oracle (INV-QUAL-002)
  , simTbl
  , simZip1
  , simUzp1
  , simExt
  , simWidenMul
    -- * Object headers
  , ObjFmt (..)
  , machoMagic64
  , elfMagic
  , classifyHeader
    -- * Blob container verifier
  , abiMagic
  , encodeAbiBlob
  , verifyAbiBlob
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.|.), shiftL)
import Data.Word (Word8, Word32)

-- Note [AArch64 NCG Slice 5 ABI split]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The NCG speaks two stack ABIs that agree on registers but disagree on
-- the stack. Both pass the first eight 64-bit arguments in @x0@--@x7@
-- (see 'AArch64NcgReloc.regClass'); only variadic\/anonymous stack
-- arguments and the platform register differ:
--
-- * Darwin Apple-ARM64 packs sub-64-bit variadic arguments tightly: an
--   argument of natural size @n@ in @{1,2,4}@ consumes exactly @n@ stack
--   bytes at an @n@-aligned offset, while 8-byte arguments consume one
--   8-aligned 8-byte slot. The platform register @x18@ is reserved by
--   the OS and is NEVER touched: any NCG use of @x18@ under the Darwin
--   profile fails closed here, since the kernel and dyld own it.
-- * Generic ELF64 AAPCS64 gives every stack argument -- however narrow --
--   its own 8-byte, 8-aligned slot, and addresses variadics through the
--   32-byte @va_list@ save area (@__stack@@0, @__gr_top@@8, @__vr_top@@16,
--   @__gr_offs@@24, @__vr_offs@@28@).
--
-- 'stackSlotBytes' and 'checkStackOffset' pin the per-profile rule, so a
-- Darwin-packed offset (say 4) presented under ELF64 rules is refused
-- rather than silently miscompiled, and 'layoutVariadicArea' derives the
-- whole anonymous-argument area deterministically from the size list.

-- Note [AArch64 NCG Slice 5 NEON permutes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The NCG emits only 128-bit (@Q = 1@) byte permutes for vectorised
-- shuffles; 64-bit (@Q = 0@) forms are refused -- the slice never emits
-- them, and the current Apple assembler rejects @TBL@ 8-byte tables
-- outright, so there is no toolchain oracle for the narrow form. The
-- layouts, re-derived from the ARM ARM and pinned against
-- @clang -arch arm64@ disassembly:
--
-- * @TBL Vd.16B, {Vn.16B x (len+1)}, Vm.16B@: @0x0E000000@ with @Q = 1@,
--   @len = regs - 1@ at bits @14:13@ (observed @0x4E020020@ for one
--   register through @0x4E056020@ for four). @len > 3@ is refused.
-- * @ZIP1@\/@UZP1 Vd.16B, Vn.16B, Vm.16B@: @0x0E000000@ with @Q = 1@,
--   @size = 00@, opcode @0x0E@ (@ZIP1@, observed @0x4E023820@) or @0x06@
--   (@UZP1@, observed @0x4E021820@).
-- * @EXT Vd.16B, Vn.16B, Vm.16B, #idx@: @(Q<<30) | 0x2E000000@ with the
--   4-bit index at bits @14:11@ (observed @0x6E021820@ for @#3@,
--   @0x6E027820@ for @#15@). @idx >= 16@ is refused.
-- * @UMULL@\/@SMULL Vd.<W>, Vn.<N>, Vm.<N>@ (widening): @U = 1\/0@
--   at bit 29 over the @0x0E000000@ base with bit 30 clear for the whole
--   group, source size at bits @23:22@, bit 21 set, and opcode @0x30@ at
--   bits @15:10@ (observed @0x2E22C020@ for @umull v0.8h@, @0x2EAEC1AC@
--   for @umull v12.2d@). The size field alone selects the lane widths;
--   there is no per-destination @Q@ bit to set.
--
-- 'simTbl', 'simZip1', 'simUzp1', 'simExt', and 'simWidenMul' re-execute
-- the same semantics on byte\/lane lists (INV-QUAL-002): the Apple
-- toolchain disassembly pins the bits while the simulator pins the
-- meaning, and the triad checks them against each other plus a live
-- @clang@-linked executable.

-- Note [AArch64 NCG Slice 5 object headers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The NCG classifies an object file before trusting it. A 64-bit
-- little-endian Mach-O header starts with @0xFEEDFACF@ (bytes
-- @CF FA ED FE@); an ELF64 little-endian header starts with
-- @7F E L F@ followed by class @2@ (64-bit) and data @1@ (little-endian).
-- Anything shorter than the probed prefix, any other magic, an ELF32
-- class, or a big-endian ELF data encoding fails closed: a corrupt
-- header can never silently select the wrong ABI profile.

-- ------------------------------------------------------------ ABI profiles

-- | Target ABI profile selecting the stack-argument packing rule.
data NcgAbiProfile
  = AbiDarwin
  | AbiElf64
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Human-readable profile name used in diagnostics.
profileName :: NcgAbiProfile -> String
profileName prof =
  case prof of
    AbiDarwin -> "darwin"
    AbiElf64 -> "elf64"

-- ------------------------------------------------------------ platform register

-- | The AAPCS64 platform register, reserved by the OS on Darwin.
platReg :: Word8
platReg = 18

-- | Fail when @r@ is the platform register under the Darwin profile: the
-- NCG never touches @x18@ on Apple platforms. Under the generic ELF64
-- profile @x18@ remains usable scratch (Linux toolchains do not reserve
-- it at runtime), so only the Darwin use fails closed here.
checkX18Use :: NcgAbiProfile -> Word8 -> Either String Word8
checkX18Use prof r =
  case prof of
    AbiDarwin ->
      if r == platReg
        then Left "abi: x18 is the Darwin platform register (reserved, never touched)"
        else Right r
    AbiElf64 -> Right r

-- ------------------------------------------------------------ stack slots

-- | Fail unless @n@ is a stack-passed natural argument size (1, 2, 4 or
-- 8 bytes). Wider homogeneous aggregates lower through registers or
-- by-reference lowering outside this slice.
-- Note [B3 AArch64 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The ABI/NEON simulation oracle used to concatenate table vectors
-- and lane lists per query (@concat tab@ then a @drop@-per-lane
-- lookup, @concat (zipWith pair ...)@ for @ZIP1@, two @evens@
-- traversals joined by @(++)@ for @UZP1@, and @take 16 . drop idx .
-- (++)@ for @EXT@): one intermediate list per lane query plus a
-- membership scan for the argument-size gate. B3 evaluates every lane
-- in a single fused walk with no intermediate vector (index arithmetic
-- over the checked table rows, direct even-lane recursion, one
-- skip-then-take traversal across the pair), gates sizes with direct
-- comparisons, and assembles blobs with one strict 'Builder' fold.
-- All simulated bytes, words, and refusal reasons are unchanged.
--
-- See Note [B3 AArch64 NCG Perf] in AArch64NcgPeephole for the
-- slice-wide single-pass discipline.

checkArgSize :: String -> Int -> Either String Int
checkArgSize what n =
  if n == 1 || n == 2 || n == 4 || n == 8
    then Right n
    else Left (what ++ ": argument size is not 1, 2, 4 or 8 bytes")

-- | Darwin stack bytes consumed by one argument of natural size @n@:
-- tight packing (the size itself) for sub-64-bit arguments.
darwinSlotBytes :: Int -> Either String Int
darwinSlotBytes n = do
  _ <- checkArgSize "abi-darwin" n
  Right n

-- | ELF64 AAPCS64 stack bytes consumed by one argument of natural size
-- @n@: every argument, however narrow, occupies a full 8-byte slot.
elfSlotBytes :: Int -> Either String Int
elfSlotBytes n = do
  _ <- checkArgSize "abi-elf64" n
  Right 8

-- | Per-profile stack bytes for one argument of natural size @n@.
stackSlotBytes :: NcgAbiProfile -> Int -> Either String Int
stackSlotBytes prof n =
  case prof of
    AbiDarwin -> darwinSlotBytes n
    AbiElf64 -> elfSlotBytes n

-- | Fail unless @off@ is a valid stack offset for an argument of natural
-- size @n@ under the profile: Darwin requires @n@-alignment (8-alignment
-- for 8-byte arguments), ELF64 requires 8-alignment for every argument.
-- A Darwin-packed offset such as 4 for a 4-byte argument therefore
-- verifies under Darwin but is refused under ELF64 rules.
checkStackOffset :: NcgAbiProfile -> Int -> Int -> Either String Int
checkStackOffset prof off n = do
  _ <- checkArgSize "abi-offset" n
  if off < 0
    then Left "abi-offset: stack offset is negative"
    else Right ()
  let align =
        case prof of
          AbiDarwin -> min n 8
          AbiElf64 -> 8
  if off `mod` align /= 0
    then Left "abi-offset: stack offset violates the profile alignment rule"
    else Right off

-- | Lay out the anonymous-argument area: @(offset, size)@ pairs packed
-- start-to-finish from offset 0 under the profile rule. Darwin packs
-- tightly, ELF64 pads every argument to its 8-byte slot.
layoutVariadicArea :: NcgAbiProfile -> [Int] -> Either String [(Int, Int)]
layoutVariadicArea prof sizes = go 0 sizes
  where
    go off pending =
      case pending of
        [] -> Right []
        (n : rest) -> do
          slot <- stackSlotBytes prof n
          _ <- checkStackOffset prof off n
          laid <- go (off + slot) rest
          Right ((off, n) : laid)

-- | Total bytes of the anonymous-argument area for @sizes@.
variadicAreaBytes :: NcgAbiProfile -> [Int] -> Either String Int
variadicAreaBytes prof sizes = do
  laid <- layoutVariadicArea prof sizes
  slots <- mapM (stackSlotBytes prof . argSize) laid
  Right (sumSlots slots)
  where
    argSize (_, n) = n
    sumSlots [] = 0
    sumSlots (s : more) = s + sumSlots more

-- ------------------------------------------------------------ frame alignment,
-- spill bounds and ABI registers

-- Note [w188-09 NCG frame and register gates]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The multibackend NCG atoms modules keep their frame totals, spill
-- windows, and argument\/scratch register sets as bare constants. A typo
-- in any of them used to emit a corrupt frame silently: a misaligned SP,
-- a spill slot outside the frame, or an argument spilled from a register
-- of the wrong class. The gates below pin the three invariants in one
-- place so both atoms modules share one vocabulary:
--
-- * 'checkFrameAlign': every NCG frame total is positive and 16-aligned
--   (AAPCS64 keeps @SP@ 16-aligned at all times; SysV keeps @RSP@
--   16-aligned before a call).
-- * 'checkSpSlot': an AArch64 @SP@-relative 8-byte spill slot satisfies
--   @0 <= off@, @off + 8 <= frameBytes@ and 8-alignment.
-- * 'checkArgReg': an AAPCS64 argument register is @x0@--@x7@; anything
--   else names the wrong class.
-- * 'checkScratchReg': NCG scratch must avoid every callee-saved register
--   and @FP@\/@LR@\/@SP@. @x18@ stays allowed here; its Darwin use is
--   gated separately by 'checkX18Use', since Linux toolchains leave it
--   usable scratch.

-- | Required @SP@\/@RSP@ alignment in bytes (AAPCS64 and SysV agree).
frameAlignBytes :: Int
frameAlignBytes = 16

-- | Fail unless @n@ is a positive 16-aligned frame total.
checkFrameAlign :: String -> Int -> Either String Int
checkFrameAlign what n
  | n <= 0 = Left (what ++ ": frame total is not positive")
  | n `mod` frameAlignBytes /= 0 = Left (what ++ ": frame total is not 16-byte aligned")
  | otherwise = Right n

-- | Fail unless @off@ is an 8-byte @SP@-relative spill slot inside a
-- @frameBytes@ frame: @0 <= off@, @off + 8 <= frameBytes@, 8-aligned.
checkSpSlot :: String -> Int -> Int -> Either String Int
checkSpSlot what frameBytes off
  | off < 0 = Left (what ++ ": spill offset is negative")
  | off `mod` 8 /= 0 = Left (what ++ ": spill offset is not 8-aligned")
  | off + 8 > frameBytes = Left (what ++ ": spill slot escapes the frame")
  | otherwise = Right off

-- | Fail unless @r@ is an AAPCS64 argument register (@x0@--@x7@).
checkArgReg :: String -> Word8 -> Either String Word8
checkArgReg what r
  | r <= 7 = Right r
  | otherwise = Left (what ++ ": not an AAPCS64 argument register (want x0--x7)")

-- | AAPCS64 callee-saved general registers (@x19@--@x28@).
aapcsCalleeSaved :: [Word8]
aapcsCalleeSaved = [19 .. 28]

-- | True for @x19@--@x28@.
isCalleeSavedReg :: Word8 -> Bool
isCalleeSavedReg r = r >= 19 && r <= 28

-- | Fail when @r@ cannot serve as NCG scratch: @FP@\/@LR@\/@SP@ and every
-- callee-saved register. @x18@ stays allowed here; its Darwin use is
-- gated separately by 'checkX18Use'.
checkScratchReg :: String -> Word8 -> Either String Word8
checkScratchReg what r
  | r == 29 = Left (what ++ ": scratch aliases the frame pointer (x29)")
  | r == 30 = Left (what ++ ": scratch aliases the link register (x30)")
  | r == 31 = Left (what ++ ": scratch aliases SP/ZR (x31)")
  | isCalleeSavedReg r = Left (what ++ ": scratch aliases a callee-saved register (x19--x28)")
  | otherwise = Right r

-- ------------------------------------------------------------ va_list

-- | Total size of the AAPCS64 @va_list@ save area in bytes.
vaListBytes :: Int
vaListBytes = 32

-- | One named @va_list@ field.
data VaField
  = VaStack
  | VaGrTop
  | VaVrTop
  | VaGrOffs
  | VaVrOffs
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Byte offset of a @va_list@ field (@__stack@@0, @__gr_top@@8,
-- @__vr_top@@16, @__gr_offs@@24, @__vr_offs@@28@).
vaFieldOff :: VaField -> Int
vaFieldOff field =
  case field of
    VaStack -> 0
    VaGrTop -> 8
    VaVrTop -> 16
    VaGrOffs -> 24
    VaVrOffs -> 28

-- | Byte size of a @va_list@ field (pointers are 8 bytes, offsets 4).
vaFieldSize :: VaField -> Int
vaFieldSize field =
  case field of
    VaStack -> 8
    VaGrTop -> 8
    VaVrTop -> 8
    VaGrOffs -> 4
    VaVrOffs -> 4

-- | Fail unless @n@ is exactly the 32-byte @va_list@ save-area size.
checkVaListSize :: Int -> Either String Int
checkVaListSize n =
  if n == vaListBytes
    then Right n
    else Left "abi: va_list save area is not 32 bytes"

-- ------------------------------------------------------------ NEON widths and checks

-- | Vector width selected by the NCG: only 128-bit (@Q = 1@, @16B@)
-- shuffles are emitted; 64-bit (@Q = 0@) forms are refused.
data NeonWidth
  = W64
  | W128
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Fail unless the width is the emitted 128-bit form; returns the @Q@
-- bit (1). The 64-bit form has no toolchain oracle in this slice (the
-- Apple assembler rejects 8-byte @TBL@ tables) and is never emitted.
checkQ128 :: String -> NeonWidth -> Either String Word32
checkQ128 what w =
  case w of
    W128 -> Right 1
    W64 -> Left (what ++ ": 64-bit D form is not emitted by the NCG (16B vectors only)")

-- | A 5-bit vector register field; @v31@ is a valid SIMD register (unlike
-- the @X@\/@W@ views, vectors have no zero\/stack alias).
checkVecReg :: String -> Word8 -> Either String Word32
checkVecReg what r =
  if r > 31
    then Left (what ++ ": vector register out of range")
    else Right (fromIntegral r)

-- | Fail unless @extra@ is a valid @TBL@ length (@regs - 1@ for 1..4
-- table registers); anything above 3 needs a second lookup.
checkTblLen :: Int -> Either String Word32
checkTblLen extra =
  if extra >= 0 && extra <= 3
    then Right (fromIntegral extra)
    else Left "TBL: length out of range (want 0..3 for 1..4 table registers)"

-- | Fail unless @idx@ is a valid 128-bit @EXT@ index (@0..15@); @16@
-- and above would read past the concatenated pair.
checkExtIndex :: Int -> Either String Word32
checkExtIndex idx =
  if idx < 0 || idx > 15
    then Left "EXT: index out of range (want 0..15 in 128-bit Q mode)"
    else Right (fromIntegral idx)

-- ------------------------------------------------------------ NEON shuffle encoders

-- | @TBL Vd.16B, {Vn.16B x (extra+1)}, Vm.16B@: single-lookup table with
-- 1..4 consecutive table registers starting at @vn@.
encTbl :: NeonWidth -> Word8 -> Word8 -> Word8 -> Int -> Either String Word32
encTbl w vd vn vm extra = do
  q <- checkQ128 "TBL" w
  d <- checkVecReg "TBL" vd
  n <- checkVecReg "TBL" vn
  m <- checkVecReg "TBL" vm
  len <- checkTblLen extra
  Right ((q `shiftL` 30) .|. (0x0E `shiftL` 24) .|. (m `shiftL` 16) .|. (len `shiftL` 13) .|. (n `shiftL` 5) .|. d)

-- | @ZIP1 Vd.16B, Vn.16B, Vm.16B@: interleave the low halves.
encZip1 :: NeonWidth -> Word8 -> Word8 -> Word8 -> Either String Word32
encZip1 w vd vn vm = do
  q <- checkQ128 "ZIP1" w
  d <- checkVecReg "ZIP1" vd
  n <- checkVecReg "ZIP1" vn
  m <- checkVecReg "ZIP1" vm
  Right ((q `shiftL` 30) .|. (0x0E `shiftL` 24) .|. (m `shiftL` 16) .|. (0x0E `shiftL` 10) .|. (n `shiftL` 5) .|. d)

-- | @UZP1 Vd.16B, Vn.16B, Vm.16B@: de-interleave (even elements).
encUzp1 :: NeonWidth -> Word8 -> Word8 -> Word8 -> Either String Word32
encUzp1 w vd vn vm = do
  q <- checkQ128 "UZP1" w
  d <- checkVecReg "UZP1" vd
  n <- checkVecReg "UZP1" vn
  m <- checkVecReg "UZP1" vm
  Right ((q `shiftL` 30) .|. (0x0E `shiftL` 24) .|. (m `shiftL` 16) .|. (0x06 `shiftL` 10) .|. (n `shiftL` 5) .|. d)

-- | @EXT Vd.16B, Vn.16B, Vm.16B, #idx@: extract 16 bytes at @idx@ from
-- the concatenated pair (@vn:vm@).
encExt :: NeonWidth -> Word8 -> Word8 -> Word8 -> Int -> Either String Word32
encExt w vd vn vm idx = do
  q <- checkQ128 "EXT" w
  d <- checkVecReg "EXT" vd
  n <- checkVecReg "EXT" vn
  m <- checkVecReg "EXT" vm
  i <- checkExtIndex idx
  Right ((q `shiftL` 30) .|. (0x2E `shiftL` 24) .|. (m `shiftL` 16) .|. (i `shiftL` 11) .|. (n `shiftL` 5) .|. d)

-- ------------------------------------------------------------ widening multiplies

-- | Widening-multiply source element size: @B@ (8-bit to @8H@),
-- @H@ (16-bit to @4S@), @S@ (32-bit to @2D@).
data WidenSize
  = WidenB
  | WidenH
  | WidenS
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Source element-size code: B=0, H=1, S=2.
widenSrcEsz :: WidenSize -> Word32
widenSrcEsz sz =
  case sz of
    WidenB -> 0
    WidenH -> 1
    WidenS -> 2

-- | Shared widening-multiply shape: @U@ selects unsigned\/signed, bit 30
-- stays clear for the whole group, the source size rides at bits
-- @23:22@, bit 21 is set, opcode @0x30@.
widenMul :: Word32 -> WidenSize -> Word8 -> Word8 -> Word8 -> Either String Word32
widenMul u sz vd vn vm = do
  d <- checkVecReg "MULL" vd
  n <- checkVecReg "MULL" vn
  m <- checkVecReg "MULL" vm
  Right ((u `shiftL` 29) .|. (0x0E `shiftL` 24) .|. (widenSrcEsz sz `shiftL` 22) .|. (1 `shiftL` 21) .|. (m `shiftL` 16) .|. (0x30 `shiftL` 10) .|. (n `shiftL` 5) .|. d)

-- | @UMULL Vd.<W>, Vn.<N>, Vm.<N>@: unsigned widening multiply.
encUmull :: WidenSize -> Word8 -> Word8 -> Word8 -> Either String Word32
encUmull = widenMul 1

-- | @SMULL Vd.<W>, Vn.<N>, Vm.<N>@: signed widening multiply.
encSmull :: WidenSize -> Word8 -> Word8 -> Word8 -> Either String Word32
encSmull = widenMul 0

-- ------------------------------------------------------------ simulation oracle

-- | Exactly 16 bytes; anything else is a malformed vector and fails
-- closed rather than simulating a truncated lane set.
checkVec16 :: String -> [Word8] -> Either String [Word8]
checkVec16 what xs =
  if length xs == 16
    then Right xs
    else Left (what ++ ": vector is not 16 bytes")

-- | Simulate @TBL@: each index byte selects from the concatenated table
-- registers (@1..4@ vectors); out-of-range indices yield zero. Single
-- pass over the index bytes with @divMod@ row arithmetic over the
-- checked rows: no concatenated intermediate, no per-lane @drop@
-- chain over the whole table.
simTbl :: [[Word8]] -> [Word8] -> Either String [Word8]
simTbl tables index = do
  _ <- checkTblLen (length tables - 1)
  tab <- mapM (checkVec16 "sim-TBL") tables
  idx <- checkVec16 "sim-TBL" index
  let bound = 16 * length tables
  Right (map (lane tab bound) idx)
  where
    lane :: [[Word8]] -> Int -> Word8 -> Word8
    lane rows b i
      | fromIntegral i >= b = 0
      | otherwise =
          case drop t rows of
            (row : _) ->
              case drop o row of
                (x : _) -> x
                [] -> 0
            [] -> 0
      where
        (t, o) = fromIntegral i `divMod` 16

-- | Simulate @ZIP1@: interleave the low halves (@a[0..7]@, @b[0..7]@).
-- Direct pair recursion (no @zipWith@ plus @concat@ intermediate).
simZip1 :: [Word8] -> [Word8] -> Either String [Word8]
simZip1 a b = do
  x <- checkVec16 "sim-ZIP1" a
  y <- checkVec16 "sim-ZIP1" b
  Right (go 0 x y)
  where
    go :: Int -> [Word8] -> [Word8] -> [Word8]
    go n (p : ps) (q : qs)
      | n < 8 = p : q : go (n + 1) ps qs
      | otherwise = []
    go _ _ _ = []

-- | Simulate @UZP1@: even elements of @a@ followed by even elements of
-- @b@. One fused walk: even lanes of the first vector stream
-- directly into even lanes of the second (no @evens@ intermediate,
-- no @(++)@ join).
simUzp1 :: [Word8] -> [Word8] -> Either String [Word8]
simUzp1 a b = do
  x <- checkVec16 "sim-UZP1" a
  y <- checkVec16 "sim-UZP1" b
  Right (sweep x y)
  where
    sweep :: [Word8] -> [Word8] -> [Word8]
    sweep [] ys = evens ys
    sweep [p] ys = p : evens ys
    sweep (p : _ : rest) ys = p : sweep rest ys
    evens :: [Word8] -> [Word8]
    evens [] = []
    evens [p] = [p]
    evens (p : _ : rest) = p : evens rest

-- | Simulate @EXT@: 16 bytes at @idx@ from the concatenated pair.
-- One skip-then-take walk across both vectors (no @(++)@
-- concatenation, no @drop@ plus @take@ re-traversal). @idx@ is
-- @0..15@ by 'checkExtIndex', so the result is always 16 bytes.
simExt :: [Word8] -> [Word8] -> Int -> Either String [Word8]
simExt a b idx = do
  x <- checkVec16 "sim-EXT" a
  y <- checkVec16 "sim-EXT" b
  _ <- checkExtIndex idx
  Right (go idx 16 x y)
  where
    go :: Int -> Int -> [Word8] -> [Word8] -> [Word8]
    go _ 0 _ _ = []
    go skip want (v : vs) ws
      | skip > 0 = go (skip - 1) want vs ws
      | otherwise = v : go 0 (want - 1) vs ws
    go skip want [] (w : ws)
      | skip > 0 = go (skip - 1) want [] ws
      | otherwise = w : go 0 (want - 1) [] ws
    go _ _ [] [] = []

-- | Simulate a widening multiply lane: unsigned lanes are @Word8@\/@Word16@
-- values, signed lanes are two's-complement integers carried as
-- @Integer@ (@-128..127@ in, @-32768..32767@-style out per width).
simWidenMul :: Bool -> [Integer] -> [Integer] -> Either String [Integer]
simWidenMul isSigned xs ys = do
  if length xs /= length ys
    then Left "sim-MULL: lane count mismatch"
    else Right ()
  if null xs
    then Left "sim-MULL: empty lane list"
    else Right ()
  let (lo, hi) =
        if isSigned
          then (-128, 127)
          else (0, 255)
  mapM_ (checkLane lo hi) xs
  mapM_ (checkLane lo hi) ys
  Right (zipWith (*) xs ys)
  where
    checkLane lo hi v =
      if v < lo || v > hi
        then Left "sim-MULL: lane out of 8-bit range"
        else Right v

-- ------------------------------------------------------------ object headers

-- | Classified object-file format.
data ObjFmt
  = ObjMachO
  | ObjElf64
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 64-bit little-endian Mach-O magic (@MH_MAGIC_64@).
machoMagic64 :: Word32
machoMagic64 = 0xFEEDFACF

-- | ELF magic prefix (@7F E L F@).
elfMagic :: B.ByteString
elfMagic = B.pack [0x7F, 0x45, 0x4C, 0x46]

-- | Read one little-endian 32-bit word; bounds-checked.
readHdrWord32LE :: B.ByteString -> Int -> Either String Word32
readHdrWord32LE bs off
  | off < 0 || off + 4 > B.length bs = Left "header: out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

-- | Classify an object header: Mach-O 64-bit (@CF FA ED FE@) or ELF64
-- (@7F E L F@, class 2, data 1). Truncated prefixes, unknown magics,
-- 32-bit ELF, and big-endian ELF all fail closed.
classifyHeader :: B.ByteString -> Either String ObjFmt
classifyHeader bs = do
  if B.length bs < 6
    then Left "header: truncated object header"
    else Right ()
  magic <- readHdrWord32LE bs 0
  if magic == machoMagic64
    then Right ObjMachO
    else
      if B.take 4 bs == elfMagic
        then do
          if B.index bs 4 /= 2
            then Left "header: ELF is not 64-bit (class /= 2)"
            else Right ()
          if B.index bs 5 /= 1
            then Left "header: ELF is not little-endian (data /= 1)"
            else Right ()
          Right ObjElf64
        else Left "header: unknown object magic"

-- ------------------------------------------------------------ blob verifier

-- | Magic prefix of a canonical Slice 5 ABI\/NEON word blob.
abiMagic :: B.ByteString
abiMagic = B.pack [0x41, 0x41, 0x52, 0x43, 0x48, 0x36, 0x34, 0x35]
-- ASCII "AARCH645".

-- | Encode words as @magic <> countLE32 <> wordsLE32@. Single
-- strict 'Builder' pass computing the count and the body together
-- (no @[ByteString]@ chunk list, no per-word @B.pack@).
encodeAbiBlob :: [Word32] -> B.ByteString
encodeAbiBlob ws =
  BL.toStrict
    (BB.toLazyByteString (BB.byteString abiMagic <> BB.word32LE (fromIntegral n) <> body))
  where
    (n, body) = go 0 mempty ws
    go :: Int -> BB.Builder -> [Word32] -> (Int, BB.Builder)
    go acc bb [] = (acc, bb)
    go acc bb (w : rest) =
      let acc' = acc + 1
       in acc' `seq` go acc' (bb <> BB.word32LE w) rest

-- | Bounds-checked little-endian 32-bit blob read.
readAbiWord32LE :: B.ByteString -> Int -> Either String Word32
readAbiWord32LE bs off
  | off < 0 || off + 4 > B.length bs = Left "blob: out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

-- | Verify a blob header and decode its words.
verifyAbiBlob :: B.ByteString -> Either String [Word32]
verifyAbiBlob bs = do
  if B.length bs < 12
    then Left "blob: truncated header"
    else Right ()
  if B.take 8 bs /= abiMagic
    then Left "blob: bad magic"
    else Right ()
  n <- readAbiWord32LE bs 8
  if n > 1024
    then Left "blob: word count out of range"
    else Right ()
  let want = 12 + 4 * fromIntegral n
  if B.length bs /= want
    then Left "blob: trailing bytes or truncation"
    else Right ()
  -- Single tail-recursive walk by byte offset (no index-list
  -- allocation); failures surface at the lowest failing offset.
  go 12 []
  where
    end = B.length bs
    go :: Int -> [Word32] -> Either String [Word32]
    go off acc
      | off >= end = Right (reverse acc)
      | otherwise = do
          w <- readAbiWord32LE bs off
          go (off + 4) (w : acc)
