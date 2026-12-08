-- SPDX-License-Identifier: Apache-2.0
-- | Position-independent dense-switch jump tables, short conditional
-- branch encoders (@CBZ@\/@CBNZ@, @TBZ@\/@TBNZ@) with automatic
-- trampoline relaxation, and Mach-O @LC_DATA_IN_CODE@ versus ELF64
-- @.rodata@ table separation for the direct native code generator.
--
-- Covers the canonical NCG switch lowering (@ADR@\/@ADRP@ table base,
-- bounds check @CMP Widx, #n@ + @B.HI default@, @LDRSW Xtmp, [Xtbl, Xidx,
-- LSL #2]@, @ADD Xtmp, Xbase, Xtmp@, @BR Xtmp@), the 19-bit @CBZ@\/@CBNZ@
-- (+/-1 MB) and 14-bit @TBZ@\/@TBNZ@ (+/-32 KB) encoders with
-- inverted-test trampoline relaxation on displacement overflow, and the
-- object-format separation (Mach-O in-@__text@ tables recorded as
-- @DICE_KIND_DATA@ versus ELF64 @.rodata@ read-only tables).
--
-- Every encoder is total-and-checked: out-of-range @TBZ@ bit indices,
-- unrelaxed @CBZ@\/@TBZ@ displacement overflows, unsorted or empty jump
-- arms, non-dense key sets, unaligned table addresses, unrepresentable
-- 32-bit table offsets, unknown @DICE@ kinds, and writable-executable
-- @.text@ tables without @LC_DATA_IN_CODE@ all fail closed with a @Left@
-- reason, so a bad layout can never silently emit a corrupt dispatch.
-- Field layouts are re-derived from the ARM ARM and pinned against the
-- Apple toolchain (@clang -arch arm64@ + @otool@) rather than copied
-- from any existing emitter, so this module stays an independent
-- differential oracle for the linker.
--
-- See Note [AArch64 NCG jump tables].
-- See Note [AArch64 NCG short-branch relaxation].
-- See Note [AArch64 NCG data in code].
module AArch64NcgJumpTable
  ( -- * Short-branch ranges
    checkCbRange
  , checkTbRange
  , checkTbBit
  , cbNeedsRelax
  , tbNeedsRelax
    -- * Short-branch encoders
  , encCb
  , encTb
    -- * Trampoline relaxation
  , relaxCb
  , relaxTb
    -- * Condition codes
  , condEq
  , condNe
  , condHi
  , condLs
  , checkCond
  , invertCond
  , encBCond
    -- * Switch-sequence encoders
  , encCmpWImm
  , encLdrswReg
  , encAddReg
  , encBr
    -- * Jump-table descriptors
  , JumpArm (..)
  , checkJumpArms
  , countArms
  , checkLdrswTableAlign
  , encodeJumpOffsets
  , encodeJumpTableBytes
  , decodeJumpTableBytes
  , JumpRegs (..)
  , checkJumpRegs
  , baseFitsAdr
  , emitJumpSeq
  , jumpSeqLen
  , simulateJump
    -- * Object formats and data-in-code
  , JTObjFmt (..)
  , jtConstSeg
  , jtConstSec
  , diceKindData
  , knownDiceKinds
  , DiceEntry (..)
  , checkDiceKind
  , encodeDiceEntry
  , decodeDiceEntry
  , checkTablePlacement
    -- * Blob container verifier
  , jtMagic
  , encodeJtBlob
  , verifyJtBlob
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), shiftL, shiftR, xor)
import Data.Either (isLeft)
import Data.Word (Word8, Word32, Word64)
import qualified AArch64NcgReloc as Reloc

-- Note [AArch64 NCG jump tables]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A dense @switch@ lowers to one position-independent dispatch sequence.
-- The 32-bit table holds signed offsets from the table address itself, so
-- a single base register serves both the table access and the target
-- computation; @place@ is the address of the first sequence word and
-- @tableAddr@ the address of the first table word:
--
-- * base: @ADR Xbase, table@ when the table lies within +/-1 MB (the
--   common case), otherwise @ADRP Xbase, table@ + @ADD Xbase, Xbase,
--   :lo12:@ ('baseFitsAdr' selects; 'emitJumpSeq' never emits a truncated
--   base);
-- * bounds: @CMP Widx, #n@ (unsigned compare against the arm count) +
--   @B.HI default@ (out-of-range indices fall through to the default
--   block, matching the GHC @switch@ default-alternative semantics);
-- * load: @LDRSW Xtmp, [Xbase, Xidx, LSL #2]@ (the signed 32-bit offset
--   at index @Xidx@, scaled by the 4-byte element size);
-- * add: @ADD Xtmp, Xbase, Xtmp@ (table-relative target address);
-- * branch: @BR Xtmp@.
--
-- 'checkJumpArms' pins the dense contract the loader relies on: at least
-- one arm, strictly ascending case keys, and a contiguous key span
-- (@max - min + 1 == length@) so the index @key - min@ can address the
-- table directly. 'encodeJumpOffsets' records each @target - tableAddr@
-- as a signed 32-bit word and fails closed past +/-2 GB.
-- 'simulateJump' re-executes that contract in Haskell (INV-QUAL-002):
-- an in-range index yields @tableAddr + offset@, an out-of-range index
-- yields the default address, and an empty table is refused.
--
-- See Note [AArch64 NCG data in code] for where the table bytes live.

-- Note [AArch64 NCG short-branch relaxation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @CBZ@\/@CBNZ@ carry a 19-bit word displacement (+/-1 MB) and
-- @TBZ@\/@TBNZ@ a 14-bit word displacement (+/-32 KB). The direct
-- encoders ('encCb', 'encTb') fail closed past those spans; the
-- relaxation drivers ('relaxCb', 'relaxTb') instead emit a two-word
-- trampoline that preserves the taken\/fall-through polarity:
--
-- >   <inverted test>, .+8      -- skip the far branch when taken
-- >   B <far target>            -- +/-128 MB unconditional span
--
-- so @cbz rt, far@ becomes @cbnz rt, .+8; b far@ (and symmetrically for
-- @cbnz@, @tbz@, @tbnz@). When even the @B@ span overflows (+/-128 MB)
-- the relaxation fails closed: only the linker (veneer) can reach that
-- far, never silent truncation. 'cbNeedsRelax'\/'tbNeedsRelax' report
-- whether a distance needs the trampoline at all.
--
-- The @TBZ@ sign bit is the bit index itself: bit 31 of the instruction
-- carries @b[5]@, so testing bit @>= 32@ selects the @X@ register view
-- and bit @< 32@ the @W@ view (observed: @tbz x2, #5@ assembles to
-- @tbz w2, #0x5@). 'checkTbBit' therefore ties the @is64@ flag to the
-- index: they must agree, and @>= 64@ is always refused.

-- Note [AArch64 NCG data in code]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The two object formats separate code and jump-table data differently.
-- Mach-O keeps the 32-bit offset table in @__TEXT,__text@ next to the
-- dispatch sequence and records every table span as a @data_in_code_entry@
-- (@offset u32, length u16, kind u16@) of kind @DICE_KIND_DATA = 1@ in
-- @LC_DATA_IN_CODE@: the words are data consumed via @LDRSW@, not
-- linker-relocated jump slots (the Apple toolchain records its own
-- @.data_region jt32@ tables as kind 4 instead -- the same 8-byte entry
-- shape parsed by 'decodeDiceEntry', only the kind differs, and
-- 'checkDiceKind' pins kind 1 for NCG tables). ELF64 has no data-in-code
-- concept: the table lives in read-only @.rodata@, never in executable
-- @.text@. 'checkTablePlacement' enforces both rules, so a
-- writable-executable @.text@ table without @LC_DATA_IN_CODE@ (Mach-O)
-- or any in-@.text@ table (ELF64) fails closed.

-- ------------------------------------------------------------ ranges

-- | @CBZ@\/@CBNZ@ range check on the byte distance: @q = d div 4@ must
-- lie in @[-262144, 262143]@ (+/-1 MB). Returns the word displacement.
checkCbRange :: Int -> Either String Int
checkCbRange = Reloc.checkCondBranch19Range

-- | @TBZ@\/@TBNZ@ range check on the byte distance: @q = d div 4@ must
-- lie in @[-8192, 8191]@ (+/-32 KB). Returns the word displacement.
checkTbRange :: Int -> Either String Int
checkTbRange d = do
  if d `mod` 4 /= 0
    then Left "TbzBranch14: target not 4-byte aligned"
    else Right ()
  let q = d `div` 4
  if q < -8192 || q > 8191
    then Left "TbzBranch14: range overflow (+/-32 KB)"
    else Right q

-- | Fail unless the @TBZ@\/@TBNZ@ bit index agrees with the register
-- width: @is64@ must equal @(bit >= 32)@, and @bit >= 64@ is always
-- refused (there is no 64th bit to test).
checkTbBit :: Bool -> Word8 -> Either String Word8
checkTbBit is64 bit =
  if bit >= 64
    then Left "TBZ: bit index out of range (want 0..63)"
    else
      if is64 /= (bit >= 32)
        then Left "TBZ: sf must match bit index (b5 selects X/W)"
        else Right bit

-- | True when the @CBZ@\/@CBNZ@ distance overflows the 19-bit span and
-- needs the trampoline.
cbNeedsRelax :: Int -> Bool
cbNeedsRelax d = isLeft (checkCbRange d)

-- | True when the @TBZ@\/@TBNZ@ distance overflows the 14-bit span and
-- needs the trampoline.
tbNeedsRelax :: Int -> Bool
tbNeedsRelax d = isLeft (checkTbRange d)

-- ------------------------------------------------------------ short-branch encoders

-- | A 5-bit register field; anything wider cannot occur in an encoding.
checkJReg :: String -> Word8 -> Either String Word32
checkJReg what r =
  if r > 31
    then Left (what ++ ": register out of range")
    else Right (fromIntegral r)

-- | @CBZ Rt, .@ (isNz False) or @CBNZ Rt, .@ (isNz True) with a byte
-- distance; @is64@ selects the @X@ (@sf@ = 1) or @W@ (@sf@ = 0) view.
-- Overflows fail closed here; use 'relaxCb' for automatic trampolines.
encCb :: Bool -> Bool -> Word8 -> Int -> Either String Word32
encCb is64 isNz rt d = do
  t <- checkJReg "CBZ" rt
  q <- checkCbRange d
  let sf = if is64 then 1 `shiftL` 31 else 0 :: Word32
      opc = if isNz then 1 `shiftL` 24 else 0 :: Word32
  Right (sf .|. 0x34000000 .|. opc .|. ((fromIntegral q .&. 0x7FFFF) `shiftL` 5) .|. t)

-- | @TBZ Rt, #bit, .@ (isNz False) or @TBNZ Rt, #bit, .@ (isNz True)
-- with a byte distance; @is64@ must agree with @bit >= 32@ (see
-- 'checkTbBit'). Overflows fail closed here; use 'relaxTb' for
-- automatic trampolines.
encTb :: Bool -> Bool -> Word8 -> Word8 -> Int -> Either String Word32
encTb isNz is64 rt bit d = do
  t <- checkJReg "TBZ" rt
  b <- checkTbBit is64 bit
  q <- checkTbRange d
  let b5 = (fromIntegral b `shiftR` 5) `shiftL` 31 :: Word32
      b40 = (fromIntegral b .&. 0x1F) `shiftL` 19 :: Word32
      opc = if isNz then 1 `shiftL` 24 else 0 :: Word32
  Right (b5 .|. 0x36000000 .|. opc .|. b40 .|. ((fromIntegral q .&. 0x3FFF) `shiftL` 5) .|. t)

-- ------------------------------------------------------------ relaxation

-- | Relax one @CBZ@\/@CBNZ@: in range, the single direct word;
-- overflowing, the inverted-test trampoline (@inverted, .+8@ + @B far@,
-- whose span is measured from the word after the test). A far target
-- past the @B@ span fails closed (linker-veneer territory).
relaxCb :: Bool -> Bool -> Word8 -> Int -> Either String [Word32]
relaxCb is64 isNz rt d =
  case encCb is64 isNz rt d of
    Right w -> Right [w]
    Left _ -> do
      skip <- encCb is64 (not isNz) rt 8
      far <- Reloc.encBranch False (d - 4)
      Right [skip, far]

-- | Relax one @TBZ@\/@TBNZ@: in range, the single direct word;
-- overflowing, the inverted-test trampoline. Bit-index violations still
-- fail closed (no trampoline can repair a bad bit).
relaxTb :: Bool -> Bool -> Word8 -> Word8 -> Int -> Either String [Word32]
relaxTb isNz is64 rt bit d =
  case encTb isNz is64 rt bit d of
    Right w -> Right [w]
    Left err ->
      if isLeft (checkTbBit is64 bit)
        then Left err
        else do
          skip <- encTb (not isNz) is64 rt bit 8
          far <- Reloc.encBranch False (d - 4)
          Right [skip, far]

-- ------------------------------------------------------------ condition codes

-- | @EQ@ (equal): the @B.cond@\/relaxation workhorse for zero tests.
condEq :: Word8
condEq = 0

-- | @NE@ (not equal): inverse of 'condEq'.
condNe :: Word8
condNe = 1

-- | @HI@ (unsigned higher): the jump-table bounds-check condition.
condHi :: Word8
condHi = 8

-- | @LS@ (unsigned lower or same): inverse of 'condHi'.
condLs :: Word8
condLs = 9

-- | Fail unless the condition is a real @B.cond@ code (@NV = 15@ is
-- reserved and has no inverse, so it can never appear here).
checkCond :: Word8 -> Either String Word8
checkCond c =
  if c <= 14
    then Right c
    else Left "B.cond: NV (15) is reserved"

-- | Inverted condition (@c xor 1@): @EQ@<->@NE@, @HI@<->@LS@, and so on
-- through the even\/odd pairs. @NV@ has no inverse and fails closed.
invertCond :: Word8 -> Either String Word8
invertCond c = do
  _ <- checkCond c
  Right (c `xor` 1)

-- | @B.cond .@: conditional branch with a byte distance (+/-1 MB).
encBCond :: Word8 -> Int -> Either String Word32
encBCond c d = do
  _ <- checkCond c
  q <- checkCbRange d
  Right (0x54000000 .|. ((fromIntegral q .&. 0x7FFFF) `shiftL` 5) .|. fromIntegral c)

-- ------------------------------------------------------------ switch-sequence encoders

-- | @CMP Widx, #n@: unsigned bounds compare (@SUBS@ with @WZR@ as the
-- destination). The index register is a real @W0..W30@ value (never
-- @SP@); @n@ is the arm count in the 12-bit immediate range.
encCmpWImm :: Word8 -> Word32 -> Either String Word32
encCmpWImm rn imm = do
  _ <- checkJReg "CMP" rn
  if rn == 31
    then Left "CMP: Rn=31 (SP) is not an index register"
    else Right ()
  if imm == 0 || imm > 4095
    then Left "CMP: arm count out of imm12 range (want 1..4095)"
    else Right (0x71000000 .|. ((imm .&. 0xFFF) `shiftL` 10) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. 0x1F)

-- | @LDRSW Xtmp, [Xtbl, Xidx, LSL #2]@: signed table-offset load with
-- the 32-bit element scaled by 4. All three registers are observed
-- values (@X0..X30@); the extend is fixed to @LSL@ with amount @#2@.
encLdrswReg :: Word8 -> Word8 -> Word8 -> Either String Word32
encLdrswReg rt rn rm = do
  t <- checkJReg "LDRSW" rt
  n <- checkJReg "LDRSW" rn
  m <- checkJReg "LDRSW" rm
  if rt == 31 || rn == 31 || rm == 31
    then Left "LDRSW: register 31 is reserved (no XZR/SP form)"
    else Right (0xB8A07800 .|. (m `shiftL` 16) .|. (n `shiftL` 5) .|. t)

-- | @ADD Xd, Xn, Xm@ (shifted register, no shift): table-relative
-- target computation. All three registers are observed values.
encAddReg :: Word8 -> Word8 -> Word8 -> Either String Word32
encAddReg rd rn rm = do
  d <- checkJReg "ADD" rd
  n <- checkJReg "ADD" rn
  m <- checkJReg "ADD" rm
  if rd == 31 || rn == 31 || rm == 31
    then Left "ADD: register 31 is reserved (no XZR/SP form)"
    else Right (0x8B000000 .|. (m `shiftL` 16) .|. (n `shiftL` 5) .|. d)

-- | @BR Xn@: indirect dispatch tail (register 31 would alias @SP@).
encBr :: Word8 -> Either String Word32
encBr rn = do
  _ <- checkJReg "BR" rn
  if rn == 31
    then Left "BR: Rn=31 (SP) is reserved"
    else Right (0xD61F0000 .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5))

-- ------------------------------------------------------------ jump-table descriptors

-- | One dense-switch arm: a case key and the absolute code address of
-- its block. Offsets are recorded relative to the table address.
data JumpArm = JumpArm
  { armKey :: Int
  , armTarget :: Word64
  }
  deriving (Eq, Show)

-- Note [B3 AArch64 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The dense-switch validation used to walk the arm list four times:
-- @length@ for the imm12 bound, a second recursion for ascending
-- order, @map armKey@ plus @foldl max@ for the span maximum, and a
-- third @length@ for the density check. B3 fuses count, ascending
-- order, and maximum into one strict left-to-right traversal and then
-- applies the three refusals in the same precedence order (count, then
-- order, then density), so a 4095-arm table is validated in O(N) time
-- with O(1) space and every refusal reason is unchanged. The table
-- decoders below likewise walk raw bytes by offset (no index-list
-- allocation) and the emit path counts once. Blob assembly uses a
-- strict 'Builder' fold (no @[ByteString]@ chunk list).
--
-- See Note [B3 AArch64 NCG Perf] in AArch64NcgPeephole for the
-- slice-wide single-pass discipline.

-- | Pin the dense contract: at least one arm, strictly ascending keys,
-- a contiguous key span (@max - min + 1 == length@) so @key - min@
-- indexes the table directly, and at most 4095 arms (the @CMP@ imm12
-- range). Unsorted, gapped, empty, or oversized arm lists fail closed.
-- Single strict traversal computing @(count, ascending, max)@; the
-- three refusals keep their original precedence.
checkJumpArms :: [JumpArm] -> Either String [JumpArm]
checkJumpArms arms =
  case arms of
    [] -> Left "jump-table: empty arm list"
    (first : rest) -> do
      let lo = armKey first
          (n, ascOk, hi) = go 1 True lo lo rest
      if n > 4095
        then Left "jump-table: arm count exceeds CMP imm12 range"
        else Right ()
      if not ascOk
        then Left "jump-table: arms are not strictly ascending"
        else Right ()
      if hi - lo + 1 /= n
        then Left "jump-table: keys are not dense (gaps in the case span)"
        else Right arms
  where
    go :: Int -> Bool -> Int -> Int -> [JumpArm] -> (Int, Bool, Int)
    go n ok _ hi [] = (n, ok, hi)
    go n ok prev hi (a : as) =
      let k = armKey a
          hi' = if k > hi then k else hi
          n' = n + 1
       in if prev < k
            then ok `seq` n' `seq` go n' ok k hi' as
            else n' `seq` go n' False k hi' as

-- | Strict arm count in one traversal (replaces @length@ over the
-- about-to-be-emitted arm list).
countArms :: [JumpArm] -> Int
countArms = go 0
  where
    go :: Int -> [JumpArm] -> Int
    go acc [] = acc
    go acc (_ : rest) = go (acc + 1) rest

-- | Fail unless the table address is 4-aligned (every entry is a
-- 4-byte @LDRSW@ element).
checkLdrswTableAlign :: Word64 -> Either String Word64
checkLdrswTableAlign addr =
  if addr `mod` 4 /= 0
    then Left "jump-table: table address is not 4-aligned"
    else Right addr

-- | Signed 32-bit range bound for one table offset.
offMin :: Integer
offMin = -2147483648

-- | Signed 32-bit range bound for one table offset.
offMax :: Integer
offMax = 2147483647

-- | Record each @target - tableAddr@ as a signed 32-bit offset word.
-- Targets past +/-2 GB fail closed (the NCG never emits a large-model
-- table without a linker veneer).
encodeJumpOffsets :: Word64 -> [JumpArm] -> Either String [Word32]
encodeJumpOffsets tableAddr arms = do
  _ <- checkLdrswTableAlign tableAddr
  _ <- checkJumpArms arms
  mapM encodeOne arms
  where
    encodeOne arm = do
      let d = fromIntegral (armTarget arm) - fromIntegral tableAddr :: Integer
      if d < offMin || d > offMax
        then Left "jump-table: target offset exceeds signed 32-bit range"
        else Right (fromIntegral (d `mod` 4294967296))

-- | Little-endian serializers shared by the table and DICE containers.
word32LE :: Word32 -> B.ByteString
word32LE w =
  B.pack
    [ fromIntegral (w .&. 0xFF)
    , fromIntegral ((w `shiftR` 8) .&. 0xFF)
    , fromIntegral ((w `shiftR` 16) .&. 0xFF)
    , fromIntegral ((w `shiftR` 24) .&. 0xFF)
    ]

-- | Encode table offsets as consecutive little-endian 32-bit words.
-- One strict 'Builder' fold: one linear pass, no @[ByteString]@ chunk
-- list, no bare lazy Prelude fold (INV-QUAL-004; matches the strict
-- fold discipline of 'encodeModInitFunc').
encodeJumpTableBytes :: [Word32] -> B.ByteString
encodeJumpTableBytes ws =
  BL.toStrict (BB.toLazyByteString (foldMap BB.word32LE ws))

-- | Bounds-checked little-endian 32-bit read.
readWord32LE :: String -> B.ByteString -> Int -> Either String Word32
readWord32LE what bs off
  | off < 0 || off + 4 > B.length bs = Left (what ++ ": out of bounds (u32)")
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

-- | Decode table bytes back to offset words; anything whose length is
-- not a positive multiple of 4 is a truncated or empty table and fails
-- closed. Single tail-recursive walk by byte offset (no index-list
-- allocation); first failure surfaces at the lowest failing offset,
-- exactly as the old @mapM@ over ascending indices.
decodeJumpTableBytes :: B.ByteString -> Either String [Word32]
decodeJumpTableBytes bs = do
  if B.length bs == 0 || B.length bs `mod` 4 /= 0
    then Left "jump-table: truncated or empty table bytes"
    else Right ()
  go 0 []
  where
    end = B.length bs
    go :: Int -> [Word32] -> Either String [Word32]
    go off acc
      | off >= end = Right (reverse acc)
      | otherwise = do
          w <- readWord32LE "jump-table" bs off
          go (off + 4) (w : acc)

-- | The three dispatch registers: table\/code base, case index, and
-- offset temporary. All three must be distinct observed registers.
data JumpRegs = JumpRegs
  { jrBase :: Word8
  , jrIdx :: Word8
  , jrTmp :: Word8
  }
  deriving (Eq, Show)

-- | Fail unless the three dispatch registers are distinct and none is
-- register 31 (the @CMP@ uses the @W@ view of @jrIdx@ and the @LDRSW@/
-- @ADD@\/@BR@ use the @X@ views, so @SP@\/@XZR@ can never appear).
checkJumpRegs :: JumpRegs -> Either String JumpRegs
checkJumpRegs regs = do
  mapM_ (checkJReg "jump-table") [jrBase regs, jrIdx regs, jrTmp regs]
  if jrBase regs == 31 || jrIdx regs == 31 || jrTmp regs == 31
    then Left "jump-table: register 31 is reserved (no XZR/SP form)"
    else Right ()
  if jrBase regs == jrIdx regs || jrBase regs == jrTmp regs || jrIdx regs == jrTmp regs
    then Left "jump-table: dispatch registers must be distinct"
    else Right regs

-- | True when @tableAddr@ lies within the @ADR@ +/-1 MB span of @place@
-- (the single-word base); otherwise the sequence uses @ADRP@+@ADD@.
baseFitsAdr :: Word64 -> Word64 -> Bool
baseFitsAdr place tableAddr =
  let d = fromIntegral tableAddr - fromIntegral place :: Integer
   in d >= -1048576 && d <= 1048575

-- | Emit the canonical dispatch sequence for @place@ (address of the
-- first word), @tableAddr@, the dense @arms@, and the @defaultAddr@
-- fallback. Six words with an @ADR@ base, seven with @ADRP@+@ADD@.
emitJumpSeq :: JumpRegs -> Word64 -> Word64 -> [JumpArm] -> Word64 -> Either String [Word32]
emitJumpSeq regs place tableAddr arms defaultAddr = do
  _ <- checkJumpRegs regs
  _ <- checkJumpArms arms
  _ <- checkLdrswTableAlign tableAddr
  let n = countArms arms
      base = jrBase regs
      idx = jrIdx regs
      tmp = jrTmp regs
  baseWords <-
    if baseFitsAdr place tableAddr
      then do
        let d = fromIntegral tableAddr - fromIntegral place :: Integer
        w <- Reloc.encAdr base (fromIntegral d)
        Right [w]
      else do
        adrp <- Reloc.encAdrp base place tableAddr
        lo <- Reloc.checkPageOff12Add tableAddr
        add <- Reloc.encAddImm base base lo
        Right [adrp, add]
  let nb = length baseWords
      cmpSite = place + fromIntegral (4 * nb)
      bhiSite = cmpSite + 4
      dHi = fromIntegral defaultAddr - fromIntegral bhiSite :: Integer
  cmp <- encCmpWImm idx (fromIntegral n)
  bhi <-
    if dHi >= -1048576 && dHi <= 1048575
      then encBCond condHi (fromIntegral dHi)
      else Left "jump-table: default target exceeds B.cond range"
  ldrsw <- encLdrswReg tmp base idx
  add <- encAddReg tmp base tmp
  br <- encBr tmp
  Right (concat [baseWords, [cmp, bhi, ldrsw, add, br]])

-- | Sequence length in words: 6 with an @ADR@ base, 7 with @ADRP@+@ADD@.
jumpSeqLen :: Bool -> Int
jumpSeqLen useAdr =
  if useAdr then 6 else 7

-- | Simulated execution of one dispatch (INV-QUAL-002): an in-range
-- @idx@ yields @tableAddr + signExtend32(offsets[idx])@, an out-of-range
-- @idx@ yields the default address, and an empty offset table is
-- refused. The Haskell model and the Python oracle in the triad must
-- agree word for word.
simulateJump :: Word64 -> [Word32] -> Int -> Word64 -> Either String Word64
simulateJump tableAddr offsets idx defaultAddr = do
  if null offsets
    then Left "jump-table: cannot simulate an empty offset table"
    else Right ()
  -- Single indexed walk (no @length@ plus @drop@ double traversal):
  -- out-of-range (including negative) indices fall back to the default.
  go 0 offsets
  where
    go :: Int -> [Word32] -> Either String Word64
    go _ [] = Right defaultAddr
    go i (w : rest)
      | i == idx = do
          let d = fromIntegral w :: Int
              signed = if d >= 2147483648 then d - 4294967296 else d
          Right (tableAddr + fromIntegral signed)
      | otherwise = go (i + 1) rest

-- ------------------------------------------------------------ object formats and data-in-code

-- | Target object format for jump-table emission.
data JTObjFmt
  = JTMachO
  | JTElf64
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Segment holding the read-only table: @__TEXT@ on Mach-O (in-text
-- @__text@ tables) or @__TEXT,__const@; ELF has no segments here.
jtConstSeg :: JTObjFmt -> Maybe String
jtConstSeg fmt =
  case fmt of
    JTMachO -> Just "__TEXT"
    JTElf64 -> Nothing

-- | Read-only table section per format: @__const@ on Mach-O (or
-- @__text@ with a @LC_DATA_IN_CODE@ kind-1 entry), @.rodata@ on ELF64.
jtConstSec :: JTObjFmt -> String
jtConstSec fmt =
  case fmt of
    JTMachO -> "__const"
    JTElf64 -> ".rodata"

-- | Mach-O @DICE_KIND_DATA@: the kind the NCG records for its in-text
-- 32-bit offset tables (See Note [AArch64 NCG data in code]).
diceKindData :: Word32
diceKindData = 1

-- | The five architected @DICE_KIND_*@ values (@loader.h@): 1 @DATA@,
-- 2 @JUMP_TABLE8@, 3 @JUMP_TABLE16@, 4 @JUMP_TABLE32@,
-- 5 @ABS_JUMP_TABLE32@. Only kind 1 is an NCG table; the rest parse but
-- never classify one.
knownDiceKinds :: [Word32]
knownDiceKinds = [1, 2, 3, 4, 5]

-- | One @data_in_code_entry@: byte offset of the table span, its byte
-- length, and the @DICE_KIND_*@ value.
data DiceEntry = DiceEntry
  { diceOff :: Word32
  , diceLen :: Word32
  , diceKind :: Word32
  }
  deriving (Eq, Show)

-- | Fail unless the kind is @DICE_KIND_DATA@ (1): only data words may
-- back an NCG table. Other architected kinds (2..5) parse but never
-- classify an NCG table; anything else is unknown.
checkDiceKind :: Word32 -> Either String Word32
checkDiceKind k =
  if k == diceKindData
    then Right k
    else
      if k == 2 || k == 3 || k == 4 || k == 5
        then Left "data-in-code: kind is not DATA (not an NCG table)"
        else Left "data-in-code: unknown DICE kind"

-- | Encode one entry as 8 bytes (@offsetLE32 <> lengthLE16 <>
-- kindLE16@).
encodeDiceEntry :: DiceEntry -> B.ByteString
encodeDiceEntry e =
  B.concat [word32LE (diceOff e), word16LE (diceLen e), word16LE (diceKind e)]
  where
    word16LE :: Word32 -> B.ByteString
    word16LE v =
      B.pack
        [ fromIntegral (v .&. 0xFF)
        , fromIntegral ((v `shiftR` 8) .&. 0xFF)
        ]

-- | Decode one 8-byte entry; anything shorter (or longer) is a
-- truncated or corrupt entry and fails closed. Well-formed entries of
-- any architected kind decode; 'checkDiceKind' decides whether one
-- classifies an NCG table.
decodeDiceEntry :: B.ByteString -> Either String DiceEntry
decodeDiceEntry bs = do
  if B.length bs /= 8
    then Left "data-in-code: truncated entry (want exactly 8 bytes)"
    else Right ()
  off <- readWord32LE "data-in-code" bs 0
  lenLo <- readWord32LE "data-in-code" bs 4
  let len = lenLo .&. 0xFFFF
      kind = (lenLo `shiftR` 16) .&. 0xFFFF
  if kind == 1 || kind == 2 || kind == 3 || kind == 4 || kind == 5
    then Right (DiceEntry off len kind)
    else Left "data-in-code: unknown DICE kind"

-- | Enforce the format separation (See Note [AArch64 NCG data in
-- code]): on Mach-O an in-@__text@ table without a @LC_DATA_IN_CODE@
-- entry fails closed (and a writable-executable @.text@ table without
-- one doubly so); on ELF64 any in-@.text@ table fails closed (tables
-- live in read-only @.rodata@, and ELF has no data-in-code concept).
checkTablePlacement :: JTObjFmt -> Bool -> Bool -> Bool -> Either String ()
checkTablePlacement fmt tableInText textWritable dicePresent =
  case fmt of
    JTMachO ->
      if tableInText && textWritable && not dicePresent
        then Left "data-in-code: writable executable .text table without LC_DATA_IN_CODE"
        else
          if tableInText && not dicePresent
            then Left "data-in-code: in-text table without LC_DATA_IN_CODE"
            else Right ()
    JTElf64 ->
      if tableInText
        then Left "data-in-code: ELF jump table must live in .rodata, not .text"
        else Right ()

-- ------------------------------------------------------------ blob verifier

-- | Magic prefix of a canonical Slice 4 jump-table word blob.
jtMagic :: B.ByteString
jtMagic = B.pack [0x41, 0x41, 0x52, 0x43, 0x48, 0x36, 0x34, 0x34]
-- ASCII "AARCH644".

-- | Encode words as @magic <> countLE32 <> wordsLE32@. Strict
-- 'Builder' fold over the word list: one linear pass computing the
-- count and the body together, no @[ByteString]@ chunk list.
encodeJtBlob :: [Word32] -> B.ByteString
encodeJtBlob ws =
  BL.toStrict
    (BB.toLazyByteString (BB.byteString jtMagic <> BB.word32LE (fromIntegral n) <> body))
  where
    (n, body) = go 0 mempty ws
    go :: Int -> BB.Builder -> [Word32] -> (Int, BB.Builder)
    go acc bb [] = (acc, bb)
    go acc bb (w : rest) =
      let acc' = acc + 1
       in acc' `seq` go acc' (bb <> BB.word32LE w) rest

-- | Bounds-checked little-endian 32-bit blob read.
readJtWord32LE :: B.ByteString -> Int -> Either String Word32
readJtWord32LE bs off
  | off < 0 || off + 4 > B.length bs = Left "blob: out of bounds (u32)"
  | otherwise = readWord32LE "blob" bs off

-- | Verify a blob header and decode its words.
verifyJtBlob :: B.ByteString -> Either String [Word32]
verifyJtBlob bs = do
  if B.length bs < 12
    then Left "blob: truncated header"
    else Right ()
  if B.take 8 bs /= jtMagic
    then Left "blob: bad magic"
    else Right ()
  n <- readJtWord32LE bs 8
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
          w <- readJtWord32LE bs off
          go (off + 4) (w : acc)
