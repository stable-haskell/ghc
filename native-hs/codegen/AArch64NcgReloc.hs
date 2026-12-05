-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell AArch64 (A64) instruction\/relocation verifier and
-- differential encoding model for the direct native code generator.
--
-- Covers the AAPCS64 register classes (Darwin macOS and Linux ELF64 share
-- the same procedure-call standard), the branch\/page relocation families
-- used by both object formats, and the Mach-O (@ARM64_RELOC_*@) and ELF64
-- (@R_AARCH64_*@) relocation numbers that classify them:
--
-- * Mach-O @arm64\/reloc.h@: @BRANCH26 = 2@, @PAGE21 = 3@, @PAGEOFF12 = 4@,
--   @GOT_LOAD_PAGE21 = 5@, @GOT_LOAD_PAGEOFF12 = 6@, @POINTER_TO_GOT = 7@.
-- * ELF for the Arm 64-bit Architecture (AArch64): @ADR_PREL_LO21 = 274@,
--   @ADR_PREL_PG_HI21 = 275@, @ADD_ABS_LO12_NC = 277@,
--   @LDST64_ABS_LO12_NC = 285@ (see @R_AARCH64_LDST*@), @JUMP26 = 282@,
--   @CALL26 = 283@.
--
-- Encoders here are total-and-checked: every out-of-range page\/branch
-- displacement, unaligned @LDR@\/@STR@ offset, and reserved @XZR@\/@SP@
-- use fails closed with a @Left@ reason, so bad layouts can never
-- silently emit a truncated instruction. The field layout is re-derived
-- from the ARM ARM (not copied from any existing emitter) so this module
-- stays an independent differential oracle for the linker.
--
-- See Note [AArch64 NCG reloc parity] for the Mach-O\/ELF mapping policy.
module AArch64NcgReloc
  ( -- * Mach-O ARM64 relocation numbers
    arm64RelocUnsigned
  , arm64RelocSubtractor
  , arm64RelocBranch26
  , arm64RelocPage21
  , arm64RelocPageOff12
  , arm64RelocGotLoadPage21
  , arm64RelocGotLoadPageOff12
  , arm64RelocPointerToGot
    -- * ELF64 AArch64 relocation numbers
  , rAarch64AdrPrelLo21
  , rAarch64AdrPrelPgHi21
  , rAarch64AddAbsLo12Nc
  , rAarch64Ldst64AbsLo12Nc
  , rAarch64Jump26
  , rAarch64Call26
    -- * AAPCS64 register classes
  , AapcsClass (..)
  , regClass
  , isArgReg
  , isCalleeSaved
  , spAlignmentBytes
    -- * NCG relocation kinds and format mapping
  , NcgRelocKind (..)
  , machoRelocNumber
  , elfRelocNumber
    -- * Checked encoders (fail closed)
  , encBranch
  , encAdrp
  , encAdr
  , encAddImm
  , encLdrU64
  , encStrU64
  , encMovz
  , encNop
  , encRet
  , encBlr
    -- * Verifiers
  , checkBranch26Range
  , checkCondBranch19Range
  , checkAdr21Range
  , checkPage21Range
  , checkPageOff12Add
  , checkPageOff12Ldr
  , checkLdrStrAlign
  , checkMovzReserved
  , checkBranchRegReserved
  , checkLdrStrReserved
  , verifyAdrpAddPair
  , verifyAdrpLdrPair
    -- * Blob container verifier
  , ncgMagic
  , encodeBlob
  , verifyBlob
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Word (Word8, Word32, Word64)

-- Note [AArch64 NCG reloc parity]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The NCG linker speaks one internal relocation language
-- ('NcgRelocKind'): @B@\/@BL@ word-relative branches, @ADRP@ page-relative
-- pages, and @ADD@\/@LDR@ @:lo12:@ page-offset companions. Each object
-- format classifies the same site differently: Mach-O names the
-- instruction shape (@ARM64_RELOC_BRANCH26@ for @B@\/@BL@,
-- @ARM64_RELOC_PAGE21@ for @ADRP@, @ARM64_RELOC_PAGEOFF12@ for the
-- companion, @ARM64_RELOC_GOT_LOAD_PAGE21@ for a GOT-fed @ADRP@), while
-- ELF names the computation (@R_AARCH64_CALL26@ for @BL@,
-- @R_AARCH64_JUMP26@ for @B@, @R_AARCH64_ADR_PREL_PG_HI21@ for @ADRP@,
-- @R_AARCH64_ADD_ABS_LO12_NC@ for the @ADD@ companion and
-- @R_AARCH64_LDST64_ABS_LO12_NC@ for the @LDR@ companion).
-- 'machoRelocNumber' and 'elfRelocNumber' pin that correspondence so a
-- single NCG site verifies identically under both the Darwin and the
-- Linux object rules.

-- ------------------------------------------------------------ reloc numbers

-- | Mach-O @ARM64_RELOC_UNSIGNED@ (plain pointers).
arm64RelocUnsigned :: Word32
arm64RelocUnsigned = 0

-- | Mach-O @ARM64_RELOC_SUBTRACTOR@ (section differences).
arm64RelocSubtractor :: Word32
arm64RelocSubtractor = 1

-- | Mach-O @ARM64_RELOC_BRANCH26@ (@B@\/@BL@, 26-bit word displacement).
arm64RelocBranch26 :: Word32
arm64RelocBranch26 = 2

-- | Mach-O @ARM64_RELOC_PAGE21@ (@ADRP@, page-relative).
arm64RelocPage21 :: Word32
arm64RelocPage21 = 3

-- | Mach-O @ARM64_RELOC_PAGEOFF12@ (@ADD@\/@LDR@ @:lo12:@ companion).
arm64RelocPageOff12 :: Word32
arm64RelocPageOff12 = 4

-- | Mach-O @ARM64_RELOC_GOT_LOAD_PAGE21@ (GOT-fed @ADRP@).
arm64RelocGotLoadPage21 :: Word32
arm64RelocGotLoadPage21 = 5

-- | Mach-O @ARM64_RELOC_GOT_LOAD_PAGEOFF12@ (GOT-fed @LDR@ companion).
arm64RelocGotLoadPageOff12 :: Word32
arm64RelocGotLoadPageOff12 = 6

-- | Mach-O @ARM64_RELOC_POINTER_TO_GOT@.
arm64RelocPointerToGot :: Word32
arm64RelocPointerToGot = 7

-- | ELF @R_AARCH64_ADR_PREL_LO21@ (@ADR@, +/-1 MB).
rAarch64AdrPrelLo21 :: Word32
rAarch64AdrPrelLo21 = 274

-- | ELF @R_AARCH64_ADR_PREL_PG_HI21@ (@ADRP@, +/-4 GB pages).
rAarch64AdrPrelPgHi21 :: Word32
rAarch64AdrPrelPgHi21 = 275

-- | ELF @R_AARCH64_ADD_ABS_LO12_NC@ (@ADD@ @:lo12:@ companion).
rAarch64AddAbsLo12Nc :: Word32
rAarch64AddAbsLo12Nc = 277

-- | ELF @R_AARCH64_LDST64_ABS_LO12_NC@ (64-bit @LDR@\/@STR@ companion).
rAarch64Ldst64AbsLo12Nc :: Word32
rAarch64Ldst64AbsLo12Nc = 285

-- | ELF @R_AARCH64_JUMP26@ (@B@).
rAarch64Jump26 :: Word32
rAarch64Jump26 = 282

-- | ELF @R_AARCH64_CALL26@ (@BL@).
rAarch64Call26 :: Word32
rAarch64Call26 = 283

-- ------------------------------------------------------------ AAPCS64

-- | AAPCS64 register role of a 5-bit register number.
data AapcsClass
  = ClsArg
  | ClsIndirectResult
  | ClsTemp
  | ClsIP
  | ClsPlatform
  | ClsCalleeSaved
  | ClsFramePointer
  | ClsLinkRegister
  | ClsSpOrZr
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Classify a 5-bit AArch64 register number per AAPCS64. Values above 31
-- cannot occur in a 5-bit field; they report 'ClsSpOrZr' so the total
-- function stays fail-closed at the use site rather than partial.
regClass :: Word8 -> AapcsClass
regClass r
  | r <= 7 = ClsArg
  | r == 8 = ClsIndirectResult
  | r <= 15 = ClsTemp
  | r <= 17 = ClsIP
  | r == 18 = ClsPlatform
  | r <= 28 = ClsCalleeSaved
  | r == 29 = ClsFramePointer
  | r == 30 = ClsLinkRegister
  | otherwise = ClsSpOrZr

-- | True for argument\/result registers @X0@--@X7@.
isArgReg :: Word8 -> Bool
isArgReg r = r <= 7

-- | True for callee-saved registers @X19@--@X28@.
isCalleeSaved :: Word8 -> Bool
isCalleeSaved r = r >= 19 && r <= 28

-- | AAPCS64 stack-pointer alignment in bytes.
spAlignmentBytes :: Int
spAlignmentBytes = 16

-- | One internal relocation shape shared by both object formats.
-- See Note [AArch64 NCG reloc parity].
data NcgRelocKind
  = RelBranch26
  | RelCondBranch19
  | RelAdr21
  | RelPage21
  | RelPageOff12Add
  | RelPageOff12Ldr
  | RelGotLoadPage21
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Mach-O relocation number for one NCG site.
-- See Note [AArch64 NCG reloc parity].
machoRelocNumber :: NcgRelocKind -> Word32
machoRelocNumber k = case k of
  RelBranch26 -> arm64RelocBranch26
  RelCondBranch19 -> arm64RelocBranch26
  RelAdr21 -> arm64RelocPage21
  RelPage21 -> arm64RelocPage21
  RelPageOff12Add -> arm64RelocPageOff12
  RelPageOff12Ldr -> arm64RelocPageOff12
  RelGotLoadPage21 -> arm64RelocGotLoadPage21

-- | ELF relocation number for one NCG site.
-- See Note [AArch64 NCG reloc parity].
elfRelocNumber :: NcgRelocKind -> Word32
elfRelocNumber k = case k of
  RelBranch26 -> rAarch64Call26
  RelCondBranch19 -> rAarch64Jump26
  RelAdr21 -> rAarch64AdrPrelLo21
  RelPage21 -> rAarch64AdrPrelPgHi21
  RelPageOff12Add -> rAarch64AddAbsLo12Nc
  RelPageOff12Ldr -> rAarch64Ldst64AbsLo12Nc
  RelGotLoadPage21 -> rAarch64AdrPrelPgHi21

-- ------------------------------------------------------------ range limits

-- | Half-open bounds for @B@\/@BL@: @q = (target - place) div 4@ must lie
-- in @[-2^25, 2^25)@ (+/-128 MB).
branchQMin :: Int
branchQMin = -33554432

branchQMax :: Int
branchQMax = 33554431

-- | Bounds for @ADRP@ page deltas: @[-2^20, 2^20)@ pages (+/-4 GB).
pageDeltaMin :: Int
pageDeltaMin = -1048576

pageDeltaMax :: Int
pageDeltaMax = 1048575

-- | Fail when @d@ is not 4-byte aligned.
requireAligned4 :: String -> Int -> Either String ()
requireAligned4 what d =
  if d `mod` 4 == 0
    then Right ()
    else Left (what ++ ": target not 4-byte aligned")

-- | @B@\/@BL@ range check on the byte distance @d = target - place@.
checkBranch26Range :: Int -> Either String Int
checkBranch26Range d = do
  requireAligned4 "Branch26" d
  let q = d `div` 4
  if q < branchQMin || q > branchQMax
    then Left "Branch26: range overflow (+/-128 MB)"
    else Right q

-- | @B.cond@\/@CBZ@ range check on the byte distance.
checkCondBranch19Range :: Int -> Either String Int
checkCondBranch19Range d = do
  requireAligned4 "CondBranch19" d
  let q = d `div` 4
  if q < -262144 || q > 262143
    then Left "CondBranch19: range overflow (+/-1 MB)"
    else Right q

-- | @ADR@ range check on the byte distance (+/-1 MB).
checkAdr21Range :: Int -> Either String ()
checkAdr21Range d =
  if d < -1048576 || d > 1048575
    then Left "Adr21: range overflow (+/-1 MB)"
    else Right ()

-- | @ADRP@ range check on page numbers.
checkPage21Range :: Word64 -> Word64 -> Either String Int
checkPage21Range place target =
  let pd = fromIntegral (target `shiftR` 12) - fromIntegral (place `shiftR` 12) :: Int
   in if pd < pageDeltaMin || pd > pageDeltaMax
        then Left "Page21: range overflow (+/-4 GB)"
        else Right pd

-- | @ADD :lo12:@ companion accepts any 12-bit page offset.
checkPageOff12Add :: Word64 -> Either String Word32
checkPageOff12Add target =
  Right (fromIntegral (target .&. 0xFFF))

-- | 64-bit @LDR :lo12:@ companion needs an 8-aligned page offset.
checkPageOff12Ldr :: Word64 -> Either String Word32
checkPageOff12Ldr target =
  let lo = target .&. 0xFFF
   in if lo `mod` 8 /= 0
        then Left "PageOff12: low12 not 8-aligned for LDR"
        else Right (fromIntegral lo)

-- | @LDR@\/@STR@ (unsigned offset, 64-bit) byte-offset check.
checkLdrStrAlign :: Word32 -> Either String Word32
checkLdrStrAlign off =
  if off `mod` 8 /= 0
    then Left "LDR/STR: offset not 8-aligned"
    else
      let scaled = off `div` 8
       in if scaled > 4095
            then Left "LDR/STR: offset out of range (max 32760)"
            else Right scaled

-- | @MOVZ@\/@MOVK@ cannot target @XZR@\/@SP@ (register 31).
checkMovzReserved :: Word8 -> Either String ()
checkMovzReserved rd =
  if rd == 31
    then Left "MOVZ/MOVK: Rd=31 (XZR/SP) is reserved"
    else Right ()

-- | Indirect branches (@BLR@\/@BR@) and @RET@ cannot target 31.
checkBranchRegReserved :: Word8 -> Either String ()
checkBranchRegReserved rn =
  if rn == 31
    then Left "BLR/BR/RET: Rn=31 (XZR/SP) is reserved"
    else Right ()

-- | NCG @LDR@\/@STR@ never moves @XZR@ (register 31 as @Rt@); @Rn@ may be
-- @SP@ (31) as a stack base.
checkLdrStrReserved :: Word8 -> Either String ()
checkLdrStrReserved rt =
  if rt == 31
    then Left "LDR/STR: Rt=31 (XZR) is reserved"
    else Right ()

-- ------------------------------------------------------------ encoders

-- | @B@ (link False) or @BL@ (link True) with a byte distance.
encBranch :: Bool -> Int -> Either String Word32
encBranch link d = do
  q <- checkBranch26Range d
  let base = if link then 0x94000000 else 0x14000000 :: Word32
  Right (base .|. (fromIntegral q .&. 0x3FFFFFF))

-- | @ADRP Xd, page@ for the page of @target@ seen from @place@.
encAdrp :: Word8 -> Word64 -> Word64 -> Either String Word32
encAdrp rd place target = do
  checkMovzReserved rd
  pd <- checkPage21Range place target
  let imm = fromIntegral pd .&. 0x1FFFFF :: Word32
  Right (0x90000000 .|. ((imm .&. 0x3) `shiftL` 29) .|. (((imm `shiftR` 2) .&. 0x7FFFF) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F))

-- | @ADR Xd, .@ with a byte distance.
encAdr :: Word8 -> Int -> Either String Word32
encAdr rd d = do
  checkMovzReserved rd
  checkAdr21Range d
  let imm = fromIntegral d .&. 0x1FFFFF :: Word32
  Right (0x10000000 .|. ((imm .&. 0x3) `shiftL` 29) .|. (((imm `shiftR` 2) .&. 0x7FFFF) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F))

-- | @ADD Xd, Xn, #imm12@ (page-offset companion allows @Rd@\/@Rn@ = @SP@).
encAddImm :: Word8 -> Word8 -> Word32 -> Either String Word32
encAddImm rd rn imm =
  if imm > 4095
    then Left "ADD: imm12 out of range"
    else Right (0x91000000 .|. ((imm .&. 0xFFF) `shiftL` 10) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F))

-- | @LDR Xt, [Xn, #off]@ (unsigned offset, 64-bit).
encLdrU64 :: Word8 -> Word8 -> Word32 -> Either String Word32
encLdrU64 rt rn off = do
  checkLdrStrReserved rt
  scaled <- checkLdrStrAlign off
  Right (0xF9400000 .|. ((scaled .&. 0xFFF) `shiftL` 10) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rt .&. 0x1F))

-- | @STR Xt, [Xn, #off]@ (unsigned offset, 64-bit).
encStrU64 :: Word8 -> Word8 -> Word32 -> Either String Word32
encStrU64 rt rn off = do
  checkLdrStrReserved rt
  scaled <- checkLdrStrAlign off
  Right (0xF9000000 .|. ((scaled .&. 0xFFF) `shiftL` 10) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rt .&. 0x1F))

-- | @MOVZ Xd, #imm16, LSL #(16*hw)@.
encMovz :: Word8 -> Word32 -> Word8 -> Either String Word32
encMovz rd imm hw = do
  checkMovzReserved rd
  if hw > 3
    then Left "MOVZ: hw out of range"
    else Right (0xD2800000 .|. ((fromIntegral hw .&. 0x3) `shiftL` 21) .|. ((imm .&. 0xFFFF) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F))

-- | @NOP@.
encNop :: Word32
encNop = 0xD503201F

-- | @RET Xn@.
encRet :: Word8 -> Either String Word32
encRet rn = do
  checkBranchRegReserved rn
  Right (0xD65F0000 .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5))

-- | @BLR Xn@.
encBlr :: Word8 -> Either String Word32
encBlr rn = do
  checkBranchRegReserved rn
  Right (0xD63F0000 .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5))

-- ------------------------------------------------------------ pair checks

-- | An @ADRP@+@ADD@ pair references @target@ iff both pages agree and the
-- @ADD@ immediate carries the low 12 bits.
verifyAdrpAddPair :: Word64 -> Word64 -> Word32 -> Word32 -> Either String ()
verifyAdrpAddPair place target adrp add = do
  pd <- checkPage21Range place target
  lo <- checkPageOff12Add target
  let imm = fromIntegral pd .&. 0x1FFFFF :: Word32
      wantAdrp = 0x90000000 .|. ((imm .&. 0x3) `shiftL` 29) .|. (((imm `shiftR` 2) .&. 0x7FFFF) `shiftL` 5)
      wantAdd = 0x91000000 .|. ((lo .&. 0xFFF) `shiftL` 10)
  if adrp .&. 0x9F000000 /= 0x90000000
    then Left "ADRP/ADD: not an ADRP"
    else
      if adrp .&. 0x9FFFFFE0 /= wantAdrp .&. 0x9FFFFFE0
        then Left "ADRP/ADD: ADRP page mismatch"
        else
          if add .&. 0xFFFFFC00 /= wantAdd .&. 0xFFFFFC00
            then Left "ADRP/ADD: ADD companion mismatch"
            else Right ()

-- | An @ADRP@+@LDR@ pair references @target@ iff pages agree, the low 12
-- bits are 8-aligned, and the @LDR@ carries the scaled offset.
verifyAdrpLdrPair :: Word64 -> Word64 -> Word32 -> Word32 -> Either String ()
verifyAdrpLdrPair place target adrp ldr = do
  pd <- checkPage21Range place target
  lo <- checkPageOff12Ldr target
  let imm = fromIntegral pd .&. 0x1FFFFF :: Word32
      scaled = lo `div` 8
      wantAdrp = 0x90000000 .|. ((imm .&. 0x3) `shiftL` 29) .|. (((imm `shiftR` 2) .&. 0x7FFFF) `shiftL` 5)
      wantLdr = 0xF9400000 .|. ((scaled .&. 0xFFF) `shiftL` 10)
  if adrp .&. 0x9F000000 /= 0x90000000
    then Left "ADRP/LDR: not an ADRP"
    else
      if adrp .&. 0x9FFFFFE0 /= wantAdrp .&. 0x9FFFFFE0
        then Left "ADRP/LDR: ADRP page mismatch"
        else
          if ldr .&. 0xFFFFFC00 /= wantLdr .&. 0xFFFFFC00
            then Left "ADRP/LDR: LDR companion mismatch"
            else Right ()

-- ------------------------------------------------------------ blob verifier

-- | Magic prefix of a canonical NCG word blob.
ncgMagic :: B.ByteString
ncgMagic = B.pack [0x41, 0x41, 0x52, 0x43, 0x48, 0x36, 0x34, 0x31]
-- ASCII "AARCH641".

-- Note [B3 AArch64 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The relocation word-blob codec used to assemble one 4-byte
-- @ByteString@ chunk per word and concatenate the chunk list (an
-- intermediate list of N strict chunks), and decoded by mapping a
-- bounds-checked read over an explicitly built index list
-- @[12, 16 ..]@ (a second N-element allocation). B3 assembles the body
-- with one strict 'Builder' fold that counts the words and emits them
-- in the same traversal, and decodes with a single tail-recursive walk
-- by byte offset. Bytes on the wire and every refusal reason are
-- unchanged.
--
-- See Note [B3 AArch64 NCG Perf] in AArch64NcgPeephole for the
-- slice-wide single-pass discipline.

-- | Encode words as @magic <> countLE32 <> wordsLE32@. Single strict
-- 'Builder' pass computing the count and the body together (no
-- @[ByteString]@ chunk list, no local @B.pack@ per word).
encodeBlob :: [Word32] -> B.ByteString
encodeBlob ws =
  BL.toStrict
    (BB.toLazyByteString (BB.byteString ncgMagic <> BB.word32LE (fromIntegral n) <> body))
  where
    (n, body) = go 0 mempty ws
    go :: Int -> BB.Builder -> [Word32] -> (Int, BB.Builder)
    go acc bb [] = (acc, bb)
    go acc bb (w : rest) =
      let acc' = acc + 1
       in acc' `seq` go acc' (bb <> BB.word32LE w) rest

-- | Read one little-endian 32-bit word; bounds-checked.
readWord32LE :: B.ByteString -> Int -> Either String Word32
readWord32LE bs off
  | off < 0 || off + 4 > B.length bs = Left "blob: out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

-- | Verify a blob header and decode its words.
verifyBlob :: B.ByteString -> Either String [Word32]
verifyBlob bs = do
  if B.length bs < 12
    then Left "blob: truncated header"
    else Right ()
  if B.take 8 bs /= ncgMagic
    then Left "blob: bad magic"
    else Right ()
  n <- readWord32LE bs 8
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
          w <- readWord32LE bs off
          go (off + 4) (w : acc)
