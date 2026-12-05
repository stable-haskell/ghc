-- SPDX-License-Identifier: Apache-2.0
-- | ARMv8.1 LSE atomics, LL\/SC fallback, barriers, and Darwin\/ELF64
-- GOT\/TLVP PIC relocations for the direct native code generator.
--
-- Covers the 64-bit compare-and-swap (@CASAL@), fetch-add (@LDADDAL@),
-- swap (@SWPAL@) and fetch-clear (@LDCLRAL@) encoders, the
-- load-acquire\/store-release exclusive fallback (@LDAXR@\/@STLXR@),
-- the @DMB ISH@\/@DMB ISHST@ publication fences and @ISB@, the Mach-O
-- (@ARM64_RELOC_GOT_LOAD_PAGE21@, @ARM64_RELOC_GOT_LOAD_PAGEOFF12@,
-- @ARM64_RELOC_TLVP_LOAD_PAGE21@, @ARM64_RELOC_TLVP_LOAD_PAGEOFF12@)
-- and ELF64 (@R_AARCH64_ADR_GOT_PAGE@, @R_AARCH64_LD64_GOT_LO12_NC@)
-- relocation numbers that classify GOT\/TLV @ADRP@+@LDR@ sites, and the
-- three-word @ADRP@\/@LDR@\/@BR x16@ dynamic PIC thunk stub.
--
-- Every encoder is total-and-checked: misaligned 64-bit atomic EAs,
-- register 31 (@XZR@\/@SP@) used as an LSE data register, out-of-range
-- 21-bit @ADRP@ page deltas, unaligned 12-bit @LDR@ companions,
-- reserved @DMB@ @CRm@ values, unknown relocation types, and truncated
-- relocation entries all fail closed with a @Left@ reason, so a bad
-- layout can never silently emit a corrupt atomic or stub. Field
-- layouts are re-derived from the ARM ARM and pinned against the Apple
-- toolchain (@clang -arch arm64@ + @otool@\/@objdump@, Mach-O @otool -r@
-- type codes and an ELF @.rela.text@ parse) rather than copied from any
-- existing emitter, so this module stays an independent differential
-- oracle for the linker.
--
-- See Note [AArch64 NCG LSE atomics].
-- See Note [AArch64 NCG GOT/TLVP PIC stubs].
-- See Note [AArch64 NCG reloc parity] in AArch64NcgReloc.
module AArch64NcgAtomics
  ( -- * Exclusive-access EA and register checks
    checkAtomicEa
  , checkAtomicDataReg
  , checkAtomicBaseReg
    -- * ARMv8.1 LSE atomic encoders (64-bit, acquire+release)
  , encCasal
  , encLdaddal
  , encSwpal
  , encLdclral
    -- * LL\/SC fallback (acquire\/release pair)
  , encLdaxr
  , encStlxr
    -- * Barriers (JMM release-acquire ordering)
  , dmbIsh
  , dmbIshst
  , isb
  , validDmbCrms
  , checkDmbCrm
  , encDmb
    -- * GOT\/TLVP relocation numbers
  , machoRelocTlvpLoadPage21
  , machoRelocTlvpLoadPageOff12
  , elfRelocAdrGotPage
  , elfRelocLd64GotLo12Nc
  , NcgPicKind (..)
  , machoPicNumbers
  , elfGotNumbers
    -- * PIC pair verification and thunk stubs
  , verifyGotPair
  , verifyTlvPair
  , stubCallReg
  , stubLengthBytes
  , encBr
  , emitGotStub
  , verifyGotStub
    -- * Relocation entries (fail-closed container)
  , PicRelocEntry (..)
  , knownTypes
  , checkPicRelocType
  , encodePicEntry
  , parsePicEntry
    -- * Blob container verifier
  , atomMagic
  , encodeAtomBlob
  , verifyAtomBlob
  ) where

import qualified AArch64NcgReloc as Reloc
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Word (Word8, Word32, Word64)

-- Note [AArch64 NCG LSE atomics]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The NCG emits 64-bit ARMv8.1 Large System Extension atomics for the
-- @fetchAdd#/fetchAnd#/casMutVar#@ primops and the RTS @StgWord64@
-- fields. The acquire+release (@AL@) forms are the only ones the NCG
-- uses, matching the JMM release-acquire contract (INV-RTS-004): an
-- @LDADDAL@ both acquires prior loads and releases prior stores, so no
-- extra fence is needed around it; mixed LL\/SC sequences pair
-- @LDAXR@ (acquire) with @STLXR@ (release) and bracket publication
-- stores with @DMB ISH@. Layouts, re-derived from the ARM ARM and
-- pinned against @clang -arch arm64@ disassembly:
--
-- * LSE data-processing (@LDADDAL@\/@SWPAL@\/@LDCLRAL@): @size=11@,
--   @bits29:24 = 111000@, @A = bit23@, @R = bit22@, @bit21 = 1@,
--   @Rs@, 4-bit @opc@ (@ADD = 0000@, @CLR = 0001@, @SWP = 1000@),
--   @bits11:10 = 00@, @Rn@, @Rt@. @AL@ sets both @A@ and @R@, giving
--   base @0xF8E00000@ (@ADD@), @0xF8E08000@ (@SWP@), @0xF8E01000@
--   (@CLR@). Observed: @ldaddal x4,x5,[x6] = 0xF8E400C5@,
--   @swpal x7,x8,[x9] = 0xF8E78128@.
-- * Compare-and-swap (@CASAL@): @size=11@, @bits29:24 = 001000@,
--   @bit23 = 1@, @A = bit22@, @bit21 = 1@, @Rs@, @bits14:10 = 1R111@
--   (@R = bit15@ is the release marker), @Rn@, @Rt@, giving base
--   @0xC8E0FC00@. Observed: @casal x0,x1,[x2] = 0xC8E0FC41@.
-- * Exclusive pair: @LDAXR@ is @0xC85FFC00@ with the fixed @Rs = 31@
--   marker (@bit15 = 1@ is the acquire marker); @STLXR@ is
--   @0xC803FC00@ (@bit15 = 1@ is the release marker) plus the status
--   register @Rs@. Observed: @ldaxr x13,[x14] = 0xC85FFDCD@,
--   @stlxr w15,x16,[x17] = 0xC80FFE30@.
-- * Barriers: @DMB <opt>@ is @0xD50330BF@ with the 4-bit @CRm@ option
--   at @bits11:8@ (@ISH = 0xB@, @ISHST = 0xA@); only the 12 architected
--   options are accepted and reserved @CRm@ values fail closed.
--   @ISB@ is the fixed @0xD5033FDF@.
--
-- The NCG contract is stricter than the architecture: @Rs@\/@Rt@ are
-- always observed data registers (@0..30@; register 31 would silently
-- discard into @XZR@ or alias @SP@), @Rn@ is always an object base
-- (@0..30@, never @SP@), and the 64-bit effective address is always
-- 8-aligned (every Haskell closure is 16-byte aligned). Violations fail
-- closed here rather than emitting a silently wrong atomic.

-- Note [AArch64 NCG GOT/TLVP PIC stubs]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Position-independent NCG code reaches globals through @ADRP@+@LDR@
-- pairs classified per object format. Mach-O names the instruction
-- shape (@ARM64_RELOC_GOT_LOAD_PAGE21 = 5@ on the @ADRP@,
-- @ARM64_RELOC_GOT_LOAD_PAGEOFF12 = 6@ on the @LDR@ companion,
-- @ARM64_RELOC_TLVP_LOAD_PAGE21 = 8@ and
-- @ARM64_RELOC_TLVP_LOAD_PAGEOFF12 = 9@ for thread-local descriptors,
-- all observed via @otool -r@ on @clang -arch arm64@ output); ELF64
-- names the computation (@R_AARCH64_ADR_GOT_PAGE = 311@ on the @ADRP@,
-- @R_AARCH64_LD64_GOT_LO12_NC = 312@ on the @LDR@ companion, both
-- observed in a parsed @.rela.text@ from
-- @clang --target=aarch64-linux-gnu@). The instruction words are
-- identical across formats -- only the recorded relocation type
-- differs -- so 'verifyGotPair' and 'verifyTlvPair' share the
-- @ADRP@\/@LDR@ shape check and differ only in the documented type the
-- linker records. The dynamic call stub is the canonical three-word
-- @adrp x16; ldr x16,[x16,#lo12]; br x16@ (@x16@ is the
-- intra-procedure-call register, so the stub preserves AAPCS64).

-- ------------------------------------------------------------ EA checks

-- | Fail unless the 64-bit atomic effective-address offset is 8-aligned.
-- The EA itself is a runtime address; the NCG proves alignment by
-- construction (16-byte closures), and this check pins every static
-- field offset the NCG folds into an atomic access.
checkAtomicEa :: Word32 -> Either String Word32
checkAtomicEa off =
  if off `mod` 8 /= 0
    then Left "atomics: EA offset is not 8-aligned for 64-bit access"
    else Right off

-- | Fail on register 31: an LSE data register must be an observed
-- @X0..X30@ value, never @XZR@ (which would silently discard the old
-- value) or @SP@.
checkAtomicDataReg :: String -> Word8 -> Either String Word32
checkAtomicDataReg what r =
  if r > 30
    then Left ("atomics: " ++ what ++ "=31 (XZR/SP) is reserved")
    else Right (fromIntegral r .&. 0x1F)

-- | Fail on register 31: an atomic base is always an object address in
-- @X0..X30@, never @SP@ (the NCG keeps Haskell state off the Java and
-- native stacks per INV-STACK-001).
checkAtomicBaseReg :: Word8 -> Either String Word32
checkAtomicBaseReg rn =
  if rn > 30
    then Left "atomics: Rn=31 (SP) is reserved as an atomic base"
    else Right (fromIntegral rn .&. 0x1F)

-- ------------------------------------------------------------ LSE encoders

-- | @CASAL Xt, Xs, [Xn]@: 64-bit compare-and-swap, acquire+release.
encCasal :: Word8 -> Word8 -> Word8 -> Either String Word32
encCasal rs rt rn = do
  s <- checkAtomicDataReg "Rs" rs
  t <- checkAtomicDataReg "Rt" rt
  n <- checkAtomicBaseReg rn
  Right (0xC8E0FC00 .|. (s `shiftL` 16) .|. (n `shiftL` 5) .|. t)

-- | Shared LSE data-processing base: @A = R = 1@ plus the 4-bit @opc@.
lseBase :: Word32 -> Word32
lseBase opc = 0xF8E00000 .|. ((opc .&. 0xF) `shiftL` 12)

-- | Checked LSE data-processing shape shared by @LDADDAL@\/@SWPAL@\/
-- @LDCLRAL@: data registers observed, base never @SP@.
lseData :: Word32 -> Word8 -> Word8 -> Word8 -> Either String Word32
lseData opc rs rt rn = do
  s <- checkAtomicDataReg "Rs" rs
  t <- checkAtomicDataReg "Rt" rt
  n <- checkAtomicBaseReg rn
  Right (lseBase opc .|. (s `shiftL` 16) .|. (n `shiftL` 5) .|. t)

-- | @LDADDAL Xt, Xs, [Xn]@: 64-bit fetch-add, acquire+release.
encLdaddal :: Word8 -> Word8 -> Word8 -> Either String Word32
encLdaddal = lseData 0x0

-- | @SWPAL Xt, Xs, [Xn]@: 64-bit swap, acquire+release.
encSwpal :: Word8 -> Word8 -> Word8 -> Either String Word32
encSwpal = lseData 0x8

-- | @LDCLRAL Xt, Xs, [Xn]@: 64-bit fetch-clear (AND-NOT), acquire+release.
encLdclral :: Word8 -> Word8 -> Word8 -> Either String Word32
encLdclral = lseData 0x1

-- ------------------------------------------------------------ LL\/SC fallback

-- | @LDAXR Xt, [Xn]@: load-acquire exclusive (retry-loop fallback where
-- LSE is unavailable).
encLdaxr :: Word8 -> Word8 -> Either String Word32
encLdaxr rt rn = do
  t <- checkAtomicDataReg "Rt" rt
  n <- checkAtomicBaseReg rn
  Right (0xC85FFC00 .|. (n `shiftL` 5) .|. t)

-- | @STLXR Ws, Xt, [Xn]@: store-release exclusive (@Ws@ carries the
-- 32-bit exclusive status).
encStlxr :: Word8 -> Word8 -> Word8 -> Either String Word32
encStlxr ws rt rn = do
  s <- checkAtomicDataReg "Rs" ws
  t <- checkAtomicDataReg "Rt" rt
  n <- checkAtomicBaseReg rn
  Right (0xC803FC00 .|. (s `shiftL` 16) .|. (n `shiftL` 5) .|. t)

-- ------------------------------------------------------------ barriers

-- | @DMB ISH@: full inner-shareable fence (publication path).
dmbIsh :: Word32
dmbIsh = 0xD5033BBF

-- | @DMB ISHST@: inner-shareable store fence (release-store path).
dmbIshst :: Word32
dmbIshst = 0xD5033ABF

-- | @ISB@: instruction synchronization barrier (code-patching path).
isb :: Word32
isb = 0xD5033FDF

-- | The 12 architected @DMB@\/@DSB@ @CRm@ options; every other 4-bit
-- value is reserved and fails closed.
validDmbCrms :: [Word8]
validDmbCrms = [1, 2, 3, 5, 6, 7, 9, 10, 11, 13, 14, 15]

-- Note [B3 AArch64 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The atomics slice validated small closed sets with 'elem' scans
-- over module-level lists (@validDmbCrms@, @knownTypes@: one full
-- list traversal per validated barrier and per relocation type) and
-- assembled word blobs with per-word @B.pack@ chunks plus an index
-- list on decode. B3 matches the closed sets with direct comparisons
-- (O(1), no list allocation), keeps the table values as the audited
-- reference lists, and moves the blob codec to one strict 'Builder'
-- fold plus a single offset walk. All words and refusal reasons are
-- unchanged.
--
-- See Note [B3 AArch64 NCG Perf] in AArch64NcgPeephole for the
-- slice-wide single-pass discipline.

-- | Fail unless @crm@ is an architected barrier option. Direct
-- comparisons over the closed set (no list scan); the reference table
-- 'validDmbCrms' below pins the audited values.
checkDmbCrm :: Word8 -> Either String Word8
checkDmbCrm crm =
  if crm == 1 || crm == 2 || crm == 3 || crm == 5 || crm == 6 || crm == 7 || crm == 9 || crm == 10 || crm == 11 || crm == 13 || crm == 14 || crm == 15
    then Right crm
    else Left "barrier: reserved DMB CRm option"

-- | @DMB <opt>@ with a checked @CRm@ option (@0xB = ISH@,
-- @0xA = ISHST@, @0xF = SY@, ...).
encDmb :: Word8 -> Either String Word32
encDmb crm = do
  c <- checkDmbCrm crm
  Right (0xD50330BF .|. ((fromIntegral c .&. 0xF) `shiftL` 8))

-- ------------------------------------------------------------ PIC relocation numbers

-- | Mach-O @ARM64_RELOC_TLVP_LOAD_PAGE21@ (TLV-descriptor @ADRP@).
machoRelocTlvpLoadPage21 :: Word32
machoRelocTlvpLoadPage21 = 8

-- | Mach-O @ARM64_RELOC_TLVP_LOAD_PAGEOFF12@ (TLV-descriptor @LDR@).
machoRelocTlvpLoadPageOff12 :: Word32
machoRelocTlvpLoadPageOff12 = 9

-- | ELF @R_AARCH64_ADR_GOT_PAGE@ (GOT-fed @ADRP@).
elfRelocAdrGotPage :: Word32
elfRelocAdrGotPage = 311

-- | ELF @R_AARCH64_LD64_GOT_LO12_NC@ (GOT-fed 64-bit @LDR@ companion).
elfRelocLd64GotLo12Nc :: Word32
elfRelocLd64GotLo12Nc = 312

-- | One PIC access shape; only the recorded relocation type differs.
data NcgPicKind
  = PicGot
  | PicTlv
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Mach-O @(page21, pageoff12)@ relocation numbers for one PIC kind:
-- @(5, 6)@ for GOT loads, @(8, 9)@ for TLVP loads.
machoPicNumbers :: NcgPicKind -> (Word32, Word32)
machoPicNumbers kind =
  case kind of
    PicGot -> (Reloc.arm64RelocGotLoadPage21, Reloc.arm64RelocGotLoadPageOff12)
    PicTlv -> (machoRelocTlvpLoadPage21, machoRelocTlvpLoadPageOff12)

-- | ELF @(page, lo12)@ relocation numbers for GOT loads: @(311, 312)@.
-- ELF thread-locals lower through the @TLSGD@ sequence instead, which
-- is outside this slice, so only GOT has an ELF mapping here.
elfGotNumbers :: (Word32, Word32)
elfGotNumbers = (elfRelocAdrGotPage, elfRelocLd64GotLo12Nc)

-- ------------------------------------------------------------ PIC pair verification and stubs

-- | A GOT-fed @ADRP@+@LDR@ pair references @target@ from @place@.
verifyGotPair :: Word64 -> Word64 -> Word32 -> Word32 -> Either String ()
verifyGotPair = Reloc.verifyAdrpLdrPair

-- | A TLV-descriptor @ADRP@+@LDR@ pair references @target@ from @place@.
-- The instruction shape matches the GOT pair; the linker records the
-- @TLVP@ relocation types instead (see 'machoPicNumbers').
verifyTlvPair :: Word64 -> Word64 -> Word32 -> Word32 -> Either String ()
verifyTlvPair = Reloc.verifyAdrpLdrPair

-- | Intra-procedure-call register used by the dynamic PIC stub.
stubCallReg :: Word8
stubCallReg = 16

-- | Stub length in bytes: three 4-byte words.
stubLengthBytes :: Int
stubLengthBytes = 12

-- | @BR Xn@: indirect stub tail (register 31 would alias @SP@).
encBr :: Word8 -> Either String Word32
encBr rn = do
  Reloc.checkBranchRegReserved rn
  Right (0xD61F0000 .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5))

-- | Three-word dynamic PIC call stub (@adrp x16; ldr x16,[x16,#lo12];
-- @br x16@) reaching @target@ from @place@.
emitGotStub :: Word64 -> Word64 -> Either String [Word32]
emitGotStub place target = do
  adrp <- Reloc.encAdrp stubCallReg place target
  lo <- Reloc.checkPageOff12Ldr target
  ldr <- Reloc.encLdrU64 stubCallReg stubCallReg lo
  br <- encBr stubCallReg
  Right [adrp, ldr, br]

-- | Split a stub into its three words; anything else is a truncated
-- or corrupt stub and fails closed. Every shape is named explicitly so
-- no silent catch-all can hide a malformed stub.
stubTriple :: [Word32] -> Either String (Word32, Word32, Word32)
stubTriple [] = Left "stub: want exactly 3 words (ADRP/LDR/BR)"
stubTriple [_] = Left "stub: want exactly 3 words (ADRP/LDR/BR)"
stubTriple [_, _] = Left "stub: want exactly 3 words (ADRP/LDR/BR)"
stubTriple [adrp, ldr, br] = Right (adrp, ldr, br)
stubTriple (_ : _ : _ : _ : _) = Left "stub: want exactly 3 words (ADRP/LDR/BR)"

-- | Verify a stub: exactly three words, the @ADRP@+@LDR@ pair reaches
-- @target@ from @place@ through @x16@, and the tail is @br x16@.
verifyGotStub :: [Word32] -> Word64 -> Word64 -> Either String ()
verifyGotStub ws place target = do
  (adrp, ldr, br) <- stubTriple ws
  verifyGotPair place target adrp ldr
  want <- encBr stubCallReg
  if br /= want
    then Left "stub: tail is not BR x16"
    else Right ()

-- ------------------------------------------------------------ relocation entries

-- | One recorded PIC relocation: byte offset of the patched site, the
-- object-format relocation type, and the linked symbol index.
data PicRelocEntry = PicRelocEntry
  { preOffset :: Word64
  , preType :: Word32
  , preSym :: Word32
  }
  deriving (Eq, Show)

-- | Fail unless the type is one the NCG linker emits: Mach-O
-- @BRANCH26@\/@PAGE21@\/@PAGEOFF12@\/GOT\/TLVP, or ELF @ADR@\/@ADRP@\/
-- @ADD@\/@LDR@\/call\/jump\/GOT relocations.
knownTypes :: [Word32]
knownTypes =
  [ Reloc.arm64RelocBranch26
  , Reloc.arm64RelocPage21
  , Reloc.arm64RelocPageOff12
  , Reloc.arm64RelocGotLoadPage21
  , Reloc.arm64RelocGotLoadPageOff12
  , machoRelocTlvpLoadPage21
  , machoRelocTlvpLoadPageOff12
  , Reloc.rAarch64AdrPrelLo21
  , Reloc.rAarch64AdrPrelPgHi21
  , Reloc.rAarch64AddAbsLo12Nc
  , Reloc.rAarch64Ldst64AbsLo12Nc
  , Reloc.rAarch64Jump26
  , Reloc.rAarch64Call26
  , elfRelocAdrGotPage
  , elfRelocLd64GotLo12Nc
  ]

-- | Fail unless the type is one the NCG linker emits: direct
-- comparisons over the same closed set as 'knownTypes' (O(1), no
-- per-query list scan). Mach-O @BRANCH26@\/@PAGE21@\/@PAGEOFF12@\/
-- GOT\/TLVP, or ELF @ADR@\/@ADRP@\/@ADD@\/@LDR@\/call\/jump\/GOT
-- relocations.
checkPicRelocType :: Word32 -> Either String Word32
checkPicRelocType t =
  if t == Reloc.arm64RelocBranch26
    || t == Reloc.arm64RelocPage21
    || t == Reloc.arm64RelocPageOff12
    || t == Reloc.arm64RelocGotLoadPage21
    || t == Reloc.arm64RelocGotLoadPageOff12
    || t == machoRelocTlvpLoadPage21
    || t == machoRelocTlvpLoadPageOff12
    || t == Reloc.rAarch64AdrPrelLo21
    || t == Reloc.rAarch64AdrPrelPgHi21
    || t == Reloc.rAarch64AddAbsLo12Nc
    || t == Reloc.rAarch64Ldst64AbsLo12Nc
    || t == Reloc.rAarch64Jump26
    || t == Reloc.rAarch64Call26
    || t == elfRelocAdrGotPage
    || t == elfRelocLd64GotLo12Nc
    then Right t
    else Left "reloc: unknown relocation type"

-- | Encode one entry as 16 bytes (@offsetLE64 <> typeLE32 <> symLE32@).
encodePicEntry :: PicRelocEntry -> B.ByteString
encodePicEntry e =
  B.concat [word64LE (preOffset e), word32LE (preType e), word32LE (preSym e)]
  where
    word32LE :: Word32 -> B.ByteString
    word32LE w =
      B.pack
        [ fromIntegral (w .&. 0xFF)
        , fromIntegral ((w `shiftR` 8) .&. 0xFF)
        , fromIntegral ((w `shiftR` 16) .&. 0xFF)
        , fromIntegral ((w `shiftR` 24) .&. 0xFF)
        ]
    word64LE :: Word64 -> B.ByteString
    word64LE w =
      B.concat
        [ word32LE (fromIntegral (w .&. 0xFFFFFFFF))
        , word32LE (fromIntegral ((w `shiftR` 32) .&. 0xFFFFFFFF))
        ]

-- | Parse one 16-byte entry; anything shorter (or longer) is a
-- truncated\/corrupt relocation section and fails closed.
parsePicEntry :: B.ByteString -> Either String PicRelocEntry
parsePicEntry bs = do
  if B.length bs /= 16
    then Left "reloc: truncated relocation entry (want 16 bytes)"
    else Right ()
  off <- readWord64LE bs 0
  typ <- readWord32LE bs 8
  sym <- readWord32LE bs 12
  _ <- checkPicRelocType typ
  Right (PicRelocEntry off typ sym)

-- | Read one little-endian 32-bit word; bounds-checked.
readWord32LE :: B.ByteString -> Int -> Either String Word32
readWord32LE bs off
  | off < 0 || off + 4 > B.length bs = Left "reloc: out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

-- | Read one little-endian 64-bit word; bounds-checked.
readWord64LE :: B.ByteString -> Int -> Either String Word64
readWord64LE bs off = do
  lo <- readWord32LE bs off
  hi <- readWord32LE bs (off + 4)
  Right ((fromIntegral hi `shiftL` 32) .|. fromIntegral lo)

-- ------------------------------------------------------------ blob verifier

-- | Magic prefix of a canonical Slice 3 atomics\/stub word blob.
atomMagic :: B.ByteString
atomMagic = B.pack [0x41, 0x41, 0x52, 0x43, 0x48, 0x36, 0x34, 0x33]
-- ASCII "AARCH643".

-- | Encode words as @magic <> countLE32 <> wordsLE32@. Single
-- strict 'Builder' pass computing the count and the body together
-- (no @[ByteString]@ chunk list, no per-word @B.pack@).
encodeAtomBlob :: [Word32] -> B.ByteString
encodeAtomBlob ws =
  BL.toStrict
    (BB.toLazyByteString (BB.byteString atomMagic <> BB.word32LE (fromIntegral n) <> body))
  where
    (n, body) = go 0 mempty ws
    go :: Int -> BB.Builder -> [Word32] -> (Int, BB.Builder)
    go acc bb [] = (acc, bb)
    go acc bb (w : rest) =
      let acc' = acc + 1
       in acc' `seq` go acc' (bb <> BB.word32LE w) rest

-- | Read one little-endian 32-bit word; bounds-checked.
readAtomWord32LE :: B.ByteString -> Int -> Either String Word32
readAtomWord32LE bs off
  | off < 0 || off + 4 > B.length bs = Left "blob: out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

-- | Verify a blob header and decode its words.
verifyAtomBlob :: B.ByteString -> Either String [Word32]
verifyAtomBlob bs = do
  if B.length bs < 12
    then Left "blob: truncated header"
    else Right ()
  if B.take 8 bs /= atomMagic
    then Left "blob: bad magic"
    else Right ()
  n <- readAtomWord32LE bs 8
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
          w <- readAtomWord32LE bs off
          go (off + 4) (w : acc)
