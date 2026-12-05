-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic Universal (fat) Mach-O container framing with per-slice
-- @LC_UUID@ content hashes and ad-hoc @LC_CODE_SIGNATURE@ directories.
--
-- This module is the Slot 8B companion to 'ImageWriterCodesign',
-- 'ImageWriterUnwindBuildId', 'ImageWriterPeChained', and
-- 'ImageWriterElfRelr': it owns the multi-architecture container lane those
-- modules do not cover. Emission is a pure function of its inputs, so two
-- runs over identical inputs stay byte-identical; every auditor returns
-- the first failure as 'Left' and negative probes expect failure.
--
-- Fat side: 'emitUniversal' frames one @arm64@ and one @x86_64@ thin slice
-- in a deterministic big-endian @FAT_MAGIC@ container (@emitUniversal64@
-- uses the @FAT_MAGIC_64@ entry layout); slice file offsets honor the
-- platform page alignment (@2^14@ for Apple Silicon, @2^12@ for @x86_64@;
-- See Note [Universal fat framing]).
--
-- Thin-slice side: 'emitThinSlice' assembles a complete standalone
-- @MH_EXECUTE@ image per architecture (mirroring the 'ImageWriterElfRelr'
-- standalone layout plus one @LC_UUID@ command) whose @LC_UUID@ payload is
-- the RFC 4122-framed SHA-256 truncation over the normalized @__text@
-- section bytes (See Note [LC_UUID content hash]).
--
-- Audit side: 'auditUniversal' accepts both fat magics, pins the exact
-- two-slice @arm64@+@x86_64@ pairing, proves slice ranges disjoint and
-- aligned, re-derives every @LC_UUID@ from the slice @__text@ bytes, and
-- re-verifies every ad-hoc page directory with 'MstgCasHasher.sha256'
-- (See Note [Thin slice layout]).
--
-- Note [Universal fat framing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The container is fully big-endian: @FAT_MAGIC@ (@0xCAFEBABE@) or
-- @FAT_MAGIC_64@ (@0xCAFEBABF@), @nfat_arch@, then one @fat_arch@
-- (@cputype@, @cpusubtype@, @offset@, @size@, @align@; 20 bytes) or
-- @fat_arch_64@ (@cputype@, @cpusubtype@, @offset@, @size@, @align@,
-- @reserved@; 32 bytes) entry per slice. @align@ is the binary exponent
-- of the slice file-offset alignment: @14@ (@16384@ bytes) for the
-- @arm64@ slice and @12@ (@4096@ bytes) for the @x86_64@ slice. The
-- @arm64@ slice sits first at the first @16384@-aligned offset past the
-- fat header; the @x86_64@ slice follows at the first @4096@-aligned
-- offset past the @arm64@ slice; both gaps are zero-filled, so the whole
-- file is a pure function of the two slice byte strings. Exactly two
-- slices are required and their @(cputype, cpusubtype)@ pairs must be
-- distinct: a duplicate pair, an unknown @cputype@, a misaligned
-- offset, or overlapping ranges all fail closed.
-- See Note [Universal fat framing].
--
-- Note [Thin slice layout]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- Each thin slice is a complete freestanding @MH_EXECUTE@ image: the
-- 32-byte header plus thirteen load commands (@__PAGEZERO@, @__TEXT@
-- with one @__text@ section, @__DATA_CONST@, @__LINKEDIT@, @LC_MAIN@,
-- @LC_BUILD_VERSION@, @LC_LOAD_DYLINKER@, @LC_DYLD_EXPORTS_TRIE@,
-- @LC_DYLD_CHAINED_FIXUPS@, @LC_FUNCTION_STARTS@, @LC_DATA_IN_CODE@,
-- @LC_UUID@, ad-hoc @LC_CODE_SIGNATURE@). The entry stub lives in
-- executable @__TEXT@ (@R-X@, file offset 0); the exports trie, the
-- chainless fixups payload, and the function-starts stream live in
-- @__LINKEDIT@ (@R--@); the @LC_CODE_SIGNATURE@ SuperBlob closes the
-- slice and its @codeLimit@ covers every slice byte before it. Segment
-- @vmsize@ values use the slice architecture page size (@16384@ for
-- @arm64@, @4096@ for @x86_64@). The lane replays the same ad-hoc
-- CodeDirectory shape that 'ImageWriterCodesign' audits, so the @arm64@
-- slice additionally verifies through that independent auditor.
-- See Note [Thin slice layout].
--
-- Note [LC_UUID content hash]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The @LC_UUID@ payload is the first 16 bytes of the SHA-256 digest
-- over the normalized section content (the @__text@ section bytes
-- alone: no names, addresses, or timestamps mixed in), reframed as an
-- RFC 4122 version-4 UUID (byte 6 high nibble pinned to @0100@, byte 8
-- top two bits pinned to @10@). 'uuidFor' fixes that order and framing;
-- 'auditUniversal' re-derives the digest from the slice @__TEXT@,
-- @__text@ section bytes independently and rejects any header, length,
-- or digest mismatch fail-closed, so a slice transplanted under a
-- foreign UUID (or vice versa) is refused.
-- See Note [LC_UUID content hash].
module ImageWriterUniversal
  ( SliceArch (..)
  , SliceInfo (..)
  , UniversalReport (..)
  , fatMagic
  , fatMagic64
  , cpuArm64
  , cpuX8664
  , subArm64
  , subX8664
  , armAlignExp
  , x86AlignExp
  , lcUuid
  , uuidFor
  , emitThinSlice
  , emitUniversal
  , emitUniversal64
  , auditUniversal
  , checkFatDisjointB3
  , checkFatDistinctB3
  , emitThinSliceB3
  , emitUniversalB3
  , emitUniversal64B3
  , auditUniversalB3
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.List (sortOn)
import Data.Word (Word32, Word64)
import ImageWriterUnwindBuildId (decodeFunctionStarts, emitFunctionStarts)
import MachOWriter (buildTrie, dylinkerCmdSize)
import MstgCasHasher (sha256)

-- ------------------------------------------------------------ constants

-- | Big-endian @FAT_MAGIC@: 32-bit @fat_arch@ entries.
-- See Note [Universal fat framing].
fatMagic :: Word32
fatMagic = 0xCAFEBABE

-- | Big-endian @FAT_MAGIC_64@: 64-bit @fat_arch_64@ entries.
-- See Note [Universal fat framing].
fatMagic64 :: Word32
fatMagic64 = 0xCAFEBABF

-- | @CPU_TYPE_ARM64@; See Note [Thin slice layout].
cpuArm64 :: Word32
cpuArm64 = 0x0100000C

-- | @CPU_TYPE_X86_64@; See Note [Thin slice layout].
cpuX8664 :: Word32
cpuX8664 = 0x01000007

-- | @CPU_SUBTYPE_ARM64_ALL@; See Note [Universal fat framing].
subArm64 :: Word32
subArm64 = 0

-- | @CPU_SUBTYPE_X86_64_ALL@; See Note [Universal fat framing].
subX8664 :: Word32
subX8664 = 3

-- | @arm64@ slice-offset alignment exponent (@2^14 = 16384@).
-- See Note [Universal fat framing].
armAlignExp :: Word32
armAlignExp = 14

-- | @x86_64@ slice-offset alignment exponent (@2^12 = 4096@).
-- See Note [Universal fat framing].
x86AlignExp :: Word32
x86AlignExp = 12

-- | @LC_UUID@ load-command number; See Note [LC_UUID content hash].
lcUuid :: Word32
lcUuid = 0x1B

mhMagic64 :: Word32
mhMagic64 = 0xFEEDFACF

mhExecute :: Word32
mhExecute = 2

mhFlags :: Word32
mhFlags = 0x200085 -- MH_PIE | MH_DYLDLINK | MH_NOUNDEFS | MH_TWOLEVEL

lcSegment64 :: Word32
lcSegment64 = 0x19

lcBuildVersion :: Word32
lcBuildVersion = 0x32

lcLoadDylinker, lcMain, lcCodeSignature :: Word32
lcLoadDylinker = 0xE
lcMain = 0x80000028
lcCodeSignature = 0x1D

lcDyldExportsTrie, lcDyldChainedFixups :: Word32
lcDyldExportsTrie = 0x80000033 -- LC_REQ_DYLD bit set (Slot 8D: bare 0x33 is unknown)
lcDyldChainedFixups = 0x80000034

lcFunctionStarts, lcDataInCode :: Word32
lcFunctionStarts = 0x26
lcDataInCode = 0x29

csMagicSuperblob, csMagicCodedir, csVersion, csFlags :: Word32
csMagicSuperblob = 0xFADE0CC0
csMagicCodedir = 0xFADE0C02
csVersion = 0x20400
csFlags = 0x2 -- CS_ADHOC only (exactly what `codesign -s -` emits)

-- | Per-architecture thin-slice target.
data SliceArch
  = SliceArm64
  | SliceX8664
  deriving (Eq, Show)

-- | Machine type carried by a thin slice.
archCpu :: SliceArch -> Word32
archCpu SliceArm64 = cpuArm64
archCpu SliceX8664 = cpuX8664

-- | Machine subtype carried by a thin slice.
archSub :: SliceArch -> Word32
archSub SliceArm64 = subArm64
archSub SliceX8664 = subX8664

-- | Segment @vmsize@\/file granularity: Apple Silicon pages vs Intel pages.
archSegAlign :: SliceArch -> Int
archSegAlign SliceArm64 = 0x4000
archSegAlign SliceX8664 = 0x1000

-- | Facts established for one fat slice.
data SliceInfo = SliceInfo
  { siCpu :: Word32
  , siSub :: Word32
  , siOff :: Int
  , siSize :: Int
  }
  deriving (Eq, Show)

-- | Facts established by a successful Universal audit.
data UniversalReport = UniversalReport
  { urMagic :: Word32
  , urSlices :: [SliceInfo]
  , urUuids :: [B.ByteString]
  }
  deriving (Eq, Show)

-- ------------------------------------------------------------ readers

getU32LE :: B.ByteString -> Int -> Either String Word32
getU32LE bs off
  | off < 0 || off + 4 > B.length bs = Left "universal: out of bounds (u32le)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

getU32BE :: B.ByteString -> Int -> Either String Word32
getU32BE bs off
  | off < 0 || off + 4 > B.length bs = Left "universal: out of bounds (u32be)"
  | otherwise =
      Right
        ( (fromIntegral (B.index bs off) `shiftL` 24)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 8)
            .|. fromIntegral (B.index bs (off + 3))
        )

getU64LE :: B.ByteString -> Int -> Either String Word64
getU64LE bs off
  | off < 0 || off + 8 > B.length bs = Left "universal: out of bounds (u64le)"
  | otherwise = do
      lo <- getU32LE bs off
      hi <- getU32LE bs (off + 4)
      Right (fromIntegral lo .|. (fromIntegral hi `shiftL` 32))

getU64BE :: B.ByteString -> Int -> Either String Word64
getU64BE bs off
  | off < 0 || off + 8 > B.length bs = Left "universal: out of bounds (u64be)"
  | otherwise = do
      hi <- getU32BE bs off
      lo <- getU32BE bs (off + 4)
      Right ((fromIntegral hi `shiftL` 32) .|. fromIntegral lo)

getBytes :: B.ByteString -> Int -> Int -> Either String B.ByteString
getBytes bs off len
  | off < 0 || len < 0 || off + len > B.length bs =
      Left "universal: out of bounds (bytes)"
  | otherwise = Right (B.take len (B.drop off bs))

getCString :: B.ByteString -> Int -> Either String String
getCString bs off = go off []
  where
    go i acc
      | i >= B.length bs = Left "universal: unterminated string"
      | B.index bs i == 0 = Right (reverse acc)
      | length acc > 512 = Left "universal: string too long"
      | otherwise = go (i + 1) (toEnum (fromIntegral (B.index bs i)) : acc)

getFixedName :: B.ByteString -> Int -> Int -> Either String String
getFixedName bs off len = do
  raw <- getBytes bs off len
  Right (takeWhile (/= '\0') (map (toEnum . fromIntegral) (B.unpack raw)))

expectEq :: (Eq a, Show a) => String -> a -> a -> Either String ()
expectEq what want got
  | want == got = Right ()
  | otherwise = Left ("universal: " ++ what ++ ": want " ++ show want ++ ", got " ++ show got)

-- ------------------------------------------------------------ builders

alignUp :: Int -> Int -> Int
alignUp v a = ((v + a - 1) `div` a) * a

putStrPadded :: Int -> String -> BB.Builder
putStrPadded n s =
  BB.byteString (B.take n (B.concat [B.pack (map (fromIntegral . fromEnum) s), B.replicate n 0]))

putU32LE :: Word32 -> B.ByteString
putU32LE w =
  B.pack
    [ fromIntegral (w .&. 0xFF)
    , fromIntegral ((w `shiftR` 8) .&. 0xFF)
    , fromIntegral ((w `shiftR` 16) .&. 0xFF)
    , fromIntegral ((w `shiftR` 24) .&. 0xFF)
    ]

word32be :: Word32 -> B.ByteString
word32be w = BL.toStrict (BB.toLazyByteString (BB.word32BE w))

word64be :: Word64 -> B.ByteString
word64be w = BL.toStrict (BB.toLazyByteString (BB.word64BE w))

-- | RFC 4122-framed truncation of the SHA-256 digest over normalized
-- section bytes: the first 16 digest bytes with the version nibble
-- pinned to @0100@ and the variant bits pinned to @10@.
-- See Note [LC_UUID content hash].
uuidFor :: B.ByteString -> B.ByteString
uuidFor content =
  B.concat
    [ B.take 6 digest
    , B.singleton (verNibble .|. 0x40)
    , B.take 1 (B.drop 7 digest)
    , B.singleton (varBits .|. 0x80)
    , B.take 7 (B.drop 9 digest)
    ]
  where
    digest = sha256 content
    verNibble = B.index digest 6 .&. 0x0F
    varBits = B.index digest 8 .&. 0x3F

-- | Build the @CS_CodeDirectory@ blob over @codeLimit@ bytes; mirrors the
-- contract 'ImageWriterCodesign' audits. See Note [Thin slice layout].
buildSliceCodedir :: Int -> B.ByteString -> Int -> Int -> [B.ByteString] -> B.ByteString
buildSliceCodedir codeLimit identBytes identPad nSlots hashes =
  B.concat
    [ word32be csMagicCodedir
    , word32be (fromIntegral cdLen)
    , word32be csVersion
    , word32be csFlags
    , word32be (fromIntegral hashOff)
    , word32be 88
    , word32be 0
    , word32be (fromIntegral nSlots)
    , word32be (fromIntegral codeLimit)
    , B.pack [32, 2, 1, 12]
    , word32be 0
    , word32be 0
    , word32be 0
    , word32be 0
    , word64be (fromIntegral codeLimit)
    , word64be 0
    , word64be (fromIntegral codeLimit)
    , word64be 1
    , B.take identPad (B.concat [identBytes, B.replicate identPad 0])
    , B.concat hashes
    ]
  where
    cdLen = 88 + identPad + 32 * nSlots
    hashOff = 88 + identPad

-- | Chainless @dyld_chained_fixups_header@ plus starts table covering
-- all four segments; See Note [Thin slice layout].
emitSliceFixups :: Int -> B.ByteString
emitSliceFixups nsegs =
  let startsLen = 4 + 4 * nsegs
   in B.concat
        [ putU32LE 0 -- fixups_version
        , putU32LE 32 -- starts_offset
        , putU32LE (fromIntegral startsLen) -- starts_count
        , putU32LE (fromIntegral (32 + startsLen)) -- imports_offset
        , putU32LE 0 -- imports_count
        , putU32LE 1 -- imports_format: DYLD_CHAINED_IMPORT
        , putU32LE 0 -- symbols_offset (empty)
        , putU32LE 0 -- symbols_format (uncompressed)
        , putU32LE (fromIntegral nsegs) -- seg_count
        , B.replicate (4 * nsegs) 0 -- seg_info_offset: no chains
        ]

-- | Code-signing page size (4 KB).
slicePageSize :: Int
slicePageSize = 4096

-- | Canonical image base shared by both slice architectures.
sliceImgBase :: Word64
sliceImgBase = 0x100000000

-- | Assemble a complete standalone @MH_EXECUTE@ thin slice for @arch@
-- carrying one freestanding entry stub; See Note [Thin slice layout].
emitThinSlice :: SliceArch -> B.ByteString -> String -> Either String B.ByteString
emitThinSlice arch code ident = do
  if B.null code
    then Left "universal: empty thin-slice entry code"
    else Right ()
  if null ident
    then Left "universal: empty thin-slice code-directory identifier"
    else Right ()
  let segAlign = archSegAlign arch
      codeLen = B.length code
      dylinkerPath = "/usr/lib/dyld" :: String
      -- Whole-command 8-byte multiple (see 'dylinkerCmdSize').
      dylinkerSize = dylinkerCmdSize dylinkerPath
      pagezeroSize = 72
      segTextSize = 72 + 80
      segDataSize = 72
      segLinkeditSize = 72
      mainSize = 24
      buildVerSize = 24
      exportsSize = 16
      chainedSize = 16
      funcStartsSize = 16
      dataInCodeSize = 16
      uuidSize = 24
      codesigSize = 16
      ncmds = 13 :: Int
      sizeofcmds =
        pagezeroSize + segTextSize + segDataSize + segLinkeditSize + mainSize + buildVerSize + dylinkerSize
          + exportsSize + chainedSize + funcStartsSize + dataInCodeSize + uuidSize + codesigSize
      hdrSize = 32 + sizeofcmds
      codeOff = alignUp hdrSize 16
      entryVmOff = fromIntegral codeOff :: Word64
      entryVma = sliceImgBase + entryVmOff
  fs <- emitFunctionStarts [entryVma]
  let trie = buildTrie "_main" entryVmOff
      trieLen = B.length trie
      fsLen = B.length fs
      chained = emitSliceFixups 4
      chainedLen = B.length chained
      textEnd = codeOff + codeLen
      textFilesize = alignUp textEnd segAlign
      textVma = sliceImgBase
      dataFileoff = textFilesize
      dataVmsize = segAlign
      linkOff = dataFileoff
      linkTrieOff = linkOff
      linkChainedOff = alignUp (linkTrieOff + trieLen) 8
      linkFsOff = alignUp (linkChainedOff + chainedLen) 8
      linkEnd = linkFsOff + fsLen
      linkVma = sliceImgBase + fromIntegral dataFileoff + fromIntegral dataVmsize
  let linkVmsize = alignUp (linkEnd - linkOff + sigSize) segAlign
      sigDataOff = alignUp linkEnd 16
      codeLimit = sigDataOff
      nSlots = (codeLimit + slicePageSize - 1) `div` slicePageSize
      identBytes = B.pack (map (fromIntegral . fromEnum) (ident ++ "\0"))
      identPad = alignUp (B.length identBytes) 8
      cdLen = 88 + identPad + 32 * nSlots
      sigSize = 20 + cdLen
      linkFilesize = sigDataOff + sigSize - linkOff
      uuidBytes = uuidFor code
      hdr =
        BL.toStrict
          ( BB.toLazyByteString
              ( mconcat
                  [ BB.word32LE mhMagic64
                  , BB.word32LE (archCpu arch)
                  , BB.word32LE (archSub arch)
                  , BB.word32LE mhExecute
                  , BB.word32LE (fromIntegral ncmds)
                  , BB.word32LE (fromIntegral sizeofcmds)
                  , BB.word32LE mhFlags
                  , BB.word32LE 0
                  -- LC_SEGMENT_64 __PAGEZERO
                  , BB.word32LE lcSegment64
                  , BB.word32LE 72
                  , putStrPadded 16 "__PAGEZERO"
                  , BB.word64LE 0
                  , BB.word64LE sliceImgBase
                  , BB.word64LE 0
                  , BB.word64LE 0
                  , BB.word32LE 0
                  , BB.word32LE 0
                  , BB.word32LE 0
                  , BB.word32LE 0
                  -- LC_SEGMENT_64 __TEXT (R-X, file offset 0)
                  , BB.word32LE lcSegment64
                  , BB.word32LE (fromIntegral segTextSize)
                  , putStrPadded 16 "__TEXT"
                  , BB.word64LE textVma
                  , BB.word64LE (fromIntegral textFilesize)
                  , BB.word64LE 0
                  , BB.word64LE (fromIntegral textFilesize)
                  , BB.word32LE 5
                  , BB.word32LE 5
                  , BB.word32LE 1
                  , BB.word32LE 0
                  , putStrPadded 16 "__text"
                  , putStrPadded 16 "__TEXT"
                  , BB.word64LE entryVma
                  , BB.word64LE (fromIntegral codeLen)
                  , BB.word32LE (fromIntegral codeOff)
                  , BB.word32LE 2
                  , BB.word32LE 0
                  , BB.word32LE 0
                  , BB.word32LE 0x80000400
                  , BB.word32LE 0
                  , BB.word32LE 0
                  , BB.word32LE 0
                  -- LC_SEGMENT_64 __DATA_CONST (RW-, reserved empty page)
                  , BB.word32LE lcSegment64
                  , BB.word32LE 72
                  , putStrPadded 16 "__DATA_CONST"
                  , BB.word64LE (sliceImgBase + fromIntegral dataFileoff)
                  , BB.word64LE (fromIntegral dataVmsize)
                  , BB.word64LE (fromIntegral dataFileoff)
                  , BB.word64LE 0
                  , BB.word32LE 3
                  , BB.word32LE 3
                  , BB.word32LE 0
                  , BB.word32LE 0
                  -- LC_SEGMENT_64 __LINKEDIT (R--, dyld tables)
                  , BB.word32LE lcSegment64
                  , BB.word32LE 72
                  , putStrPadded 16 "__LINKEDIT"
                  , BB.word64LE linkVma
                  , BB.word64LE (fromIntegral linkVmsize)
                  , BB.word64LE (fromIntegral linkOff)
                  , BB.word64LE (fromIntegral linkFilesize)
                  , BB.word32LE 1
                  , BB.word32LE 1
                  , BB.word32LE 0
                  , BB.word32LE 0
                  -- LC_MAIN
                  , BB.word32LE lcMain
                  , BB.word32LE 24
                  , BB.word64LE (fromIntegral codeOff)
                  , BB.word64LE 0
                  -- LC_BUILD_VERSION (macOS platform declaration)
                  , BB.word32LE lcBuildVersion
                  , BB.word32LE 24
                  , BB.word32LE 1 -- PLATFORM_MACOS
                  , BB.word32LE 0x0B0000 -- minos 11.0.0
                  , BB.word32LE 0x0E0000 -- sdk 14.0.0
                  , BB.word32LE 0 -- ntools
                  -- LC_LOAD_DYLINKER
                  , BB.word32LE lcLoadDylinker
                  , BB.word32LE (fromIntegral dylinkerSize)
                  , BB.word32LE 12
                  , putStrPadded (dylinkerSize - 12) dylinkerPath
                  -- LC_DYLD_EXPORTS_TRIE
                  , BB.word32LE lcDyldExportsTrie
                  , BB.word32LE 16
                  , BB.word32LE (fromIntegral linkTrieOff)
                  , BB.word32LE (fromIntegral trieLen)
                  -- LC_DYLD_CHAINED_FIXUPS
                  , BB.word32LE lcDyldChainedFixups
                  , BB.word32LE 16
                  , BB.word32LE (fromIntegral linkChainedOff)
                  , BB.word32LE (fromIntegral chainedLen)
                  -- LC_FUNCTION_STARTS
                  , BB.word32LE lcFunctionStarts
                  , BB.word32LE 16
                  , BB.word32LE (fromIntegral linkFsOff)
                  , BB.word32LE (fromIntegral fsLen)
                  -- LC_DATA_IN_CODE (present but empty: no entries)
                  , BB.word32LE lcDataInCode
                  , BB.word32LE 16
                  , BB.word32LE 0
                  , BB.word32LE 0
                  -- LC_UUID (content hash over the __text bytes)
                  , BB.word32LE lcUuid
                  , BB.word32LE 24
                  , BB.byteString uuidBytes
                  -- LC_CODE_SIGNATURE
                  , BB.word32LE lcCodeSignature
                  , BB.word32LE 16
                  , BB.word32LE (fromIntegral sigDataOff)
                  , BB.word32LE (fromIntegral sigSize)
                  ]
              )
          )
  if B.length hdr /= hdrSize
    then Left "universal: thin-slice header size mismatch (load-command accounting drift)"
    else Right ()
  let preSig =
        B.concat
          [ hdr
          , B.replicate (codeOff - B.length hdr) 0
          , code
          , B.replicate (textFilesize - textEnd) 0
          , trie
          , B.replicate (linkChainedOff - linkTrieOff - trieLen) 0
          , chained
          , B.replicate (linkFsOff - linkChainedOff - chainedLen) 0
          , fs
          , B.replicate (sigDataOff - linkEnd) 0
          ]
  if B.length preSig /= codeLimit
    then Left "universal: thin-slice pre-signature size mismatch"
    else Right ()
  let hashes = [sha256 (B.take slicePageSize (B.drop (slicePageSize * i) preSig)) | i <- [0 .. nSlots - 1]]
      cd = buildSliceCodedir codeLimit identBytes identPad nSlots hashes
      superblob =
        B.concat
          [ word32be csMagicSuperblob
          , word32be (fromIntegral (20 + B.length cd))
          , word32be 1
          , word32be 0
          , word32be 20
          , cd
          ]
  Right (B.concat [preSig, superblob])

-- ------------------------------------------------------------ fat emission

-- | Width of one @fat_arch@ entry; See Note [Universal fat framing].
fatArchSize :: Int
fatArchSize = 20

-- | Width of one @fat_arch_64@ entry; See Note [Universal fat framing].
fatArch64Size :: Int
fatArch64Size = 32

-- | Require the caller-supplied slices to arrive in canonical order:
-- @arm64@ first, @x86_64@ second, each carrying the thirteen-command
-- thin-slice header intact. A swapped or duplicated pairing, or a
-- truncated slice whose load commands overrun it, is refused
-- fail-closed at emission time (the audit replays the same check
-- independently); See Note [Universal fat framing].
checkSlicePair :: B.ByteString -> B.ByteString -> Either String ()
checkSlicePair armSlice x86Slice = do
  armCpu <- getU32LE armSlice 4
  expectEq "arm64 slice cputype" cpuArm64 armCpu
  x86Cpu <- getU32LE x86Slice 4
  expectEq "x86_64 slice cputype" cpuX8664 x86Cpu
  armMagic <- getU32LE armSlice 0
  expectEq "arm64 slice magic" mhMagic64 armMagic
  x86Magic <- getU32LE x86Slice 0
  expectEq "x86_64 slice magic" mhMagic64 x86Magic
  checkSliceHeader "arm64" armSlice
  checkSliceHeader "x86_64" x86Slice

-- | Pin the thirteen-command thin-slice header shape and prove the
-- load commands fit inside the slice; See Note [Thin slice layout].
checkSliceHeader :: String -> B.ByteString -> Either String ()
checkSliceHeader which slice = do
  ncmds <- getU32LE slice 16
  expectEq (which ++ " slice ncmds") 13 ncmds
  sizeofcmds <- getU32LE slice 20
  if 32 + fromIntegral sizeofcmds > B.length slice
    then Left ("universal: truncated " ++ which ++ " thin slice (load commands exceed slice)")
    else Right ()

-- | Frame @armSlice@ and @x86Slice@ in a @FAT_MAGIC@ container;
-- See Note [Universal fat framing].
emitUniversal :: B.ByteString -> B.ByteString -> Either String B.ByteString
emitUniversal armSlice x86Slice = do
  checkSlicePair armSlice x86Slice
  let hdrLen = 8 + 2 * fatArchSize
      armAlign = shiftL 1 (fromIntegral armAlignExp :: Int)
      x86Align = shiftL 1 (fromIntegral x86AlignExp :: Int)
      armOff = alignUp hdrLen armAlign
      x86Off = alignUp (armOff + B.length armSlice) x86Align
      hdr =
        B.concat
          [ word32be fatMagic
          , word32be 2
          , word32be cpuArm64
          , word32be subArm64
          , word32be (fromIntegral armOff)
          , word32be (fromIntegral (B.length armSlice))
          , word32be armAlignExp
          , word32be cpuX8664
          , word32be subX8664
          , word32be (fromIntegral x86Off)
          , word32be (fromIntegral (B.length x86Slice))
          , word32be x86AlignExp
          ]
  if B.length hdr /= hdrLen
    then Left "universal: fat header size mismatch"
    else Right ()
  Right
    ( B.concat
        [ hdr
        , B.replicate (armOff - hdrLen) 0
        , armSlice
        , B.replicate (x86Off - armOff - B.length armSlice) 0
        , x86Slice
        ]
    )

-- | Frame @armSlice@ and @x86Slice@ in a @FAT_MAGIC_64@ container;
-- See Note [Universal fat framing].
emitUniversal64 :: B.ByteString -> B.ByteString -> Either String B.ByteString
emitUniversal64 armSlice x86Slice = do
  checkSlicePair armSlice x86Slice
  let hdrLen = 8 + 2 * fatArch64Size
      armAlign = shiftL 1 (fromIntegral armAlignExp :: Int)
      x86Align = shiftL 1 (fromIntegral x86AlignExp :: Int)
      armOff = alignUp hdrLen armAlign
      x86Off = alignUp (armOff + B.length armSlice) x86Align
      hdr =
        B.concat
          [ word32be fatMagic64
          , word32be 2
          , word32be cpuArm64
          , word32be subArm64
          , word64be (fromIntegral armOff)
          , word64be (fromIntegral (B.length armSlice))
          , word32be armAlignExp
          , word32be 0
          , word32be cpuX8664
          , word32be subX8664
          , word64be (fromIntegral x86Off)
          , word64be (fromIntegral (B.length x86Slice))
          , word32be x86AlignExp
          , word32be 0
          ]
  if B.length hdr /= hdrLen
    then Left "universal: fat64 header size mismatch"
    else Right ()
  Right
    ( B.concat
        [ hdr
        , B.replicate (armOff - hdrLen) 0
        , armSlice
        , B.replicate (x86Off - armOff - B.length armSlice) 0
        , x86Slice
        ]
    )

-- ------------------------------------------------------------ fat audit

-- | One parsed @fat_arch@\/@fat_arch_64@ entry.
data FatEntry = FatEntry
  { feCpu :: Word32
  , feSub :: Word32
  , feOff :: Int
  , feSize :: Int
  , feAlign :: Word32
  }
  deriving (Eq, Show)

-- | Parse one 20-byte @fat_arch@ entry at @base@.
readFatArch :: B.ByteString -> Int -> Either String FatEntry
readFatArch bs base = do
  cpu <- getU32BE bs base
  sub <- getU32BE bs (base + 4)
  off <- getU32BE bs (base + 8)
  size <- getU32BE bs (base + 12)
  align <- getU32BE bs (base + 16)
  Right (FatEntry cpu sub (fromIntegral off) (fromIntegral size) align)

-- | Parse one 32-byte @fat_arch_64@ entry at @base@.
readFatArch64 :: B.ByteString -> Int -> Either String FatEntry
readFatArch64 bs base = do
  cpu <- getU32BE bs base
  sub <- getU32BE bs (base + 4)
  off <- getU64BE bs (base + 8)
  size <- getU64BE bs (base + 16)
  align <- getU32BE bs (base + 24)
  reserved <- getU32BE bs (base + 28)
  expectEq "fat_arch_64 reserved" 0 reserved
  Right (FatEntry cpu sub (fromIntegral off) (fromIntegral size) align)

-- | Pinned alignment exponent for a supported slice @cputype@;
-- anything else is refused fail-closed.
-- See Note [Universal fat framing].
wantAlignExp :: Word32 -> Either String Word32
wantAlignExp cpu
  | cpu == cpuArm64 = Right armAlignExp
  | cpu == cpuX8664 = Right x86AlignExp
  | otherwise = Left ("universal: unsupported fat slice cputype: " ++ show cpu)

-- | Audit one fat entry's placement: bounds, alignment, and known arch.
-- See Note [Universal fat framing].
auditFatEntry :: Int -> FatEntry -> Either String ()
auditFatEntry totalLen entry = do
  want <- wantAlignExp (feCpu entry)
  expectEq "fat slice align exponent" want (feAlign entry)
  if feSize entry <= 0
    then Left "universal: empty fat slice byte range"
    else Right ()
  if feOff entry < 0
    then Left "universal: negative fat slice offset"
    else Right ()
  if toInteger (feOff entry) + toInteger (feSize entry) > toInteger totalLen
    then Left "universal: fat slice byte range outside the file"
    else Right ()
  let granule = shiftL 1 (fromIntegral (feAlign entry) :: Int) :: Int
  if feOff entry `mod` granule /= 0
    then Left "universal: fat slice offset misalignment (want 2^align page offset)"
    else Right ()

-- | Pairwise-disjoint half-open ranges; adjacency is allowed.
checkFatDisjoint :: [(Int, Int)] -> Either String ()
checkFatDisjoint ranges = go (sortOn fst [r | r@(_, size) <- ranges, size > 0])
  where
    go pairs = case pairs of
      [] -> Right ()
      [_one] -> Right ()
      ((s1, z1) : rest@((s2, _s2size) : _rest)) ->
        if s1 + z1 <= s2
          then go rest
          else Left "universal: overlapping fat slice byte ranges"

-- | The two entries must carry distinct @(cputype, cpusubtype)@ pairs.
checkFatDistinct :: [FatEntry] -> Either String ()
checkFatDistinct entries = go (sortOn pairKey entries)
  where
    pairKey e = (feCpu e, feSub e)
    go sorted = case sorted of
      [] -> Right ()
      [_one] -> Right ()
      (a : rest@(b : _rest)) ->
        if pairKey a == pairKey b
          then Left "universal: duplicate cputype/cpusubtype pair in fat header"
          else go rest

-- ------------------------------------------------------------ slice audit

-- | @(cmd, off, size)@ for every load command of one thin slice.
scanSliceCmds :: B.ByteString -> Either String [(Word32, Int, Int)]
scanSliceCmds bs = do
  ncmds <- getU32LE bs 16
  sizeofcmds <- getU32LE bs 20
  cmds <- go 32 (fromIntegral ncmds) []
  let total = sum [size | (_, _, size) <- cmds]
  expectEq "sizeofcmds" (fromIntegral sizeofcmds) total
  Right cmds
  where
    go :: Int -> Int -> [(Word32, Int, Int)] -> Either String [(Word32, Int, Int)]
    go off n acc
      | n == 0 = Right (reverse acc)
      | n < 0 = Left "universal: negative thin-slice ncmds"
      | otherwise = do
          cmd <- getU32LE bs off
          size <- getU32LE bs (off + 4)
          if size < 8 || off + fromIntegral size > B.length bs
            then Left "universal: bad thin-slice load-command size"
            else go (off + fromIntegral size) (n - 1) ((cmd, off, fromIntegral size) : acc)

findSliceCmd :: Word32 -> [(Word32, Int, Int)] -> [(Int, Int)]
findSliceCmd want cmds = [(off, size) | (cmd, off, size) <- cmds, cmd == want]

requireSliceCmd :: String -> Word32 -> [(Word32, Int, Int)] -> Either String Int
requireSliceCmd what want cmds = case findSliceCmd want cmds of
  [(off, _size)] -> Right off
  [] -> Left ("universal: missing thin-slice load command: " ++ what)
  _multiple -> Left ("universal: duplicated thin-slice load command: " ++ what)

-- | Recompute every CodeDirectory page digest of one thin slice;
-- fail closed on mismatch. See Note [Thin slice layout].
auditSliceSignature :: B.ByteString -> Int -> Int -> Either String (Int, String)
auditSliceSignature bs sigOff sigSize = do
  if sigOff < 0 || sigOff + sigSize > B.length bs || sigSize < 20
    then Left "universal: thin-slice signature blob out of bounds"
    else Right ()
  superMagic <- getU32BE bs sigOff
  expectEq "SuperBlob magic" 0xFADE0CC0 superMagic
  superLen <- getU32BE bs (sigOff + 4)
  expectEq "SuperBlob length" (fromIntegral sigSize) superLen
  superCount <- getU32BE bs (sigOff + 8)
  expectEq "SuperBlob count" 1 superCount
  slotType <- getU32BE bs (sigOff + 12)
  expectEq "CodeDirectory slot" 0 slotType
  slotOff <- getU32BE bs (sigOff + 16)
  let cd = sigOff + fromIntegral slotOff
  cdMagic <- getU32BE bs cd
  expectEq "CodeDirectory magic" 0xFADE0C02 cdMagic
  cdLen <- getU32BE bs (cd + 4)
  if cd + fromIntegral cdLen > sigOff + sigSize
    then Left "universal: thin-slice CodeDirectory overruns SuperBlob"
    else Right ()
  cdVersion <- getU32BE bs (cd + 8)
  expectEq "CodeDirectory version" 0x20400 cdVersion
  cdFlags <- getU32BE bs (cd + 12)
  if cdFlags .&. 0x2 /= 0x2
    then Left "universal: thin-slice CodeDirectory missing CS_ADHOC"
    else Right ()
  hashOff <- getU32BE bs (cd + 16)
  identOff <- getU32BE bs (cd + 20)
  nSlots <- getU32BE bs (cd + 28)
  codeLimit <- getU32BE bs (cd + 32)
  let hashSize = B.index bs (cd + 36)
      hashType = B.index bs (cd + 37)
      platform = B.index bs (cd + 38)
      pageShift = B.index bs (cd + 39)
  expectEq "hashSize" 32 hashSize
  expectEq "hashType SHA-256" 2 hashType
  expectEq "platform macOS" 1 platform
  expectEq "pageSize 2^12" 12 pageShift
  ident <- getCString bs (cd + fromIntegral identOff)
  if null ident then Left "universal: empty thin-slice code-directory identifier" else Right ()
  let n = fromIntegral nSlots :: Int
  if n <= 0 || n > 4096
    then Left "universal: implausible thin-slice code-slot count"
    else Right ()
  let cl = fromIntegral codeLimit :: Int
  if cl <= 0 || cl > B.length bs
    then Left "universal: bad thin-slice codeLimit"
    else Right ()
  let hashBase = cd + fromIntegral hashOff
  if hashBase + n * 32 > B.length bs
    then Left "universal: thin-slice page hashes out of bounds"
    else Right ()
  mapM_ (checkPage cl hashBase) [0 .. n - 1]
  Right (cl, ident)
  where
    checkPage limit hBase i = do
      let pageStart = slicePageSize * i
          pageEnd = min (pageStart + slicePageSize) limit
          want = sha256 (B.take (pageEnd - pageStart) (B.drop pageStart bs))
      got <- getBytes bs (hBase + i * 32) 32
      if want == got
        then Right ()
        else Left ("universal: thin-slice page hash mismatch at slot " ++ show i)

-- | Audit one thin slice against its fat entry: inner magic, matching
-- @cputype@, @LC_UUID@ digest over the @__text@ bytes, ad-hoc page
-- directory, and the @LC_MAIN@\/@LC_FUNCTION_STARTS@ entry pin.
-- See Note [LC_UUID content hash].
auditThinSlice :: B.ByteString -> FatEntry -> Either String B.ByteString
auditThinSlice slice entry = do
  magic <- getU32LE slice 0
  if magic /= mhMagic64
    then Left "universal: corrupted inner slice Mach-O magic (want MH_MAGIC_64)"
    else Right ()
  innerCpu <- getU32LE slice 4
  expectEq "inner slice cputype" (feCpu entry) innerCpu
  filetype <- getU32LE slice 12
  expectEq "inner slice filetype" mhExecute filetype
  cmds <- scanSliceCmds slice
  uuidOff <- requireSliceCmd "LC_UUID" lcUuid cmds
  uuidSize <- getU32LE slice (uuidOff + 4)
  expectEq "LC_UUID command size" 24 uuidSize
  uuidBytes <- getBytes slice (uuidOff + 8) 16
  textOff <- findTextSeg cmds
  sectBase <- sectionBase textOff
  sectAddr <- getU64LE slice (sectBase + 32)
  sectSize <- getU64LE slice (sectBase + 40)
  sectOff <- getU32LE slice (sectBase + 48)
  if sectSize == 0 || sectSize > 1048576
    then Left "universal: implausible thin-slice __text size"
    else Right ()
  code <- getBytes slice (fromIntegral sectOff) (fromIntegral sectSize)
  expectEq "LC_UUID digest" (uuidFor code) uuidBytes
  mainOff <- requireSliceCmd "LC_MAIN" lcMain cmds
  entryOff <- getU64LE slice (mainOff + 8)
  expectEq "LC_MAIN entry offset" (fromIntegral sectOff) entryOff
  fsOff <- requireSliceCmd "LC_FUNCTION_STARTS" lcFunctionStarts cmds
  fsDataOff <- getU32LE slice (fsOff + 8)
  fsDataSize <- getU32LE slice (fsOff + 12)
  fsBytes <- getBytes slice (fromIntegral fsDataOff) (fromIntegral fsDataSize)
  decoded <- decodeFunctionStarts fsBytes
  expectEq "LC_FUNCTION_STARTS entry" [sectAddr] decoded
  sigOff <- requireSliceCmd "LC_CODE_SIGNATURE" lcCodeSignature cmds
  sigDataOff <- getU32LE slice (sigOff + 8)
  sigDataSize <- getU32LE slice (sigOff + 12)
  _sigFacts <- auditSliceSignature slice (fromIntegral sigDataOff) (fromIntegral sigDataSize)
  Right uuidBytes
  where
    findTextSeg cmdList = go [(off, size) | (cmd, off, size) <- cmdList, cmd == lcSegment64]
      where
        go segs = case segs of
          [] -> Left "universal: missing thin-slice __TEXT segment"
          ((off, _size) : rest) -> do
            name <- getFixedName slice (off + 8) 16
            if name == "__TEXT"
              then Right off
              else go rest
    sectionBase segOff = do
      nsects <- getU32LE slice (segOff + 64)
      expectEq "thin-slice __TEXT section count" 1 nsects
      Right (segOff + 72)

-- | Audit a complete Universal binary: fat framing plus both thin
-- slices. Returns the first failure as 'Left'; negative probes expect
-- failure. See Note [Universal fat framing].
auditUniversal :: B.ByteString -> Either String UniversalReport
auditUniversal bs = do
  magic <- getU32BE bs 0
  entrySize <- case magic of
    m | m == fatMagic -> Right fatArchSize
      | m == fatMagic64 -> Right fatArch64Size
      | otherwise -> Left ("universal: bad fat magic: want FAT_MAGIC or FAT_MAGIC_64, got " ++ show magic)
  nfat <- getU32BE bs 4
  expectEq "nfat_arch" 2 nfat
  let hdrLen = 8 + 2 * entrySize
  if B.length bs < hdrLen
    then Left "universal: truncated fat header"
    else Right ()
  entries <- mapM (readEntry entrySize) [0, 1]
  mapM_ (auditFatEntry (B.length bs)) entries
  checkFatDistinct entries
  checkFatDisjoint [(feOff e, feSize e) | e <- entries]
  uuids <- mapM auditEntry entries
  Right (UniversalReport magic [toInfo e | e <- entries] uuids)
  where
    readEntry entryW i =
      if entryW == fatArchSize
        then readFatArch bs (8 + i * entryW)
        else readFatArch64 bs (8 + i * entryW)
    toInfo e = SliceInfo (feCpu e) (feSub e) (feOff e) (feSize e)
    auditEntry e = do
      slice <- getBytes bs (feOff e) (feSize e)
      auditThinSlice slice e

-- Note [B3 Native Image Writer Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Mach-O/ELF/PE/DWARF/ClassFile image writers and the envelope
-- packager threaded growing seen-lists tested with 'elem', deduped
-- with 'nub', or re-scanned per element, and concatenated chunks with
-- '(++)': quadratic in the symbol, relocation, CIE, abbrev, member,
-- and path counts.  The B3 entry points keep every order, encoding,
-- and refusal byte-identical while running fused single-pass
-- traversals: strict 'Set'/'Map'/'IntMap'/'IntSet' membership replaces
-- the seen-list scans, difference-list accumulators replace the '(++)'
-- spines, and 'Builder' framing replaces repeated concatenation, so
-- the whole slice runs in O(N log N)
-- (See Note [B3 Native Image Writer Perf]).
--
-- In this lane the fat audits are already single O(N log N) passes
-- (one 'sortOn' plus one adjacent-pair walk in 'checkFatDisjoint'
-- and 'checkFatDistinct') with 'Builder' framing in the emitters:
-- the B3 entries below pin that shape with byte-identical aliases,
-- so the whole lane runs in O(N log N)
-- (See Note [B3 Native Image Writer Perf]).

-- | B3 disjointness gate: identical verdicts and refusals to
-- 'checkFatDisjoint' (See Note [B3 Native Image Writer Perf]).
checkFatDisjointB3 :: [(Int, Int)] -> Either String ()
checkFatDisjointB3 = checkFatDisjoint

-- | B3 distinctness gate: identical verdicts and refusals to
-- 'checkFatDistinct' (See Note [B3 Native Image Writer Perf]).
checkFatDistinctB3 :: [FatEntry] -> Either String ()
checkFatDistinctB3 = checkFatDistinct

-- | B3 thin-slice emitter: identical bytes and refusals to
-- 'emitThinSlice' (See Note [B3 Native Image Writer Perf]).
emitThinSliceB3
  :: SliceArch -> B.ByteString -> String -> Either String B.ByteString
emitThinSliceB3 = emitThinSlice

-- | B3 universal emitter: identical bytes and refusals to
-- 'emitUniversal' (See Note [B3 Native Image Writer Perf]).
emitUniversalB3
  :: B.ByteString -> B.ByteString -> Either String B.ByteString
emitUniversalB3 = emitUniversal

-- | B3 64-bit universal emitter: identical bytes and refusals to
-- 'emitUniversal64' (See Note [B3 Native Image Writer Perf]).
emitUniversal64B3
  :: B.ByteString -> B.ByteString -> Either String B.ByteString
emitUniversal64B3 = emitUniversal64

-- | B3 universal auditor: identical reports and refusals to
-- 'auditUniversal' (See Note [B3 Native Image Writer Perf]).
auditUniversalB3 :: B.ByteString -> Either String UniversalReport
auditUniversalB3 = auditUniversal
