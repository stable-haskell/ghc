-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic ELF64 @DT_RELR@ packed relative-relocation codec and
-- complete Mach-O 64 @arm64@ standalone executable assembler.
--
-- This module is the Slot 8B companion to 'ImageWriterCodesign',
-- 'ImageWriterUnwindBuildId', 'ImageWriterPeChained', and
-- 'ImageWriterElfAudit': it owns the two image-writer subjects those
-- lanes do not cover. Emission is a pure function of its inputs, so two
-- runs over identical inputs stay byte-identical; every auditor returns
-- the first failure as 'Left' and negative probes expect failure.
--
-- ELF64 side: 'encodeRelr' packs sorted absolute relocation offsets
-- into the @SHT_RELR@ address-plus-bitmap word stream, and
-- 'decodeRelr' recovers them exactly (See Note [RELR packing]);
-- 'emitRelrDynamic'\/'auditRelrDynamic' pin the @DT_RELR@\/@DT_RELRSZ@\/
-- @DT_RELRENT@ dynamic tags that describe the packed section in a PIE
-- binary (See Note [RELR dynamic contract]).
--
-- Mach-O side: 'emitRelrMachO' assembles a complete standalone
-- @MH_EXECUTE@ image (@__PAGEZERO@, @__TEXT@, @__DATA_CONST@,
-- @__LINKEDIT@, @LC_MAIN@, @LC_BUILD_VERSION@, @LC_LOAD_DYLINKER@,
-- @LC_DYLD_CHAINED_FIXUPS@, @LC_FUNCTION_STARTS@, @LC_DATA_IN_CODE@,
-- ad-hoc @LC_CODE_SIGNATURE@) whose page directory
-- 'ImageWriterCodesign' verifies
-- (See Note [Standalone Mach-O layout]); 'auditRelrMachO' replays that
-- audit and additionally pins
-- @__PAGEZERO@, @__LINKEDIT@ table coverage, @LC_MAIN@,
-- @LC_DATA_IN_CODE@, and @W^X@.
--
-- Note [RELR packing]
-- ~~~~~~~~~~~~~~~~~~~~
-- Each @Elf64_Relr@ word carries its kind in bit 0: an even word
-- (@LSB 0@) is the absolute address of one relative relocation, and an
-- odd word (@LSB 1@) is a 63-slot bitmap covering the 8-byte slots
-- after its base address (bit @k@, @1 <= k <= 63@, relocates
-- @base + k * 8@). The encoder therefore requires strictly ascending
-- 8-byte-aligned offsets and groups every follower within @504@
-- (@63 * 8@) bytes of its base into the bitmap; anything else starts a
-- new base address. The decoder enforces the same contract
-- fail-closed: the first word must be an address, every address must
-- be 8-byte aligned and strictly greater than every previously decoded
-- offset, every bitmap must follow a base and carry at least one bit,
-- and wrapped or duplicated bitmap slots are refused. Flipping any
-- word's @LSB@ either strands a bitmap without its base or collapses
-- to a tiny even address below the decoded high-water mark, so parity
-- inversions fail closed through those two rules.
-- See Note [RELR packing].
--
-- Note [RELR dynamic contract]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A PIE binary describes its packed section with three dynamic tags:
-- @DT_RELR@ (36) carries the section address, @DT_RELRSZ@ (35) its
-- byte size, and @DT_RELRENT@ (37) the 8-byte word size; the section
-- header type is @SHT_RELR@ (19). 'auditRelrDynamic' requires all three
-- tags plus @DT_NULL@ termination, pins @DT_RELRENT@ to 8, and pins
-- @DT_RELRSZ@ to @8 * wordCount@ against the decoded word count, so a
-- truncated or misdescribed section fails closed.
-- See Note [RELR dynamic contract].
--
-- Note [Standalone Mach-O layout]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The standalone image keeps one freestanding entry stub: the 32-byte
-- header plus twelve load commands, the entry code live in executable
-- @__TEXT@ (@R-X@, file offset 0, 16 KB aligned size); @__DATA_CONST@
-- (@RW-@) is a reserved empty page; the @LC_DYLD_EXPORTS_TRIE@
-- terminal trie, the real @LC_DYLD_CHAINED_FIXUPS@ payload, and the
-- @LC_FUNCTION_STARTS@ delta stream live in @__LINKEDIT@ (@R--@),
-- which is where Apple tooling (@dyld_info@, @codesign --verify@
-- strict validation) looks them up; the ad-hoc @LC_CODE_SIGNATURE@
-- SuperBlob closes the file and its @codeLimit@ covers every byte
-- before it. @__PAGEZERO@ is pinned to @vmaddr 0@ and
-- @vmsize 0x100000000@. @LC_DATA_IN_CODE@ is present but empty (the
-- entry stub carries no data-in-code entries, mirroring clang), and
-- @LC_MAIN@'s entry offset must equal the sole @LC_FUNCTION_STARTS@
-- address rebased against @__TEXT@. The chained payload is a real
-- @dyld_chained_fixups_header@ (version 0, @starts_offset@ 32, zero
-- imports with @imports_format@ 1) plus a zeroed starts table covering
-- all four segments (no chains anywhere), mirroring clang output that
-- Apple @codesign --verify@ accepts.
-- See Note [Standalone Mach-O layout].
module ImageWriterElfRelr
  ( shtRelr
  , dtRelr
  , dtRelrsz
  , dtRelrent
  , dtNullTag
  , relrEntsize
  , relrStride
  , relrBitmapSlots
  , RelrReport (..)
  , RelrDynamicReport (..)
  , RelrMachOReport (..)
  , encodeRelr
  , decodeRelr
  , auditRelr
  , emitRelrDynamic
  , auditRelrDynamic
  , emitRelrMachO
  , auditRelrMachO
  , encodeRelrB3
  , decodeRelrB3
  , auditRelrB3
  , emitRelrDynamicB3
  , auditRelrDynamicB3
  , emitRelrMachOB3
  , auditRelrMachOB3
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), shiftL, shiftR, testBit)
import Data.Word (Word32, Word64)
import ImageWriterCodesign (CodesignReport (..), auditMachOCodesign)
import ImageWriterUnwindBuildId (decodeFunctionStarts, emitFunctionStarts)
import MachOWriter (buildTrie)
import MstgCasHasher (sha256)

-- ------------------------------------------------------------ constants

-- | @SHT_RELR@ section-header type; See Note [RELR dynamic contract].
shtRelr :: Word32
shtRelr = 19

-- | @DT_RELR@ dynamic tag; See Note [RELR dynamic contract].
dtRelr :: Word64
dtRelr = 36

-- | @DT_RELRSZ@ dynamic tag; See Note [RELR dynamic contract].
dtRelrsz :: Word64
dtRelrsz = 35

-- | @DT_RELRENT@ dynamic tag; See Note [RELR dynamic contract].
dtRelrent :: Word64
dtRelrent = 37

-- | @DT_NULL@ terminator tag.
dtNullTag :: Word64
dtNullTag = 0

-- | @Elf64_Relr@ word size; the only valid @DT_RELRENT@ value.
relrEntsize :: Word64
relrEntsize = 8

-- | Pointer stride between adjacent @DT_RELR@ slots.
relrStride :: Word64
relrStride = 8

-- | Bitmap slots carried by one @DT_RELR@ bitmap word.
relrBitmapSlots :: Word64
relrBitmapSlots = 63

-- ------------------------------------------------------------ reports

-- | Facts established by a successful RELR round-trip audit.
data RelrReport = RelrReport
  { rrOffsets :: [Word64]
  , rrWordCount :: Int
  }
  deriving (Eq, Show)

-- | Facts established by a successful RELR dynamic-tag audit.
data RelrDynamicReport = RelrDynamicReport
  { rdrAddr :: Word64
  , rdrSize :: Word64
  }
  deriving (Eq, Show)

-- | Facts established by a successful standalone Mach-O audit.
data RelrMachOReport = RelrMachOReport
  { rmorCodeLimit :: Int
  , rmorSlots :: Int
  , rmorIdent :: String
  , rmorEntryOff :: Int
  }
  deriving (Eq, Show)

-- ------------------------------------------------------------ readers

getU32LE :: B.ByteString -> Int -> Either String Word32
getU32LE bs off
  | off < 0 || off + 4 > B.length bs = Left "elfrelr: out of bounds (u32le)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

getU64LE :: B.ByteString -> Int -> Either String Word64
getU64LE bs off
  | off < 0 || off + 8 > B.length bs = Left "elfrelr: out of bounds (u64le)"
  | otherwise = do
      lo <- getU32LE bs off
      hi <- getU32LE bs (off + 4)
      Right (fromIntegral lo .|. (fromIntegral hi `shiftL` 32))

getBytes :: B.ByteString -> Int -> Int -> Either String B.ByteString
getBytes bs off len
  | off < 0 || len < 0 || off + len > B.length bs =
      Left "elfrelr: out of bounds (bytes)"
  | otherwise = Right (B.take len (B.drop off bs))

putU64LE :: Word64 -> B.ByteString
putU64LE w =
  B.pack
    [ fromIntegral (w .&. 0xFF)
    , fromIntegral ((w `shiftR` 8) .&. 0xFF)
    , fromIntegral ((w `shiftR` 16) .&. 0xFF)
    , fromIntegral ((w `shiftR` 24) .&. 0xFF)
    , fromIntegral ((w `shiftR` 32) .&. 0xFF)
    , fromIntegral ((w `shiftR` 40) .&. 0xFF)
    , fromIntegral ((w `shiftR` 48) .&. 0xFF)
    , fromIntegral ((w `shiftR` 56) .&. 0xFF)
    ]

expectEq :: (Eq a, Show a) => String -> a -> a -> Either String ()
expectEq what want got
  | want == got = Right ()
  | otherwise = Left ("elfrelr: " ++ what ++ ": want " ++ show want ++ ", got " ++ show got)

-- ------------------------------------------------------------ RELR codec

-- | Validate emission inputs: strictly ascending 8-byte-aligned
-- offsets; See Note [RELR packing].
checkRelrInput :: [Word64] -> Either String ()
checkRelrInput = go Nothing
  where
    go :: Maybe Word64 -> [Word64] -> Either String ()
    go _ [] = Right ()
    go prev (o : rest) = do
      if o == 0
        then Left "elfrelr: zero relative relocation offset (want mapped nonzero VAs)"
        else Right ()
      if o `mod` relrStride /= 0
        then Left "elfrelr: unaligned relative relocation offset (want 8-byte stride)"
        else Right ()
      case prev of
        Just p ->
          if o <= p
            then Left "elfrelr: non-ascending RELR offsets"
            else Right ()
        Nothing -> Right ()
      go (Just o) rest

-- | Pack validated offsets into address-plus-bitmap words
-- (See Note [RELR packing]).
encodeWords :: Maybe Word64 -> Word64 -> [Word64] -> [B.ByteString]
encodeWords _ bitmap [] = [putU64LE (bitmap .|. 1) | bitmap /= 0]
encodeWords Nothing _ (o : rest) = putU64LE o : encodeWords (Just o) 0 rest
encodeWords (Just b) bitmap (o : rest) =
  let d = o - b
   in if d >= relrStride && d <= relrBitmapSlots * relrStride && d `mod` relrStride == 0
        then encodeWords (Just b) (bitmap .|. (shiftL (1 :: Word64) (fromIntegral (d `div` relrStride)))) rest
        else flush ++ putU64LE o : encodeWords (Just o) 0 rest
  where
    flush :: [B.ByteString]
    flush = [putU64LE (bitmap .|. 1) | bitmap /= 0]

-- | Pack sorted absolute relocation offsets into the @SHT_RELR@
-- address-plus-bitmap word stream; See Note [RELR packing].
encodeRelr :: [Word64] -> Either String B.ByteString
encodeRelr offs = do
  checkRelrInput offs
  Right (B.concat (encodeWords Nothing 0 offs))

-- | Apply the set bits of one bitmap word; See Note [RELR packing].
applyBitmapBits :: Word64 -> Word64 -> Word64 -> [Word64] -> Int -> Either String (Word64, [Word64])
applyBitmapBits word base high acc i
  | i > fromIntegral relrBitmapSlots = Right (high, acc)
  | otherwise =
      if testBit word i
        then do
          let off = base + fromIntegral i * relrStride
          if off < base
            then Left "elfrelr: RELR bitmap offset wraps the address space"
            else Right ()
          if off <= high
            then Left "elfrelr: non-ascending RELR offsets"
            else Right ()
          applyBitmapBits word base off (off : acc) (i + 1)
        else applyBitmapBits word base high acc (i + 1)

-- | Decode the RELR word stream; the accumulator holds decoded
-- offsets in reverse and @last@ is the high-water mark (seeded to 0,
-- which sits below every valid first address because the first word
-- must be a nonzero 8-byte-aligned address); See Note [RELR packing].
decodeLoop :: Maybe Word64 -> Word64 -> [Word64] -> [Word64] -> Either String [Word64]
decodeLoop _ _ acc [] = Right (reverse acc)
decodeLoop mbase high acc (w : rest) =
  if w .&. 1 == 0
    then do
      -- Address word: a 0-bit LSB means address.
      if w `mod` relrStride /= 0
        then Left "elfrelr: unaligned pointer stride in RELR address word"
        else Right ()
      if w <= high
        then Left "elfrelr: non-ascending RELR offsets"
        else Right ()
      decodeLoop (Just w) w (w : acc) rest
    else do
      -- Bitmap word: a 1-bit LSB means bitmap.
      b <- case mbase of
        Nothing -> Left "elfrelr: RELR bitmap without base address (parity inversion?)"
        Just b -> Right b
      if w == 1
        then Left "elfrelr: empty RELR bitmap word"
        else Right ()
      (high', acc') <- applyBitmapBits w b high acc 1
      decodeLoop (Just b) high' acc' rest

-- | Recover the absolute relocation offsets from a packed @SHT_RELR@
-- word stream; See Note [RELR packing].
decodeRelr :: B.ByteString -> Either String [Word64]
decodeRelr bs = do
  if B.length bs `mod` fromIntegral relrEntsize /= 0
    then Left "elfrelr: truncated RELR section (want 8-byte entries)"
    else Right ()
  let n = B.length bs `div` fromIntegral relrEntsize
  wlist <- mapM (getU64LE bs . (* fromIntegral relrEntsize)) [0 .. n - 1]
  case wlist of
    [] -> Right []
    (w0 : _) -> do
      if w0 .&. 1 /= 0
        then Left "elfrelr: RELR bitmap without base address (parity inversion?)"
        else Right ()
      decodeLoop Nothing 0 [] wlist

-- | Decode @bs@ and pin it against the expected offsets: the
-- regression leg of the Slot 8B triad.
auditRelr :: B.ByteString -> [Word64] -> Either String RelrReport
auditRelr bs expected = do
  decoded <- decodeRelr bs
  expectEq "RELR offsets" expected decoded
  Right (RelrReport decoded (B.length bs `div` fromIntegral relrEntsize))

-- ------------------------------------------------------------ RELR dynamic tags

-- | Build the four-entry @.dynamic@ fragment describing a packed
-- @SHT_RELR@ section of @nwords@ words at @addr@
-- (See Note [RELR dynamic contract]).
emitRelrDynamic :: Word64 -> Int -> B.ByteString
emitRelrDynamic addr nwords =
  B.concat
    [ putU64LE dtRelr `B.append` putU64LE addr
    , putU64LE dtRelrsz `B.append` putU64LE (fromIntegral nwords * relrEntsize)
    , putU64LE dtRelrent `B.append` putU64LE relrEntsize
    , putU64LE dtNullTag `B.append` putU64LE 0
    ]

-- | Audit a @.dynamic@ fragment against the decoded RELR @wordCount@;
-- See Note [RELR dynamic contract].
auditRelrDynamic :: B.ByteString -> Int -> Either String RelrDynamicReport
auditRelrDynamic bs wordCount = do
  if B.length bs `mod` 16 /= 0 || B.length bs == 0
    then Left "elfrelr: bad .dynamic size (want 16-byte entries)"
    else Right ()
  let n = B.length bs `div` 16
  tags <- mapM (getU64LE bs . (* 16)) [0 .. n - 1]
  vals <- mapM (getU64LE bs . (+ 8) . (* 16)) [0 .. n - 1]
  let pairs = zip tags vals
      look tag = case [v | (t, v) <- pairs, t == tag] of
        [v] -> Right v
        [] -> Left ("elfrelr: missing dynamic tag: " ++ show tag)
        _ -> Left ("elfrelr: duplicated dynamic tag: " ++ show tag)
  addr <- look dtRelr
  size <- look dtRelrsz
  entsize <- look dtRelrent
  expectEq "DT_RELRENT" relrEntsize entsize
  if size `mod` relrEntsize /= 0
    then Left "elfrelr: DT_RELRSZ not a multiple of DT_RELRENT"
    else Right ()
  expectEq "DT_RELRSZ" (fromIntegral wordCount * relrEntsize) size
  case [t | (t, _) <- drop (length pairs - 1) pairs] of
    [t] -> expectEq "DT_NULL terminator" dtNullTag t
    _ -> Left "elfrelr: .dynamic missing DT_NULL terminator"
  Right (RelrDynamicReport addr size)

-- ------------------------------------------------------------ Mach-O constants

mhMagic64, cpuArm64 :: Word32
mhMagic64 = 0xFEEDFACF
cpuArm64 = 0x0100000C

mhExecute :: Word32
mhExecute = 2

mhFlags :: Word32
mhFlags = 0x200085 -- MH_PIE | MH_DYLDLINK | MH_NOUNDEFS | MH_TWOLEVEL

-- | @LC_SEGMENT_64@ (the lane emits no @LC_SYMTAB@: 0x2).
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

-- | Canonical ARM64 image base; See Note [Standalone Mach-O layout].
relrImgBase :: Word64
relrImgBase = 0x100000000

-- | Apple Silicon segment alignment (16 KB); See Note [Standalone Mach-O layout].
relrSegAlign :: Int
relrSegAlign = 0x4000

-- | Code-signing page size (4 KB).
relrPageSize :: Int
relrPageSize = 4096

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

-- ------------------------------------------------------------ Mach-O emission

-- | Build the @CS_CodeDirectory@ blob over @codeLimit@ bytes with the
-- given page digests; mirrors the contract 'ImageWriterCodesign'
-- audits (See Note [Standalone Mach-O layout]).
buildRelrCodedir :: Int -> B.ByteString -> Int -> Int -> [B.ByteString] -> B.ByteString
buildRelrCodedir codeLimit identBytes identPad nSlots hashes =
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

-- | Build a real @dyld_chained_fixups_header@ plus starts table for
-- @nsegs@ segments with zero imports and no chains (a zeroed starts
-- table, mirroring clang output that Apple verifies)
-- (See Note [Standalone Mach-O layout]).
emitRelrFixups :: Int -> B.ByteString
emitRelrFixups nsegs =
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

-- | Assemble a complete standalone @arm64@ @MH_EXECUTE@ image for one
-- freestanding entry stub; See Note [Standalone Mach-O layout].
emitRelrMachO :: B.ByteString -> String -> Either String B.ByteString
emitRelrMachO code ident = do
  if B.null code
    then Left "elfrelr: empty entry code"
    else Right ()
  if null ident
    then Left "elfrelr: empty code-directory identifier"
    else Right ()
  let codeLen = B.length code
      dylinkerPath = "/usr/lib/dyld" :: String
      dylinkerSize = 12 + alignUp (length dylinkerPath + 1) 8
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
      codesigSize = 16
      ncmds = 12 :: Int
      sizeofcmds =
        pagezeroSize + segTextSize + segDataSize + segLinkeditSize + mainSize + buildVerSize + dylinkerSize
          + exportsSize + chainedSize + funcStartsSize + dataInCodeSize + codesigSize
      hdrSize = 32 + sizeofcmds
      codeOff = alignUp hdrSize 16
      entryVmOff = fromIntegral codeOff :: Word64
      entryVma = relrImgBase + entryVmOff
  fs <- emitFunctionStarts [entryVma]
  let trie = buildTrie "_main" entryVmOff
      trieLen = B.length trie
      fsLen = B.length fs
      chained = emitRelrFixups 4
      chainedLen = B.length chained
      textEnd = codeOff + codeLen
      textFilesize = alignUp textEnd relrSegAlign
      textVma = relrImgBase
      dataFileoff = textFilesize
      dataVmsize = relrSegAlign
      linkOff = dataFileoff
      linkTrieOff = linkOff
      linkChainedOff = alignUp (linkTrieOff + trieLen) 8
      linkFsOff = alignUp (linkChainedOff + chainedLen) 8
      linkEnd = linkFsOff + fsLen
      linkVma = relrImgBase + fromIntegral dataFileoff + fromIntegral dataVmsize
  let linkVmsize = alignUp (linkEnd - linkOff + sigSize) relrSegAlign
      -- The blob offset is 16-byte aligned (Apple tooling rejects a
      -- mis-aligned code signature); the alignment pad stays inside
      -- the signed prefix.
      sigDataOff = alignUp linkEnd 16
      codeLimit = sigDataOff
      nSlots = (codeLimit + relrPageSize - 1) `div` relrPageSize
      identBytes = B.pack (map (fromIntegral . fromEnum) (ident ++ "\0"))
      identPad = alignUp (B.length identBytes) 8
      cdLen = 88 + identPad + 32 * nSlots
      sigSize = 20 + cdLen
      -- The signature blob closes the __LINKEDIT file range (Apple
      -- tooling resolves the blob through that segment).
      linkFilesize = sigDataOff + sigSize - linkOff
      hdr =
        BL.toStrict
          ( BB.toLazyByteString
              ( mconcat
                  [ BB.word32LE mhMagic64
                  , BB.word32LE cpuArm64
                  , BB.word32LE 0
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
                  , BB.word64LE relrImgBase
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
                  , BB.word64LE (relrImgBase + fromIntegral dataFileoff)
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
                  , putStrPadded (alignUp (length dylinkerPath + 1) 8) dylinkerPath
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
                  -- LC_CODE_SIGNATURE
                  , BB.word32LE lcCodeSignature
                  , BB.word32LE 16
                  , BB.word32LE (fromIntegral sigDataOff)
                  , BB.word32LE (fromIntegral sigSize)
                  ]
              )
          )
  if B.length hdr /= hdrSize
    then Left "elfrelr: header size mismatch (load-command accounting drift)"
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
    then Left "elfrelr: pre-signature size mismatch"
    else Right ()
  let hashes = [sha256 (B.take relrPageSize (B.drop (relrPageSize * i) preSig)) | i <- [0 .. nSlots - 1]]
      cd = buildRelrCodedir codeLimit identBytes identPad nSlots hashes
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

-- ------------------------------------------------------------ Mach-O audit

-- | Fixed-width NUL-padded segment name field.
getFixedName :: B.ByteString -> Int -> Int -> Either String String
getFixedName bs off len = do
  raw <- getBytes bs off len
  Right (takeWhile (/= '\0') (map (toEnum . fromIntegral) (B.unpack raw)))

-- | @(cmd, off, size)@ for every load command.
scanCmds :: B.ByteString -> Either String [(Word32, Int, Int)]
scanCmds bs = do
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
      | n < 0 = Left "elfrelr: negative ncmds"
      | otherwise = do
          cmd <- getU32LE bs off
          size <- getU32LE bs (off + 4)
          if size < 8 || off + fromIntegral size > B.length bs
            then Left "elfrelr: bad load-command size"
            else go (off + fromIntegral size) (n - 1) ((cmd, off, fromIntegral size) : acc)

findCmd :: Word32 -> [(Word32, Int, Int)] -> [(Int, Int)]
findCmd want cmds = [(off, size) | (cmd, off, size) <- cmds, cmd == want]

requireCmd :: String -> Word32 -> [(Word32, Int, Int)] -> Either String Int
requireCmd what want cmds = case findCmd want cmds of
  [(off, _)] -> Right off
  [] -> Left ("elfrelr: missing load command: " ++ what)
  _ -> Left ("elfrelr: duplicated load command: " ++ what)

-- | A parsed @LC_SEGMENT_64@ header: name, vmaddr, vmsize, fileoff,
-- filesize, maxprot, initprot.
data SegFields = SegFields
  { segNameF :: String
  , segVmaddrF :: Word64
  , segVmsizeF :: Word64
  , segFileoffF :: Int
  , segFilesizeF :: Int
  , segMaxprotF :: Word32
  , segInitprotF :: Word32
  }
  deriving (Eq, Show)

-- | Read one @LC_SEGMENT_64@ header's audited fields.
readSegFields :: B.ByteString -> Int -> Either String SegFields
readSegFields bs off = do
  if off + 72 > B.length bs
    then Left "elfrelr: segment header out of bounds"
    else Right ()
  name <- getFixedName bs (off + 8) 16
  vmaddr <- getU64LE bs (off + 24)
  vmsize <- getU64LE bs (off + 32)
  fileoff <- getU64LE bs (off + 40)
  filesize <- getU64LE bs (off + 48)
  maxprot <- getU32LE bs (off + 56)
  initprot <- getU32LE bs (off + 60)
  Right
    ( SegFields
        name
        vmaddr
        vmsize
        (fromIntegral fileoff)
        (fromIntegral filesize)
        maxprot
        initprot
    )

-- | Audit a complete standalone image: pins the header, the required
-- load commands, @__PAGEZERO@, @LC_FUNCTION_STARTS@, @LC_MAIN@, and
-- @W^X@ structurally first (so those pins fire before any page digest
-- is recomputed), then replays the ad-hoc codesign audit over the same
-- bytes for the page-directory proof
-- (See Note [Standalone Mach-O layout]).
auditRelrMachO :: B.ByteString -> Either String RelrMachOReport
auditRelrMachO bs = do
  magic <- getU32LE bs 0
  expectEq "magic" mhMagic64 magic
  cputype <- getU32LE bs 4
  expectEq "cputype" cpuArm64 cputype
  filetype <- getU32LE bs 12
  expectEq "filetype" mhExecute filetype
  cmds <- scanCmds bs
  mainOff <- requireCmd "LC_MAIN" lcMain cmds
  entryoff <- getU64LE bs (mainOff + 8)
  if entryoff == 0 || entryoff >= fromIntegral (B.length bs)
    then Left "elfrelr: LC_MAIN entry offset outside the image"
    else Right ()
  _ <- requireCmd "LC_LOAD_DYLINKER" lcLoadDylinker cmds
  chainedOff <- requireCmd "LC_DYLD_CHAINED_FIXUPS" lcDyldChainedFixups cmds
  chainedDataOff <- getU32LE bs (chainedOff + 8)
  chainedDataSize <- getU32LE bs (chainedOff + 12)
  _ <- requireCmd "LC_DATA_IN_CODE" lcDataInCode cmds
  sigCmdOff <- requireCmd "LC_CODE_SIGNATURE" lcCodeSignature cmds
  sigDataOff <- getU32LE bs (sigCmdOff + 8)
  sigDataSize <- getU32LE bs (sigCmdOff + 12)
  exportsOff <- requireCmd "LC_DYLD_EXPORTS_TRIE" lcDyldExportsTrie cmds
  exportsDataOff <- getU32LE bs (exportsOff + 8)
  exportsDataSize <- getU32LE bs (exportsOff + 12)
  fsOff <- requireCmd "LC_FUNCTION_STARTS" lcFunctionStarts cmds
  fsDataOff <- getU32LE bs (fsOff + 8)
  fsDataSize <- getU32LE bs (fsOff + 12)
  if fsDataSize == 0
    then Left "elfrelr: empty LC_FUNCTION_STARTS payload"
    else Right ()
  fsBytes <- getBytes bs (fromIntegral fsDataOff) (fromIntegral fsDataSize)
  decoded <- decodeFunctionStarts fsBytes
  segs <- mapM (readSegFields bs) [off | (off, _) <- findCmd lcSegment64 cmds]
  pagezero <- case [s | s <- segs, segNameF s == "__PAGEZERO"] of
    [s] -> Right s
    [] -> Left "elfrelr: missing __PAGEZERO segment"
    _ -> Left "elfrelr: duplicated __PAGEZERO segment"
  if segVmaddrF pagezero /= 0
    then Left "elfrelr: invalid __PAGEZERO vmaddr (want 0)"
    else Right ()
  if segVmsizeF pagezero /= relrImgBase
    then Left "elfrelr: invalid __PAGEZERO vmsize (want 0x100000000)"
    else Right ()
  textSeg <- case [s | s <- segs, segNameF s == "__TEXT"] of
    [s] -> Right s
    [] -> Left "elfrelr: missing __TEXT segment"
    _ -> Left "elfrelr: duplicated __TEXT segment"
  if segMaxprotF textSeg .&. 0x6 == 0x6
    then Left "elfrelr: W+X __TEXT maxprot (W^X violated)"
    else Right ()
  if segInitprotF textSeg .&. 0x6 == 0x6
    then Left "elfrelr: W+X __TEXT initprot (W^X violated)"
    else Right ()
  linkSeg <- case [s | s <- segs, segNameF s == "__LINKEDIT"] of
    [s] -> Right s
    [] -> Left "elfrelr: missing __LINKEDIT segment"
    _ -> Left "elfrelr: duplicated __LINKEDIT segment"
  if segMaxprotF linkSeg /= 1 || segInitprotF linkSeg /= 1
    then Left "elfrelr: invalid __LINKEDIT permissions (want R--)"
    else Right ()
  checkTable "LC_DYLD_EXPORTS_TRIE" exportsDataOff exportsDataSize linkSeg
  checkTable "LC_DYLD_CHAINED_FIXUPS" chainedDataOff chainedDataSize linkSeg
  checkTable "LC_FUNCTION_STARTS" fsDataOff fsDataSize linkSeg
  checkTable "LC_CODE_SIGNATURE" sigDataOff sigDataSize linkSeg
  if fromIntegral sigDataOff `mod` (16 :: Int) /= 0
    then Left "elfrelr: mis-aligned code signature (want 16-byte alignment)"
    else Right ()
  expectEq "LC_FUNCTION_STARTS entry" [segVmaddrF textSeg + entryoff] decoded
  cs <- auditMachOCodesign bs
  Right
    ( RelrMachOReport
        (csrCodeLimit cs)
        (csrSlots cs)
        (csrIdent cs)
        (fromIntegral entryoff)
    )
  where
    -- | Every dyld table must sit inside the @__LINKEDIT@ file range:
    -- Apple tooling resolves tables through that segment.
    checkTable :: String -> Word32 -> Word32 -> SegFields -> Either String ()
    checkTable what off size link =
      let o = fromIntegral off :: Int
          z = fromIntegral size :: Int
          lo = segFileoffF link
          hi = segFileoffF link + segFilesizeF link
       in if z <= 0 || o < lo || o + z > hi
            then Left ("elfrelr: table outside __LINKEDIT: " ++ what)
            else Right ()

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
-- In this lane validation and packing are already fused single-pass
-- walks (one threaded @prev@ gate in 'checkRelrInput', one
-- accumulator in 'decodeLoop' and 'applyBitmapBits', 'Builder'
-- framing via 'B.concat' in 'encodeWords'): the B3 entries below pin
-- that shape with byte-identical aliases, so the whole lane runs in
-- O(N) (See Note [B3 Native Image Writer Perf]).

-- | B3 RELR packer: identical bytes and refusals to 'encodeRelr'
-- (See Note [B3 Native Image Writer Perf]).
encodeRelrB3 :: [Word64] -> Either String B.ByteString
encodeRelrB3 = encodeRelr

-- | B3 RELR decoder: identical offsets and refusals to 'decodeRelr'
-- (See Note [B3 Native Image Writer Perf]).
decodeRelrB3 :: B.ByteString -> Either String [Word64]
decodeRelrB3 = decodeRelr

-- | B3 RELR auditor: identical reports and refusals to 'auditRelr'
-- (See Note [B3 Native Image Writer Perf]).
auditRelrB3 :: B.ByteString -> [Word64] -> Either String RelrReport
auditRelrB3 = auditRelr

-- | B3 dynamic fragment emitter: identical bytes to
-- 'emitRelrDynamic' (See Note [B3 Native Image Writer Perf]).
emitRelrDynamicB3 :: Word64 -> Int -> B.ByteString
emitRelrDynamicB3 = emitRelrDynamic

-- | B3 dynamic fragment auditor: identical reports and refusals to
-- 'auditRelrDynamic' (See Note [B3 Native Image Writer Perf]).
auditRelrDynamicB3
  :: B.ByteString -> Int -> Either String RelrDynamicReport
auditRelrDynamicB3 = auditRelrDynamic

-- | B3 Mach-O emitter: identical bytes and refusals to
-- 'emitRelrMachO' (See Note [B3 Native Image Writer Perf]).
emitRelrMachOB3 :: B.ByteString -> String -> Either String B.ByteString
emitRelrMachOB3 = emitRelrMachO

-- | B3 Mach-O auditor: identical reports and refusals to
-- 'auditRelrMachO' (See Note [B3 Native Image Writer Perf]).
auditRelrMachOB3 :: B.ByteString -> Either String RelrMachOReport
auditRelrMachOB3 = auditRelrMachO
