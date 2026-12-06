-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic big-endian 64-bit (@s390x@) @ET_EXEC@ writer and
-- verifier for the Slice 1 NCG.
--
-- The image keeps @.text@ 100% Slice 1 instructions (no info-table
-- prefix data, 2-byte aligned, literal-pool free: @IIHF@\/@IILF@ and
-- PC-relative @LARL@\/@BRASL@ carry every constant and address).
--
-- File order (every region start @0x1000@-aligned,
-- @p_vaddr = base + p_offset@):
--
-- @
-- [ELF header 64B][1 x PHDR 56B] ..pad.. [.text]
-- @
--
-- One @PT_LOAD@ @R|X@ segment. @W^X@ holds. No timestamps, no
-- section headers: output is a pure function of the inputs.
module S390xElf64Writer
  ( S390xImage (..)
  , emitS390xExec
  , verifyS390xExec
  , s390xImageLen
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), complement, shiftL)
import Data.Word (Word8, Word16, Word32, Word64)

import S390xBinaryEncode (elfClass64, elfDataMSB, emS390)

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
-- reorder output. In this module the big-endian readers decode words
-- with direct shifts in one pass instead of folding a @[0..3]\/@[0..7]@
-- index list per word. See Note [B3 Arch Elf Perf].

-- | Size of @Elf64_Ehdr@.
ehSize :: Int
ehSize = 64

-- | Size of one @Elf64_Phdr@.
phEntsize :: Int
phEntsize = 56

-- | File offset of @.text@ (first page after headers).
textOff :: Int
textOff = 0x1000

-- | A verified image: entry VMA plus the raw @.text@ bytes.
data S390xImage = S390xImage
  { imgEntry :: !Word64
  , imgTextBase :: !Word64
  , imgText :: ![Word8]
  } deriving (Eq, Show)

-- | Round @n@ up to a multiple of @a@ (@a@ a power of two).
alignUp :: Int -> Int -> Int
alignUp n a = (n + a - 1) .&. complement (a - 1)

-- | Big-endian field encoders.
w16 :: Word16 -> BB.Builder
w16 = BB.word16BE

w32 :: Word32 -> BB.Builder
w32 = BB.word32BE

w64 :: Word64 -> BB.Builder
w64 = BB.word64BE

-- | Emit a deterministic @ET_EXEC@ image at @base@: @code@ is the
-- raw big-endian @.text@ (non-empty, even length). The entry point
-- is the first @.text@ byte.
emitS390xExec :: Word64 -> [Word8] -> Either String B.ByteString
emitS390xExec base code = do
  if null code
    then Left "emitS390xExec: empty .text"
    else Right ()
  if length code `mod` 2 /= 0
    then Left "emitS390xExec: odd .text length"
    else Right ()
  let textBase = base + fromIntegral textOff
      textLen = length code
  if toInteger base + toInteger (textOff + textLen) > toInteger (maxBound :: Word64)
    then Left "emitS390xExec: image top overflows 64 bits"
    else Right ()
  let hdr = BL.toStrict (BB.toLazyByteString (mconcat
        [ BB.byteString (B.pack
            [0x7F, 0x45, 0x4C, 0x46, elfClass64, elfDataMSB, 1, 0])
        , BB.byteString (B.replicate 8 0)
        , w16 2 -- e_type ET_EXEC
        , w16 (fromIntegral emS390) -- e_machine EM_S390
        , w32 1 -- e_version
        , w64 textBase -- e_entry
        , w64 (fromIntegral ehSize) -- e_phoff
        , w64 0 -- e_shoff (no section headers)
        , w32 0 -- e_flags
        , w16 (fromIntegral ehSize) -- e_ehsize
        , w16 (fromIntegral phEntsize) -- e_phentsize
        , w16 1 -- e_phnum
        , w16 0 -- e_shentsize
        , w16 0 -- e_shnum
        , w16 0 -- e_shstrndx
        , w32 1 -- p_type PT_LOAD
        , w32 5 -- p_flags R+X
        , w64 (fromIntegral textOff) -- p_offset
        , w64 textBase -- p_vaddr
        , w64 textBase -- p_paddr
        , w64 (fromIntegral textLen) -- p_filesz
        , w64 (fromIntegral textLen) -- p_memsz
        , w64 0x1000 -- p_align
        ]))
  if B.length hdr /= ehSize + phEntsize
    then Left "emitS390xExec: header size mismatch"
    else Right ()
  let padLen = textOff - B.length hdr
      body = B.concat [hdr, B.replicate padLen 0, B.pack code]
  if B.length body /= textOff + textLen
    then Left "emitS390xExec: file size mismatch"
    else Right ()
  Right body

-- | Big-endian readers at a file offset.
getU16 :: B.ByteString -> Int -> Either String Word16
getU16 bs off
  | off < 0 || off + 2 > B.length bs = Left "s390x-elf: out of bounds (u16)"
  | otherwise =
      Right (fromIntegral (B.index bs off) `shiftL` 8
        .|. fromIntegral (B.index bs (off + 1)))

getU32 :: B.ByteString -> Int -> Either String Word32
getU32 bs off
  | off < 0 || off + 4 > B.length bs = Left "s390x-elf: out of bounds (u32)"
  | otherwise =
      Right
        ( (fromIntegral (B.index bs off) `shiftL` 24)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 8)
            .|. fromIntegral (B.index bs (off + 3))
        )

getU64 :: B.ByteString -> Int -> Either String Word64
getU64 bs off
  | off < 0 || off + 8 > B.length bs = Left "s390x-elf: out of bounds (u64)"
  | otherwise =
      Right
        ( (fromIntegral (B.index bs off) `shiftL` 56)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 48)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 40)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 32)
            .|. (fromIntegral (B.index bs (off + 4)) `shiftL` 24)
            .|. (fromIntegral (B.index bs (off + 5)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 6)) `shiftL` 8)
            .|. fromIntegral (B.index bs (off + 7))
        )

-- | Verify a Slice 1 image. Fails closed on: short files, bad magic,
-- non-64-bit class, non-big-endian data, wrong machine, odd-length
-- or misaligned @.text@, and an entry outside @.text@.
verifyS390xExec :: B.ByteString -> Either String S390xImage
verifyS390xExec bs = do
  if B.length bs < ehSize + phEntsize
    then Left "s390x-elf: image too short"
    else Right ()
  if B.take 4 bs /= B.pack [0x7F, 0x45, 0x4C, 0x46]
    then Left "s390x-elf: bad ELF magic"
    else Right ()
  if B.index bs 4 /= elfClass64
    then Left "s390x-elf: not ELFCLASS64"
    else Right ()
  if B.index bs 5 /= elfDataMSB
    then Left "s390x-elf: not big-endian (ELFDATA2MSB)"
    else Right ()
  if B.index bs 6 /= 1
    then Left "s390x-elf: bad EI_VERSION"
    else Right ()
  eType <- getU16 bs 16
  if eType /= 2
    then Left "s390x-elf: not ET_EXEC"
    else Right ()
  machine <- getU16 bs 18
  if machine /= fromIntegral emS390
    then Left "s390x-elf: not EM_S390"
    else Right ()
  entry <- getU64 bs 24
  if entry `mod` 2 /= 0
    then Left "s390x-elf: misaligned entry"
    else Right ()
  phoff <- getU64 bs 32
  phentsize <- getU16 bs 54
  phnum <- getU16 bs 56
  if phnum < 1
    then Left "s390x-elf: no program headers"
    else Right ()
  if phentsize /= fromIntegral phEntsize
    then Left "s390x-elf: bad phentsize"
    else Right ()
  let ph0 = fromIntegral phoff :: Int
  pType <- getU32 bs ph0
  if pType /= 1
    then Left "s390x-elf: first segment not PT_LOAD"
    else Right ()
  pFlags <- getU32 bs (ph0 + 4)
  if pFlags .&. 5 /= 5
    then Left "s390x-elf: text segment not R+X"
    else Right ()
  pOff <- getU64 bs (ph0 + 8)
  pVaddr <- getU64 bs (ph0 + 16)
  pFilesz <- getU64 bs (ph0 + 32)
  let off = fromIntegral pOff :: Int
      len = fromIntegral pFilesz :: Int
  if off < 0 || len < 0 || off + len > B.length bs
    then Left "s390x-elf: text outside file"
    else Right ()
  if len == 0
    then Left "s390x-elf: empty .text"
    else Right ()
  if len `mod` 2 /= 0
    then Left "s390x-elf: odd .text length"
    else Right ()
  if entry < pVaddr || entry >= pVaddr + fromIntegral len
    then Left "s390x-elf: entry outside .text"
    else Right ()
  let textBytes = B.unpack (B.take len (B.drop off bs))
  Right (S390xImage entry pVaddr textBytes)

-- | Recompute the file size a base-plus-code pair must produce.
-- Exposed for the regression pins.
s390xImageLen :: Int -> Int
s390xImageLen textLen = alignUp (textOff + textLen) 1
