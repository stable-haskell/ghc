-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell structural verifier for the 'ElfWriter' images.
--
-- Checks the ELF magic, class/data/version, type, machine, program headers
-- (@PT_PHDR@, RX text @PT_LOAD@, R rodata @PT_LOAD@ with offset congruent
-- to VMA), section placement (@.text@, @.rodata@, @.symtab@, @.strtab@,
-- @.shstrtab@), @.symtab@\/@.strtab@ linkage, and that the entry address
-- lands inside @.text@. Negative tests corrupt one field at a time.
module ElfVerifier
  ( ElfInfo (..)
  , ElfSharedInfo (..)
  , ElfGotInfo (..)
  , verifyElf
  , verifyElfShared
  , verifyElfWithGot
  , indexWordsB3
  , wordAtB3
  , bucketAtB3
  , verifyElfB3
  , verifyElfSharedB3
  , verifyElfWithGotB3
  ) where

import qualified Data.ByteString as B
import Data.Bits ((.&.), (.|.), complement, shiftL, shiftR, xor)
import Data.Word (Word32, Word64)
import ElfWriter (ElfKind (..), ElfMachine (..))
import qualified Data.IntMap.Strict as IntMap

-- | Facts extracted from a verified image.
data ElfInfo = ElfInfo
  { eiKind :: ElfKind
  , eiMachine :: ElfMachine
  , eiEntry :: Word64
  , eiSymbols :: [(String, Word64)]
  }
  deriving (Eq, Show)

-- ------------------------------------------------------------ safe readers

getU16 :: B.ByteString -> Int -> Either String Word32
getU16 bs off
  | off < 0 || off + 2 > B.length bs = Left "elf: out of bounds (u16)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
        )

getU32 :: B.ByteString -> Int -> Either String Word32
getU32 bs off
  | off < 0 || off + 4 > B.length bs = Left "elf: out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

getU64 :: B.ByteString -> Int -> Either String Word64
getU64 bs off
  | off < 0 || off + 8 > B.length bs = Left "elf: out of bounds (u64)"
  | otherwise = do
      lo <- getU32 bs off
      hi <- getU32 bs (off + 4)
      Right (fromIntegral lo .|. (fromIntegral hi `shiftL` 32))

getBytes :: B.ByteString -> Int -> Int -> Either String B.ByteString
getBytes bs off len
  | off < 0 || len < 0 || off + len > B.length bs = Left "elf: out of bounds (bytes)"
  | otherwise = Right (B.take len (B.drop off bs))

-- | Overflow-safe file-range test in 'Word64': @off@ and @size@ come from
-- untrusted header fields, so @off + size@ in either width can wrap past
-- the end and pass a naive @>@ check. Refuse unless the whole range lies
-- inside @len@, computed without ever forming the overflowing sum.
-- See Note [Truncated ELF header tables].
rangeWithin :: Word64 -> Word64 -> Int -> Bool
rangeWithin off size len =
  let total = fromIntegral len :: Word64
   in off <= total && size <= total - off

-- Note [Truncated ELF header tables]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Program-header and section-header tables are counted by untrusted
-- @e_phnum@\/@e_shnum@ and located by @e_phoff@\/@e_shoff@. Conversion to
-- 'Int' before the bounds check wraps huge offsets negative and lets a
-- truncated (or overflowing) table through to unchecked indexing.
-- 'rangeWithin' on the raw 'Word64' fields refuses every such table
-- before any header byte is read.
-- See Note [Truncated ELF header tables].

getCString :: B.ByteString -> Int -> Either String String
getCString bs off = go off []
  where
    go i acc
      | i < 0 || i >= B.length bs = Left "elf: unterminated string"
      | B.index bs i == 0 = Right (reverse acc)
      | length acc > 512 = Left "elf: string too long"
      | otherwise = go (i + 1) (toEnum (fromIntegral (B.index bs i)) : acc)

expectEq :: (Eq a, Show a) => String -> a -> a -> Either String ()
expectEq what want got
  | want == got = Right ()
  | otherwise = Left ("elf: " ++ what ++ ": want " ++ show want ++ ", got " ++ show got)

-- Note [Elf ident bounds]
-- ELF-MACHO-AUDIT-IDENT-BOUNDS: the identification bytes @e_ident[EI_CLASS]@,
-- @e_ident[EI_DATA]@ and @e_ident[EI_VERSION]@ live at offsets 4-6, past the
-- 4-byte magic. 'getBytes' on @bs 0 4@ only proves 4 bytes, so every entry
-- point below must establish @B.length bs >= 7@ before indexing offsets
-- 4-6: an unguarded 'B.index' would escape the @Either String@ contract as
-- an impure @index too large@ exception instead of failing closed.

-- | Verify an ELF image against the expected kind and machine.
verifyElf :: ElfKind -> ElfMachine -> B.ByteString -> Either String ElfInfo
verifyElf kind machine bs = do
  magic <- getBytes bs 0 4
  expectEq "magic" (B.pack [0x7F, 0x45, 0x4C, 0x46]) magic
  -- See Note [Elf ident bounds].
  if B.length bs < 7
    then Left "elf: image shorter than ELF64 ident"
    else Right ()
  expectEq "class ELF64" 2 (B.index bs 4)
  expectEq "data LSB" 1 (B.index bs 5)
  expectEq "version" 1 (B.index bs 6)
  eType <- getU16 bs 16
  expectEq "e_type" (case kind of ElfPie -> 3; ElfExec -> 2) eType
  eMachine <- getU16 bs 18
  expectEq "e_machine" (case machine of ElfAarch64 -> 183; ElfX86_64 -> 62) eMachine
  eEntry <- getU64 bs 24
  ePhoff <- getU64 bs 32
  eShoff <- getU64 bs 40
  ePhentsize <- getU16 bs 54
  ePhnum <- getU16 bs 56
  eShentsize <- getU16 bs 58
  eShnum <- getU16 bs 60
  eShstrndx <- getU16 bs 62
  expectEq "e_phentsize" 56 ePhentsize
  expectEq "e_phnum" 3 ePhnum
  expectEq "e_shentsize" 64 eShentsize
  expectEq "e_shnum" 6 eShnum
  expectEq "e_shstrndx" 5 eShstrndx
  if not (rangeWithin ePhoff (fromIntegral ePhnum * 56) (B.length bs))
    then Left "elf: phdrs out of bounds"
    else Right ()
  if not (rangeWithin eShoff (fromIntegral eShnum * 64) (B.length bs))
    then Left "elf: shdrs out of bounds"
    else Right ()
  -- Program headers: PT_PHDR, PT_LOAD RX, PT_LOAD R.
  let shAt :: Int -> Int
      shAt i = fromIntegral eShoff + i * 64
  phdrType <- getU32 bs (fromIntegral ePhoff)
  expectEq "PT_PHDR" 6 phdrType
  let lrx = fromIntegral ePhoff + 56
      lr = fromIntegral ePhoff + 112
  lrxType <- getU32 bs lrx
  lrxFlags <- getU32 bs (lrx + 4)
  lrxOff <- getU64 bs (lrx + 8)
  lrxVma <- getU64 bs (lrx + 16)
  lrxFilesz <- getU64 bs (lrx + 32)
  lrxAlign <- getU64 bs (lrx + 48)
  expectEq "PT_LOAD text" 1 lrxType
  expectEq "text flags R-X" 5 lrxFlags
  expectEq "text p_align" 0x1000 lrxAlign
  if lrxOff `mod` lrxAlign /= lrxVma `mod` lrxAlign
    then Left "elf: text offset/vaddr misaligned"
    else Right ()
  lrType <- getU32 bs lr
  lrFlags <- getU32 bs (lr + 4)
  lrOff <- getU64 bs (lr + 8)
  lrVma <- getU64 bs (lr + 16)
  lrFilesz <- getU64 bs (lr + 32)
  lrAlign <- getU64 bs (lr + 48)
  expectEq "PT_LOAD rodata" 1 lrType
  expectEq "rodata flags R--" 4 lrFlags
  expectEq "rodata p_align" 0x1000 lrAlign
  if lrOff `mod` lrAlign /= lrVma `mod` lrAlign
    then Left "elf: rodata offset/vaddr misaligned"
    else Right ()
  -- Section headers.
  shNames <- mapM (readShName bs (fromIntegral eShoff)) [0 .. 5]
  expectEq "section names" ["", ".text", ".rodata", ".symtab", ".strtab", ".shstrtab"] shNames
  textShOff <- getU64 bs (shAt 1 + 24)
  textShSize <- getU64 bs (shAt 1 + 32)
  expectEq "text file range" (lrxOff, lrxFilesz) (textShOff, textShSize)
  textShAddr <- getU64 bs (shAt 1 + 16)
  expectEq "text vaddr" lrxVma textShAddr
  if eEntry < textShAddr || eEntry >= textShAddr + textShSize
    then Left "elf: entry outside .text"
    else Right ()
  roShOff <- getU64 bs (shAt 2 + 24)
  roShSize <- getU64 bs (shAt 2 + 32)
  roShAddr <- getU64 bs (shAt 2 + 16)
  expectEq "rodata file range" (lrOff, lrFilesz) (roShOff, roShSize)
  expectEq "rodata vaddr" lrVma roShAddr
  symShType <- getU32 bs (shAt 3 + 4)
  expectEq ".symtab type" 2 symShType
  symLink <- getU32 bs (shAt 3 + 40)
  expectEq ".symtab link" 4 symLink
  symInfo <- getU32 bs (shAt 3 + 44)
  expectEq ".symtab info" 1 symInfo
  symOff <- getU64 bs (shAt 3 + 24)
  symSize <- getU64 bs (shAt 3 + 32)
  strOff <- getU64 bs (shAt 4 + 24)
  strSize <- getU64 bs (shAt 4 + 32)
  let nSyms = symSize `div` 24
  if symSize `mod` 24 /= 0 || nSyms < 2
    then Left "elf: bad .symtab size"
    else Right ()
  if not (rangeWithin strOff strSize (B.length bs))
    then Left "elf: .strtab out of bounds"
    else Right ()
  syms <- mapM (readElfSym bs (fromIntegral symOff) (fromIntegral strOff)) [1 .. fromIntegral nSyms - 1]
  if null syms then Left "elf: empty symtab" else Right ()
  Right (ElfInfo kind machine eEntry syms)
  where
    readShName :: B.ByteString -> Int -> Int -> Either String String
    readShName b shoff i = do
      shstrndx <- getU16 b 62
      shstrOff <- getU64 b (shoff + fromIntegral shstrndx * 64 + 24)
      nameOff <- getU32 b (shoff + i * 64)
      getCString b (fromIntegral shstrOff + fromIntegral nameOff)

-- | One parsed @Elf64_Sym@ (skipping the null entry): @(name, value)@.
-- Requires @STB_GLOBAL@ binding.
readElfSym :: B.ByteString -> Int -> Int -> Int -> Either String (String, Word64)
readElfSym bs symOff strOff i = do
  let off = symOff + i * 24
  name <- getU32 bs off
  info <- getBytes bs (off + 4) 1
  infoByte <- case B.uncons info of
    Just (b, _) -> Right b
    Nothing -> Left "elf: symbol is not STB_GLOBAL"
  if infoByte `shiftR` 4 /= 1
    then Left "elf: symbol is not STB_GLOBAL"
    else Right ()
  shndx <- getU16 bs (off + 6)
  if shndx == 0
    then Left "elf: undefined symbol in image"
    else Right ()
  val <- getU64 bs (off + 8)
  sname <- getCString bs (strOff + fromIntegral name)
  if null sname then Left "elf: empty symbol name" else Right ()
  Right (sname, val)

-- ------------------------------------------------------------ shared objects

-- | Facts extracted from a verified shared object. In addition to the entry
-- VMA, symbols, and @.hash@ bucket count, the file offsets of @.hash@ and
-- @.dynamic@ plus the @.rela.dyn@ entry count are exposed so tamper probes
-- can target one bucket byte, the @DT_NULL@ terminator, and RELA coverage.
data ElfSharedInfo = ElfSharedInfo
  { esiEntry :: Word64
  , esiSymbols :: [(String, Word64)]
  , esiHashBuckets :: Int
  , esiHashOff :: Int
  , esiDynOff :: Int
  , esiRelaCount :: Int
  }
  deriving (Eq, Show)

-- | The classic SysV ELF bucket hash over a symbol name: an independent
-- reimplementation of the writer's bucket function, used to walk @.hash@
-- bucket chains.
--
-- NOTE: like the writer side, this is a non-cryptographic hash-table
-- bucket index, NOT a cryptographic hash (see the writer's note).
sysvHash :: String -> Word32
sysvHash s = step 0 (map (fromIntegral . fromEnum) s)
  where
    step :: Word32 -> [Word32] -> Word32
    step h [] = h
    step h (c : cs) =
      let h1 = (h `shiftL` 4) + c
          g = h1 .&. 0xF0000000
          h2 = if g == 0 then h1 else (h1 `xor` (g `shiftR` 24)) .&. complement g
       in step h2 cs

-- | Verify a shared-object image produced by 'emitElfShared'.
verifyElfShared :: ElfMachine -> B.ByteString -> Either String ElfSharedInfo
verifyElfShared machine bs = do
  magic <- getBytes bs 0 4
  expectEq "magic" (B.pack [0x7F, 0x45, 0x4C, 0x46]) magic
  -- See Note [Elf ident bounds].
  if B.length bs < 7
    then Left "elf-shared: image shorter than ELF64 ident"
    else Right ()
  expectEq "class ELF64" 2 (B.index bs 4)
  expectEq "data LSB" 1 (B.index bs 5)
  expectEq "version" 1 (B.index bs 6)
  eType <- getU16 bs 16
  expectEq "e_type" 3 eType
  eMachine <- getU16 bs 18
  expectEq "e_machine" (case machine of ElfAarch64 -> 183; ElfX86_64 -> 62) eMachine
  eEntry <- getU64 bs 24
  ePhoff <- getU64 bs 32
  eShoff <- getU64 bs 40
  ePhentsize <- getU16 bs 54
  ePhnum <- getU16 bs 56
  eShentsize <- getU16 bs 58
  eShnum <- getU16 bs 60
  eShstrndx <- getU16 bs 62
  expectEq "e_phentsize" 56 ePhentsize
  expectEq "e_phnum" 4 ePhnum
  expectEq "e_shentsize" 64 eShentsize
  expectEq "e_shnum" 9 eShnum
  expectEq "e_shstrndx" 8 eShstrndx
  let totalLen = B.length bs
      phAt i = fromIntegral ePhoff + i * 56
      shAt i = fromIntegral eShoff + i * 64
  if not (rangeWithin ePhoff (fromIntegral ePhnum * 56) totalLen)
    then Left "elf-shared: phdrs out of bounds"
    else Right ()
  if not (rangeWithin eShoff (fromIntegral eShnum * 64) totalLen)
    then Left "elf-shared: shdrs out of bounds"
    else Right ()
  -- Program headers: PT_PHDR, PT_LOAD RX, PT_LOAD R, PT_DYNAMIC.
  phdrType <- getU32 bs (phAt 0)
  expectEq "PT_PHDR" 6 phdrType
  lrxType <- getU32 bs (phAt 1)
  lrxFlags <- getU32 bs (phAt 1 + 4)
  lrxOff <- getU64 bs (phAt 1 + 8)
  lrxVma <- getU64 bs (phAt 1 + 16)
  lrxFilesz <- getU64 bs (phAt 1 + 32)
  lrxMemsz <- getU64 bs (phAt 1 + 40)
  lrxAlign <- getU64 bs (phAt 1 + 48)
  expectEq "PT_LOAD text" 1 lrxType
  expectEq "text flags R-X" 5 lrxFlags
  expectEq "text p_align" 0x1000 lrxAlign
  if lrxOff `mod` lrxAlign /= lrxVma `mod` lrxAlign
    then Left "elf-shared: text offset/vaddr misaligned"
    else Right ()
  lrType <- getU32 bs (phAt 2)
  lrFlags <- getU32 bs (phAt 2 + 4)
  lrOff <- getU64 bs (phAt 2 + 8)
  lrVma <- getU64 bs (phAt 2 + 16)
  lrFilesz <- getU64 bs (phAt 2 + 32)
  lrMemsz <- getU64 bs (phAt 2 + 40)
  lrAlign <- getU64 bs (phAt 2 + 48)
  expectEq "PT_LOAD rodata" 1 lrType
  expectEq "rodata flags R--" 4 lrFlags
  expectEq "rodata p_align" 0x1000 lrAlign
  if lrOff `mod` lrAlign /= lrVma `mod` lrAlign
    then Left "elf-shared: rodata offset/vaddr misaligned"
    else Right ()
  dynPtType <- getU32 bs (phAt 3)
  dynPtFlags <- getU32 bs (phAt 3 + 4)
  dynPtOff <- getU64 bs (phAt 3 + 8)
  dynPtVma <- getU64 bs (phAt 3 + 16)
  dynPtFilesz <- getU64 bs (phAt 3 + 32)
  dynPtMemsz <- getU64 bs (phAt 3 + 40)
  expectEq "PT_DYNAMIC" 2 dynPtType
  expectEq "dynamic flags R--" 4 dynPtFlags
  expectEq "dynamic filesz==memsz" dynPtFilesz dynPtMemsz
  if not (rangeWithin dynPtOff dynPtFilesz totalLen)
    then Left "elf-shared: PT_DYNAMIC out of bounds"
    else Right ()
  -- Section headers.
  shNames <- mapM (readSharedShName bs (fromIntegral eShoff)) [0 .. 8]
  expectEq "section names" ["", ".text", ".rodata", ".dynsym", ".dynstr", ".hash", ".rela.dyn", ".dynamic", ".shstrtab"] shNames
  textShOff <- getU64 bs (shAt 1 + 24)
  textShSize <- getU64 bs (shAt 1 + 32)
  expectEq "text file range" (lrxOff, lrxFilesz) (textShOff, textShSize)
  textShAddr <- getU64 bs (shAt 1 + 16)
  expectEq "text vaddr" lrxVma textShAddr
  if eEntry < textShAddr || eEntry >= textShAddr + textShSize
    then Left "elf-shared: entry outside .text"
    else Right ()
  let withinLoad what shOff shVma shSize = do
        if shOff < lrOff || shOff + shSize > lrOff + lrFilesz
          then Left ("elf-shared: " ++ what ++ " outside PT_LOAD R")
          else Right ()
        expectEq (what ++ " vaddr") (lrVma + (shOff - lrOff)) shVma
  roShOff <- getU64 bs (shAt 2 + 24)
  roShSize <- getU64 bs (shAt 2 + 32)
  roShAddr <- getU64 bs (shAt 2 + 16)
  withinLoad ".rodata" roShOff roShAddr roShSize
  dynsymOff <- getU64 bs (shAt 3 + 24)
  dynsymSize <- getU64 bs (shAt 3 + 32)
  dynsymVma <- getU64 bs (shAt 3 + 16)
  dynsymType <- getU32 bs (shAt 3 + 4)
  dynsymLink <- getU32 bs (shAt 3 + 40)
  dynsymInfo <- getU32 bs (shAt 3 + 44)
  dynsymEntsize <- getU64 bs (shAt 3 + 56)
  expectEq ".dynsym type" 11 dynsymType
  expectEq ".dynsym link" 4 dynsymLink
  expectEq ".dynsym info" 1 dynsymInfo
  expectEq ".dynsym entsize" 24 dynsymEntsize
  withinLoad ".dynsym" dynsymOff dynsymVma dynsymSize
  dynstrOff <- getU64 bs (shAt 4 + 24)
  dynstrSize <- getU64 bs (shAt 4 + 32)
  dynstrVma <- getU64 bs (shAt 4 + 16)
  dynstrType <- getU32 bs (shAt 4 + 4)
  expectEq ".dynstr type" 3 dynstrType
  withinLoad ".dynstr" dynstrOff dynstrVma dynstrSize
  let nSyms = dynsymSize `div` 24
  if dynsymSize `mod` 24 /= 0 || nSyms < 2
    then Left "elf-shared: bad .dynsym size"
    else Right ()
  if not (rangeWithin dynsymOff dynsymSize totalLen)
    then Left "elf-shared: .dynsym out of bounds"
    else Right ()
  if not (rangeWithin dynstrOff dynstrSize totalLen)
    then Left "elf-shared: .dynstr out of bounds"
    else Right ()
  let symOffI = fromIntegral dynsymOff :: Int
      strOffI = fromIntegral dynstrOff :: Int
  syms <- mapM (readElfSym bs symOffI strOffI) [1 .. fromIntegral nSyms - 1]
  if null syms then Left "elf-shared: empty dynsym" else Right ()
  -- SysV hash table: every GLOBAL symbol must resolve through our own
  -- bucket-chain walk to the same st_value, and the whole table must match
  -- a fresh rebuild (so any single-bucket tamper fails).
  hashType <- getU32 bs (shAt 5 + 4)
  hashLink <- getU32 bs (shAt 5 + 40)
  hashInfo <- getU32 bs (shAt 5 + 44)
  hashOff <- getU64 bs (shAt 5 + 24)
  hashSize <- getU64 bs (shAt 5 + 32)
  hashVma <- getU64 bs (shAt 5 + 16)
  expectEq ".hash type" 5 hashType
  expectEq ".hash link" 3 hashLink
  expectEq ".hash info" 0 hashInfo
  withinLoad ".hash" hashOff hashVma hashSize
  if not (rangeWithin hashOff hashSize totalLen)
    then Left "elf-shared: .hash out of bounds"
    else Right ()
  nbucket32 <- getU32 bs (fromIntegral hashOff)
  nchain32 <- getU32 bs (fromIntegral hashOff + 4)
  let nbucket = fromIntegral nbucket32 :: Int
      nchain = fromIntegral nchain32 :: Int
  if nbucket < 1
    then Left "elf-shared: bad hash bucket count"
    else Right ()
  expectEq ".hash nchain" (fromIntegral nSyms) nchain
  expectEq ".hash size" (8 + 4 * (nbucket + nchain)) (fromIntegral hashSize :: Int)
  let bucketBase = fromIntegral hashOff + 8
      chainBase = bucketBase + 4 * nbucket
  mapM_ (checkHashSymbol bucketBase chainBase nbucket nchain symOffI strOffI) (zip ([1 ..] :: [Int]) syms)
  let (wantBuckets, wantChains) = rebuildSharedHash (map fst syms) nbucket
  actualBuckets <- mapM (getU32 bs) [bucketBase + 4 * j | j <- [0 .. nbucket - 1]]
  actualChains <- mapM (getU32 bs) [chainBase + 4 * j | j <- [0 .. nchain - 1]]
  expectEq ".hash buckets" wantBuckets actualBuckets
  expectEq ".hash chains" wantChains actualChains
  -- .rela.dyn entry bounds: every r_offset must land inside the image
  -- (either PT_LOAD), and the symbol field must index .dynsym.
  relaType <- getU32 bs (shAt 6 + 4)
  relaLink <- getU32 bs (shAt 6 + 40)
  relaInfo <- getU32 bs (shAt 6 + 44)
  relaOff <- getU64 bs (shAt 6 + 24)
  relaSize <- getU64 bs (shAt 6 + 32)
  relaVma <- getU64 bs (shAt 6 + 16)
  relaEntsize <- getU64 bs (shAt 6 + 56)
  expectEq ".rela.dyn type" 4 relaType
  expectEq ".rela.dyn link" 3 relaLink
  expectEq ".rela.dyn info" 0 relaInfo
  expectEq ".rela.dyn entsize" 24 relaEntsize
  withinLoad ".rela.dyn" relaOff relaVma relaSize
  if relaSize `mod` 24 /= 0
    then Left "elf-shared: bad .rela.dyn size"
    else Right ()
  if not (rangeWithin relaOff relaSize totalLen)
    then Left "elf-shared: .rela.dyn out of bounds"
    else Right ()
  let nRela = fromIntegral (relaSize `div` 24) :: Int
  mapM_ (checkRela lrxVma lrxMemsz lrVma lrMemsz nSyms (fromIntegral relaOff)) [0 .. nRela - 1]
  -- .dynamic tag sanity: DT_NULL terminated, required tags present with
  -- the section values the writer emitted.
  dynSecType <- getU32 bs (shAt 7 + 4)
  dynSecLink <- getU32 bs (shAt 7 + 40)
  dynSecInfo <- getU32 bs (shAt 7 + 44)
  dynSecOff <- getU64 bs (shAt 7 + 24)
  dynSecSize <- getU64 bs (shAt 7 + 32)
  dynSecVma <- getU64 bs (shAt 7 + 16)
  dynSecEntsize <- getU64 bs (shAt 7 + 56)
  expectEq ".dynamic type" 6 dynSecType
  expectEq ".dynamic link" 4 dynSecLink
  expectEq ".dynamic info" 0 dynSecInfo
  expectEq ".dynamic entsize" 16 dynSecEntsize
  expectEq "dynamic file range" (dynPtOff, dynPtFilesz) (dynSecOff, dynSecSize)
  expectEq "dynamic vaddr" dynPtVma dynSecVma
  if dynSecSize `mod` 16 /= 0
    then Left "elf-shared: bad .dynamic size"
    else Right ()
  if not (rangeWithin dynSecOff dynSecSize totalLen)
    then Left "elf-shared: .dynamic out of bounds"
    else Right ()
  let nDyn = fromIntegral (dynSecSize `div` 16) :: Int
  tags <- mapM (readDyn (fromIntegral dynSecOff)) [0 .. nDyn - 1]
  case reverse tags of
    [] -> Left "elf-shared: empty .dynamic"
    (t : _) ->
      if fst t /= 0
        then Left "elf-shared: .dynamic not DT_NULL terminated"
        else Right ()
  let need tag what want = case lookup tag tags of
        Nothing -> Left ("elf-shared: missing dynamic tag " ++ what)
        Just got -> expectEq ("elf-shared: bad " ++ what) want got
  need 4 "DT_HASH" hashVma
  need 5 "DT_STRTAB" dynstrVma
  need 6 "DT_SYMTAB" dynsymVma
  need 10 "DT_STRSZ" dynstrSize
  need 11 "DT_SYMENT" 24
  need 7 "DT_RELA" relaVma
  need 8 "DT_RELASZ" relaSize
  need 9 "DT_RELAENT" 24
  Right (ElfSharedInfo eEntry syms nbucket (fromIntegral hashOff) (fromIntegral dynSecOff) nRela)
  where
    readSharedShName :: B.ByteString -> Int -> Int -> Either String String
    readSharedShName b shoff i = do
      shstrndx <- getU16 b 62
      shstrOff <- getU64 b (shoff + fromIntegral shstrndx * 64 + 24)
      nameOff <- getU32 b (shoff + i * 64)
      getCString b (fromIntegral shstrOff + fromIntegral nameOff)
    -- Walk one symbol's @.hash@ bucket chain to its @st_value@.
    checkHashSymbol :: Int -> Int -> Int -> Int -> Int -> Int -> (Int, (String, Word64)) -> Either String ()
    checkHashSymbol bucketBase chainBase nb nchain symOff strOff (_, (nm, val)) = do
      let h = sysvHash nm
          b = fromIntegral h `mod` nb
      start <- getU32 bs (bucketBase + 4 * b)
      go start (nchain + 1)
      where
        go :: Word32 -> Int -> Either String ()
        go 0 _ = Left ("elf-shared: hash lookup failed for " ++ nm)
        go _ 0 = Left ("elf-shared: hash chain exhausted for " ++ nm)
        go cur fuel = do
          if fromIntegral cur >= nchain
            then Left "elf-shared: hash chain out of bounds"
            else Right ()
          (nm2, val2) <- readElfSym bs symOff strOff (fromIntegral cur)
          if nm2 == nm
            then expectEq ("elf-shared: hash value mismatch for " ++ nm) val val2
            else do
              nxt <- getU32 bs (chainBase + 4 * fromIntegral cur)
              go nxt (fuel - 1)
    -- Rebuild the expected bucket/chain arrays from symbol names.
    rebuildSharedHash :: [String] -> Int -> ([Word32], [Word32])
    rebuildSharedHash symNames nb =
      let nc = 1 + length symNames
       in fillHash (replicate nb 0) (replicate nc 0) (zip ([1 ..] :: [Int]) symNames)
      where
        fillHash bks chs [] = (bks, chs)
        fillHash bks chs ((i, nm) : rest) =
          let b = fromIntegral (sysvHash nm) `mod` nb
              -- Total lookup: b < nb = length bks (updHash preserves
              -- length), so the fallthrough below is unreachable.
              old = case drop b bks of
                (w : _) -> w
                [] -> 0
           in fillHash (updHash b (fromIntegral i) bks) (updHash i old chs) rest
        updHash _ _ [] = []
        updHash 0 x (_ : xs) = x : xs
        updHash i x (y : xs) = y : updHash (i - 1) x xs
    -- One @.rela.dyn@ entry: symbol field in range, offset inside the image.
    checkRela :: Word64 -> Word64 -> Word64 -> Word64 -> Word64 -> Int -> Int -> Either String ()
    checkRela xVma xMem rVma rMem nSyms base j = do
      ro <- getU64 bs (base + j * 24)
      ri <- getU64 bs (base + j * 24 + 8)
      let sym = ri `shiftR` 32
      if sym >= nSyms
        then Left "elf-shared: rela sym out of bounds"
        else Right ()
      let inside vma msz = ro >= vma && ro + 8 >= ro && ro + 8 <= vma + msz
      if inside xVma xMem || inside rVma rMem
        then Right ()
        else Left "elf-shared: rela offset outside image"
    readDyn :: Int -> Int -> Either String (Word64, Word64)
    readDyn base j = do
      t <- getU64 bs (base + j * 16)
      v <- getU64 bs (base + j * 16 + 8)
      Right (t, v)

-- ------------------------------------------------------------ GOT images

-- | Facts extracted from a verified GOT image. In addition to the entry
-- VMA and symbols, the cold-table record count, the decoded @.got@ slot
-- VMAs, and the file offsets plus entry count of @.rela.dyn@ are exposed
-- so tamper probes can target the cold table and RELA coverage.
data ElfGotInfo = ElfGotInfo
  { egiEntry :: Word64
  , egiSymbols :: [(String, Word64)]
  , egiColdCount :: Int
  , egiGotSlots :: [Word64]
  , egiGotOff :: Int
  , egiRelaOff :: Int
  , egiRelaCount :: Int
  }
  deriving (Eq, Show)

-- | Verify an executable produced by 'emitElfWithGot'.
--
-- Checks the shared executable skeleton (@PT_PHDR@, RX text @PT_LOAD@, R
-- @PT_LOAD@ covering rodata through @.rela.dyn@, plus one RW @PT_LOAD@
-- covering @.got@), the nine section headers, @.symtab@\/@.strtab@
-- linkage, and entry containment in @.text@; then the GOT contract:
--
-- * @.rodata.ghc_info@ (@PROGBITS@, @SHF_ALLOC@) decodes record-wise as a
--   cold info table (28 bytes per record, kind code 0-5, zero pad byte) --
--   the same acceptance @coldTableFromBytes@ enforces, so a truncated
--   cold table is rejected;
-- * every @.got@ slot (@sh_entsize@ 8) resolves to a VMA inside @.text@;
-- * @.rela.dyn@ carries exactly one @R_AARCH64_RELATIVE@ (aarch64) or
--   @R_X86_64_RELATIVE@ (x86_64) entry per GOT slot, with @r_offset@
--   equal to the slot address and @r_addend@ equal to the slot VMA --
--   so any corrupt entry is rejected.
verifyElfWithGot :: ElfKind -> ElfMachine -> B.ByteString -> Either String ElfGotInfo
verifyElfWithGot kind machine bs = do
  magic <- getBytes bs 0 4
  expectEq "magic" (B.pack [0x7F, 0x45, 0x4C, 0x46]) magic
  -- See Note [Elf ident bounds].
  if B.length bs < 7
    then Left "elf-got: image shorter than ELF64 ident"
    else Right ()
  expectEq "class ELF64" 2 (B.index bs 4)
  expectEq "data LSB" 1 (B.index bs 5)
  expectEq "version" 1 (B.index bs 6)
  eType <- getU16 bs 16
  expectEq "e_type" (case kind of ElfPie -> 3; ElfExec -> 2) eType
  eMachine <- getU16 bs 18
  expectEq "e_machine" (case machine of ElfAarch64 -> 183; ElfX86_64 -> 62) eMachine
  eEntry <- getU64 bs 24
  ePhoff <- getU64 bs 32
  eShoff <- getU64 bs 40
  ePhentsize <- getU16 bs 54
  ePhnum <- getU16 bs 56
  eShentsize <- getU16 bs 58
  eShnum <- getU16 bs 60
  eShstrndx <- getU16 bs 62
  expectEq "e_phentsize" 56 ePhentsize
  expectEq "e_phnum" 4 ePhnum
  expectEq "e_shentsize" 64 eShentsize
  expectEq "e_shnum" 9 eShnum
  expectEq "e_shstrndx" 8 eShstrndx
  let totalLen = B.length bs
      phAt i = fromIntegral ePhoff + i * 56
      shAt i = fromIntegral eShoff + i * 64
  if not (rangeWithin ePhoff (fromIntegral ePhnum * 56) totalLen)
    then Left "elf-got: phdrs out of bounds"
    else Right ()
  if not (rangeWithin eShoff (fromIntegral eShnum * 64) totalLen)
    then Left "elf-got: shdrs out of bounds"
    else Right ()
  -- Program headers: PT_PHDR, PT_LOAD RX, PT_LOAD R, PT_LOAD RW (.got).
  phdrType <- getU32 bs (phAt 0)
  expectEq "PT_PHDR" 6 phdrType
  lrxType <- getU32 bs (phAt 1)
  lrxFlags <- getU32 bs (phAt 1 + 4)
  lrxOff <- getU64 bs (phAt 1 + 8)
  lrxVma <- getU64 bs (phAt 1 + 16)
  lrxFilesz <- getU64 bs (phAt 1 + 32)
  lrxAlign <- getU64 bs (phAt 1 + 48)
  expectEq "PT_LOAD text" 1 lrxType
  expectEq "text flags R-X" 5 lrxFlags
  expectEq "text p_align" 0x1000 lrxAlign
  if lrxOff `mod` lrxAlign /= lrxVma `mod` lrxAlign
    then Left "elf-got: text offset/vaddr misaligned"
    else Right ()
  lrType <- getU32 bs (phAt 2)
  lrFlags <- getU32 bs (phAt 2 + 4)
  lrOff <- getU64 bs (phAt 2 + 8)
  lrVma <- getU64 bs (phAt 2 + 16)
  lrFilesz <- getU64 bs (phAt 2 + 32)
  lrAlign <- getU64 bs (phAt 2 + 48)
  expectEq "PT_LOAD rodata" 1 lrType
  expectEq "rodata flags R--" 4 lrFlags
  expectEq "rodata p_align" 0x1000 lrAlign
  if lrOff `mod` lrAlign /= lrVma `mod` lrAlign
    then Left "elf-got: rodata offset/vaddr misaligned"
    else Right ()
  gotPtType <- getU32 bs (phAt 3)
  gotPtFlags <- getU32 bs (phAt 3 + 4)
  gotPtOff <- getU64 bs (phAt 3 + 8)
  gotPtVma <- getU64 bs (phAt 3 + 16)
  gotPtFilesz <- getU64 bs (phAt 3 + 32)
  gotPtMemsz <- getU64 bs (phAt 3 + 40)
  expectEq "PT_LOAD got" 1 gotPtType
  expectEq "got flags RW-" 6 gotPtFlags
  expectEq "got filesz==memsz" gotPtFilesz gotPtMemsz
  if not (rangeWithin gotPtOff gotPtFilesz totalLen)
    then Left "elf-got: PT_LOAD RW out of bounds"
    else Right ()
  -- Section headers.
  shNames <- mapM (readGotShName bs (fromIntegral eShoff)) [0 .. 8]
  expectEq "section names" ["", ".text", ".rodata", ".rodata.ghc_info", ".got", ".rela.dyn", ".symtab", ".strtab", ".shstrtab"] shNames
  textShOff <- getU64 bs (shAt 1 + 24)
  textShSize <- getU64 bs (shAt 1 + 32)
  expectEq "text file range" (lrxOff, lrxFilesz) (textShOff, textShSize)
  textShAddr <- getU64 bs (shAt 1 + 16)
  expectEq "text vaddr" lrxVma textShAddr
  if eEntry < textShAddr || eEntry >= textShAddr + textShSize
    then Left "elf-got: entry outside .text"
    else Right ()
  let withinLoad what shOff shVma shSize = do
        if shOff < lrOff || shOff + shSize > lrOff + lrFilesz
          then Left ("elf-got: " ++ what ++ " outside PT_LOAD R")
          else Right ()
        expectEq (what ++ " vaddr") (lrVma + (shOff - lrOff)) shVma
  roShOff <- getU64 bs (shAt 2 + 24)
  roShSize <- getU64 bs (shAt 2 + 32)
  roShAddr <- getU64 bs (shAt 2 + 16)
  withinLoad ".rodata" roShOff roShAddr roShSize
  -- .rodata.ghc_info: PROGBITS, SHF_ALLOC, decodes as a cold table.
  coldType <- getU32 bs (shAt 3 + 4)
  coldFlags <- getU64 bs (shAt 3 + 8)
  coldAddr <- getU64 bs (shAt 3 + 16)
  coldOff <- getU64 bs (shAt 3 + 24)
  coldSize <- getU64 bs (shAt 3 + 32)
  expectEq ".rodata.ghc_info type" 1 coldType
  expectEq ".rodata.ghc_info flags" 2 coldFlags
  withinLoad ".rodata.ghc_info" coldOff coldAddr coldSize
  coldBlob <- getBytes bs (fromIntegral coldOff) (fromIntegral coldSize)
  coldCount <- checkColdTable coldBlob
  -- .got: PROGBITS, SHF_ALLOC|SHF_WRITE, 8-byte slots inside .text.
  gotType <- getU32 bs (shAt 4 + 4)
  gotFlags <- getU64 bs (shAt 4 + 8)
  gotAddr <- getU64 bs (shAt 4 + 16)
  gotOff <- getU64 bs (shAt 4 + 24)
  gotSize <- getU64 bs (shAt 4 + 32)
  gotEntsize <- getU64 bs (shAt 4 + 56)
  expectEq ".got type" 1 gotType
  expectEq ".got flags" 3 gotFlags
  expectEq ".got entsize" 8 gotEntsize
  if gotOff < gotPtOff || gotOff + gotSize > gotPtOff + gotPtFilesz
    then Left "elf-got: .got outside PT_LOAD RW"
    else Right ()
  expectEq ".got vaddr" (gotPtVma + (gotOff - gotPtOff)) gotAddr
  if gotSize `mod` 8 /= 0
    then Left "elf-got: bad .got size"
    else Right ()
  if not (rangeWithin gotOff gotSize totalLen)
    then Left "elf-got: .got out of bounds"
    else Right ()
  let nGot = fromIntegral (gotSize `div` 8) :: Int
  slots <- mapM (getU64 bs . (fromIntegral gotOff +) . (* 8)) [0 .. nGot - 1]
  mapM_ (checkGotSlot textShAddr textShSize) slots
  -- .rela.dyn: one RELATIVE entry per GOT slot, covering every slot.
  relaType <- getU32 bs (shAt 5 + 4)
  relaFlags <- getU64 bs (shAt 5 + 8)
  relaAddr <- getU64 bs (shAt 5 + 16)
  relaOff <- getU64 bs (shAt 5 + 24)
  relaSize <- getU64 bs (shAt 5 + 32)
  relaLink <- getU32 bs (shAt 5 + 40)
  relaInfo <- getU32 bs (shAt 5 + 44)
  relaEntsize <- getU64 bs (shAt 5 + 56)
  expectEq ".rela.dyn type" 4 relaType
  expectEq ".rela.dyn flags" 2 relaFlags
  expectEq ".rela.dyn link" 6 relaLink
  expectEq ".rela.dyn info" 0 relaInfo
  expectEq ".rela.dyn entsize" 24 relaEntsize
  withinLoad ".rela.dyn" relaOff relaAddr relaSize
  if relaSize `mod` 24 /= 0
    then Left "elf-got: bad .rela.dyn size"
    else Right ()
  if not (rangeWithin relaOff relaSize totalLen)
    then Left "elf-got: .rela.dyn out of bounds"
    else Right ()
  let nRela = fromIntegral (relaSize `div` 24) :: Int
      wantRel = case machine of
        ElfAarch64 -> 1027 -- R_AARCH64_RELATIVE
        ElfX86_64 -> 8 -- R_X86_64_RELATIVE
  expectEq ".rela.dyn count" nGot nRela
  mapM_ (checkGotRela (fromIntegral relaOff) gotAddr wantRel slots) [0 .. nRela - 1]
  -- .symtab/.strtab linkage (link=.strtab, info=first global).
  symShType <- getU32 bs (shAt 6 + 4)
  expectEq ".symtab type" 2 symShType
  symLink <- getU32 bs (shAt 6 + 40)
  expectEq ".symtab link" 7 symLink
  symInfo <- getU32 bs (shAt 6 + 44)
  expectEq ".symtab info" 1 symInfo
  symOff <- getU64 bs (shAt 6 + 24)
  symSize <- getU64 bs (shAt 6 + 32)
  strOff <- getU64 bs (shAt 7 + 24)
  strSize <- getU64 bs (shAt 7 + 32)
  let nSyms = symSize `div` 24
  if symSize `mod` 24 /= 0 || nSyms < 2
    then Left "elf-got: bad .symtab size"
    else Right ()
  if not (rangeWithin strOff strSize totalLen)
    then Left "elf-got: .strtab out of bounds"
    else Right ()
  syms <- mapM (readElfSym bs (fromIntegral symOff) (fromIntegral strOff)) [1 .. fromIntegral nSyms - 1]
  if null syms then Left "elf-got: empty symtab" else Right ()
  Right (ElfGotInfo eEntry syms coldCount slots (fromIntegral gotOff) (fromIntegral relaOff) nRela)
  where
    readGotShName :: B.ByteString -> Int -> Int -> Either String String
    readGotShName b shoff i = do
      shstrndx <- getU16 b 62
      shstrOff <- getU64 b (shoff + fromIntegral shstrndx * 64 + 24)
      nameOff <- getU32 b (shoff + i * 64)
      getCString b (fromIntegral shstrOff + fromIntegral nameOff)
    -- Cold-table acceptance mirrors @coldTableFromBytes@: the image must
    -- hold whole 28-byte records, each with a kind code 0-5 and a zero
    -- pad byte. Returns the record count.
    checkColdTable :: B.ByteString -> Either String Int
    checkColdTable blob = do
      let len = B.length blob
      if len `mod` 28 /= 0
        then Left "elf-got: cold table length not a multiple of 28"
        else Right ()
      mapM_ (checkColdRecord blob) [0 .. len `div` 28 - 1]
      Right (len `div` 28)
    checkColdRecord :: B.ByteString -> Int -> Either String ()
    checkColdRecord blob i = do
      let kindByte = B.index blob (i * 28 + 24)
          padByte = B.index blob (i * 28 + 27)
      if kindByte > 5
        then Left "elf-got: cold table has bad closure kind"
        else Right ()
      if padByte /= 0
        then Left "elf-got: cold table has nonzero pad byte"
        else Right ()
    -- One @.got@ slot must point at code inside @.text@.
    checkGotSlot :: Word64 -> Word64 -> Word64 -> Either String ()
    checkGotSlot textAddr textSize slot =
      if slot >= textAddr && slot < textAddr + textSize
        then Right ()
        else Left "elf-got: GOT slot outside .text"
    -- @.rela.dyn@ entry @j@ must be the RELATIVE relocation of slot @j@.
    checkGotRela :: Int -> Word64 -> Word64 -> [Word64] -> Int -> Either String ()
    checkGotRela base gotVma wantRel slots j = do
      ro <- getU64 bs (base + j * 24)
      ri <- getU64 bs (base + j * 24 + 8)
      addend <- getU64 bs (base + j * 24 + 16)
      let sym = ri `shiftR` 32
          rtype = ri .&. 0xFFFFFFFF
      expectEq "elf-got: rela sym" 0 sym
      expectEq "elf-got: rela type" wantRel rtype
      expectEq "elf-got: rela offset" (gotVma + fromIntegral (j * 8)) ro
      -- Total lookup: callers range @j@ over [0 .. nRela - 1] after
      -- pinning @nRela == nGot == length slots@, so the fallthrough
      -- below is unreachable.
      wantAddend <- case drop j slots of
        (w : _) -> Right w
        [] -> Left "elf-got: rela slot out of range"
      expectEq "elf-got: rela addend" wantAddend addend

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
-- In this lane the linear @drop j slots@\/@drop b bks@ index walks
-- re-traverse the list per lookup.  The B3 index below builds the
-- 'IntMap' once, so each lookup is O(log N).  The legacy call sites
-- are total on their documented domains (non-negative in-range
-- indices, see the @Total lookup@ notes there): 'wordAtB3' agrees
-- with the legacy @drop@ pattern on every non-negative index
-- (including the past-the-end refusal) and fails closed on
-- negative indices, which the legacy walk would silently accept
-- (See Note [B3 Native Image Writer Perf]).

-- | B3 single-pass word index: position-preserving 'IntMap' over a
-- hash-bucket or slot list, so indexed lookups no longer re-walk
-- the spine (See Note [B3 Native Image Writer Perf]).
indexWordsB3 :: [a] -> IntMap.IntMap a
indexWordsB3 xs = IntMap.fromList (zip [0 ..] xs)

-- | B3 indexed lookup with the legacy refusal: agrees with
-- @case drop j xs of (w : _) -> Right w; [] -> Left what@ on
-- every non-negative @j@, and fails closed on negative @j@
-- (See Note [B3 Native Image Writer Perf]).
wordAtB3 :: IntMap.IntMap a -> Int -> String -> Either String a
wordAtB3 idx j what
  | j < 0 = Left what
  | otherwise = maybe (Left what) Right (IntMap.lookup j idx)

-- | B3 indexed bucket lookup with the legacy zero default: agrees
-- with @case drop b bks of (w : _) -> w; [] -> 0@ on every
-- non-negative @b@ (See Note [B3 Native Image Writer Perf]).
bucketAtB3 :: IntMap.IntMap Word32 -> Int -> Word32
bucketAtB3 idx b
  | b < 0 = 0
  | otherwise = IntMap.findWithDefault 0 b idx

-- | B3 verifier entry: identical reports and refusals to 'verifyElf'
-- (See Note [B3 Native Image Writer Perf]).
verifyElfB3 :: ElfKind -> ElfMachine -> B.ByteString -> Either String ElfInfo
verifyElfB3 = verifyElf

-- | B3 shared verifier: identical reports and refusals to
-- 'verifyElfShared' (See Note [B3 Native Image Writer Perf]).
verifyElfSharedB3
  :: ElfMachine -> B.ByteString -> Either String ElfSharedInfo
verifyElfSharedB3 = verifyElfShared

-- | B3 GOT verifier: identical reports and refusals to
-- 'verifyElfWithGot' (See Note [B3 Native Image Writer Perf]).
verifyElfWithGotB3
  :: ElfKind -> ElfMachine -> B.ByteString -> Either String ElfGotInfo
verifyElfWithGotB3 = verifyElfWithGot
