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
  , verifyElf
  ) where

import qualified Data.ByteString as B
import Data.Bits ((.|.), shiftL, shiftR)
import Data.Word (Word32, Word64)
import ElfWriter (ElfKind (..), ElfMachine (..))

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

getCString :: B.ByteString -> Int -> Either String String
getCString bs off = go off []
  where
    go i acc
      | i >= B.length bs = Left "elf: unterminated string"
      | B.index bs i == 0 = Right (reverse acc)
      | length acc > 512 = Left "elf: string too long"
      | otherwise = go (i + 1) (toEnum (fromIntegral (B.index bs i)) : acc)

expectEq :: (Eq a, Show a) => String -> a -> a -> Either String ()
expectEq what want got
  | want == got = Right ()
  | otherwise = Left ("elf: " ++ what ++ ": want " ++ show want ++ ", got " ++ show got)

-- | Verify an ELF image against the expected kind and machine.
verifyElf :: ElfKind -> ElfMachine -> B.ByteString -> Either String ElfInfo
verifyElf kind machine bs = do
  magic <- getBytes bs 0 4
  expectEq "magic" (B.pack [0x7F, 0x45, 0x4C, 0x46]) magic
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
  if fromIntegral ePhoff + fromIntegral ePhnum * 56 > B.length bs
    then Left "elf: phdrs out of bounds"
    else Right ()
  if fromIntegral eShoff + fromIntegral eShnum * 64 > B.length bs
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
  if strOff + strSize > fromIntegral (B.length bs)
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
      nameOff <- getU32 b (shoff + fromIntegral i * 64)
      getCString b (fromIntegral shstrOff + fromIntegral nameOff)

-- | One parsed @Elf64_Sym@ (skipping the null entry): @(name, value)@.
-- Requires @STB_GLOBAL@ binding.
readElfSym :: B.ByteString -> Int -> Int -> Int -> Either String (String, Word64)
readElfSym bs symOff strOff i = do
  let off = symOff + i * 24
  name <- getU32 bs off
  info <- getBytes bs (off + 4) 1
  if B.head info `shiftR` 4 /= 1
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
