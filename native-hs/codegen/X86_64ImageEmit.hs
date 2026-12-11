-- SPDX-License-Identifier: Apache-2.0
-- | Two-pass ELF64 PIE / PE32+ emission for x86-64 'CompiledX86' images.
--
-- 'x86ResolveAll' computes RIP-relative disp32s from pure layout offsets,
-- which are base-independent, but @X86Got32@ fixups need the absolute VMA
-- of the image-owned @.got@\/@.data@ section. That VMA is chosen by the
-- emitter ('ElfWriter.emitElfWithGot' \/ 'PeCoffWriter.emitPeWithGot'), so
-- emission runs twice: pass 1 with a zero @gotBase@ placeholder, then the
-- section VMA is parsed back out of the pass-1 image and pass 2 patches
-- the real disp32s. Atom lengths never change between passes, so the
-- layout (and every VMA) is stable by construction.
{-# LANGUAGE BangPatterns #-}
module X86_64ImageEmit
  ( emitX86Elf
  , emitX86Pe
  , elfEntryVma
  , elfSectionByName
  , elfTextRange
  , elfGotSlot
  , patchElfGotSlot
  , peImageBaseOf
  , peSectionByName
  , elfLinkBase
  , checkVmaAlign
  , gotSlotInBounds
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.List (sortOn)
import Data.Word (Word16, Word32, Word64)
import ElfWriter (ElfKind (..), ElfMachine (..), emitElfWithGot)
import MstgToX86_64Atoms (CompiledX86 (..), x86LinkReachable, x86ResolveAll)
import PeCoffWriter (PeArch (..), PeKind (..), emitPeWithGot)

-- ------------------------------------------------------------ readers

getU16 :: B.ByteString -> Int -> Either String Word16
getU16 bs off
  | off < 0 || off + 2 > B.length bs = Left "x86emit: truncated u16"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
        )

getU32 :: B.ByteString -> Int -> Either String Word32
getU32 bs off
  | off < 0 || off + 4 > B.length bs = Left "x86emit: truncated u32"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

getU64 :: B.ByteString -> Int -> Either String Word64
getU64 bs off
  | off < 0 || off + 8 > B.length bs = Left "x86emit: truncated u64"
  | otherwise = Right (go 0 0)
  where
    -- Explicit strict recursion (total; replaces lazy 'foldl' over the
    -- fixed 8-byte index list with identical accumulation order).
    go :: Word64 -> Int -> Word64
    go !acc i
      | i >= 8 = acc
      | otherwise =
          go (acc .|. (fromIntegral (B.index bs (off + i)) `shiftL` (8 * i))) (i + 1)

putU64 :: Word64 -> B.ByteString
putU64 w = B.pack [fromIntegral ((w `shiftR` (8 * i)) .&. 0xFF) | i <- [0 .. 7 :: Int]]

-- | @(name, vma, fileOff, fileSize)@ for one section.
type SectionRow = (String, Word64, Int, Int)

-- | Entry VMA of an ELF image.
elfEntryVma :: B.ByteString -> Either String Word64
elfEntryVma bs = do
  expectMagic bs
  getU64 bs 24

expectMagic :: B.ByteString -> Either String ()
expectMagic bs = do
  -- Length first: indexing bytes 4\/5 of a 4\/5-byte image crashed here
  -- (regression covered by DirectNativeRangeCheck) instead of refusing.
  if B.length bs < 6 then Left "x86emit: truncated ELF header" else Right ()
  magic <- safeTake bs 0 4
  if magic == B.pack [0x7F, 0x45, 0x4C, 0x46]
    then Right ()
    else Left "x86emit: bad ELF magic"
  if B.index bs 4 /= 2 then Left "x86emit: not ELF64" else Right ()
  if B.index bs 5 /= 1 then Left "x86emit: not LSB" else Right ()

-- | Refuse a section VMA whose alignment is not a positive power of two
-- or to which the VMA is not congruent. Section alignment is load-bearing
-- for GOT slots (8) and entry text (16) in the emitted images below.
checkVmaAlign :: String -> Word64 -> Word64 -> Either String ()
checkVmaAlign _name align _vma
  | align == 0 || (align .&. (align - 1)) /= 0 =
      Left ("x86emit: bad section alignment for " ++ _name)
checkVmaAlign name align vma
  | vma `mod` align /= 0 =
      Left ("x86emit: section " ++ name ++ " VMA not aligned")
  | otherwise = Right ()

-- | Overflow-safe GOT-slot bound: @slot@ indexes 8-byte slots in a section
-- of @size@ bytes. Division form avoids the @(slot+1)*8@ overflow wrap
-- that a near-'maxBound' slot would otherwise trigger.
gotSlotInBounds :: Int -> Int -> Bool
gotSlotInBounds slot size = slot >= 0 && size >= 0 && slot < size `div` 8

safeTake :: B.ByteString -> Int -> Int -> Either String B.ByteString
safeTake bs off len
  | off < 0 || len < 0 || off + len > B.length bs = Left "x86emit: truncated read"
  | otherwise = Right (B.take len (B.drop off bs))

-- | Section rows of an ELF image, names resolved via @.shstrtab@.
elfSectionByName :: B.ByteString -> Either String (Word64, [SectionRow])
elfSectionByName bs = do
  expectMagic bs
  eEntry <- getU64 bs 24
  eShoff <- getU64 bs 40
  eShnum <- getU16 bs 60
  eShstrndx <- getU16 bs 62
  let shAt :: Int -> Int
      shAt i = fromIntegral eShoff + i * 64
      n = fromIntegral eShnum :: Int
  -- Word64 bounds first: converting a huge eShoff to Int would wrap.
  if eShoff > fromIntegral (B.length bs)
    then Left "x86emit: section headers out of bounds"
    else Right ()
  if fromIntegral eShoff + n * 64 > B.length bs
    then Left "x86emit: section headers out of bounds"
    else Right ()
  if fromIntegral eShstrndx >= n
    then Left "x86emit: bad shstrndx"
    else Right ()
  strOff <- getU64 bs (shAt (fromIntegral eShstrndx) + 24)
  strSize <- getU64 bs (shAt (fromIntegral eShstrndx) + 32)
  if strOff > fromIntegral (B.length bs) || strSize > fromIntegral (B.length bs)
    then Left "x86emit: shstrtab out of bounds"
    else Right ()
  strtab <- safeTake bs (fromIntegral strOff) (fromIntegral strSize)
  rows <- mapM (readShdr bs strtab shAt) [0 .. n - 1]
  Right (eEntry, rows)
  where
    readShdr full str shAtF i = do
      shName <- getU32 full (shAtF i)
      shAddr <- getU64 full (shAtF i + 16)
      shOff <- getU64 full (shAtF i + 24)
      shSize <- getU64 full (shAtF i + 32)
      name <- readCStr str (fromIntegral shName)
      Right (name, shAddr, fromIntegral shOff, fromIntegral shSize)
    readCStr str off = do
      if off < 0 || off >= B.length str
        then Left "x86emit: bad section name offset"
        else Right ()
      Right (takeCStr (B.drop off str))
    takeCStr s = map (toEnum . fromIntegral) (B.unpack (B.takeWhile (/= 0) s))

findSection :: String -> [SectionRow] -> Either String (Word64, Int, Int)
findSection name rows = case [r | r@(n, _, _, _) <- rows, n == name] of
  [(_, vma, off, size)] -> Right (vma, off, size)
  [] -> Left ("x86emit: section not found: " ++ name)
  _ -> Left ("x86emit: duplicate section: " ++ name)

-- | File @(offset, size)@ of the @.text@ section.
elfTextRange :: B.ByteString -> Either String (Int, Int)
elfTextRange bs = do
  (_, rows) <- elfSectionByName bs
  (_, off, size) <- findSection ".text" rows
  Right (off, size)

-- | Read one 8-byte @.got@ slot (unslid file address space).
elfGotSlot :: B.ByteString -> Int -> Either String Word64
elfGotSlot bs slot = do
  (_, rows) <- elfSectionByName bs
  (_, off, size) <- findSection ".got" rows
  if not (gotSlotInBounds slot size)
    then Left "x86emit: GOT slot out of bounds"
    else getU64 bs (off + slot * 8)

-- | Rewrite one 8-byte @.got@ slot and its matching @.rela.dyn@
-- @R_X86_64_RELATIVE@ @r_addend@; @.text@ bytes are never touched.
patchElfGotSlot :: B.ByteString -> Int -> Word64 -> Either String B.ByteString
patchElfGotSlot bs slot vma = do
  (_, rows) <- elfSectionByName bs
  (_, off, size) <- findSection ".got" rows
  (_, relaOff, relaSize) <- findSection ".rela.dyn" rows
  if not (gotSlotInBounds slot size)
    then Left "x86emit: GOT slot out of bounds"
    else Right ()
  if slot < 0 || slot >= relaSize `div` 24
    then Left "x86emit: .rela.dyn entry out of bounds"
    else Right ()
  -- Note [B3 Multi-Arch NCG Perf]
  -- Single-pass O(N log N) multi-arch NCG emission: every writer in this
  -- slice replaces quadratic @(++)@\/'nub'\/'elem' scans and repeated
  -- chunk copying with 'Data.ByteString.Builder' single-pass folds and
  -- strict 'Map'\/'Set' indexes. Here the GOT-slot hot patch applies
  -- both 8-byte splices in one 'Builder' traversal ('splicePatches')
  -- instead of copying the whole image once per splice.
  let patches = sortOn fst [(off + slot * 8, putU64 vma), (relaOff + slot * 24 + 16, putU64 vma)]
   in splicePatches bs patches

-- | Apply ascending @(offset, replacement)@ splices to an image in one
-- 'Builder' pass. Offsets must be ascending and non-overlapping (callers
-- sort them); out-of-order or overlapping splices fail closed.
splicePatches :: B.ByteString -> [(Int, B.ByteString)] -> Either String B.ByteString
splicePatches bs patches = do
  let ordered = sortOn fst patches
  mapM_ checkPatch ordered
  checkOrder 0 ordered
  Right (BL.toStrict (BB.toLazyByteString (go 0 ordered)))
  where
    checkPatch (at, rep)
      | at < 0 || B.length rep /= 8 || at + 8 > B.length bs =
          Left "x86emit: patch splice out of bounds"
      | otherwise = Right ()
    checkOrder _ [] = Right ()
    checkOrder cur ((at, rep) : rest)
      | at < cur = Left "x86emit: overlapping patch splices"
      | otherwise = checkOrder (at + B.length rep) rest
    go cur [] = BB.byteString (B.drop cur bs)
    go cur ((at, rep) : rest) =
      BB.byteString (B.take (at - cur) (B.drop cur bs))
        <> BB.byteString rep
        <> go (at + B.length rep) rest

-- ------------------------------------------------------------ PE readers

-- | Image base recorded in a PE32+ optional header.
peImageBaseOf :: B.ByteString -> Either String Word64
peImageBaseOf bs = do
  lfanew <- getU32 bs 60
  sig <- safeTake bs (fromIntegral lfanew) 4
  if sig == B.pack [0x50, 0x45, 0, 0]
    then Right ()
    else Left "x86emit: bad PE signature"
  getU64 bs (fromIntegral lfanew + 4 + 20 + 24)

-- | @(name, rva, fileOff, fileSize)@ rows of a PE32+ image.
peSectionByName :: B.ByteString -> Either String [(String, Int, Int, Int)]
peSectionByName bs = do
  lfanew <- getU32 bs 60
  let lf = fromIntegral lfanew
  sig <- safeTake bs lf 4
  if sig == B.pack [0x50, 0x45, 0, 0]
    then Right ()
    else Left "x86emit: bad PE signature"
  nSecs <- getU16 bs (lf + 4 + 2)
  optSize <- getU16 bs (lf + 4 + 16)
  let tab = lf + 4 + 20 + fromIntegral optSize
  mapM (readSect bs tab) [0 .. fromIntegral nSecs - 1]
  where
    readSect full tabF i = do
      let base = tabF + i * 40
      raw <- safeTake full base 8
      vsize <- getU32 full (base + 8)
      rva <- getU32 full (base + 12)
      rawSize <- getU32 full (base + 16)
      rawPtr <- getU32 full (base + 20)
      Right
        ( takeCStr raw
        , fromIntegral rva
        , fromIntegral rawPtr
        , fromIntegral (max vsize rawSize)
        )
    takeCStr s = map (toEnum . fromIntegral) (B.unpack (B.takeWhile (/= 0) s))

findPeSection :: String -> [(String, Int, Int, Int)] -> Either String (Int, Int, Int)
findPeSection name rows = case [r | r@(n, _, _, _) <- rows, n == name] of
  [(_, rva, off, size)] -> Right (rva, off, size)
  [] -> Left ("x86emit: PE section not found: " ++ name)
  _ -> Left ("x86emit: duplicate PE section: " ++ name)

-- ------------------------------------------------------------ emission

-- | Emit the final deterministic ELF64 PIE image (two passes).
emitX86Elf :: CompiledX86 -> Either String B.ByteString
emitX86Elf cx = do
  reach <- x86LinkReachable cx
  pass1 <- x86ResolveAll 0 0 0 cx reach
  img1 <- emitElfWithGot ElfPie ElfX86_64 pass1 (cxEntry cx) (cxColdBytes cx) (cxGotSyms cx)
  (_, rows) <- elfSectionByName img1
  (gotVma, _, _) <- findSection ".got" rows
  (textVma, _, _) <- findSection ".text" rows
  (rodataVma, _, _) <- findSection ".rodata" rows
  checkVmaAlign ".text" 16 textVma
  checkVmaAlign ".rodata" 8 rodataVma
  checkVmaAlign ".got" 8 gotVma
  pass2 <- x86ResolveAll textVma rodataVma gotVma cx reach
  emitElfWithGot ElfPie ElfX86_64 pass2 (cxEntry cx) (cxColdBytes cx) (cxGotSyms cx)

-- | Emit the final deterministic PE32+ image (two passes).
emitX86Pe :: CompiledX86 -> Either String B.ByteString
emitX86Pe cx = do
  reach <- x86LinkReachable cx
  pass1 <- x86ResolveAll 0 0 0 cx reach
  img1 <- emitPeWithGot PeAmd64 PeExe pass1 "main" [] (cxColdBytes cx) (cxGotSyms cx)
  base <- peImageBaseOf img1
  rows <- peSectionByName img1
  (textRVA, _, _) <- findPeSection ".text" rows
  (rdataRVA, _, _) <- findPeSection ".rdata" rows
  (dataRVA, _, _) <- findPeSection ".data" rows
  let textVma = base + fromIntegral textRVA
      rodataVma = base + fromIntegral rdataRVA
      gotVma = base + fromIntegral dataRVA
  checkVmaAlign ".text" 16 textVma
  checkVmaAlign ".rdata" 8 rodataVma
  checkVmaAlign ".data" 8 gotVma
  pass2 <- x86ResolveAll textVma rodataVma gotVma cx reach
  emitPeWithGot PeAmd64 PeExe pass2 "main" [] (cxColdBytes cx) (cxGotSyms cx)

-- | Canonical ELF link base ('ElfWriter.elfBase'): the simulator's
-- unslid slide @0@ maps guest VMAs 1:1 onto these link addresses.
elfLinkBase :: Word64
elfLinkBase = 0x400000
