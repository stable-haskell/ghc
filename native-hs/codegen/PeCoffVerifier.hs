-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell structural verifier for the 'PeCoffWriter' images.
--
-- Checks the DOS magic and @e_lfanew@ bounds, the PE signature, the COFF
-- machine\/characteristics\/section count, the PE32+ optional magic,
-- alignments, subsystem, DLL characteristics, @SizeOfHeaders@ and
-- @SizeOfImage@ consistency, section raw ranges and characteristics, the
-- entry address inside @.text@, the export directory (@.rdata@ bounds,
-- strictly ascending names, ordinals below @NumberOfFunctions@, function
-- RVAs inside the image), import-descriptor termination with sane
-- ILT\/IAT entries and NUL-terminated DLL names, and @.reloc@ block
-- framing (page alignment, even sizes, types @ABSOLUTE@\/@DIR64@ only).
-- Returns the first failure as @Left@; tampers from the writer suite each
-- trip exactly one of these checks.
module PeCoffVerifier
  ( PeInfo (..)
  , PeGotInfo (..)
  , peRelocRange
  , verifyPe
  , verifyPeWithGot
  ) where

import qualified Data.ByteString as B
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.Set as Set
import Data.Word (Word32, Word64)
import GotImageSection (ghcColdTableSymbol, ghcEntryGotSymbol)
import GotInfoLayout (ColdInfoEntry, coldTableFromBytes)
import PeCoffWriter (PeArch (..), PeKind (..))

-- | Facts extracted from a verified image.
data PeInfo = PeInfo
  { piArch :: PeArch
  , piKind :: PeKind
  , piEntryRva :: Word32
  , piExports :: [(String, Word32)]
  , piImports :: [(String, [String])]
  , piRelocs :: Int
  }
  deriving (Eq, Show)

-- | One parsed section header.
data Sect = Sect
  { sName :: String
  , sVSize :: Word32
  , sVAddr :: Word32
  , sRawSize :: Word32
  , sRawPtr :: Word32
  , sChars :: Word32
  }
  deriving (Eq, Show)

-- ------------------------------------------------------------ safe readers

getU16 :: B.ByteString -> Int -> Either String Word32
getU16 bs off
  | off < 0 || off + 2 > B.length bs = Left "pe: out of bounds (u16)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
        )

getU32 :: B.ByteString -> Int -> Either String Word32
getU32 bs off
  | off < 0 || off + 4 > B.length bs = Left "pe: out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

getU64 :: B.ByteString -> Int -> Either String Word64
getU64 bs off
  | off < 0 || off + 8 > B.length bs = Left "pe: out of bounds (u64)"
  | otherwise = do
      lo <- getU32 bs off
      hi <- getU32 bs (off + 4)
      Right (fromIntegral lo .|. (fromIntegral hi `shiftL` 32))

getBytes :: B.ByteString -> Int -> Int -> Either String B.ByteString
getBytes bs off len
  | off < 0 || len < 0 || off + len > B.length bs = Left "pe: out of bounds (bytes)"
  | otherwise = Right (B.take len (B.drop off bs))

getCString :: B.ByteString -> Int -> Either String String
getCString bs off = go off []
  where
    go i acc
      | i >= B.length bs = Left "pe: unterminated string"
      | B.index bs i == 0 = Right (reverse acc)
      | length acc > 512 = Left "pe: string too long"
      | otherwise = go (i + 1) (toEnum (fromIntegral (B.index bs i)) : acc)

expectEq :: (Eq a, Show a) => String -> a -> a -> Either String ()
expectEq what want got
  | want == got = Right ()
  | otherwise = Left ("pe: " ++ what ++ ": want " ++ show want ++ ", got " ++ show got)

-- | Range containment with 64-bit arithmetic (no 32-bit wraparound).
within :: Word32 -> Word32 -> Word32 -> Word32 -> Bool
within base size a n =
  let b = fromIntegral base :: Word64
      s = fromIntegral size :: Word64
      x = fromIntegral a :: Word64
      m = fromIntegral n :: Word64
   in m <= s && x >= b && x - b <= s - m

-- ------------------------------------------------------------ sections

-- | Map an RVA to a file offset using the section table. The readable
-- extent of a section is the larger of its virtual and raw sizes (raw
-- padding past the virtual size is still file-backed).
rvaToOff :: [Sect] -> Int -> Word32 -> Int -> Either String Int
rvaToOff secs fileLen rva len = go secs
  where
    r = fromIntegral rva :: Word64
    go [] = Left "pe: RVA out of image"
    go (s : rest)
      | r >= fromIntegral (sVAddr s)
          && r - fromIntegral (sVAddr s) + fromIntegral len
            <= max (fromIntegral (sVSize s)) (fromIntegral (sRawSize s) :: Word64) =
          let off = fromIntegral (sRawPtr s) + fromIntegral (r - fromIntegral (sVAddr s)) :: Int
           in if off + len > fileLen
                then Left "pe: file offset out of bounds"
                else Right off
      | otherwise = go rest

-- | Read a little-endian 32-bit word at an RVA.
getU32rva :: B.ByteString -> [Sect] -> Word32 -> Either String Word32
getU32rva bs secs rva = do
  off <- rvaToOff secs (B.length bs) rva 4
  getU32 bs off

-- | Read a little-endian 16-bit word at an RVA.
getU16rva :: B.ByteString -> [Sect] -> Word32 -> Either String Word32
getU16rva bs secs rva = do
  off <- rvaToOff secs (B.length bs) rva 2
  getU16 bs off

-- | Read one 40-byte section header.
readSect :: B.ByteString -> Int -> Int -> Either String Sect
readSect bs shOff i = do
  let off = shOff + i * 40
  nameRaw <- getBytes bs off 8
  vsize <- getU32 bs (off + 8)
  vaddr <- getU32 bs (off + 12)
  rawsize <- getU32 bs (off + 16)
  rawptr <- getU32 bs (off + 20)
  ch <- getU32 bs (off + 36)
  let name = map (toEnum . fromIntegral) (B.unpack (B.takeWhile (/= 0) nameRaw))
  Right (Sect name vsize vaddr rawsize rawptr ch)

-- | Find a section by name.
findSect :: String -> [Sect] -> Maybe Sect
findSect want = foldr (\s acc -> if sName s == want then Just s else acc) Nothing

-- | Raw-range, alignment, and characteristics checks for one section.
checkSect :: B.ByteString -> Sect -> Either String ()
checkSect bs s = do
  let end = fromIntegral (sRawPtr s) + fromIntegral (sRawSize s) :: Int
  if end > B.length bs
    then Left ("pe: section raw range out of bounds: " ++ sName s)
    else Right ()
  if sRawSize s `mod` 0x200 /= 0
    then Left ("pe: section raw size not file-aligned: " ++ sName s)
    else Right ()
  if sRawPtr s `mod` 0x200 /= 0
    then Left ("pe: section raw pointer not file-aligned: " ++ sName s)
    else Right ()
  let wantChars = case sName s of
        ".text" -> 0x60000020
        ".rdata" -> 0x40000040
        ".data" -> 0xC0000040
        ".reloc" -> 0x42000040
        _ -> 0
  expectEq ("characteristics " ++ sName s) wantChars (sChars s)

-- ------------------------------------------------------------ top level

-- | Verify a PE32+ image against the expected architecture and flavour.
verifyPe :: PeArch -> PeKind -> B.ByteString -> Either String PeInfo
verifyPe arch kind bs = do
  if B.length bs < 64 then Left "pe: file too small" else Right ()
  magic <- getBytes bs 0 2
  expectEq "DOS magic" (B.pack [0x4D, 0x5A]) magic
  lfanew <- getU32 bs 0x3C
  let coff = fromIntegral lfanew :: Int
  if coff < 64 || coff + 6 > B.length bs
    then Left "pe: e_lfanew out of bounds"
    else Right ()
  sig <- getBytes bs coff 4
  expectEq "PE signature" (B.pack [0x50, 0x45, 0, 0]) sig
  machine <- getU16 bs (coff + 4)
  expectEq "machine" (case arch of PeArm64 -> 0xAA64; PeAmd64 -> 0x8664) machine
  nSecs <- getU16 bs (coff + 6)
  if nSecs < 2 || nSecs > 3
    then Left "pe: unexpected NumberOfSections"
    else Right ()
  optSize <- getU16 bs (coff + 20)
  expectEq "SizeOfOptionalHeader" 240 optSize
  chars <- getU16 bs (coff + 22)
  expectEq "Characteristics" (case kind of PeExe -> 0x22; PeDll -> 0x2022) chars
  let opt = coff + 24
  if opt + 240 > B.length bs
    then Left "pe: optional header out of bounds"
    else Right ()
  optMagic <- getU16 bs opt
  expectEq "optional magic" 0x20B optMagic
  entry <- getU32 bs (opt + 16)
  sectAlign <- getU32 bs (opt + 32)
  expectEq "SectionAlignment" 0x1000 sectAlign
  fileAlign <- getU32 bs (opt + 36)
  expectEq "FileAlignment" 0x200 fileAlign
  sizeImage <- getU32 bs (opt + 56)
  sizeHeaders <- getU32 bs (opt + 60)
  subSys <- getU16 bs (opt + 68)
  expectEq "SubSystem" 3 subSys
  dllChars <- getU16 bs (opt + 70)
  expectEq "DllCharacteristics" 0x160 dllChars
  numDirs <- getU32 bs (opt + 108)
  expectEq "NumberOfRvaAndSizes" 16 numDirs
  expRVA <- getU32 bs (opt + 112)
  expSize <- getU32 bs (opt + 116)
  impRVA <- getU32 bs (opt + 120)
  impSize <- getU32 bs (opt + 124)
  relRVA <- getU32 bs (opt + 152)
  relSize <- getU32 bs (opt + 156)
  let shOff = opt + 240
      nSecsI = fromIntegral nSecs :: Int
  if shOff + nSecsI * 40 > B.length bs
    then Left "pe: section headers out of bounds"
    else Right ()
  secs <- mapM (readSect bs shOff) [0 .. nSecsI - 1]
  expectEq "section names" (take nSecsI [".text", ".rdata", ".reloc"]) (map sName secs)
  mapM_ (checkSect bs) secs
  let hdrEnd = coff + 4 + 20 + 240 + nSecsI * 40
      expectHeaders = ((hdrEnd + 0x200 - 1) `div` 0x200) * 0x200
  expectEq "SizeOfHeaders" (fromIntegral expectHeaders :: Word32) sizeHeaders
  let maxEnd = foldr max 0 [sVAddr s + sVSize s | s <- secs]
      expectImage = ((maxEnd + 0xFFF) `div` 0x1000) * 0x1000
  expectEq "SizeOfImage" expectImage sizeImage
  case secs of
    (textSec : _) -> do
      if entry < sVAddr textSec || entry >= sVAddr textSec + sVSize textSec
        then Left "pe: entry outside .text"
        else Right ()
      exports <- parseExports bs secs sizeImage expRVA expSize
      imports <- parseImports bs secs sizeImage impRVA impSize
      nRelocs <- parseReloc bs secs sizeImage relRVA relSize
      Right (PeInfo arch kind entry exports imports nRelocs)
    [] -> Left "pe: no sections"

-- ------------------------------------------------------------ exports

-- | Parse the export directory: tables must sit inside the directory
-- range (which itself sits inside @.rdata@), @Base@ must be 1, names must
-- be strictly ascending, ordinals below @NumberOfFunctions@, and every
-- function RVA inside the image.
parseExports :: B.ByteString -> [Sect] -> Word32 -> Word32 -> Word32 -> Either String [(String, Word32)]
parseExports bs secs sizeImage rva size
  | rva == 0 && size == 0 = Right []
  | rva == 0 || size == 0 = Left "pe: half-present export directory"
  | otherwise = do
      rd <- maybe (Left "pe: no .rdata section") Right (findSect ".rdata" secs)
      if within (sVAddr rd) (sVSize rd) rva size
        then Right ()
        else Left "pe: export directory outside .rdata"
      dirOff <- rvaToOff secs (B.length bs) rva 40
      eBase <- getU32 bs (dirOff + 16)
      expectEq "export Base" 1 eBase
      nF <- getU32 bs (dirOff + 20)
      nN <- getU32 bs (dirOff + 24)
      aFuncs <- getU32 bs (dirOff + 28)
      aNames <- getU32 bs (dirOff + 32)
      aOrds <- getU32 bs (dirOff + 36)
      if nF > 4096 || nN > nF
        then Left "pe: bad export counts"
        else Right ()
      let checkTable a n what =
            if within rva size a n
              then Right ()
              else Left ("pe: export table outside directory: " ++ what)
      checkTable aFuncs (4 * nF) "functions"
      checkTable aNames (4 * nN) "names"
      checkTable aOrds (2 * nN) "ordinals"
      let nFI = fromIntegral nF :: Int
          nNI = fromIntegral nN :: Int
      funcRVAs <- mapM (\j -> getU32rva bs secs (aFuncs + fromIntegral j * 4)) [0 .. nFI - 1]
      nameRVAs <- mapM (\i -> getU32rva bs secs (aNames + fromIntegral i * 4)) [0 .. nNI - 1]
      ords <- mapM (\i -> getU16rva bs secs (aOrds + fromIntegral i * 2)) [0 .. nNI - 1]
      mapM_
        (\f ->
          if f >= sizeImage
            then Left "pe: export function RVA out of image"
            else Right ()
        )
        funcRVAs
      names <- mapM (readName bs secs) nameRVAs
      mapM_ (\o -> if o >= nF then Left "pe: export ordinal out of range" else Right ()) ords
      let pairs = zip names ords
      if and (zipWith (\(a, _) (b, _) -> a < b) pairs (drop 1 pairs))
        then Right ()
        else Left "pe: export names not sorted"
      -- Total lookup: every ordinal @o@ was range-checked against @nF@
      -- above and @length funcRVAs == nF@, so the fallthrough below is
      -- unreachable.
      mapM
        ( \(nm, o) -> case drop (fromIntegral o) funcRVAs of
            (fnRva : _) -> Right (nm, fnRva)
            [] -> Left "pe: export ordinal out of range"
        )
        pairs

-- | Read a NUL-terminated name at an RVA (non-empty, bounded).
readName :: B.ByteString -> [Sect] -> Word32 -> Either String String
readName bs secs rva = do
  off <- rvaToOff secs (B.length bs) rva 1
  nm <- getCString bs off
  if null nm then Left "pe: empty name" else Right nm

-- ------------------------------------------------------------ imports

-- | Parse the import directory: descriptors live inside the directory
-- range (itself inside @.rdata@) and end with a null entry; each ILT
-- entry is either an ordinal (high bit set, low 16 bits nonzero) or the
-- RVA of a readable hint\/name entry; IAT entries get the same sanity
-- treatment; DLL names are NUL-terminated in bounds. Yields
-- @(dllName, [symbol])@ in descriptor order with symbols in ILT order.
parseImports :: B.ByteString -> [Sect] -> Word32 -> Word32 -> Word32 -> Either String [(String, [String])]
parseImports bs secs sizeImage rva size
  | rva == 0 && size == 0 = Right []
  | rva == 0 || size == 0 = Left "pe: half-present import directory"
  | otherwise = do
      rd <- maybe (Left "pe: no .rdata section") Right (findSect ".rdata" secs)
      if within (sVAddr rd) (sVSize rd) rva size
        then Right ()
        else Left "pe: import directory outside .rdata"
      dirOff <- rvaToOff secs (B.length bs) rva (fromIntegral size)
      walkDescs dirOff 0
  where
    walkDescs dirOff k = do
      if fromIntegral k * 20 + 20 > size
        then Left "pe: unterminated import descriptors"
        else Right ()
      let dOff = dirOff + k * 20
      o <- getU32 bs dOff
      nm <- getU32 bs (dOff + 12)
      ft <- getU32 bs (dOff + 16)
      t <- getU32 bs (dOff + 4)
      f <- getU32 bs (dOff + 8)
      if o == 0 && t == 0 && f == 0 && nm == 0 && ft == 0
        then Right []
        else do
          dll <- readName bs secs nm
          syms <- walkThunks o True
          _ <- walkThunks ft False
          rest <- walkDescs dirOff (k + 1)
          Right ((dll, syms) : rest)
    -- | Walk a null-terminated thunk array. Named entries yield the
    -- hint\/name symbol; ordinal entries yield nothing but must be sane.
    walkThunks thunkRVA wantNames = go thunkRVA (0 :: Int) []
      where
        go base n acc = do
          if n >= 4096
            then Left "pe: unterminated thunk array"
            else Right ()
          e <- getU64rva bs secs (base + fromIntegral n * 8)
          if e == 0
            then Right (reverse acc)
            else do
              mName <-
                if e .&. 0x8000000000000000 /= 0
                  then do
                    let ord = e .&. 0x7FFFFFFFFFFFFFFF
                    if ord == 0 || ord >= 0x10000
                      then Left "pe: bad ordinal import"
                      else Right Nothing
                  else do
                    if e `shiftR` 32 /= 0
                      then Left "pe: thunk RVA out of range"
                      else Right ()
                    let r = fromIntegral e :: Word32
                    if r >= sizeImage
                      then Left "pe: thunk RVA out of image"
                      else Right ()
                    ho <- rvaToOff secs (B.length bs) r 2
                    _ <- getU16 bs ho -- hint word
                    nm <- getCString bs (ho + 2)
                    if null nm then Left "pe: empty hint name" else Right ()
                    Right (if wantNames then Just nm else Nothing)
              go base (n + 1) (maybe acc (: acc) mName)

-- | Read a little-endian 64-bit word at an RVA.
getU64rva :: B.ByteString -> [Sect] -> Word32 -> Either String Word64
getU64rva bs secs rva = do
  off <- rvaToOff secs (B.length bs) rva 8
  getU64 bs off

-- ------------------------------------------------------------ relocations

-- | Parse the base-relocation directory: it must agree with the @.reloc@
-- section (present exactly when the directory is non-empty), and every
-- block must be at least 8 bytes with an even size, page-aligned, inside
-- the image, carrying only @ABSOLUTE@ (0) or @DIR64@ (10) entries.
-- Returns the @DIR64@ entry count.
parseReloc :: B.ByteString -> [Sect] -> Word32 -> Word32 -> Word32 -> Either String Int
parseReloc bs secs sizeImage rva size =
  case findSect ".reloc" secs of
    Nothing ->
      if rva == 0 && size == 0
        then Right 0
        else Left "pe: reloc directory without section"
    Just sec -> do
      expectEq "basereloc RVA" (sVAddr sec) rva
      if size == 0 then Left "pe: empty basereloc directory" else Right ()
      if size > sRawSize sec
        then Left "pe: basereloc directory exceeds section"
        else Right ()
      base <- rvaToOff secs (B.length bs) rva (fromIntegral size)
      go base (fromIntegral size :: Int) (0 :: Int)
  where
    go off remaining count
      | remaining == 0 = Right count
      | otherwise = do
          va <- getU32 bs off
          sz <- getU32 bs (off + 4)
          if sz < 8 then Left "pe: bad reloc block size" else Right ()
          if sz `mod` 2 /= 0 then Left "pe: bad reloc block size" else Right ()
          if fromIntegral sz > remaining
            then Left "pe: reloc block overruns directory"
            else Right ()
          if va `mod` 0x1000 /= 0 then Left "pe: reloc block not page-aligned" else Right ()
          if not (within 0 sizeImage va sz)
            then Left "pe: reloc block outside image"
            else Right ()
          let nEntries = (fromIntegral sz - 8) `div` 2 :: Int
          entries <- mapM (\i -> getU16 bs (off + 8 + i * 2)) [0 .. nEntries - 1]
          mapM_
            ( \e ->
                let ty = e `shiftR` 12
                 in if ty == 0 || ty == 10
                      then Right ()
                      else Left "pe: bad reloc entry type"
            )
            entries
          let nDir = length (filter (\e -> e `shiftR` 12 == 10) entries)
          go (off + fromIntegral sz) (remaining - fromIntegral sz) (count + nDir)

-- | File range of the @.reloc@ section: @(raw file offset, raw size)@.
-- Exposed so suites can plant base-relocation corruptions at exact bytes
-- (the first @DIR64@ entry of the single-page GOT block starts 8 bytes in).
peRelocRange :: B.ByteString -> Either String (Int, Int)
peRelocRange bs = do
  if B.length bs < 64 then Left "pe: file too small" else Right ()
  magic <- getBytes bs 0 2
  expectEq "DOS magic" (B.pack [0x4D, 0x5A]) magic
  lfanew <- getU32 bs 0x3C
  let coff = fromIntegral lfanew :: Int
  if coff < 64 || coff + 6 > B.length bs
    then Left "pe: e_lfanew out of bounds"
    else Right ()
  nSecs <- getU16 bs (coff + 6)
  optSize <- getU16 bs (coff + 20)
  let shOff = coff + 4 + 20 + fromIntegral optSize
      nSecsI = fromIntegral nSecs :: Int
  if shOff + nSecsI * 40 > B.length bs
    then Left "pe: section headers out of bounds"
    else Right ()
  secs <- mapM (readSect bs shOff) [0 .. nSecsI - 1]
  sec <- maybe (Left "pe: no .reloc section") Right (findSect ".reloc" secs)
  Right (fromIntegral (sRawPtr sec), fromIntegral (sRawSize sec))

-- ------------------------------------------------------------ GOT images

-- | Facts extracted from a verified 'emitPeWithGot' image: the base
-- 'PeInfo', the decoded cold @__ghc_info_table@ entries (dense 'InfoId's
-- from 0), and the resolved @__ghc_entry_got@ slot VMAs in slot order.
data PeGotInfo = PeGotInfo
  { pgiBase :: PeInfo
  , pgiCold :: [(Word32, ColdInfoEntry)]
  , pgiGotSlots :: [Word64]
  }
  deriving (Eq, Show)

-- | Verify an @emitPeWithGot@ image: every 'verifyPe' structural check
-- (over @.text@\/@.rdata@\/@.data@, plus @.reloc@ when present), plus the
-- direct-@GOT@ contract: the @__ghc_entry_got@ export must equal the
-- @.data@ section address with every slot VMA resolving inside @.text@,
-- the @__ghc_info_table@ export must delimit cold @.rdata@ bytes that
-- decode via 'GotInfoLayout.coldTableFromBytes' (truncated tables are
-- rejected), and @.reloc@ must carry an @IMAGE_REL_BASED_DIR64@ entry
-- covering every GOT slot. Plain @emitPe@ images fail here (no @.data@
-- section).
verifyPeWithGot :: PeArch -> PeKind -> B.ByteString -> Either String PeGotInfo
verifyPeWithGot arch kind bs = do
  if B.length bs < 64 then Left "pe: file too small" else Right ()
  magic <- getBytes bs 0 2
  expectEq "DOS magic" (B.pack [0x4D, 0x5A]) magic
  lfanew <- getU32 bs 0x3C
  let coff = fromIntegral lfanew :: Int
  if coff < 64 || coff + 6 > B.length bs
    then Left "pe: e_lfanew out of bounds"
    else Right ()
  sig <- getBytes bs coff 4
  expectEq "PE signature" (B.pack [0x50, 0x45, 0, 0]) sig
  machine <- getU16 bs (coff + 4)
  expectEq "machine" (case arch of PeArm64 -> 0xAA64; PeAmd64 -> 0x8664) machine
  nSecs <- getU16 bs (coff + 6)
  if nSecs < 3 || nSecs > 4
    then Left "pe: unexpected NumberOfSections"
    else Right ()
  optSize <- getU16 bs (coff + 20)
  expectEq "SizeOfOptionalHeader" 240 optSize
  chars <- getU16 bs (coff + 22)
  expectEq "Characteristics" (case kind of PeExe -> 0x22; PeDll -> 0x2022) chars
  let opt = coff + 24
  if opt + 240 > B.length bs
    then Left "pe: optional header out of bounds"
    else Right ()
  optMagic <- getU16 bs opt
  expectEq "optional magic" 0x20B optMagic
  entry <- getU32 bs (opt + 16)
  sectAlign <- getU32 bs (opt + 32)
  expectEq "SectionAlignment" 0x1000 sectAlign
  fileAlign <- getU32 bs (opt + 36)
  expectEq "FileAlignment" 0x200 fileAlign
  sizeImage <- getU32 bs (opt + 56)
  sizeHeaders <- getU32 bs (opt + 60)
  subSys <- getU16 bs (opt + 68)
  expectEq "SubSystem" 3 subSys
  dllChars <- getU16 bs (opt + 70)
  expectEq "DllCharacteristics" 0x160 dllChars
  numDirs <- getU32 bs (opt + 108)
  expectEq "NumberOfRvaAndSizes" 16 numDirs
  expRVA <- getU32 bs (opt + 112)
  expSize <- getU32 bs (opt + 116)
  impRVA <- getU32 bs (opt + 120)
  impSize <- getU32 bs (opt + 124)
  relRVA <- getU32 bs (opt + 152)
  relSize <- getU32 bs (opt + 156)
  imgBase <- getU64 bs (opt + 24)
  let shOff = opt + 240
      nSecsI = fromIntegral nSecs :: Int
  if shOff + nSecsI * 40 > B.length bs
    then Left "pe: section headers out of bounds"
    else Right ()
  secs <- mapM (readSect bs shOff) [0 .. nSecsI - 1]
  expectEq "section names" (take nSecsI [".text", ".rdata", ".data", ".reloc"]) (map sName secs)
  mapM_ (checkSect bs) secs
  let hdrEnd = coff + 4 + 20 + 240 + nSecsI * 40
      expectHeaders = ((hdrEnd + 0x200 - 1) `div` 0x200) * 0x200
  expectEq "SizeOfHeaders" (fromIntegral expectHeaders :: Word32) sizeHeaders
  let maxEnd = foldr max 0 [sVAddr s + sVSize s | s <- secs]
      expectImage = ((maxEnd + 0xFFF) `div` 0x1000) * 0x1000
  expectEq "SizeOfImage" expectImage sizeImage
  case secs of
    (textSec : _) -> do
      if entry < sVAddr textSec || entry >= sVAddr textSec + sVSize textSec
        then Left "pe: entry outside .text"
        else Right ()
      exports <- parseExports bs secs sizeImage expRVA expSize
      imports <- parseImports bs secs sizeImage impRVA impSize
      dir64s <- parseRelocSites bs secs sizeImage relRVA relSize
      gotRVA <- maybe (Left "pe: missing __ghc_entry_got export") Right (lookup ghcEntryGotSymbol exports)
      coldRVA <- maybe (Left "pe: missing __ghc_info_table export") Right (lookup ghcColdTableSymbol exports)
      dataSec <- maybe (Left "pe: no .data section") Right (findSect ".data" secs)
      rdSec <- maybe (Left "pe: no .rdata section") Right (findSect ".rdata" secs)
      expectEq "GOT section address" (sVAddr dataSec) gotRVA
      let gotSize = sVSize dataSec
      if gotSize `mod` 8 /= 0
        then Left "pe: GOT size is not a multiple of 8"
        else Right ()
      let nSlots = fromIntegral (gotSize `div` 8) :: Int
      slots <- mapM (\i -> getU64rva bs secs (gotRVA + fromIntegral i * 8)) [0 .. nSlots - 1]
      mapM_ (requireSlotInText imgBase sizeImage textSec) slots
      if expRVA < coldRVA
        then Left "pe: cold table after export directory"
        else Right ()
      let coldLen = expRVA - coldRVA
      if not (within (sVAddr rdSec) (sVSize rdSec) coldRVA coldLen)
        then Left "pe: cold table outside .rdata"
        else Right ()
      coldOff <- rvaToOff secs (B.length bs) coldRVA (fromIntegral coldLen)
      coldBytes <- getBytes bs coldOff (fromIntegral coldLen)
      cold <- case coldTableFromBytes coldBytes 0 of
        Left e -> Left ("pe: cold info-table undecodable: " ++ e)
        Right es -> Right es
      case findSect ".reloc" secs of
        Nothing ->
          if nSlots == 0
            then Right ()
            else Left "pe: GOT slots without relocations"
        Just _ -> Right ()
      -- Note [B3 Multi-Arch NCG Perf]
      -- Single-pass O(N log N) multi-arch NCG emission: every verifier in
      -- this slice replaces quadratic @(++)@\/'nub'\/'elem' scans and
      -- repeated chunk copying with strict 'Map'\/'Set' single-pass
      -- folds. Here the GOT relocation-coverage gate probes one 'Set'
      -- (O(log N) per slot) instead of the linear @`elem` dir64s@ scan
      -- per slot.
      let relocSet = Set.fromList dir64s
      mapM_ (requireSlotRelocated relocSet gotRVA) [0 .. nSlots - 1]
      Right (PeGotInfo (PeInfo arch kind entry exports imports (length dir64s)) cold slots)
    [] -> Left "pe: no sections"
  where
    -- | A GOT slot VMA must resolve inside @.text@ (pure code target).
    requireSlotInText base imgSize textSec vma = do
      if vma < base || vma - base >= fromIntegral imgSize
        then Left "pe: GOT slot VMA out of image"
        else Right ()
      let rva = fromIntegral (vma - base) :: Word32
      if within (sVAddr textSec) (sVSize textSec) rva 8
        then Right ()
        else Left "pe: GOT slot outside .text"
    -- | Every GOT slot RVA must be covered by a @DIR64@ base relocation.
    requireSlotRelocated relocSet gotRVA i =
      let rva = gotRVA + fromIntegral i * 8
       in if Set.member rva relocSet
            then Right ()
            else Left "pe: GOT slot without base relocation"

-- | Like 'parseReloc' but returning the @DIR64@ target RVAs, so GOT slot
-- coverage can be checked per slot. Same framing checks, same errors.
parseRelocSites :: B.ByteString -> [Sect] -> Word32 -> Word32 -> Word32 -> Either String [Word32]
parseRelocSites bs secs sizeImage rva size =
  case findSect ".reloc" secs of
    Nothing ->
      if rva == 0 && size == 0
        then Right []
        else Left "pe: reloc directory without section"
    Just sec -> do
      expectEq "basereloc RVA" (sVAddr sec) rva
      if size == 0 then Left "pe: empty basereloc directory" else Right ()
      if size > sRawSize sec
        then Left "pe: basereloc directory exceeds section"
        else Right ()
      base <- rvaToOff secs (B.length bs) rva (fromIntegral size)
      go base (fromIntegral size :: Int) []
  where
    go off remaining acc
      | remaining == 0 = Right acc
      | otherwise = do
          va <- getU32 bs off
          sz <- getU32 bs (off + 4)
          if sz < 8 then Left "pe: bad reloc block size" else Right ()
          if sz `mod` 2 /= 0 then Left "pe: bad reloc block size" else Right ()
          if fromIntegral sz > remaining
            then Left "pe: reloc block overruns directory"
            else Right ()
          if va `mod` 0x1000 /= 0 then Left "pe: reloc block not page-aligned" else Right ()
          if not (within 0 sizeImage va sz)
            then Left "pe: reloc block outside image"
            else Right ()
          let nEntries = (fromIntegral sz - 8) `div` 2 :: Int
          entries <- mapM (\i -> getU16 bs (off + 8 + i * 2)) [0 .. nEntries - 1]
          mapM_
            ( \e ->
                let ty = e `shiftR` 12
                 in if ty == 0 || ty == 10
                      then Right ()
                      else Left "pe: bad reloc entry type"
            )
            entries
          let dirSites = [va + (e .&. 0x0FFF) | e <- entries, e `shiftR` 12 == 10]
          go (off + fromIntegral sz) (remaining - fromIntegral sz) (acc ++ dirSites)
