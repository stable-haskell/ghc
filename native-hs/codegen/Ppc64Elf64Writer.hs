-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic little-endian 64-bit (@ppc64le@, ELFv2 ABI) @ET_REL@
-- writer and verifier for the Slice 1 NCG.
--
-- A Slice 1 object carries @.text@ (100% Slice 1 instructions, 4-byte
-- aligned), @.rela.text@ (one entry per branch relocation plus any
-- caller-supplied synthetic entries, e.g. @TOC16@ probes), @.symtab@
-- (null, @.text@ section symbol, one @GLOBAL FUNC@ per function, then
-- caller-supplied absolute symbols), @.strtab@ and @.shstrtab@.
-- @e_flags@ carries @EF_PPC64_ABI = 2@ per the work-order contract.
-- No timestamps: output is a pure function of the inputs.
--
-- Note [PowerPC64 relocatable branch relocations]:
-- Intra-object @B@\/@BL@\/@BC@ references are emitted as real
-- @R_PPC64_REL24@ relocations with a zero displacement placeholder and
-- resolved by the simulator link step ('Ppc64SimOracle.loadProc'), exactly
-- as a static linker would. See Note [PowerPC64 TOC relocations are
-- synthetic in Slice 1].
--
-- Note [PowerPC64 TOC relocations are synthetic in Slice 1]:
-- Slice 1 kernels are position-independent static code and emit no TOC
-- sequences, so no @RK_TOC16_*@ relocation arises from real instructions.
-- 'emitPpc64Obj' still accepts caller-supplied synthetic @TOC16@ entries
-- (validated end to end by the writer\/verifier round trip) and
-- 'Ppc64BinaryEncode.resolveReloc' implements their math; wiring real
-- @ADDIS@\/@LD@ TOC sequences lands in Slice 2.
module Ppc64Elf64Writer
  ( PpcRela (..)
  , PpcObject (..)
  , emitPpc64Obj
  , verifyPpc64Obj
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), complement, shiftL, shiftR)
import Data.Word (Word8, Word16, Word32, Word64)

import Ppc64BinaryEncode
  ( PpcInstr (..)
  , PEnc (..)
  , PRelocKind (..)
  , encodeProc
  , collectLabels
  , relocNumber
  , resolveReloc
  )

-- | One validated relocation entry.
data PpcRela = PpcRela
  { relaOff :: !Int
  , relaKind :: !PRelocKind
  , relaSym :: !String
  , relaAddend :: !Word64
  } deriving (Eq, Show)

-- | A verified relocatable object: raw @.text@ plus resolved symbols
-- (name, value) and relocations.
data PpcObject = PpcObject
  { poText :: ![Word8]
  , poSyms :: ![(String, Word64)]
  , poRelas :: ![PpcRela]
  } deriving (Eq, Show)

-- | Round @n@ up to a multiple of @a@ (@a@ a power of two).
alignUp :: Int -> Int -> Int
alignUp n a = (n + a - 1) .&. complement (a - 1)

-- | Little-endian field encoders.
w16 :: Word16 -> BB.Builder
w16 = BB.word16LE

w32 :: Word32 -> BB.Builder
w32 = BB.word32LE

w64 :: Word64 -> BB.Builder
w64 = BB.word64LE

-- | Assemble all functions into one @.text@ image starting at offset 0.
-- Returns the raw bytes, the function extents @(name, offset, size)@ and
-- the branch relocations @(offset, kind, symbol)@ in emission order.
assembleText
  :: [(String, [PpcInstr])]
  -> Either String ([Word8], [(String, Int, Int)], [(String, Int, PRelocKind, String)])
assembleText funcs = do
  if null funcs
    then Left "emitPpc64Obj: no functions"
    else Right ()
  go 0 [] [] [] funcs
  where
    go :: Int -> [Word8] -> [(String, Int, Int)] -> [(String, Int, PRelocKind, String)]
       -> [(String, [PpcInstr])]
       -> Either String ([Word8], [(String, Int, Int)], [(String, Int, PRelocKind, String)])
    go _ accBytes accFuncs accRelas [] =
      Right (accBytes, accFuncs, accRelas)
    go base accBytes accFuncs accRelas ((name, is) : rest) = do
      if any (\(n, _, _) -> n == name) accFuncs
        then Left ("emitPpc64Obj: duplicate function " ++ name)
        else Right ()
      enc <- maybe (Left ("emitPpc64Obj: unencodable " ++ name)) Right (encodeProc is)
      let start = base
      (bytes, relas, size) <- foldl (step name start) (Right ([], [], 0)) enc
      if size == 0
        then Left ("emitPpc64Obj: empty function " ++ name)
        else Right ()
      if size `mod` 4 /= 0
        then Left ("emitPpc64Obj: misaligned size " ++ name)
        else Right ()
      go (start + size) (accBytes ++ bytes) (accFuncs ++ [(name, start, size)])
        (accRelas ++ relas) rest
    step :: String
         -> Int
         -> Either String ([Word8], [(String, Int, PRelocKind, String)], Int)
         -> (Int, PEnc)
         -> Either String ([Word8], [(String, Int, PRelocKind, String)], Int)
    step fname start acc (off, ew) = do
      (bytes, relas, _) <- acc
      let absOff = start + off
      case ew of
        PWord bs -> Right (bytes ++ bs, relas, off + 4)
        PReloc kind sym tmpl ->
          Right (bytes ++ tmplBytes tmpl, relas ++ [(fname, absOff, kind, sym)], off + 4)
    -- | Template word bytes, little-endian (zero displacement field).
    tmplBytes :: Word32 -> [Word8]
    tmplBytes w =
      [ fromIntegral (w .&. 0xFF)
      , fromIntegral ((w `shiftR` 8) .&. 0xFF)
      , fromIntegral ((w `shiftR` 16) .&. 0xFF)
      , fromIntegral (w `shiftR` 24)
      ]

-- | Emit a deterministic relocatable (@ET_REL@) object. @funcs@ maps
-- function names to instruction streams; @absSyms@ maps absolute symbol
-- names to values; @extraRelas@ are synthetic @(offset, kind, symbol,
-- addend)@ entries (section-relative @.text@ offsets, used for @TOC16@
-- probes in Slice 1). Intra-function branches resolve statically;
-- cross-function references become @R_PPC64_REL24@ relocations.
emitPpc64Obj
  :: [(String, [PpcInstr])]
  -> [(String, Word64)]
  -> [(Int, PRelocKind, String, Word64)]
  -> Either String B.ByteString
emitPpc64Obj funcs absSyms extraRelas = do
  (text, funcExts, branchRelas) <- assembleText funcs
  let textLen = length text
      funcOffs = [(n, off) | (n, off, _) <- funcExts]
  -- Resolve intra-function branches statically; keep the rest.
  (textBytes, keptRelas) <- linkLocal funcExts text branchRelas
  let absNames = [n | (n, _) <- absSyms]
  mapM_ (checkSym funcOffs absSyms) [s | (_, _, s) <- keptRelas]
  mapM_ (checkExtra textLen funcOffs absSyms) extraRelas
  let allRelas = [(off, kind, sym, 0) | (off, kind, sym) <- keptRelas]
        ++ extraRelas
      -- Symbol table: null, .text section, functions, absolute.
      funcSyms = [(n, fromIntegral off :: Word64, fromIntegral size :: Word64)
                 | (n, off, size) <- funcExts]
      strtab = buildStrtab (map (\(n, _, _) -> n) funcSyms ++ absNames)
      shstrtab = buildShstrtab
      nSyms = 2 + length funcSyms + length absSyms
      symSize = nSyms * 24
      relaSize = length allRelas * 24
      offText = 64
      offRela = alignUp (offText + textLen) 8
      offSym = alignUp (offRela + relaSize) 8
      offStr = offSym + symSize
      offShstr = offStr + B.length strtab
      offShdr = alignUp (offShstr + B.length shstrtab) 8
      symIdx name =
        case (lookup name funcOffs, lookup name absSyms) of
          (Just _, _) -> Just (2 + funcPos name funcExts)
          (_, Just _) -> Just (2 + length funcSyms + absPos name absSyms)
          _ -> Nothing
  symTab <- buildSymtab funcSyms absSyms strtab
  relaBytes <- buildRela allRelas symIdx
  let hdr = mconcat
        [ BB.byteString (B.pack
            [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0])
        , BB.byteString (B.replicate 8 0)
        , w16 1 -- e_type ET_REL
        , w16 21 -- e_machine EM_PPC64
        , w32 1 -- e_version
        , w64 0 -- e_entry (relocatable)
        , w64 0 -- e_phoff (none)
        , w64 (fromIntegral offShdr) -- e_shoff
        , w32 2 -- e_flags EF_PPC64_ABI
        , w16 64 -- e_ehsize
        , w16 0 -- e_phentsize
        , w16 0 -- e_phnum
        , w16 64 -- e_shentsize
        , w16 6 -- e_shnum
        , w16 5 -- e_shstrndx
        ]
      padTo n bs = bs `B.append` B.replicate (n - B.length bs) 0
      body0 = BL.toStrict (BB.toLazyByteString hdr)
      body1 = padTo offText body0 `B.append` B.pack textBytes
      body2 = padTo offRela body1 `B.append` relaBytes
      body3 = padTo offSym body2 `B.append` symTab
      body4 = padTo offStr body3 `B.append` strtab
      body5 = padTo offShstr body4 `B.append` shstrtab
      body6 = padTo offShdr body5
      shdr = mconcat
        [ shent 0 0 0 0 0 0 0 0 0 0
        , shent (shNameText shstrtab) 1 6 0 (fromIntegral offText)
            (fromIntegral textLen) 0 0 4 0
        , shent (shNameRela shstrtab) 4 0x40 0 (fromIntegral offRela)
            (fromIntegral relaSize) 3 1 8 24
        , shent (shNameSym shstrtab) 2 0 0 (fromIntegral offSym)
            (fromIntegral symSize) 4 (fromIntegral (2 :: Int)) 8 24
        , shent (shNameStr shstrtab) 3 0 0 (fromIntegral offStr)
            (fromIntegral (B.length strtab)) 0 0 1 0
        , shent (shNameShstr shstrtab) 3 0 0 (fromIntegral offShstr)
            (fromIntegral (B.length shstrtab)) 0 0 1 0
        ]
  if B.length body6 /= offShdr
    then Left "emitPpc64Obj: layout size mismatch"
    else Right ()
  Right (body6 `B.append` BL.toStrict (BB.toLazyByteString shdr))
  where
    -- | Patch intra-function branches; keep cross-function relocations.
    linkLocal :: [(String, Int, Int)] -> [Word8]
              -> [(String, Int, PRelocKind, String)]
              -> Either String ([Word8], [(Int, PRelocKind, String)])
    linkLocal exts textBytes relas = foldl step (Right (textBytes, [])) relas
      where
        offs = [(n, off) | (n, off, _) <- exts]
        labelsOf fname =
          case (lookup fname funcs, lookup fname offs) of
            (Just is, Just base) -> [(l, base + off) | (l, off) <- collectLabels is]
            _ -> []
        step acc (fname, off, kind, sym) = do
          (bytes, kept) <- acc
          case lookup sym (labelsOf fname) of
            Just target -> do
              let tmpl = wordAt bytes off
              patch <- resolveReloc kind tmpl
                (fromIntegral off) (fromIntegral target)
              Right (patchAt bytes off patch, kept)
            Nothing -> Right (bytes, kept ++ [(off, kind, sym)])
        wordAt :: [Word8] -> Int -> Word32
        wordAt bs off =
          fromIntegral (bytesAt bs off 0)
            .|. (fromIntegral (bytesAt bs off 1) `shiftL` 8)
            .|. (fromIntegral (bytesAt bs off 2) `shiftL` 16)
            .|. (fromIntegral (bytesAt bs off 3) `shiftL` 24)
        bytesAt :: [Word8] -> Int -> Int -> Word8
        bytesAt bs off k = case drop (off + k) bs of
          (b : _) -> b
          [] -> 0
        patchAt :: [Word8] -> Int -> [Word8] -> [Word8]
        patchAt bs off patch =
          take off bs ++ patch ++ drop (off + 4) bs
    checkSym funcOffs absNames sym =
      case (lookup sym funcOffs, lookup sym absNames) of
        (Just _, _) -> Right ()
        (_, Just _) -> Right ()
        _ -> Left ("emitPpc64Obj: undefined symbol " ++ sym)
    checkExtra textLen funcOffs absNames (off, _, sym, _) = do
      if off < 0 || off + 4 > textLen || off `mod` 4 /= 0
        then Left "emitPpc64Obj: synthetic rela offset out of bounds"
        else Right ()
      checkSym funcOffs absNames sym
    funcPos name exts = case [i | ((n, _, _), i) <- zip exts [0 :: Int ..], n == name] of
      (i : _) -> i
      [] -> 0
    absPos name syms = case [i | ((n, _), i) <- zip syms [0 :: Int ..], n == name] of
      (i : _) -> i
      [] -> 0

-- | @.strtab@: NUL, then each name NUL-terminated. The section symbol
-- uses offset 0 (the empty name).
buildStrtab :: [String] -> B.ByteString
buildStrtab names = B.pack (0 : concatMap (\n -> map (fromIntegral . fromEnum) n ++ [0]) names)

-- | @.shstrtab@: fixed section-name table.
buildShstrtab :: B.ByteString
buildShstrtab = B.pack (0 : concatMap sectionName
  [".text", ".rela.text", ".symtab", ".strtab", ".shstrtab"])
  where
    sectionName s = map (fromIntegral . fromEnum) s ++ [0]

-- | Byte offset of a section name inside @.shstrtab@.
shNameOff :: B.ByteString -> String -> Word32
shNameOff shstr name = fromIntegral (go 1)
  where
    bytes = B.unpack shstr
    go i
      | take (length name) (map (toEnum . fromIntegral) (drop i bytes)) == name
        && bytesAtS bytes (i + length name) == 0 = i
      | i >= length bytes = 0
      | otherwise = go (i + 1)
    bytesAtS bs j = case drop j bs of
      (b : _) -> b
      [] -> 1

shNameText, shNameRela, shNameSym, shNameStr, shNameShstr :: B.ByteString -> Word32
shNameText shstr = shNameOff shstr ".text"
shNameRela shstr = shNameOff shstr ".rela.text"
shNameSym shstr = shNameOff shstr ".symtab"
shNameStr shstr = shNameOff shstr ".strtab"
shNameShstr shstr = shNameOff shstr ".shstrtab"

-- | One @Elf64_Shdr@ (all little-endian).
shent :: Word32 -> Word32 -> Word64 -> Word64 -> Word64 -> Word64
      -> Word32 -> Word32 -> Word64 -> Word64 -> BB.Builder
shent name stype flags addr off size link info algn entsz = mconcat
  [ w32 name, w32 stype, w64 flags, w64 addr, w64 off, w64 size
  , w32 link, w32 info, w64 algn, w64 entsz
  ]

-- | Offset of a symbol name inside @.strtab@.
strOff :: B.ByteString -> String -> Either String Word32
strOff strtab name = go 1
  where
    bytes = B.unpack strtab
    go i
      | i >= length bytes = Left ("emitPpc64Obj: name missing " ++ name)
      | take (length name) (map (toEnum . fromIntegral) (drop i bytes)) == name
        && atEnd (i + length name) = Right (fromIntegral i)
      | otherwise = go (i + 1)
    atEnd j = case drop j bytes of
      (0 : _) -> True
      _ -> False

-- | One @Elf64_Sym@ (all little-endian).
syment :: Word32 -> Word8 -> Word8 -> Word16 -> Word64 -> Word64 -> BB.Builder
syment name bind typ shndx value size = mconcat
  [ w32 name, w8 (bind `shiftL` 4 .|. typ), w8 0, w16 shndx, w64 value, w64 size ]
  where
    w8 :: Word8 -> BB.Builder
    w8 = BB.word8

-- | Symbol table bytes: null, @.text@ section symbol, @GLOBAL FUNC@
-- entries with extents, then @GLOBAL NOTYPE ABS@ entries.
buildSymtab
  :: [(String, Word64, Word64)] -> [(String, Word64)] -> B.ByteString
  -> Either String B.ByteString
buildSymtab funcSyms absSyms strtab = do
  funcEnts <- mapM funcEnt funcSyms
  absEnts <- mapM absEnt absSyms
  Right (BL.toStrict (BB.toLazyByteString (mconcat
    ([ syment 0 0 0 0 0 0
     , syment 0 0 3 1 0 0
     ] ++ funcEnts ++ absEnts))))
  where
    funcEnt (name, value, size) = do
      off <- strOff strtab name
      Right (syment off 1 2 1 value size)
    absEnt (name, value) = do
      off <- strOff strtab name
      Right (syment off 1 0 0xFFF1 value 0)

-- | @.rela.text@ bytes: @(offset, sym<<32|type, addend)@ triples.
-- Fails closed on an unmapped symbol (unreachable after 'checkSym',
-- kept total regardless).
buildRela
  :: [(Int, PRelocKind, String, Word64)]
  -> (String -> Maybe Int)
  -> Either String B.ByteString
buildRela relas symIdx = do
  ents <- mapM entry relas
  Right (BL.toStrict (BB.toLazyByteString (mconcat ents)))
  where
    entry (off, kind, sym, addend) = do
      i <- maybe (Left ("emitPpc64Obj: unmapped rela symbol " ++ sym)) Right (symIdx sym)
      Right (mconcat
        [ w64 (fromIntegral off)
        , w64 (fromIntegral i `shiftL` 32 .|. fromIntegral (relocNumber kind))
        , w64 addend
        ])

-- | Little-endian readers at a file offset.
getU16 :: B.ByteString -> Int -> Either String Word16
getU16 bs off
  | off < 0 || off + 2 > B.length bs = Left "ppc64-elf: out of bounds (u16)"
  | otherwise =
      Right (fromIntegral (B.index bs off)
        .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8))

getU32 :: B.ByteString -> Int -> Either String Word32
getU32 bs off
  | off < 0 || off + 4 > B.length bs = Left "ppc64-elf: out of bounds (u32)"
  | otherwise = Right (foldl step 0 [0 .. 3])
  where
    step :: Word32 -> Int -> Word32
    step acc k = acc .|. (fromIntegral (B.index bs (off + k)) `shiftL` (8 * k))

getU64 :: B.ByteString -> Int -> Either String Word64
getU64 bs off
  | off < 0 || off + 8 > B.length bs = Left "ppc64-elf: out of bounds (u64)"
  | otherwise = Right (foldl step 0 [0 .. 7])
  where
    step :: Word64 -> Int -> Word64
    step acc k = acc .|. (fromIntegral (B.index bs (off + k)) `shiftL` (8 * k))

-- | One parsed section header.
data Shdr = Shdr
  { shName :: !Word32
  , shType :: !Word32
  , shFlags :: !Word64
  , shOff :: !Int
  , shSize :: !Int
  } deriving (Eq, Show)

-- | Read the @i@-th section header at @shoff@.
getShdr :: B.ByteString -> Int -> Int -> Either String Shdr
getShdr bs shoff i = do
  let base = shoff + i * 64
  name <- getU32 bs base
  stype <- getU32 bs (base + 4)
  flags <- getU64 bs (base + 8)
  off <- getU64 bs (base + 24)
  size <- getU64 bs (base + 32)
  if toInteger off > toInteger (maxBound :: Int)
    || toInteger size > toInteger (maxBound :: Int)
    then Left "ppc64-elf: section header address overflow"
    else Right (Shdr name stype flags (fromIntegral off) (fromIntegral size))

-- | Read a NUL-terminated name at an offset inside a string table.
getName :: B.ByteString -> Int -> Int -> Either String String
getName bs tabOff off = go (tabOff + off) []
  where
    go p acc = do
      if p < 0 || p >= B.length bs
        then Left "ppc64-elf: string out of bounds"
        else Right ()
      let b = B.index bs p
      if b == 0
        then Right (reverse acc)
        else if length acc > 255
          then Left "ppc64-elf: symbol name too long"
          else go (p + 1) (toEnum (fromIntegral b) : acc)

-- | Verify a Slice 1 relocatable object. Fails closed on: short files,
-- bad magic, non-64-bit class, non-little-endian data, wrong machine or
-- type, bad flags, missing sections, dangling names, out-of-range
-- relocations, unknown relocation types, and dangling symbols.
verifyPpc64Obj :: B.ByteString -> Either String PpcObject
verifyPpc64Obj bs = do
  if B.length bs < 64
    then Left "ppc64-elf: image too short"
    else Right ()
  if B.take 4 bs /= B.pack [0x7F, 0x45, 0x4C, 0x46]
    then Left "ppc64-elf: bad ELF magic"
    else Right ()
  if B.index bs 4 /= 2
    then Left "ppc64-elf: not ELFCLASS64"
    else Right ()
  if B.index bs 5 /= 1
    then Left "ppc64-elf: not little-endian (ELFDATA2LSB)"
    else Right ()
  if B.index bs 6 /= 1
    then Left "ppc64-elf: bad EI_VERSION"
    else Right ()
  eType <- getU16 bs 16
  if eType /= 1
    then Left "ppc64-elf: not ET_REL"
    else Right ()
  machine <- getU16 bs 18
  if machine /= 21
    then Left "ppc64-elf: not EM_PPC64"
    else Right ()
  eFlags <- getU32 bs 48
  if eFlags /= 2
    then Left "ppc64-elf: bad e_flags (want EF_PPC64_ABI)"
    else Right ()
  shoff64 <- getU64 bs 40
  shentsize <- getU16 bs 58
  shnum <- getU16 bs 60
  shstrndx <- getU16 bs 62
  if shentsize /= 64
    then Left "ppc64-elf: bad shentsize"
    else Right ()
  if shnum /= 6
    then Left "ppc64-elf: bad shnum (want 6)"
    else Right ()
  if shstrndx /= 5
    then Left "ppc64-elf: bad shstrndx (want 5)"
    else Right ()
  if toInteger shoff64 > toInteger (maxBound :: Int)
    then Left "ppc64-elf: shoff overflow"
    else Right ()
  let shoff = fromIntegral shoff64 :: Int
  if shoff < 0 || shoff + 6 * 64 > B.length bs
    then Left "ppc64-elf: section headers outside file"
    else Right ()
  shdrs <- mapM (getShdr bs shoff) [0 .. 5]
  let shAt i = case drop i shdrs of
        (h : _) -> h
        [] -> Shdr 0 0 0 0 0
      textSh = shAt 1
      relaSh = shAt 2
      symSh = shAt 3
      strSh = shAt 4
  if shType textSh /= 1 || shType relaSh /= 4
    || shType symSh /= 2 || shType strSh /= 3
    then Left "ppc64-elf: bad section types"
    else Right ()
  _shstr <- sliceBs (shOff (shAt 5)) (shSize (shAt 5))
  textName <- getName bs (shOff (shAt 5)) (fromIntegral (shName textSh))
  relaName <- getName bs (shOff (shAt 5)) (fromIntegral (shName relaSh))
  symName <- getName bs (shOff (shAt 5)) (fromIntegral (shName symSh))
  strName <- getName bs (shOff (shAt 5)) (fromIntegral (shName strSh))
  if textName /= ".text" || relaName /= ".rela.text"
    || symName /= ".symtab" || strName /= ".strtab"
    then Left "ppc64-elf: bad section names"
    else Right ()
  if shSize textSh == 0 || shSize textSh `mod` 4 /= 0
    then Left "ppc64-elf: bad .text size"
    else Right ()
  textBytes <- sliceBs (shOff textSh) (shSize textSh)
  if shSize relaSh `mod` 24 /= 0
    then Left "ppc64-elf: bad .rela.text size"
    else Right ()
  if shSize symSh `mod` 24 /= 0 || shSize symSh < 48
    then Left "ppc64-elf: bad .symtab size"
    else Right ()
  syms <- parseSyms (shOff symSh) (shSize symSh) (shOff strSh) (shSize strSh)
  relas <- parseRelas (shOff relaSh) (shSize relaSh) syms (shSize textSh)
  let funcVals = [(n, v, s) | (_, n, v, s, t, _) <- syms, t == 2]
      absVals = [(n, v) | (_, n, v, _, t, _) <- syms, t == 0]
  mapM_ (checkFuncBounds (shSize textSh)) funcVals
  Right (PpcObject (B.unpack textBytes)
    ([(n, v) | (n, v, _) <- funcVals] ++ absVals) relas)
  where
    sliceBs off size = do
      if off < 0 || size < 0 || off + size > B.length bs
        then Left "ppc64-elf: section outside file"
        else Right (B.take size (B.drop off bs))
    -- | Parsed symbol: @(index, name, value, size, type, section)@.
    parseSyms symOff symSize strTabOff strTabSize = go 0 []
      where
        nSyms = symSize `div` 24
        go i acc
          | i >= nSyms = Right (reverse acc)
          | otherwise = do
              let base = symOff + i * 24
              nameOff <- getU32 bs base
              info <- byteAt (base + 4)
              shndx <- getU16 bs (base + 6)
              value <- getU64 bs (base + 8)
              size <- getU64 bs (base + 16)
              name <- if i == 0
                then Right ""
                else getName bs strTabOff (fromIntegral nameOff)
              let bind = info `shiftR` 4
                  typ = info .&. 0xF
              if i == 0
                then go (i + 1) acc
                else if i == 1
                  then do
                    if bind /= 0 || typ /= 3 || shndx /= 1
                      then Left "ppc64-elf: bad section symbol"
                      else Right ()
                    go (i + 1) acc
                  else do
                    if toInteger nameOff >= toInteger strTabSize
                      then Left "ppc64-elf: symbol name outside strtab"
                      else Right ()
                    if bind /= 1
                      then Left "ppc64-elf: symbol not GLOBAL"
                      else Right ()
                    if typ /= 2 && typ /= 0
                      then Left "ppc64-elf: bad symbol type"
                      else Right ()
                    if typ == 2 && shndx /= 1
                      then Left "ppc64-elf: FUNC symbol outside .text"
                      else Right ()
                    if typ == 0 && shndx /= 0xFFF1
                      then Left "ppc64-elf: NOTYPE symbol not ABS"
                      else Right ()
                    if any (\(j, n, _, _, _, _) -> j /= i && n == name) acc
                      then Left "ppc64-elf: duplicate symbol"
                      else Right ()
                    go (i + 1) ((i, name, value, size, typ, shndx) : acc)
        byteAt p
          | p < 0 || p >= B.length bs = Left "ppc64-elf: out of bounds (u8)"
          | otherwise = Right (B.index bs p)
    parseRelas relaOff relaSize syms textSize = go 0 []
      where
        nRelas = relaSize `div` 24
        symNames = [(j, n) | (j, n, _, _, _, _) <- syms]
        go i acc
          | i >= nRelas = Right (reverse acc)
          | otherwise = do
              let base = relaOff + i * 24
              off64 <- getU64 bs base
              info <- getU64 bs (base + 8)
              addend <- getU64 bs (base + 16)
              let symIdx = fromIntegral (info `shiftR` 32) :: Int
                  typ = fromIntegral (info .&. 0xFFFFFFFF) :: Word32
              if toInteger off64 > toInteger (maxBound :: Int)
                then Left "ppc64-elf: rela offset overflow"
                else Right ()
              let off = fromIntegral off64 :: Int
              if off < 0 || off + 4 > textSize || off `mod` 4 /= 0
                then Left "ppc64-elf: rela offset out of .text"
                else Right ()
              kind <- case typ of
                10 -> Right RK_REL24
                50 -> Right RK_TOC16_HA
                52 -> Right RK_TOC16_LO_DS
                _ -> Left "ppc64-elf: unknown rela type"
              name <- case lookup symIdx symNames of
                Just n -> Right n
                Nothing -> Left "ppc64-elf: rela symbol out of range"
              go (i + 1) (PpcRela off kind name addend : acc)
    checkFuncBounds textSize (name, value, size) =
      if toInteger value + toInteger size > toInteger textSize
        then Left ("ppc64-elf: symbol outside .text: " ++ name)
        else Right ()
