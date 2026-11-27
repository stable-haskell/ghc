-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic little-endian 64-bit (@ppc64le@, ELFv2 ABI) @ET_REL@
-- writer and verifier for the Slices 1--3 NCG.
--
-- Slice 3 adds Full objects
-- (See Note [PowerPC64 Full objects carry eh_frame]): the 6-section Slice
-- 1 layout plus @.eh_frame@ (a CIE plus one FDE per function) and @UNDEF
-- FUNC@ externals for PLT calls
-- (See Note [PowerPC64 PLT calls are REL24 to UNDEF]).
-- Unwind record layout: See Note [PowerPC64 eh_frame layout].
--
-- Slice 4 adds @R_PPC64_PCREL34@ POWER10-style prefixed pairs (8-byte
-- @.text@ entries resolved @target - site@) to the relocation-class
-- table shared by both verifiers, covering PC-relative slot loads and
-- PIC GOT-indirect calls in Full objects
-- (See Note [PowerPC64 PIC GOT calls are PCREL34 plus BCTRL]).
--
-- Slice 5 adds the TLS relocation classes (@R_PPC64_TPREL16_LO=70@,
-- @R_PPC64_TPREL16_HA=72@, @R_PPC64_GOT_TPREL16_DS=87@) to the shared
-- table plus Full5 objects: per-function @st_other@ local entries and
-- @.eh_frame@ FDEs carrying DWARF CFA\/callee-save restore programs
-- (See Note [PowerPC64 Full5 objects carry localentry and CFI]).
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
  , PpcFullObject (..)
  , emitPpc64Obj
  , verifyPpc64Obj
  , emitPpc64ObjFull
  , verifyPpc64ObjFull
  , verifyEhFrame
  , ehFrameFor
  , cfiDirectives
  , ehFrameFor5
  , verifyEhFrame5
  , cfiDirectives5
  , uleb128
  , getULEB
  , emitPpc64ObjFull5
  , verifyPpc64ObjFull5
  , verifyPpc64Relas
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
  , localEntryStOther
  , stOtherLocalEntry
  , relocNumber
  , resolveReloc
  , resolvePrefReloc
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
-- POWER10-style prefixed pairs contribute 8 bytes; every other
-- instruction contributes 4.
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
        PRelocPref kind sym pref suff ->
          Right (bytes ++ tmplBytes pref ++ tmplBytes suff
            , relas ++ [(fname, absOff, kind, sym)], off + 8)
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
          case (kind, lookup sym (labelsOf fname)) of
            (RK_PCREL34, Just target) -> do
              let (pref, suff) = wordsAt8 bytes off
              patch <- resolvePrefReloc pref suff
                (fromIntegral off) (fromIntegral target)
              Right (patchAt8 bytes off patch, kept)
            (RK_PCREL34, Nothing) ->
              Right (bytes, kept ++ [(off, kind, sym)])
            (_, Just target) -> do
              let tmpl = wordAt bytes off
              patch <- resolveReloc kind tmpl
                (fromIntegral off) (fromIntegral target)
              Right (patchAt bytes off patch, kept)
            (_, Nothing) -> Right (bytes, kept ++ [(off, kind, sym)])
        wordAt :: [Word8] -> Int -> Word32
        wordAt bs off =
          fromIntegral (bytesAt bs off 0)
            .|. (fromIntegral (bytesAt bs off 1) `shiftL` 8)
            .|. (fromIntegral (bytesAt bs off 2) `shiftL` 16)
            .|. (fromIntegral (bytesAt bs off 3) `shiftL` 24)
        -- | Prefix\/suffix template pair of an 8-byte PC-relative entry.
        wordsAt8 :: [Word8] -> Int -> (Word32, Word32)
        wordsAt8 bs off = (wordAt bs off, wordAt bs (off + 4))
        bytesAt :: [Word8] -> Int -> Int -> Word8
        bytesAt bs off k = case drop (off + k) bs of
          (b : _) -> b
          [] -> 0
        patchAt :: [Word8] -> Int -> [Word8] -> [Word8]
        patchAt bs off patch =
          take off bs ++ patch ++ drop (off + 4) bs
        -- | Patch an 8-byte PC-relative entry in place.
        patchAt8 :: [Word8] -> Int -> [Word8] -> [Word8]
        patchAt8 bs off patch =
          take off bs ++ patch ++ drop (off + 8) bs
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
  , shLink :: !Word32
  , shInfo :: !Word32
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
  link <- getU32 bs (base + 40)
  info <- getU32 bs (base + 44)
  off <- getU64 bs (base + 24)
  size <- getU64 bs (base + 32)
  if toInteger off > toInteger (maxBound :: Int)
    || toInteger size > toInteger (maxBound :: Int)
    then Left "ppc64-elf: section header address overflow"
    else Right (Shdr name stype flags link info
      (fromIntegral off) (fromIntegral size))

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

-- | Classify an ELFv2 relocation number shared by both verifiers (the
-- Slice 1 and Full readers must agree on the relocation class table;
-- Slice 4 adds @R_PPC64_PCREL34@ for POWER10-style prefixed pairs;
-- Slice 5 adds the TLS classes for @%r13@-relative access).
classifyRela :: Word32 -> Either String PRelocKind
classifyRela typ
  | typ == 10 = Right RK_REL24
  | typ == 50 = Right RK_TOC16_HA
  | typ == 52 = Right RK_TOC16_LO_DS
  | typ == 132 = Right RK_PCREL34
  | typ == 70 = Right RK_TPREL16_LO
  | typ == 72 = Right RK_TPREL16_HA
  | typ == 87 = Right RK_GOT_TPREL16_DS
  | otherwise = Left "ppc64-elf: unknown rela type"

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
        [] -> Shdr 0 0 0 0 0 0 0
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
              kind <- classifyRela typ
              name <- case lookup symIdx symNames of
                Just n -> Right n
                Nothing -> Left "ppc64-elf: rela symbol out of range"
              go (i + 1) (PpcRela off kind name addend : acc)
    checkFuncBounds textSize (name, value, size) =
      if toInteger value + toInteger size > toInteger textSize
        then Left ("ppc64-elf: symbol outside .text: " ++ name)
        else Right ()

-- ---------------------------------------------------------------------------
-- Slice 3: Full objects with .eh_frame, CFI directives and PLT externals.
-- ---------------------------------------------------------------------------

-- Note [PowerPC64 Full objects carry eh_frame]:
-- A Full object has seven sections: null, @.text@, @.rela.text@,
-- @.eh_frame@, @.symtab@, @.strtab@, @.shstrtab@. The symbol table holds
-- null, the @.text@ section symbol, the @.eh_frame@ section symbol, one
-- @GLOBAL FUNC@ entry per function, @GLOBAL NOTYPE ABS@ entries, then one
-- @GLOBAL FUNC UNDEF@ entry per external PLT target
-- (See Note [PowerPC64 PLT calls are REL24 to UNDEF]), so @sh_info@ is 3.
-- The @.eh_frame@ section carries 'ehFrameFor' output
-- (See Note [PowerPC64 eh_frame layout]) and 'verifyEhFrame' checks every
-- FDE against the function extents. The Slice 1 six-section layout is
-- untouched; 'emitPpc64Obj' delegates nothing here.
--
-- Note [PowerPC64 eh_frame layout]:
-- The CIE is 16 bytes: a 4-byte length of 12, a 4-byte id of 0, version
-- 1, empty augmentation, code-alignment 4, data-alignment -8, return
-- column 65 (@LR@), and three @DW_CFA_nop@ pad bytes. Each FDE is 24
-- bytes: a 4-byte length of 20, the CIE-pointer back to the CIE start, the
-- 8-byte @.text@ offset of the function, and its 8-byte size. FDE
-- @initial_location@ values are @.text@ offsets here; a static linker
-- rewrites them into @R_PPC64_REL32@\/@R_PPC64_ADDR64@ relocations at
-- link time. 'verifyEhFrame' parses every record and checks lengths, the
-- CIE id\/version, the CIE-pointer arithmetic, 4-byte alignment and exact
-- coverage of the function extents.
-- (See Note [PowerPC64 Full objects carry eh_frame].)

-- | A verified Full object: raw @.text@, resolved symbols (function and
-- absolute values plus externals at 0), relocations and @.eh_frame@ bytes.
data PpcFullObject = PpcFullObject
  { pfoText :: ![Word8]
  , pfoSyms :: ![(String, Word64)]
  , pfoRelas :: ![PpcRela]
  , pfoEh :: ![Word8]
  } deriving (Eq, Show)

-- | Little-endian 32-bit field as bytes.
leW32 :: Word32 -> [Word8]
leW32 w =
  [ fromIntegral (w .&. 0xFF)
  , fromIntegral ((w `shiftR` 8) .&. 0xFF)
  , fromIntegral ((w `shiftR` 16) .&. 0xFF)
  , fromIntegral (w `shiftR` 24)
  ]

-- | Little-endian 64-bit field as bytes.
leW64 :: Word64 -> [Word8]
leW64 w = concatMap byteAt [0 .. 7]
  where
    byteAt :: Int -> [Word8]
    byteAt k = [fromIntegral ((w `shiftR` (8 * k)) .&. 0xFF)]

-- | @.eh_frame@ bytes for @ extents: one CIE plus one FDE per function
-- (See Note [PowerPC64 eh_frame layout]).
ehFrameFor :: [(String, Int, Int)] -> [Word8]
ehFrameFor exts = cie ++ concatMap fde (zip [0 :: Int ..] exts)
  where
    cie :: [Word8]
    cie = leW32 12 ++ [0, 0, 0, 0, 1, 0, 0x04, 0x78, 0x41, 0, 0, 0]
    fde :: (Int, (String, Int, Int)) -> [Word8]
    fde (k, (_, foff, fsize)) =
      let off = 16 + 24 * k
      in leW32 20
        ++ leW32 (fromIntegral (off + 4))
        ++ leW64 (fromIntegral foff)
        ++ leW64 (fromIntegral fsize)

-- | Assembly CFI directives for framed kernels: @%r1@ is the CFA at the
-- frame size and @LR@ (DWARF register 65) is saved at @16(%r1)@.
cfiDirectives :: [(String, Int)] -> [String]
cfiDirectives frames = concatMap one frames
  where
    one :: (String, Int) -> [String]
    one (name, size) =
      [ ".cfi_startproc  # " ++ name
      , ".cfi_def_cfa 1, " ++ show size
      , ".cfi_offset 65, 16"
      , ".cfi_endproc"
      ]

-- | Verify @.eh_frame@ bytes against @.text@ size and function extents
-- (See Note [PowerPC64 eh_frame layout]). Fails closed on truncation,
-- bad CIE records, dangling CIE pointers, misaligned or out-of-range
-- FDEs, coverage mismatches and trailing bytes.
verifyEhFrame :: B.ByteString -> Int -> [(String, Int, Int)]
  -> Either String ()
verifyEhFrame eh textSize exts = do
  if B.length eh < 16
    then Left "ppc64-eh: truncated CIE"
    else Right ()
  cieLen <- getU32 eh 0
  if cieLen /= 12
    then Left "ppc64-eh: bad CIE length"
    else Right ()
  cieId <- getU32 eh 4
  if cieId /= 0
    then Left "ppc64-eh: bad CIE id"
    else Right ()
  if B.index eh 8 /= 1
    then Left "ppc64-eh: bad CIE version"
    else Right ()
  go 16 exts
  where
    go :: Int -> [(String, Int, Int)] -> Either String ()
    go off remaining = case remaining of
      [] ->
        if off == B.length eh
          then Right ()
          else Left "ppc64-eh: trailing bytes"
      ((name, foff, fsize) : rest) -> do
        if off + 24 > B.length eh
          then Left "ppc64-eh: truncated FDE"
          else Right ()
        flen <- getU32 eh off
        if flen /= 20
          then Left "ppc64-eh: bad FDE length"
          else Right ()
        ptr <- getU32 eh (off + 4)
        if ptr /= fromIntegral (off + 4)
          then Left "ppc64-eh: bad FDE CIE pointer"
          else Right ()
        loc <- getU64 eh (off + 8)
        rng <- getU64 eh (off + 16)
        if toInteger loc + toInteger rng > toInteger textSize
          then Left ("ppc64-eh: FDE outside .text: " ++ name)
          else Right ()
        if loc /= fromIntegral foff || rng /= fromIntegral fsize
          then Left ("ppc64-eh: FDE does not cover " ++ name)
          else Right ()
        if rng == 0 || loc `mod` 4 /= 0 || rng `mod` 4 /= 0
          then Left ("ppc64-eh: misaligned FDE: " ++ name)
          else Right ()
        go (off + 24) rest

-- | @.shstrtab@ for Full objects (adds @.eh_frame@).
buildFullShstrtab :: B.ByteString
buildFullShstrtab = B.pack (0 : concatMap sectionName
  [".text", ".rela.text", ".eh_frame", ".symtab", ".strtab", ".shstrtab"])
  where
    sectionName s = map (fromIntegral . fromEnum) s ++ [0]

-- | Emit a Full relocatable object
-- (See Note [PowerPC64 Full objects carry eh_frame]). @extSyms@ are
-- external PLT targets kept as @R_PPC64_REL24@ relocations against @UNDEF
-- FUNC@ symbols (See Note [PowerPC64 PLT calls are REL24 to UNDEF]);
-- @TOC16@
-- relocations must reference @absSyms@ slot addresses. Intra-function
-- branches resolve statically; cross-function @REL24@ references become
-- relocations. No timestamps: output is a pure function of the inputs.
emitPpc64ObjFull
  :: [(String, [PpcInstr])]
  -> [(String, Word64)]
  -> [String]
  -> Either String B.ByteString
emitPpc64ObjFull funcs absSyms extSyms = do
  (text, funcExts, branchRelas) <- assembleText funcs
  let textLen = length text
      funcOffs = [(n, off) | (n, off, _) <- funcExts]
  (textBytes, keptRelas) <- linkLocalFull funcExts text branchRelas
  mapM_ (checkFullSym funcOffs) [s | (_, _, s) <- keptRelas]
  mapM_ (checkTocAbs funcOffs) keptRelas
  mapM_ checkExt extSyms
  let allRelas = [(off, kind, sym, 0) | (off, kind, sym) <- keptRelas]
      funcSyms = [(n, fromIntegral off :: Word64, fromIntegral size :: Word64)
                 | (n, off, size) <- funcExts]
      strtab = buildStrtab
        (map (\(n, _, _) -> n) funcSyms ++ map fst absSyms ++ extSyms)
      shstrtab = buildFullShstrtab
      ehBytes = B.pack (ehFrameFor funcExts)
      nSyms = 3 + length funcSyms + length absSyms + length extSyms
      symSize = nSyms * 24
      relaSize = length allRelas * 24
      offText = 64
      offRela = alignUp (offText + textLen) 8
      offEh = alignUp (offRela + relaSize) 8
      offSym = alignUp (offEh + B.length ehBytes) 8
      offStr = offSym + symSize
      offShstr = offStr + B.length strtab
      offShdr = alignUp (offShstr + B.length shstrtab) 8
      symIdx name =
        case (lookup name funcOffs, lookup name absSyms) of
          (Just _, _) -> Just (3 + funcPos name funcExts)
          (Nothing, Just _) ->
            Just (3 + length funcSyms + absPos name absSyms)
          (Nothing, Nothing) ->
            case extPos name extSyms of
              Just k -> Just (3 + length funcSyms + length absSyms + k)
              Nothing -> Nothing
  symTab <- buildFullSymtab funcSyms absSyms extSyms strtab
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
        , w16 7 -- e_shnum
        , w16 6 -- e_shstrndx
        ]
      padTo n bs = bs `B.append` B.replicate (n - B.length bs) 0
      body0 = BL.toStrict (BB.toLazyByteString hdr)
      body1 = padTo offText body0 `B.append` B.pack textBytes
      body2 = padTo offRela body1 `B.append` relaBytes
      body3 = padTo offEh body2 `B.append` ehBytes
      body4 = padTo offSym body3 `B.append` symTab
      body5 = padTo offStr body4 `B.append` strtab
      body6 = padTo offShstr body5 `B.append` shstrtab
      body7 = padTo offShdr body6
      shdr = mconcat
        [ shent 0 0 0 0 0 0 0 0 0 0
        , shent (shNameText shstrtab) 1 6 0 (fromIntegral offText)
            (fromIntegral textLen) 0 0 4 0
        , shent (shNameRela shstrtab) 4 0x40 0 (fromIntegral offRela)
            (fromIntegral relaSize) 4 1 8 24
        , shent (shNameEh shstrtab) 1 0 0 (fromIntegral offEh)
            (fromIntegral (B.length ehBytes)) 0 0 8 0
        , shent (shNameSym shstrtab) 2 0 0 (fromIntegral offSym)
            (fromIntegral symSize) 5 3 8 24
        , shent (shNameStr shstrtab) 3 0 0 (fromIntegral offStr)
            (fromIntegral (B.length strtab)) 0 0 1 0
        , shent (shNameShstr shstrtab) 3 0 0 (fromIntegral offShstr)
            (fromIntegral (B.length shstrtab)) 0 0 1 0
        ]
  if B.length body7 /= offShdr
    then Left "emitPpc64Obj: layout size mismatch"
    else Right ()
  Right (body7 `B.append` BL.toStrict (BB.toLazyByteString shdr))
  where
    -- | Patch intra-function @REL24@ branches; keep cross-function
    -- branches and every @TOC16@ relocation (slot addresses live in
    -- @absSyms@, never in labels).
    linkLocalFull :: [(String, Int, Int)] -> [Word8]
      -> [(String, Int, PRelocKind, String)]
      -> Either String ([Word8], [(Int, PRelocKind, String)])
    linkLocalFull exts textBytes relas = foldl step (Right (textBytes, [])) relas
      where
        offs = [(n, off) | (n, off, _) <- exts]
        labelsOf fname =
          case (lookup fname funcs, lookup fname offs) of
            (Just is, Just base) -> [(l, base + off) | (l, off) <- collectLabels is]
            (Just _, Nothing) -> []
            (Nothing, _) -> []
        step acc (fname, off, kind, sym) = do
          (bytes, kept) <- acc
          case (kind, lookup sym (labelsOf fname)) of
            (RK_REL24, Just target) -> do
              let tmpl = wordAt bytes off
              patch <- resolveReloc kind tmpl
                (fromIntegral off) (fromIntegral target)
              Right (patchAt bytes off patch, kept)
            (RK_REL24, Nothing) -> Right (bytes, kept ++ [(off, kind, sym)])
            (RK_PCREL34, Just target) -> do
              let (pref, suff) = wordsAt8 bytes off
              patch <- resolvePrefReloc pref suff
                (fromIntegral off) (fromIntegral target)
              Right (patchAt8 bytes off patch, kept)
            (RK_PCREL34, Nothing) ->
              Right (bytes, kept ++ [(off, kind, sym)])
            (RK_TOC16_HA, Nothing) -> Right (bytes, kept ++ [(off, kind, sym)])
            (RK_TOC16_LO_DS, Nothing) -> Right (bytes, kept ++ [(off, kind, sym)])
            (RK_TPREL16_HA, Nothing) -> Right (bytes, kept ++ [(off, kind, sym)])
            (RK_TPREL16_LO, Nothing) -> Right (bytes, kept ++ [(off, kind, sym)])
            (RK_GOT_TPREL16_DS, Nothing) ->
              Right (bytes, kept ++ [(off, kind, sym)])
            (_, Just _) -> Left "emitPpc64Obj: TOC symbol must be absolute"
        wordAt :: [Word8] -> Int -> Word32
        wordAt bs off =
          fromIntegral (bytesAt bs off 0)
            .|. (fromIntegral (bytesAt bs off 1) `shiftL` 8)
            .|. (fromIntegral (bytesAt bs off 2) `shiftL` 16)
            .|. (fromIntegral (bytesAt bs off 3) `shiftL` 24)
        -- | Prefix\/suffix template pair of an 8-byte PC-relative entry.
        wordsAt8 :: [Word8] -> Int -> (Word32, Word32)
        wordsAt8 bs off = (wordAt bs off, wordAt bs (off + 4))
        bytesAt :: [Word8] -> Int -> Int -> Word8
        bytesAt bs off k = case drop (off + k) bs of
          (b : _) -> b
          [] -> 0
        patchAt :: [Word8] -> Int -> [Word8] -> [Word8]
        patchAt bs off patch =
          take off bs ++ patch ++ drop (off + 4) bs
        -- | Patch an 8-byte PC-relative entry in place.
        patchAt8 :: [Word8] -> Int -> [Word8] -> [Word8]
        patchAt8 bs off patch =
          take off bs ++ patch ++ drop (off + 8) bs
    checkFullSym funcOffs sym =
      case (lookup sym funcOffs, lookup sym absSyms) of
        (Just _, _) -> Right ()
        (Nothing, Just _) -> Right ()
        (Nothing, Nothing) ->
          if any (== sym) extSyms
            then Right ()
            else Left ("emitPpc64Obj: undefined symbol " ++ sym)
    checkTocAbs funcOffs (_, kind, sym) = case kind of
      RK_REL24 -> Right ()
      RK_PCREL34 -> Right ()
      RK_TOC16_HA -> requireAbs sym
      RK_TOC16_LO_DS -> requireAbs sym
      RK_TPREL16_HA -> requireAbs sym
      RK_TPREL16_LO -> requireAbs sym
      RK_GOT_TPREL16_DS -> requireAbs sym
      where
        requireAbs s = case (lookup s funcOffs, lookup s absSyms) of
          (Just _, _) ->
            Left ("emitPpc64Obj: TOC symbol must be absolute: " ++ s)
          (Nothing, Just _) -> Right ()
          (Nothing, Nothing) ->
            Left ("emitPpc64Obj: undefined symbol " ++ s)
    checkExt e = do
      if any ((== e) . fst) funcs
        then Left ("emitPpc64Obj: external collides with function " ++ e)
        else Right ()
      if any ((== e) . fst) absSyms
        then Left ("emitPpc64Obj: external collides with absolute " ++ e)
        else Right ()
      if length (filter (== e) extSyms) /= 1
        then Left ("emitPpc64Obj: duplicate external " ++ e)
        else Right ()
    funcPos name exts = case [i | ((n, _, _), i) <- zip exts [0 :: Int ..], n == name] of
      (i : _) -> i
      [] -> 0
    absPos name syms = case [i | ((n, _), i) <- zip syms [0 :: Int ..], n == name] of
      (i : _) -> i
      [] -> 0
    extPos name syms = case [i | (n, i) <- zip syms [0 :: Int ..], n == name] of
      (i : _) -> Just i
      [] -> Nothing

-- | Byte offset of @.eh_frame@ inside a Full @.shstrtab@.
shNameEh :: B.ByteString -> Word32
shNameEh shstr = shNameOff shstr ".eh_frame"

-- | Full symbol table bytes: null, @.text@\/@.eh_frame@ section symbols,
-- @GLOBAL FUNC@ entries, @GLOBAL NOTYPE ABS@ entries, then @GLOBAL FUNC
-- UNDEF@ externals (See Note [PowerPC64 Full objects carry eh_frame]).
buildFullSymtab
  :: [(String, Word64, Word64)] -> [(String, Word64)] -> [String]
  -> B.ByteString -> Either String B.ByteString
buildFullSymtab funcSyms absSyms extSyms strtab = do
  funcEnts <- mapM funcEnt funcSyms
  absEnts <- mapM absEnt absSyms
  extEnts <- mapM extEnt extSyms
  Right (BL.toStrict (BB.toLazyByteString (mconcat
    ([ syment 0 0 0 0 0 0
     , syment 0 0 3 1 0 0
     , syment 0 0 3 3 0 0
     ] ++ funcEnts ++ absEnts ++ extEnts))))
  where
    funcEnt (name, value, size) = do
      off <- strOff strtab name
      Right (syment off 1 2 1 value size)
    absEnt (name, value) = do
      off <- strOff strtab name
      Right (syment off 1 0 0xFFF1 value 0)
    extEnt name = do
      off <- strOff strtab name
      Right (syment off 1 2 0 0 0)

-- | Verify a Full relocatable object
-- (See Note [PowerPC64 Full objects carry eh_frame]). Fails closed on
-- short files, bad magic\/class\/data\/type\/machine\/flags, missing
-- sections, bad section linkage, dangling names, out-of-range
-- relocations, unknown relocation types, dangling symbols, out-of-bounds
-- functions and malformed @.eh_frame@.
verifyPpc64ObjFull :: B.ByteString -> Either String PpcFullObject
verifyPpc64ObjFull bs = do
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
  if shnum /= 7
    then Left "ppc64-elf: bad shnum (want 7)"
    else Right ()
  if shstrndx /= 6
    then Left "ppc64-elf: bad shstrndx (want 6)"
    else Right ()
  if toInteger shoff64 > toInteger (maxBound :: Int)
    then Left "ppc64-elf: shoff overflow"
    else Right ()
  let shoff = fromIntegral shoff64 :: Int
  if shoff < 0 || shoff + 7 * 64 > B.length bs
    then Left "ppc64-elf: section headers outside file"
    else Right ()
  shdrs <- mapM (getShdr bs shoff) [0 .. 6]
  let shAt i = case drop i shdrs of
        (h : _) -> h
        [] -> Shdr 0 0 0 0 0 0 0
      textSh = shAt 1
      relaSh = shAt 2
      ehSh = shAt 3
      symSh = shAt 4
      strSh = shAt 5
  if shType textSh /= 1 || shType relaSh /= 4 || shType ehSh /= 1
    || shType symSh /= 2 || shType strSh /= 3
    then Left "ppc64-elf: bad section types"
    else Right ()
  if shLink relaSh /= 4 || shInfo relaSh /= 1
    then Left "ppc64-elf: bad .rela.text linkage"
    else Right ()
  if shLink symSh /= 5 || shInfo symSh /= 3
    then Left "ppc64-elf: bad .symtab linkage"
    else Right ()
  textName <- getName bs (shOff (shAt 6)) (fromIntegral (shName textSh))
  relaName <- getName bs (shOff (shAt 6)) (fromIntegral (shName relaSh))
  ehName <- getName bs (shOff (shAt 6)) (fromIntegral (shName ehSh))
  symName <- getName bs (shOff (shAt 6)) (fromIntegral (shName symSh))
  strName <- getName bs (shOff (shAt 6)) (fromIntegral (shName strSh))
  if textName /= ".text" || relaName /= ".rela.text" || ehName /= ".eh_frame"
    || symName /= ".symtab" || strName /= ".strtab"
    then Left "ppc64-elf: bad section names"
    else Right ()
  if shSize textSh == 0 || shSize textSh `mod` 4 /= 0
    then Left "ppc64-elf: bad .text size"
    else Right ()
  textBytes <- sliceBs (shOff textSh) (shSize textSh)
  ehBytes <- sliceBs (shOff ehSh) (shSize ehSh)
  if shSize relaSh `mod` 24 /= 0
    then Left "ppc64-elf: bad .rela.text size"
    else Right ()
  if shSize symSh `mod` 24 /= 0 || shSize symSh < 72
    then Left "ppc64-elf: bad .symtab size"
    else Right ()
  syms <- parseSyms (shOff symSh) (shSize symSh) (shOff strSh) (shSize strSh)
  relas <- parseRelas (shOff relaSh) (shSize relaSh) syms (shSize textSh)
  let funcDefs = [(n, v, s) | (_, n, v, s, t, x) <- syms, t == 2, x == 1]
      absVals = [(n, v) | (_, n, v, _, t, x) <- syms, t == 0, x == 0xFFF1]
      extVals = [(n, v) | (_, n, v, _, t, x) <- syms, t == 2, x == 0]
  mapM_ (checkFuncBounds (shSize textSh)) funcDefs
  verifyEhFrame ehBytes (shSize textSh)
    [(n, fromIntegral v, fromIntegral s) | (n, v, s) <- funcDefs]
  Right (PpcFullObject (B.unpack textBytes)
    ([(n, v) | (n, v, _) <- funcDefs] ++ absVals ++ extVals) relas
    (B.unpack ehBytes))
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
                  else if i == 2
                    then do
                      if bind /= 0 || typ /= 3 || shndx /= 3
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
                      if typ == 2 && shndx /= 1 && shndx /= 0
                        then Left "ppc64-elf: FUNC symbol outside .text"
                        else Right ()
                      if typ == 0 && shndx /= 0xFFF1
                        then Left "ppc64-elf: NOTYPE symbol not ABS"
                        else Right ()
                      if typ == 2 && shndx == 0 && (value /= 0 || size /= 0)
                        then Left "ppc64-elf: UNDEF symbol must be empty"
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
              kind <- classifyRela typ
              name <- case lookup symIdx symNames of
                Just n -> Right n
                Nothing -> Left "ppc64-elf: rela symbol out of range"
              go (i + 1) (PpcRela off kind name addend : acc)
    checkFuncBounds textSize (name, value, size) =
      if toInteger value + toInteger size > toInteger textSize
        then Left ("ppc64-elf: symbol outside .text: " ++ name)
        else Right ()
-- ---------------------------------------------------------------------------
-- Slice 5: Full5 objects with local entries, TLS relocations and FDE
-- CFI programs.
-- ---------------------------------------------------------------------------

-- Note [PowerPC64 Full5 objects carry localentry and CFI]:
-- A Full5 object has the same seven sections as a Full object, but the
-- symbol table carries per-function @st_other@ local entries
-- (See Note [PowerPC64 ELFv2 local entry points]) and the @.eh_frame@
-- section carries FDEs with DWARF CFA\/callee-save restore programs
-- (See Note [PowerPC64 FDE CFI programs]). The relocation table may
-- additionally hold @R_PPC64_TPREL16_LO@\/@R_PPC64_TPREL16_HA@ and
-- @R_PPC64_GOT_TPREL16_DS@ entries against absolute TLS symbols
-- (See Note [PowerPC64 TLS thread-pointer sequences]). Emitting a
-- Full5 object requires an exact-coverage local-entry table (every
-- defined function, each @0@ or @8@); verification additionally takes
-- the per-function frame-size table so the CFI programs can be checked
-- structurally. 'verifyPpc64ObjFull5' returns the verified object plus
-- the @(name, st_other)@ pairs for every non-section symbol.
-- (See Note [PowerPC64 FDE CFI programs].)
-- (See Note [PowerPC64 TLS thread-pointer simulation].)
--
-- Note [PowerPC64 FDE CFI programs]:
-- A Slice 5 FDE extends the Slice 3 layout with a CFI program after
-- the address range: @DW_CFA_def_cfa_offset F@ (@0x0e@ plus the ULEB
-- frame size, so @CFA = %r1 + F@), @DW_CFA_offset@ for @%r31@
-- (@0x9f@ plus @ULEB 1@: saved at @CFA-8@ with the CIE @-8@ data
-- alignment), @DW_CFA_offset_extended@ for @LR@ (@%r65@: @0x05 0x41@
-- plus @ULEB 2@: saved at @CFA-16@), then @DW_CFA_nop@ (@0x00@) padding
-- to a 4-byte boundary. For a 32-byte frame the program is
-- @0e 20 9f 01 05 41 02 00@ and the FDE is 32 bytes. 'verifyEhFrame5'
-- validates the program structurally: the first opcode must define
-- exactly the declared frame size, every offset rule must name @%r31@
-- or @LR@ with @1 <= u@ and @u*8 <= F@ (the save lies inside the
-- frame) with no duplicate register, and only @DW_CFA_nop@ may follow.
-- Truncated ULEBs, overflowing ULEBs, unexpected opcodes and trailing
-- non-@nop@ bytes fail closed. The Slice 5 check kernels save @LR@ at
-- @16(%r1)@ and @%r31@ at @24(%r1)@ of a 32-byte frame, so the program
-- describes the code truthfully; 'cfiDirectives5' emits the matching
-- assembler directives.
-- (See Note [PowerPC64 Full5 objects carry localentry and CFI].)

-- | Unsigned LEB128 encoding (at least one byte; total on @Word64@).
uleb128 :: Word64 -> [Word8]
uleb128 w
  | w < 128 = [fromIntegral w]
  | otherwise = fromIntegral ((w .&. 0x7F) .|. 0x80) : uleb128 (w `shiftR` 7)

-- | Decode one unsigned LEB128 value. Fails closed on truncation (a
-- dangling continuation bit) and on values that overflow 64 bits.
getULEB :: [Word8] -> Either String (Word64, [Word8])
getULEB = go 0 0
  where
    go :: Int -> Word64 -> [Word8] -> Either String (Word64, [Word8])
    go _ _ [] = Left "ppc64-eh: truncated ULEB"
    go shift acc (b : rest)
      | shift >= 64 = Left "ppc64-eh: ULEB overflow"
      | otherwise =
          let acc' = acc .|. (fromIntegral (b .&. 0x7F) `shiftL` shift)
          in if b .&. 0x80 == 0
            then Right (acc', rest)
            else go (shift + 7) acc' rest

-- | CFI program bytes for a frame of @size@ bytes
-- (See Note [PowerPC64 FDE CFI programs]).
cfiFor :: Int -> [Word8]
cfiFor size = body ++ replicate padLen 0x00
  where
    body = [0x0E] ++ uleb128 (fromIntegral size) ++ [0x9F, 0x01, 0x05, 0x41, 0x02]
    padLen = (4 - length body `mod` 4) `mod` 4

-- | @.eh_frame@ bytes for @extents@ with per-function frame sizes
-- @frames@: one CIE plus one CFI-carrying FDE per function
-- (See Note [PowerPC64 FDE CFI programs]). Fails closed when a
-- function lacks its frame size.
ehFrameFor5 :: [(String, Int, Int)] -> [(String, Int)] -> Either String [Word8]
ehFrameFor5 exts frames = do
  fdes <- go 16 exts
  Right (cie ++ fdes)
  where
    cie :: [Word8]
    cie = leW32 12 ++ [0, 0, 0, 0, 1, 0, 0x04, 0x78, 0x41, 0, 0, 0]
    go :: Int -> [(String, Int, Int)] -> Either String [Word8]
    go _ [] = Right []
    go off ((name, foff, fsize) : rest) = do
      f <- maybe (Left ("ppc64-eh: no frame size for " ++ name))
        Right (lookup name frames)
      if f <= 0 || f `mod` 4 /= 0
        then Left ("ppc64-eh: bad frame size for " ++ name)
        else Right ()
      let cfi = cfiFor f
          n = 20 + length cfi
          fde = leW32 (fromIntegral n)
            ++ leW32 (fromIntegral (off + 4))
            ++ leW64 (fromIntegral foff)
            ++ leW64 (fromIntegral fsize)
            ++ cfi
      more <- go (off + 4 + n) rest
      Right (fde ++ more)

-- | Assembly CFI directives for framed kernels: @%r1@ is the CFA at
-- the frame size, @%r31@ is saved at @24(%r1)@ and @LR@ (DWARF
-- register 65) at @16(%r1)@
-- (See Note [PowerPC64 FDE CFI programs]).
cfiDirectives5 :: [(String, Int)] -> [String]
cfiDirectives5 frames = concatMap one frames
  where
    one :: (String, Int) -> [String]
    one (name, size) =
      [ ".cfi_startproc  # " ++ name
      , ".cfi_def_cfa 1, " ++ show size
      , ".cfi_offset 31, 24"
      , ".cfi_offset 65, 16"
      , ".cfi_endproc"
      ]

-- | Verify @.eh_frame@ bytes with FDE CFI programs against @.text@
-- size, function extents and frame sizes
-- (See Note [PowerPC64 FDE CFI programs]). Fails closed on truncation,
-- bad CIE records, dangling CIE pointers, misaligned or out-of-range
-- FDEs, coverage mismatches, trailing bytes and malformed CFI programs.
verifyEhFrame5 :: B.ByteString -> Int -> [(String, Int, Int)] -> [(String, Int)]
  -> Either String ()
verifyEhFrame5 eh textSize exts frames = do
  if B.length eh < 16
    then Left "ppc64-eh: truncated CIE"
    else Right ()
  cieLen <- getU32 eh 0
  if cieLen /= 12
    then Left "ppc64-eh: bad CIE length"
    else Right ()
  cieId <- getU32 eh 4
  if cieId /= 0
    then Left "ppc64-eh: bad CIE id"
    else Right ()
  if B.index eh 8 /= 1
    then Left "ppc64-eh: bad CIE version"
    else Right ()
  go 16 exts
  where
    go :: Int -> [(String, Int, Int)] -> Either String ()
    go off remaining = case remaining of
      [] ->
        if off == B.length eh
          then Right ()
          else Left "ppc64-eh: trailing bytes"
      ((name, foff, fsize) : rest) -> do
        if off + 28 > B.length eh
          then Left "ppc64-eh: truncated FDE"
          else Right ()
        flen <- getU32 eh off
        if flen < 28 || flen `mod` 4 /= 0
          then Left "ppc64-eh: bad FDE length"
          else Right ()
        let n = fromIntegral flen :: Int
        if off + 4 + n > B.length eh
          then Left "ppc64-eh: truncated FDE"
          else Right ()
        ptr <- getU32 eh (off + 4)
        if ptr /= fromIntegral (off + 4)
          then Left "ppc64-eh: bad FDE CIE pointer"
          else Right ()
        loc <- getU64 eh (off + 8)
        rng <- getU64 eh (off + 16)
        if toInteger loc + toInteger rng > toInteger textSize
          then Left ("ppc64-eh: FDE outside .text: " ++ name)
          else Right ()
        if loc /= fromIntegral foff || rng /= fromIntegral fsize
          then Left ("ppc64-eh: FDE does not cover " ++ name)
          else Right ()
        if rng == 0 || loc `mod` 4 /= 0 || rng `mod` 4 /= 0
          then Left ("ppc64-eh: misaligned FDE: " ++ name)
          else Right ()
        f <- maybe (Left ("ppc64-eh: no frame size for " ++ name))
          Right (lookup name frames)
        checkCfi name f
          (B.unpack (B.take (n - 20) (B.drop (off + 24) eh)))
        go (off + 4 + n) rest
    -- | Structural CFI check: @def_cfa_offset F@, offset rules for
    -- @%r31@\/@LR@ inside the frame, then only @nop@ padding.
    checkCfi :: String -> Int -> [Word8] -> Either String ()
    checkCfi name f bytes = case bytes of
      (0x0E : rest) -> do
        (v, after) <- getULEB rest
        if v /= fromIntegral f
          then Left ("ppc64-eh: CFA offset does not match frame: " ++ name)
          else Right ()
        offsets after []
      _ -> Left ("ppc64-eh: CFI must open with def_cfa_offset: " ++ name)
      where
        offsets :: [Word8] -> [Int] -> Either String ()
        offsets [] _ = Right ()
        offsets (0x00 : rest) seen = offsets rest seen
        offsets (op : rest) seen
          | op >= 0x80 && op <= 0xBF = do
              (u, after) <- getULEB rest
              let reg = fromIntegral (op - 0x80) :: Int
              if reg /= 31
                then Left ("ppc64-eh: unexpected CFI register: " ++ name)
                else Right ()
              if u == 0 || toInteger u * 8 > toInteger f
                then Left ("ppc64-eh: CFI offset outside frame: " ++ name)
                else Right ()
              if reg `elem` seen
                then Left ("ppc64-eh: duplicate CFI register: " ++ name)
                else Right ()
              offsets after (reg : seen)
        offsets (0x05 : rest) seen = do
          (regW, afterReg) <- getULEB rest
          (u, after) <- getULEB afterReg
          let reg = fromIntegral regW :: Int
          if reg /= 65
            then Left ("ppc64-eh: unexpected CFI register: " ++ name)
            else Right ()
          if u == 0 || toInteger u * 8 > toInteger f
            then Left ("ppc64-eh: CFI offset outside frame: " ++ name)
            else Right ()
          if reg `elem` seen
            then Left ("ppc64-eh: duplicate CFI register: " ++ name)
            else Right ()
          offsets after (reg : seen)
        offsets _ _ = Left ("ppc64-eh: unsupported CFI opcode: " ++ name)

-- | One @Elf64_Sym@ with an explicit @st_other@ byte (all little-endian).
symentOther :: Word32 -> Word8 -> Word8 -> Word8 -> Word16 -> Word64 -> Word64
  -> BB.Builder
symentOther name bind typ other shndx value size = mconcat
  [ w32 name, w8 (bind `shiftL` 4 .|. typ), w8 other, w16 shndx
  , w64 value, w64 size
  ]
  where
    w8 :: Word8 -> BB.Builder
    w8 = BB.word8

-- | Full5 symbol table bytes: null, @.text@\/@.eh_frame@ section symbols,
-- @GLOBAL FUNC@ entries with local-entry @st_other@, @GLOBAL NOTYPE ABS@
-- entries, then @GLOBAL FUNC UNDEF@ externals
-- (See Note [PowerPC64 Full5 objects carry localentry and CFI]).
buildFullSymtab5
  :: [(String, Word64, Word64)] -> [(String, Word64)] -> [String]
  -> [(String, Int)] -> B.ByteString -> Either String B.ByteString
buildFullSymtab5 funcSyms absSyms extSyms localEntries strtab = do
  funcEnts <- mapM funcEnt funcSyms
  absEnts <- mapM absEnt absSyms
  extEnts <- mapM extEnt extSyms
  Right (BL.toStrict (BB.toLazyByteString (mconcat
    ([ symentOther 0 0 0 0 0 0 0
     , symentOther 0 0 3 0 1 0 0
     , symentOther 0 0 3 0 3 0 0
     ] ++ funcEnts ++ absEnts ++ extEnts))))
  where
    funcEnt (name, value, size) = do
      off <- strOff strtab name
      entry <- maybe (Left ("ppc64-elf: localentry missing for " ++ name))
        Right (lookup name localEntries)
      other <- maybe (Left ("ppc64-elf: bad localentry for " ++ name))
        Right (localEntryStOther entry)
      Right (symentOther off 1 2 other 1 value size)
    absEnt (name, value) = do
      off <- strOff strtab name
      Right (symentOther off 1 0 0 0xFFF1 value 0)
    extEnt name = do
      off <- strOff strtab name
      Right (symentOther off 1 2 0 0 0 0)

-- | Emit a Full5 relocatable object with local entries
-- (See Note [PowerPC64 Full5 objects carry localentry and CFI]).
-- @localEntries@ maps every defined function to @0@ or @8@. @TOC16@
-- relocations must reference @absSyms@ slot addresses, @TPREL16@ and
-- @GOT_TPREL16@ relocations must reference absolute TLS symbols, and
-- intra-function branches resolve statically. No timestamps: output is
-- a pure function of the inputs.
emitPpc64ObjFull5
  :: [(String, [PpcInstr])]
  -> [(String, Word64)]
  -> [String]
  -> [(String, Int)]
  -> Either String B.ByteString
emitPpc64ObjFull5 funcs absSyms extSyms localEntries = do
  (text, funcExts, branchRelas) <- assembleText funcs
  let textLen = length text
      funcOffs = [(n, off) | (n, off, _) <- funcExts]
  checkLocalEntries funcExts localEntries
  (textBytes, keptRelas) <- linkLocalFull5 funcExts text branchRelas
  mapM_ (checkFullSym funcOffs) [s | (_, _, s) <- keptRelas]
  mapM_ (checkTlsAbs funcOffs) keptRelas
  mapM_ checkExt extSyms
  let allRelas = [(off, kind, sym, 0) | (off, kind, sym) <- keptRelas]
      funcSyms = [(n, fromIntegral off :: Word64, fromIntegral size :: Word64)
                 | (n, off, size) <- funcExts]
      strtab = buildStrtab
        (map (\(n, _, _) -> n) funcSyms ++ map fst absSyms ++ extSyms)
      shstrtab = buildFullShstrtab
  ehBytes <- either Left (Right . B.pack) (ehFrameFor5 funcExts (frameTable localEntries))
  let nSyms = 3 + length funcSyms + length absSyms + length extSyms
      symSize = nSyms * 24
      relaSize = length allRelas * 24
      offText = 64
      offRela = alignUp (offText + textLen) 8
      offEh = alignUp (offRela + relaSize) 8
      offSym = alignUp (offEh + B.length ehBytes) 8
      offStr = offSym + symSize
      offShstr = offStr + B.length strtab
      offShdr = alignUp (offShstr + B.length shstrtab) 8
      symIdx name =
        case (lookup name funcOffs, lookup name absSyms) of
          (Just _, _) -> Just (3 + funcPos name funcExts)
          (Nothing, Just _) ->
            Just (3 + length funcSyms + absPos name absSyms)
          (Nothing, Nothing) ->
            case extPos name extSyms of
              Just k -> Just (3 + length funcSyms + length absSyms + k)
              Nothing -> Nothing
  symTab <- buildFullSymtab5 funcSyms absSyms extSyms localEntries strtab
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
        , w16 7 -- e_shnum
        , w16 6 -- e_shstrndx
        ]
      padTo n bs = bs `B.append` B.replicate (n - B.length bs) 0
      body0 = BL.toStrict (BB.toLazyByteString hdr)
      body1 = padTo offText body0 `B.append` B.pack textBytes
      body2 = padTo offRela body1 `B.append` relaBytes
      body3 = padTo offEh body2 `B.append` ehBytes
      body4 = padTo offSym body3 `B.append` symTab
      body5 = padTo offStr body4 `B.append` strtab
      body6 = padTo offShstr body5 `B.append` shstrtab
      body7 = padTo offShdr body6
      shdr = mconcat
        [ shent 0 0 0 0 0 0 0 0 0 0
        , shent (shNameText shstrtab) 1 6 0 (fromIntegral offText)
            (fromIntegral textLen) 0 0 4 0
        , shent (shNameRela shstrtab) 4 0x40 0 (fromIntegral offRela)
            (fromIntegral relaSize) 4 1 8 24
        , shent (shNameEh shstrtab) 1 0 0 (fromIntegral offEh)
            (fromIntegral (B.length ehBytes)) 0 0 8 0
        , shent (shNameSym shstrtab) 2 0 0 (fromIntegral offSym)
            (fromIntegral symSize) 5 3 8 24
        , shent (shNameStr shstrtab) 3 0 0 (fromIntegral offStr)
            (fromIntegral (B.length strtab)) 0 0 1 0
        , shent (shNameShstr shstrtab) 3 0 0 (fromIntegral offShstr)
            (fromIntegral (B.length shstrtab)) 0 0 1 0
        ]
  if B.length body7 /= offShdr
    then Left "emitPpc64Obj: layout size mismatch"
    else Right ()
  Right (body7 `B.append` BL.toStrict (BB.toLazyByteString shdr))
  where
    -- | Every defined function maps to frame 32 (the Slice 5 kernel
    -- frame); the local-entry table drives coverage.
    frameTable :: [(String, Int)] -> [(String, Int)]
    frameTable les = [(n, 32) | (n, _) <- les]
    -- | Exact-coverage local-entry table: every defined function exactly
    -- once, each entry @0@ or @8@
    -- (See Note [PowerPC64 ELFv2 local entry points]).
    checkLocalEntries :: [(String, Int, Int)] -> [(String, Int)]
      -> Either String ()
    checkLocalEntries funcExts les = do
      let names = [n | (n, _, _) <- funcExts]
          given = [n | (n, _) <- les]
      if any (\n -> length (filter (== n) given) /= 1) names
        then Left "emitPpc64Obj: localentry entries must cover every function exactly once"
        else Right ()
      mapM_ checkEntry les
      where
        checkEntry (n, v) = do
          if any (\(m, _, _) -> m == n) funcExts
            then Right ()
            else Left ("emitPpc64Obj: localentry for unknown function " ++ n)
          if v == 0 || v == 8
            then Right ()
            else Left ("emitPpc64Obj: bad localentry value for " ++ n)
    -- | Patch intra-function @REL24@ branches; keep cross-function
    -- branches and every @TOC16@\/@TPREL16@\/@GOT_TPREL16@ relocation
    -- (slot addresses live in @absSyms@, never in labels).
    linkLocalFull5 :: [(String, Int, Int)] -> [Word8]
      -> [(String, Int, PRelocKind, String)]
      -> Either String ([Word8], [(Int, PRelocKind, String)])
    linkLocalFull5 exts textBytes relas = foldl step (Right (textBytes, [])) relas
      where
        offs = [(n, off) | (n, off, _) <- exts]
        labelsOf fname =
          case (lookup fname funcs, lookup fname offs) of
            (Just is, Just base) -> [(l, base + off) | (l, off) <- collectLabels is]
            (Just _, Nothing) -> []
            (Nothing, _) -> []
        step acc (fname, off, kind, sym) = do
          (bytes, kept) <- acc
          case (kind, lookup sym (labelsOf fname)) of
            (RK_REL24, Just target) -> do
              let tmpl = wordAt bytes off
              patch <- resolveReloc kind tmpl
                (fromIntegral off) (fromIntegral target)
              Right (patchAt bytes off patch, kept)
            (RK_REL24, Nothing) -> Right (bytes, kept ++ [(off, kind, sym)])
            (RK_PCREL34, Just target) -> do
              let (pref, suff) = wordsAt8 bytes off
              patch <- resolvePrefReloc pref suff
                (fromIntegral off) (fromIntegral target)
              Right (patchAt8 bytes off patch, kept)
            (RK_PCREL34, Nothing) ->
              Right (bytes, kept ++ [(off, kind, sym)])
            (RK_TOC16_HA, Nothing) -> Right (bytes, kept ++ [(off, kind, sym)])
            (RK_TOC16_LO_DS, Nothing) -> Right (bytes, kept ++ [(off, kind, sym)])
            (RK_TPREL16_HA, Nothing) -> Right (bytes, kept ++ [(off, kind, sym)])
            (RK_TPREL16_LO, Nothing) -> Right (bytes, kept ++ [(off, kind, sym)])
            (RK_GOT_TPREL16_DS, Nothing) ->
              Right (bytes, kept ++ [(off, kind, sym)])
            (RK_TPREL16_HA, Just _) ->
              Left "emitPpc64Obj: TLS symbol must be absolute"
            (RK_TPREL16_LO, Just _) ->
              Left "emitPpc64Obj: TLS symbol must be absolute"
            (RK_GOT_TPREL16_DS, Just _) ->
              Left "emitPpc64Obj: TLS symbol must be absolute"
            (_, Just _) -> Left "emitPpc64Obj: TOC symbol must be absolute"
        wordAt :: [Word8] -> Int -> Word32
        wordAt bs off =
          fromIntegral (bytesAt bs off 0)
            .|. (fromIntegral (bytesAt bs off 1) `shiftL` 8)
            .|. (fromIntegral (bytesAt bs off 2) `shiftL` 16)
            .|. (fromIntegral (bytesAt bs off 3) `shiftL` 24)
        -- | Prefix\/suffix template pair of an 8-byte PC-relative entry.
        wordsAt8 :: [Word8] -> Int -> (Word32, Word32)
        wordsAt8 bs off = (wordAt bs off, wordAt bs (off + 4))
        bytesAt :: [Word8] -> Int -> Int -> Word8
        bytesAt bs off k = case drop (off + k) bs of
          (b : _) -> b
          [] -> 0
        patchAt :: [Word8] -> Int -> [Word8] -> [Word8]
        patchAt bs off patch =
          take off bs ++ patch ++ drop (off + 4) bs
        -- | Patch an 8-byte PC-relative entry in place.
        patchAt8 :: [Word8] -> Int -> [Word8] -> [Word8]
        patchAt8 bs off patch =
          take off bs ++ patch ++ drop (off + 8) bs
    checkFullSym funcOffs sym =
      case (lookup sym funcOffs, lookup sym absSyms) of
        (Just _, _) -> Right ()
        (Nothing, Just _) -> Right ()
        (Nothing, Nothing) ->
          if any (== sym) extSyms
            then Right ()
            else Left ("emitPpc64Obj: undefined symbol " ++ sym)
    checkTlsAbs funcOffs (_, kind, sym) = case kind of
      RK_REL24 -> Right ()
      RK_PCREL34 -> Right ()
      RK_TOC16_HA -> requireAbs sym
      RK_TOC16_LO_DS -> requireAbs sym
      RK_TPREL16_HA -> requireTlsAbs sym
      RK_TPREL16_LO -> requireTlsAbs sym
      RK_GOT_TPREL16_DS -> requireTlsAbs sym
      where
        requireAbs s = case (lookup s funcOffs, lookup s absSyms) of
          (Just _, _) ->
            Left ("emitPpc64Obj: TOC symbol must be absolute: " ++ s)
          (Nothing, Just _) -> Right ()
          (Nothing, Nothing) ->
            Left ("emitPpc64Obj: undefined symbol " ++ s)
        requireTlsAbs s = case (lookup s funcOffs, lookup s absSyms) of
          (Just _, _) ->
            Left ("emitPpc64Obj: TLS symbol must be absolute: " ++ s)
          (Nothing, Just _) -> Right ()
          (Nothing, Nothing) ->
            Left ("emitPpc64Obj: undefined symbol " ++ s)
    checkExt e = do
      if any ((== e) . fst) funcs
        then Left ("emitPpc64Obj: external collides with function " ++ e)
        else Right ()
      if any ((== e) . fst) absSyms
        then Left ("emitPpc64Obj: external collides with absolute " ++ e)
        else Right ()
      if length (filter (== e) extSyms) /= 1
        then Left ("emitPpc64Obj: duplicate external " ++ e)
        else Right ()
    funcPos name exts = case [i | ((n, _, _), i) <- zip exts [0 :: Int ..], n == name] of
      (i : _) -> i
      [] -> 0
    absPos name syms = case [i | ((n, _), i) <- zip syms [0 :: Int ..], n == name] of
      (i : _) -> i
      [] -> 0
    extPos name syms = case [i | (n, i) <- zip syms [0 :: Int ..], n == name] of
      (i : _) -> Just i
      [] -> Nothing

-- | Verify a Full5 relocatable object: the Full checks plus
-- per-function @st_other@ local entries and structural FDE CFI
-- programs (See Note [PowerPC64 Full5 objects carry localentry and
-- CFI]). Returns the verified object plus the @(name, st_other)@ pairs
-- for every non-section symbol. Fails closed on short files, bad
-- magic\/class\/data\/type\/machine\/flags, missing sections, bad
-- section linkage, dangling names, out-of-range relocations, unknown
-- relocation types, dangling symbols, out-of-bounds functions,
-- non-absolute TLS symbols, reserved local-entry values and malformed
-- @.eh_frame@ CFI programs.
verifyPpc64ObjFull5 :: B.ByteString -> [(String, Int)]
  -> Either String (PpcFullObject, [(String, Word8)])
verifyPpc64ObjFull5 bs frames = do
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
  if shnum /= 7
    then Left "ppc64-elf: bad shnum (want 7)"
    else Right ()
  if shstrndx /= 6
    then Left "ppc64-elf: bad shstrndx (want 6)"
    else Right ()
  if toInteger shoff64 > toInteger (maxBound :: Int)
    then Left "ppc64-elf: shoff overflow"
    else Right ()
  let shoff = fromIntegral shoff64 :: Int
  if shoff < 0 || shoff + 7 * 64 > B.length bs
    then Left "ppc64-elf: section headers outside file"
    else Right ()
  shdrs <- mapM (getShdr bs shoff) [0 .. 6]
  let shAt i = case drop i shdrs of
        (h : _) -> h
        [] -> Shdr 0 0 0 0 0 0 0
      textSh = shAt 1
      relaSh = shAt 2
      ehSh = shAt 3
      symSh = shAt 4
      strSh = shAt 5
  if shType textSh /= 1 || shType relaSh /= 4 || shType ehSh /= 1
    || shType symSh /= 2 || shType strSh /= 3
    then Left "ppc64-elf: bad section types"
    else Right ()
  if shLink relaSh /= 4 || shInfo relaSh /= 1
    then Left "ppc64-elf: bad .rela.text linkage"
    else Right ()
  if shLink symSh /= 5 || shInfo symSh /= 3
    then Left "ppc64-elf: bad .symtab linkage"
    else Right ()
  textName <- getName bs (shOff (shAt 6)) (fromIntegral (shName textSh))
  relaName <- getName bs (shOff (shAt 6)) (fromIntegral (shName relaSh))
  ehName <- getName bs (shOff (shAt 6)) (fromIntegral (shName ehSh))
  symName <- getName bs (shOff (shAt 6)) (fromIntegral (shName symSh))
  strName <- getName bs (shOff (shAt 6)) (fromIntegral (shName strSh))
  if textName /= ".text" || relaName /= ".rela.text" || ehName /= ".eh_frame"
    || symName /= ".symtab" || strName /= ".strtab"
    then Left "ppc64-elf: bad section names"
    else Right ()
  if shSize textSh == 0 || shSize textSh `mod` 4 /= 0
    then Left "ppc64-elf: bad .text size"
    else Right ()
  textBytes <- sliceBs (shOff textSh) (shSize textSh)
  ehBytes <- sliceBs (shOff ehSh) (shSize ehSh)
  if shSize relaSh `mod` 24 /= 0
    then Left "ppc64-elf: bad .rela.text size"
    else Right ()
  if shSize symSh `mod` 24 /= 0 || shSize symSh < 72
    then Left "ppc64-elf: bad .symtab size"
    else Right ()
  syms <- parseSyms (shOff symSh) (shSize symSh) (shOff strSh) (shSize strSh)
  relas <- parseRelas (shOff relaSh) (shSize relaSh) syms (shSize textSh)
  let funcDefs = [(n, v, s, o) | (_, n, v, s, t, x, o) <- syms, t == 2, x == 1]
      absVals = [(n, v) | (_, n, v, _, t, x, _) <- syms, t == 0, x == 0xFFF1]
      extVals = [(n, v) | (_, n, v, _, t, x, _) <- syms, t == 2, x == 0]
  mapM_ (checkFuncBounds (shSize textSh)) funcDefs
  mapM_ checkLocalEntry funcDefs
  verifyEhFrame5 ehBytes (shSize textSh)
    [(n, fromIntegral v, fromIntegral s) | (n, v, s, _) <- funcDefs] frames
  Right (PpcFullObject (B.unpack textBytes)
    ([(n, v) | (n, v, _, _) <- funcDefs] ++ absVals ++ extVals) relas
    (B.unpack ehBytes)
    , [(n, o) | (_, n, _, _, _, _, o) <- syms])
  where
    sliceBs off size = do
      if off < 0 || size < 0 || off + size > B.length bs
        then Left "ppc64-elf: section outside file"
        else Right (B.take size (B.drop off bs))
    -- | Parsed symbol: @(index, name, value, size, type, section, other)@.
    parseSyms symOff symSize strTabOff strTabSize = go 0 []
      where
        nSyms = symSize `div` 24
        go i acc
          | i >= nSyms = Right (reverse acc)
          | otherwise = do
              let base = symOff + i * 24
              nameOff <- getU32 bs base
              info <- byteAt (base + 4)
              other <- byteAt (base + 5)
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
                  else if i == 2
                    then do
                      if bind /= 0 || typ /= 3 || shndx /= 3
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
                      if typ == 2 && shndx /= 1 && shndx /= 0
                        then Left "ppc64-elf: FUNC symbol outside .text"
                        else Right ()
                      if typ == 0 && shndx /= 0xFFF1
                        then Left "ppc64-elf: NOTYPE symbol not ABS"
                        else Right ()
                      if typ == 2 && shndx == 0 && (value /= 0 || size /= 0)
                        then Left "ppc64-elf: UNDEF symbol must be empty"
                        else Right ()
                      if typ == 2 && shndx == 0 && other /= 0
                        then Left "ppc64-elf: UNDEF symbol with local entry"
                        else Right ()
                      if typ == 0 && other /= 0
                        then Left "ppc64-elf: ABS symbol with local entry"
                        else Right ()
                      if any (\(j, n, _, _, _, _, _) -> j /= i && n == name) acc
                        then Left "ppc64-elf: duplicate symbol"
                        else Right ()
                      go (i + 1) ((i, name, value, size, typ, shndx, other) : acc)
        byteAt p
          | p < 0 || p >= B.length bs = Left "ppc64-elf: out of bounds (u8)"
          | otherwise = Right (B.index bs p)
    parseRelas relaOff relaSize syms textSize = go 0 []
      where
        nRelas = relaSize `div` 24
        symNames = [(j, n) | (j, n, _, _, _, _, _) <- syms]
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
              kind <- classifyRela typ
              name <- case lookup symIdx symNames of
                Just n -> Right n
                Nothing -> Left "ppc64-elf: rela symbol out of range"
              go (i + 1) (PpcRela off kind name addend : acc)
    checkFuncBounds textSize (name, value, size, _) =
      if toInteger value + toInteger size > toInteger textSize
        then Left ("ppc64-elf: symbol outside .text: " ++ name)
        else Right ()
    -- | Defined functions must carry a decodable (non-reserved)
    -- local-entry @st_other@
    -- (See Note [PowerPC64 ELFv2 local entry points]).
    checkLocalEntry (name, _, _, other) =
      case stOtherLocalEntry other of
        Just _ -> Right ()
        Nothing -> Left ("ppc64-elf: reserved local-entry value: " ++ name)

-- ---------------------------------------------------------------------------
-- Slice 6: relocation-section validation for the multi-object link step.
-- ---------------------------------------------------------------------------

-- | Validate a relocation list against a @.text@ image length, as the
-- multi-object link step does before resolving entries: every offset
-- must be 4-aligned and its patched width (4 bytes, or 8 for a
-- @RK_PCREL34@ prefixed pair) must lie inside @.text@; every symbol must
-- be non-empty. Corrupt relocation sections fail closed here instead of
-- silently linking (See Note [PowerPC64 TOC-to-PCREL relaxation]).
verifyPpc64Relas :: Int -> [(Int, PRelocKind, String, Word64)]
  -> Either String ()
verifyPpc64Relas textLen relas = mapM_ check relas
  where
    check :: (Int, PRelocKind, String, Word64) -> Either String ()
    check (off, kind, sym, _) = do
      if null sym
        then Left "ppc64-elf: rela with empty symbol"
        else Right ()
      if off `mod` 4 /= 0
        then Left "ppc64-elf: rela offset misaligned"
        else Right ()
      let width = case kind of
            RK_REL24 -> 4
            RK_TOC16_HA -> 4
            RK_TOC16_LO_DS -> 4
            RK_PCREL34 -> 8
            RK_TPREL16_HA -> 4
            RK_TPREL16_LO -> 4
            RK_GOT_TPREL16_DS -> 4
      if off < 0 || off + width > textLen
        then Left "ppc64-elf: rela offset out of .text"
        else Right ()
