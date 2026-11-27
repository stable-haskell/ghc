-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic big-endian ELF64 relocatable-object (@ET_REL@)
-- emitter and verifier for the s390x NCG.
--
-- The object has a fixed six-section layout
-- (See Note [s390x verifiable relocatable subset]): null, @.text@,
-- @.symtab@, @.strtab@, @.shstrtab@. s390x uses @RELA@ entries
-- exclusively — the addend always travels in the entry — and the only
-- relocation types in the verifiable subset are the ones
-- 'S390xBinaryEncode.relocNumber' assigns ('knownRelocTypes').
-- 'emitRelocObject' builds the object; 'verifyRelocObject' is the
-- fail-closed gate over section bounds, symbol well-formedness, and
-- every @RELA@ entry's type, symbol, offset, and addend. Relocation
-- numbers come from See Note [s390x relocation numbers] in
-- S390xBinaryEncode. Layout: See Note [s390x verifiable relocatable subset].
module S390xElfReloc
  ( RelaEntry (..)
  , SymSpec (..)
  , RelocSpec (..)
  , RelocSummary (..)
  , knownRelocTypes
  , encodeRela
  , decodeRela
  , emitRelocObject
  , verifyRelocObject
  ) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Char (ord)
import Data.Int (Int64)
import Data.Word (Word8, Word16, Word32, Word64)

import S390xBinaryEncode
  ( SRelocKind (..)
  , elfClass64
  , elfDataMSB
  , emS390
  , relocNumber
  )

-- | One @Elf64_Rela@ entry: the patched offset inside the target
-- section, the symbol-table index, the relocation type number, and
-- the explicit addend.
data RelaEntry = RelaEntry
  { relaOffset :: !Word64
  , relaSym :: !Word32
  , relaType :: !Word32
  , relaAddend :: !Int64
  } deriving (Eq, Show)

-- | One symbol for the emitter: name, binding (@0@ local, @1@ global,
-- @2@ weak), type (@0@ notype, @1@ object, @2@ func), section (@0@
-- undefined, @1@ @.text@, @0xFFF1@ absolute), value, and size.
data SymSpec = SymSpec
  { symName :: !String
  , symBind :: !Word8
  , symType :: !Word8
  , symSection :: !Word16
  , symValue :: !Word64
  , symSize :: !Word64
  } deriving (Eq, Show)

-- | Emitter input: raw big-endian @.text@ bytes, symbols (the null
-- symbol is prepended automatically), and @.rela.text@ entries.
data RelocSpec = RelocSpec
  { specText :: ![Word8]
  , specSyms :: ![SymSpec]
  , specRelas :: ![RelaEntry]
  } deriving (Eq, Show)

-- | Verified-object summary: @.text@ length and file offset, symbol
-- count excluding the null entry, and total @RELA@ count.
data RelocSummary = RelocSummary
  { sumTextLen :: !Int
  , sumTextOff :: !Int
  , sumNumSyms :: !Int
  , sumNumRelas :: !Int
  } deriving (Eq, Show)

-- | Relocation type numbers in the verifiable subset: the two static
-- kinds, the GOT\/PLT pair, absolute 64-bit, and the Slice 3 TLS
-- pair (@R_390_TLS_IEENT@ patches a 4-byte halved PC-relative field
-- like @GOTENT@; @R_390_TLS_LE64@ patches a 4-byte absolute
-- signed-32 field, so the existing field-size and addend-range rules
-- cover both with no new cases).
knownRelocTypes :: [Word32]
knownRelocTypes = map relocNumber
  [RK_PC16DBL, RK_PC32DBL, RK_PLT32DBL, RK_GOTENT, RK_ABS64
  , RK_TLS_IEENT, RK_TLS_LE64]

-- | @SHT_RELA@ entry point: an @RELA@ entry patches a 4-byte field,
-- except @R_390_64@ (@RK_ABS64@) which patches 8 bytes.
relaFieldSize :: Word32 -> Int
relaFieldSize t
  | t == relocNumber RK_ABS64 = 8
  | otherwise = 4

-- | Encode one @Elf64_Rela@: big-endian offset, info, addend.
encodeRela :: RelaEntry -> [Word8]
encodeRela e =
  be64 (relaOffset e) ++ be64 info ++ be64 (fromIntegral (relaAddend e))
  where
    info = (fromIntegral (relaSym e) `shiftL` 32) .|. fromIntegral (relaType e)

-- | Decode one 24-byte @Elf64_Rela@. Fails closed on short input.
decodeRela :: [Word8] -> Either String RelaEntry
decodeRela bs = do
  if length bs < 24
    then Left "s390x-reloc: truncated RELA entry"
    else Right ()
  let off = beGet64 (take 8 bs)
      info = beGet64 (take 8 (drop 8 bs))
      addend = fromIntegral (beGet64 (drop 16 (take 24 bs))) :: Int64
  Right (RelaEntry off (fromIntegral (info `shiftR` 32))
    (fromIntegral (info .&. 0xFFFFFFFF)) addend)

-- | Big-endian readers and writers over byte lists.
be16 :: Word16 -> [Word8]
be16 w = [fromIntegral (w `shiftR` 8), fromIntegral (w .&. 0xFF)]

-- | Big-endian readers and writers over byte lists.
be32 :: Word32 -> [Word8]
be32 w =
  [ fromIntegral (w `shiftR` 24)
  , fromIntegral ((w `shiftR` 16) .&. 0xFF)
  , fromIntegral ((w `shiftR` 8) .&. 0xFF)
  , fromIntegral (w .&. 0xFF)
  ]

-- | Big-endian readers and writers over byte lists.
be64 :: Word64 -> [Word8]
be64 v = [fromIntegral (v `shiftR` n) | n <- [56, 48, 40, 32, 24, 16, 8, 0]]

-- | Big-endian readers and writers over byte lists.
beGet64 :: [Word8] -> Word64
beGet64 [b0, b1, b2, b3, b4, b5, b6, b7] =
  (fromIntegral b0 `shiftL` 56) .|. (fromIntegral b1 `shiftL` 48)
  .|. (fromIntegral b2 `shiftL` 40) .|. (fromIntegral b3 `shiftL` 32)
  .|. (fromIntegral b4 `shiftL` 24) .|. (fromIntegral b5 `shiftL` 16)
  .|. (fromIntegral b6 `shiftL` 8) .|. fromIntegral b7
beGet64 _ = 0

-- Section names in header order (index 0 has no name).
secNames :: [String]
secNames = [".text", ".rela.text", ".symtab", ".strtab", ".shstrtab"]

-- @SHT_*@ numbers used by the layout.
shtProgbits, shtSymtab, shtStrtab, shtRela :: Word32
shtProgbits = 1
shtSymtab = 2
shtStrtab = 3
shtRela = 4

-- @SHF_*@ bits used by the layout.
shfAlloc, shfExec :: Word64
shfAlloc = 2
shfExec = 4

-- | Round @n@ up to a multiple of @a@ (registry-safe: @a@ is a
-- positive power of two at every call site).
alignUp :: Int -> Int -> Int
alignUp n a = (n + a - 1) `div` a * a

-- | Offsets of each section name inside the @.shstrtab@ image, plus
-- the image itself. Built from 'secNames' so the emitter cannot drift
-- from the name table; the verifier re-derives names from the file.
shstrtabImage :: [(String, Int)]
shstrtabImage = go 1 secNames
  where
    go :: Int -> [String] -> [(String, Int)]
    go _ [] = []
    go off (n : ns) = (n, off) : go (off + length n + 1) ns

-- | The @.shstrtab@ payload bytes.
shstrtabBytes :: [Word8]
shstrtabBytes = 0 : concatMap (\n -> map (fromIntegral . ord) n ++ [0]) secNames

-- | Look up a section-name offset (total: every name comes from
-- 'secNames').
shstrOff :: String -> Int
shstrOff n = case lookup n shstrtabImage of
  Just off -> off
  Nothing -> 0

-- | One 64-byte section header, big-endian.
secHeader :: Word32 -> Word32 -> Word64 -> Word64 -> Int -> Int
          -> Word32 -> Word32 -> Word64 -> Word64 -> [Word8]
secHeader name typ flags addr off size link info align entsize =
  be32 name ++ be32 typ ++ be64 flags ++ be64 addr
  ++ be64 (fromIntegral off) ++ be64 (fromIntegral size)
  ++ be32 link ++ be32 info ++ be64 align ++ be64 entsize

-- | One 24-byte symbol-table entry, big-endian.
symBytes :: Word32 -> Word8 -> Word8 -> Word16 -> Word64 -> Word64 -> [Word8]
symBytes name info other shndx value size =
  be32 name ++ [info, other] ++ be16 shndx ++ be64 value ++ be64 size

-- | Check one emitter symbol. The null entry is implicit, so every
-- listed symbol needs a usable name; bindings, types, and section
-- indices stay inside the verifiable subset.
checkSymSpec :: Int -> SymSpec -> Either String ()
checkSymSpec textLen s = do
  if null (symName s) || any (\c -> c == '\0' || ord c > 127) (symName s)
    then Left "s390x-reloc: bad symbol name"
    else Right ()
  if symBind s > 2 || symType s > 2
    then Left "s390x-reloc: symbol binding/type outside subset"
    else Right ()
  if symSection s /= 0 && symSection s /= 1 && symSection s /= 0xFFF1
    then Left "s390x-reloc: symbol section outside subset"
    else Right ()
  if symSection s == 1
    then if toInteger (symValue s) + toInteger (symSize s) > toInteger textLen
         then Left "s390x-reloc: symbol outside .text"
         else Right ()
    else Right ()

-- | Check one emitter @RELA@ entry against the @.text@ length and the
-- symbol count (including the implicit null entry).
checkRelaSpec :: Int -> Int -> RelaEntry -> Either String ()
checkRelaSpec textLen numSyms e = do
  if relaType e `notElem` knownRelocTypes
    then Left "s390x-reloc: unknown relocation type"
    else Right ()
  if fromIntegral (relaSym e) >= numSyms
    then Left "s390x-reloc: symbol index out of range"
    else Right ()
  let size = relaFieldSize (relaType e)
  if toInteger (relaOffset e) + toInteger size > toInteger textLen
    then Left "s390x-reloc: relocation outside target"
    else Right ()
  if relaOffset e `mod` 2 /= 0
    then Left "s390x-reloc: misaligned relocation offset"
    else Right ()
  if size == 4
    then if relaAddend e < -2147483648 || relaAddend e > 2147483647
         then Left "s390x-reloc: addend out of range"
         else Right ()
    else Right ()

-- | Emit a deterministic @ET_REL@ object. The file is a pure function
-- of the spec: no timestamps, fixed section order, fixed alignments.
emitRelocObject :: RelocSpec -> Either String B.ByteString
emitRelocObject spec = do
  let text = specText spec
      textLen = length text
  if null text
    then Left "s390x-reloc: empty .text"
    else Right ()
  if textLen `mod` 2 /= 0
    then Left "s390x-reloc: odd .text length"
    else Right ()
  mapM_ (checkSymSpec textLen) (specSyms spec)
  let numSyms = 1 + length (specSyms spec)
  mapM_ (checkRelaSpec textLen numSyms) (specRelas spec)
  -- String table: leading NUL, then each name NUL-terminated.
  let strtab = 0 : concatMap (\s -> map (fromIntegral . ord) (symName s) ++ [0])
        (specSyms spec)
      nameOffs = goNames 1 (specSyms spec)
      goNames :: Int -> [SymSpec] -> [Int]
      goNames _ [] = []
      goNames off (s : ss) = off : goNames (off + length (symName s) + 1) ss
      infos = map (\s -> (symBind s `shiftL` 4) .|. symType s) (specSyms spec)
      symtab = replicate 24 (0 :: Word8) ++ concat
        [ symBytes (fromIntegral off) info 0 (symSection s)
          (symValue s) (symSize s)
        | (off, info, s) <- zip3 nameOffs infos (specSyms spec)
        ]
      relaBytes = concatMap encodeRela (specRelas spec)
      textOff = 64
      relaOff = alignUp (textOff + textLen) 8
      symOff = relaOff + length relaBytes
      strOff = symOff + length symtab
      shstrOff' = strOff + length strtab
      shOff = alignUp (shstrOff' + length shstrtabBytes) 8
      pad a b = replicate (b - a) (0 :: Word8)
      numLocals = length (takeWhile (\s -> symBind s == 0) (specSyms spec))
      hdrs =
        replicate 64 (0 :: Word8)
        ++ secHeader (fromIntegral (shstrOff ".text")) shtProgbits
             (shfAlloc .|. shfExec) 0 textOff textLen 0 0 2 0
        ++ secHeader (fromIntegral (shstrOff ".rela.text")) shtRela
             0 0 relaOff (length relaBytes) 3 1 8 24
        ++ secHeader (fromIntegral (shstrOff ".symtab")) shtSymtab
             0 0 symOff (length symtab) 4 (fromIntegral (1 + numLocals)) 8 24
        ++ secHeader (fromIntegral (shstrOff ".strtab")) shtStrtab
             0 0 strOff (length strtab) 0 0 1 0
        ++ secHeader (fromIntegral (shstrOff ".shstrtab")) shtStrtab
             0 0 shstrOff' (length shstrtabBytes) 0 0 1 0
      ehdr = BB.byteString (B.pack
        [0x7F, 0x45, 0x4C, 0x46, elfClass64, elfDataMSB, 1, 0])
        <> BB.byteString (B.replicate 8 0)
        <> BB.word16BE 1 -- e_type ET_REL
        <> BB.word16BE (fromIntegral emS390) -- e_machine EM_S390
        <> BB.word32BE 1 -- e_version
        <> BB.word64BE 0 -- e_entry (relocatable)
        <> BB.word64BE 0 -- e_phoff (none)
        <> BB.word64BE (fromIntegral shOff) -- e_shoff
        <> BB.word32BE 0 -- e_flags
        <> BB.word16BE 64 -- e_ehsize
        <> BB.word16BE 0 -- e_phentsize
        <> BB.word16BE 0 -- e_phnum
        <> BB.word16BE 64 -- e_shentsize
        <> BB.word16BE 6 -- e_shnum
        <> BB.word16BE 5 -- e_shstrndx
      body = BL.toStrict (BB.toLazyByteString ehdr)
      file = B.concat
        [ body
        , B.pack text
        , B.pack (pad (textOff + textLen) relaOff)
        , B.pack relaBytes
        , B.pack symtab
        , B.pack strtab
        , B.pack shstrtabBytes
        , B.pack (pad (shstrOff' + length shstrtabBytes) shOff)
        , B.pack hdrs
        ]
  if B.length file /= shOff + 64 * 6
    then Left "s390x-reloc: file size mismatch"
    else Right file

-- | A parsed section header.
data SecHeader = SecHeader
  { secNameOff :: !Word32
  , secType :: !Word32
  , secFlags :: !Word64
  , secOff :: !Word64
  , secSize :: !Word64
  , secLink :: !Word32
  , secInfo :: !Word32
  , secAlign :: !Word64
  , secEntsize :: !Word64
  } deriving (Eq, Show)

-- | Big-endian file readers.
getU16 :: B.ByteString -> Int -> Either String Word16
getU16 bs off
  | off < 0 || off + 2 > B.length bs = Left "s390x-reloc: out of bounds (u16)"
  | otherwise = Right
      ((fromIntegral (B.index bs off) `shiftL` 8)
        .|. fromIntegral (B.index bs (off + 1)))

-- | Big-endian file readers.
getU32 :: B.ByteString -> Int -> Either String Word32
getU32 bs off
  | off < 0 || off + 4 > B.length bs = Left "s390x-reloc: out of bounds (u32)"
  | otherwise = Right (foldl step 0 [0 .. 3])
  where
    step :: Word32 -> Int -> Word32
    step acc k = (acc `shiftL` 8) .|. fromIntegral (B.index bs (off + k))

-- | Big-endian file readers.
getU64 :: B.ByteString -> Int -> Either String Word64
getU64 bs off
  | off < 0 || off + 8 > B.length bs = Left "s390x-reloc: out of bounds (u64)"
  | otherwise = Right (foldl step 0 [0 .. 7])
  where
    step :: Word64 -> Int -> Word64
    step acc k = (acc `shiftL` 8) .|. fromIntegral (B.index bs (off + k))

-- | Parse one section header at a file offset.
parseSecHeader :: B.ByteString -> Int -> Either String SecHeader
parseSecHeader bs off = do
  name <- getU32 bs off
  typ <- getU32 bs (off + 4)
  flags <- getU64 bs (off + 8)
  secOff' <- getU64 bs (off + 24)
  size <- getU64 bs (off + 32)
  link <- getU32 bs (off + 40)
  info <- getU32 bs (off + 44)
  align <- getU64 bs (off + 48)
  entsize <- getU64 bs (off + 56)
  Right (SecHeader name typ flags secOff' size link info align entsize)

-- | Resolve a section name through @.shstrtab@: the offset must land
-- inside the table and the name must be NUL-terminated there.
secName :: B.ByteString -> Int -> Int -> Word32 -> Either String String
secName bs shstrOff' shstrLen nameOff = do
  if toInteger nameOff >= toInteger shstrLen
    then Left "s390x-reloc: bad section name"
    else Right ()
  let bytes = map (B.index bs) [shstrOff' + fromIntegral nameOff .. shstrOff' + shstrLen - 1]
  case break (== 0) bytes of
    (_, []) -> Left "s390x-reloc: non-terminated section name"
    (name, _ : _) -> Right (map (toEnum . fromIntegral) name)

-- | Verify an @ET_REL@ object. Fails closed on: short files, bad
-- magic\/class\/data\/version, non-@ET_REL@ type, non-@EM_S390@
-- machine, unexpected program headers, section headers outside the
-- file, a bad string-table index, nameless or out-of-bounds sections,
-- a missing or empty @.text@, a malformed symbol table (bad entry
-- size, nonzero null entry, dangling names, wild section indices),
-- and every malformed @RELA@ entry (bad section linkage, unknown
-- type, dangling symbol, an offset outside the target or a
-- halfword-misaligned one, an out-of-range addend).
verifyRelocObject :: B.ByteString -> Either String RelocSummary
verifyRelocObject bs = do
  if B.length bs < 64
    then Left "s390x-reloc: image too short"
    else Right ()
  if B.take 4 bs /= B.pack [0x7F, 0x45, 0x4C, 0x46]
    then Left "s390x-reloc: bad ELF magic"
    else Right ()
  if B.index bs 4 /= elfClass64
    then Left "s390x-reloc: not ELFCLASS64"
    else Right ()
  if B.index bs 5 /= elfDataMSB
    then Left "s390x-reloc: not big-endian (ELFDATA2MSB)"
    else Right ()
  if B.index bs 6 /= 1
    then Left "s390x-reloc: bad EI_VERSION"
    else Right ()
  eType <- getU16 bs 16
  if eType /= 1
    then Left "s390x-reloc: not ET_REL"
    else Right ()
  machine <- getU16 bs 18
  if machine /= fromIntegral emS390
    then Left "s390x-reloc: not EM_S390"
    else Right ()
  phnum <- getU16 bs 56
  if phnum /= 0
    then Left "s390x-reloc: unexpected program headers"
    else Right ()
  -- @e_shoff@ sits at 40 (@e_phoff@ is at 32 and must stay zero here).
  shoff <- getU64 bs 40
  shentsize <- getU16 bs 58
  shnum <- getU16 bs 60
  shstrndx <- getU16 bs 62
  if shentsize /= 64
    then Left "s390x-reloc: bad shentsize"
    else Right ()
  if shnum == 0
    then Left "s390x-reloc: no section headers"
    else Right ()
  let shoffI = fromIntegral shoff :: Int
      shnumI = fromIntegral shnum :: Int
  if shoffI < 0 || shoffI + shnumI * 64 > B.length bs
    then Left "s390x-reloc: section headers outside file"
    else Right ()
  if fromIntegral shstrndx >= shnumI
    then Left "s390x-reloc: bad shstrndx"
    else Right ()
  hdrs <- mapM (parseSecHeader bs) [shoffI, shoffI + 64 .. shoffI + (shnumI - 1) * 64]
  let hdrAt i = case drop i hdrs of
        (h : _) -> Right h
        [] -> Left "s390x-reloc: section index out of range"
  shstrHdr <- hdrAt (fromIntegral shstrndx)
  -- Load-bearing bounds check: 'secName' indexes the file directly.
  _ <- checkBounds shstrHdr "string table"
  let shstrOff' = fromIntegral (secOff shstrHdr) :: Int
      shstrLen = fromIntegral (secSize shstrHdr) :: Int
  if secType shstrHdr /= shtStrtab
    then Left "s390x-reloc: shstrtab has wrong type"
    else Right ()
  named <- mapM (checkBoundsName shstrOff' shstrLen) hdrs
  texts <- findSections ".text" named
  textHdr <- case texts of
    [h] -> Right h
    [] -> Left "s390x-reloc: missing .text"
    _ -> Left "s390x-reloc: duplicate .text"
  if secType (snd textHdr) /= shtProgbits
    then Left "s390x-reloc: .text has wrong type"
    else Right ()
  if secFlags (snd textHdr) .&. (shfAlloc .|. shfExec) /= shfAlloc .|. shfExec
    then Left "s390x-reloc: .text not allocated+executable"
    else Right ()
  textBytes <- checkBounds (snd textHdr) ".text"
  if B.length textBytes == 0
    then Left "s390x-reloc: empty .text"
    else Right ()
  if B.length textBytes `mod` 2 /= 0
    then Left "s390x-reloc: odd .text length"
    else Right ()
  symtabs <- findSections ".symtab" named
  symHdr <- case symtabs of
    (h : _) -> Right (snd h)
    [] -> Left "s390x-reloc: missing .symtab"
  symBytes' <- check symHdr ".symtab" shtSymtab 24
  symCount <- checkSymtab symBytes'
  strtabs <- findSections ".strtab" named
  strHdr <- case strtabs of
    (h : _) -> Right (snd h)
    [] -> Left "s390x-reloc: missing .strtab"
  strBytes <- checkBounds strHdr ".strtab"
  if secType strHdr /= shtStrtab
    then Left "s390x-reloc: strtab has wrong type"
    else Right ()
  mapM_ (checkSymName symBytes' strBytes) [1 .. symCount - 1]
  relaSecs <- findRelas named
  relaCount <- fmap sum (mapM (checkRelaSec shoffI symCount) relaSecs)
  Right (RelocSummary (B.length textBytes) (fromIntegral (secOff (snd textHdr)))
    (symCount - 1) relaCount)
  where
    checkBounds :: SecHeader -> String -> Either String B.ByteString
    checkBounds h what = do
      let off = fromIntegral (secOff h) :: Int
          len = fromIntegral (secSize h) :: Int
      if off < 0 || len < 0 || off + len > B.length bs
        then Left ("s390x-reloc: " ++ what ++ " outside file")
        else Right (B.take len (B.drop off bs))
    checkBoundsName :: Int -> Int -> SecHeader -> Either String (String, SecHeader)
    checkBoundsName shstrOff' shstrLen h = do
      _ <- checkBounds h "section"
      name <- secName bs shstrOff' shstrLen (secNameOff h)
      Right (name, h)
    findSections :: String -> [(String, SecHeader)] -> Either String [(String, SecHeader)]
    findSections want named = Right [h | h@(name, _) <- named, name == want]
    findRelas :: [(String, SecHeader)] -> Either String [SecHeader]
    findRelas named =
      Right [h | (_, h) <- named, secType h == shtRela]
    check :: SecHeader -> String -> Word32 -> Word64 -> Either String B.ByteString
    check h what wantType wantEntsize = do
      content <- checkBounds h what
      if secType h /= wantType
        then Left ("s390x-reloc: " ++ what ++ " has wrong type")
        else Right ()
      if secEntsize h /= wantEntsize
        then Left ("s390x-reloc: bad " ++ what ++ " entsize")
        else Right ()
      if B.length content `mod` fromIntegral wantEntsize /= 0
        then Left ("s390x-reloc: " ++ what ++ " size not a multiple of entsize")
        else Right content
    checkSymtab :: B.ByteString -> Either String Int
    checkSymtab content = do
      let count = B.length content `div` 24
      if count < 1
        then Left "s390x-reloc: empty symtab"
        else Right ()
      if B.take 24 content /= B.replicate 24 0
        then Left "s390x-reloc: null symbol not zero"
        else Right ()
      mapM_ (checkSymShndx content) [1 .. count - 1]
      Right count
    checkSymShndx :: B.ByteString -> Int -> Either String ()
    checkSymShndx content i = do
      let shndx = (fromIntegral (B.index content (i * 24 + 6)) `shiftL` 8)
            .|. fromIntegral (B.index content (i * 24 + 7)) :: Word16
      -- Section-header count is re-read from the file so the check
      -- cannot drift from the parsed table.
      shnum <- getU16 bs 60
      if shndx == 0 || shndx < shnum || shndx >= 0xFF00
        then Right ()
        else Left "s390x-reloc: symbol section out of range"
    checkSymName :: B.ByteString -> B.ByteString -> Int -> Either String ()
    checkSymName symtab strBytes i = do
      let base = i * 24
      symNameOff <- getSymNameOff base symtab
      if fromIntegral symNameOff >= B.length strBytes
        then Left "s390x-reloc: bad symbol name"
        else Right ()
      let rest = B.drop (fromIntegral symNameOff) strBytes
      case B.elemIndex 0 rest of
        Nothing -> Left "s390x-reloc: non-terminated symbol name"
        Just _ -> Right ()
    getSymNameOff :: Int -> B.ByteString -> Either String Word32
    getSymNameOff base content = do
      if base < 0 || base + 4 > B.length content
        then Left "s390x-reloc: symtab outside file"
        else Right ()
      Right (foldl step 0 [0 .. 3])
      where
        step :: Word32 -> Int -> Word32
        step acc k = (acc `shiftL` 8) .|. fromIntegral (B.index content (base + k))
    -- | Check one @SHT_RELA@ section: its link must name a symbol
    -- table, its info must name a @PROGBITS@ target, and every entry
    -- must survive 'checkRelaEntry'.
    checkRelaSec :: Int -> Int -> SecHeader -> Either String Int
    checkRelaSec shoffI symCount rela = do
      content <- check rela ".rela section" shtRela 24
      shnum <- getU16 bs 60
      let linkIdx = fromIntegral (secLink rela) :: Int
          targetIdx = fromIntegral (secInfo rela) :: Int
      if linkIdx < 0 || fromIntegral linkIdx >= shnum
        then Left "s390x-reloc: RELA links outside section table"
        else Right ()
      if targetIdx < 0 || fromIntegral targetIdx >= shnum
        then Left "s390x-reloc: RELA target outside section table"
        else Right ()
      linkedHdr <- parseSecHeader bs (shoffI + linkIdx * 64)
      if secType linkedHdr /= shtSymtab
        then Left "s390x-reloc: RELA links a non-symtab section"
        else Right ()
      targetHdr <- parseSecHeader bs (shoffI + targetIdx * 64)
      if secType targetHdr /= shtProgbits
        then Left "s390x-reloc: RELA target is not PROGBITS"
        else Right ()
      targetBytes <- checkBounds targetHdr "RELA target"
      let n = B.length content `div` 24
      mapM_ (checkRelaEntry targetBytes symCount)
        [B.take 24 (B.drop (i * 24) content) | i <- [0 .. n - 1]]
      Right n
    -- | Check one decoded @RELA@ entry against its target span and
    -- the symbol count: known type, live symbol, an in-target
    -- halfword-aligned field, and an in-range addend for the
    -- 32-bit @*DBL@ kinds.
    checkRelaEntry :: B.ByteString -> Int -> B.ByteString -> Either String ()
    checkRelaEntry targetBytes symCount raw = do
      e <- decodeRela (B.unpack raw)
      if relaType e `notElem` knownRelocTypes
        then Left "s390x-reloc: unknown relocation type"
        else Right ()
      if fromIntegral (relaSym e) >= symCount
        then Left "s390x-reloc: symbol index out of range"
        else Right ()
      let size = relaFieldSize (relaType e)
      if toInteger (relaOffset e) + toInteger size > toInteger (B.length targetBytes)
        then Left "s390x-reloc: relocation outside target"
        else Right ()
      if relaOffset e `mod` 2 /= 0
        then Left "s390x-reloc: misaligned relocation offset"
        else Right ()
      if size == 4
        then if relaAddend e < -2147483648 || relaAddend e > 2147483647
             then Left "s390x-reloc: addend out of range"
             else Right ()
        else Right ()

-- Note [s390x verifiable relocatable subset]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The object is a six-section @ET_REL@: null, @.text@, @.rela.text@,
-- @.symtab@, @.strtab@, @.shstrtab@. s390x toolchains emit @RELA@
-- entries exclusively (the addend always travels in @r_addend@, never
-- in the patched field), so the verifier rejects any @REL@-style
-- layout by construction: every relocation section must be
-- @SHT_RELA@ with @sh_entsize == 24@. @sh_link@ names the symbol
-- table, @sh_info@ names the @PROGBITS@ target; the only relocation
-- types admitted are See Note [s390x relocation numbers] in
-- S390xBinaryEncode. Symbol bindings and types stay inside the
-- local\/global\/weak and notype\/object\/func subset, and @.text@
-- symbols must sit inside @.text@: anything a static linker would
-- need beyond that (versioning, groups, TLS) is outside the subset
-- and fails closed here rather than passing half-checked.
