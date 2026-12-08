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
  , DynEntry (..)
  , knownRelocTypes
  , knownRelocTypeSetB3
  , encodeRela
  , decodeRela
  , emitRelocObject
  , verifyRelocObject
  , checkRelaAddend
  , LinkSym (..)
  , LinkUnit (..)
  , LinkSummary (..)
  , extractLinkUnit
  , dupGlobalB3
  , getU32B3
  , getU64B3
  , countRelaCensusB3
  , linkRelocObjects
  , shtInitArray
  , shtFiniArray
  , dtNull
  , dtInitArray
  , dtInitArrsz
  , dtFiniArray
  , dtFiniArrsz
  , encodeDyn
  , decodeDyn
  , checkDynTable
  , emitInitArray
  , checkInitArray
  ) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Char (ord)
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8, Word16, Word32, Word64)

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
-- reorder output. In this module the relocation-type gate is a strict
-- 'Set' ('knownRelocTypeSetB3'), duplicate-global detection counts
-- definitions once ('dupGlobalB3'), per-entry resolution consults one
-- global-definition 'Set' and one indexed symbol 'Map' per unit, and
-- the PLT\/GOT census folds once. See Note [B3 Arch Elf Perf].
--
-- Totality (INV-QUAL-004, w247): every byte fold is explicit strict
-- tail recursion ('getU32B3', 'getU64B3', 'countRelaCensusB3'), with
-- the accumulator forced at every step; identical bytes and counts to
-- the retired lazy and strict library folds on every input.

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
-- kinds, the GOT\/PLT pair, absolute 64-bit, the Slice 3 TLS
-- pair (@R_390_TLS_IEENT@ patches a 4-byte halved PC-relative field
-- like @GOTENT@; @R_390_TLS_LE64@ patches a 4-byte absolute
-- signed-32 field, so the existing field-size and addend-range rules
-- cover both with no new cases), the Slice 6 @.got.plt@
-- lazy-binding kind (@R_390_JMP_SLOT@ patches an 8-byte absolute
-- slot like @R_390_64@, but against the PLT slot address with a
-- pinned zero addend), the Slice 7 Initial-Exec kind
-- (@R_390_TLS_IE64@ patches an 8-byte absolute GOT-entry address like
-- @R_390_64@, against the GOT entry address), and the Slice 11
-- large-TOC pair (@R_390_GOT20@ patches a 4-byte even-displacement
-- GOT-offset field like the @*DBL@ kinds; @R_390_GOT64@ patches an
-- 8-byte absolute GOT-entry slot like @R_390_64@).
-- See Note [s390x relocation numbers] in S390xBinaryEncode.
knownRelocTypes :: [Word32]
knownRelocTypes = map relocNumber
  [RK_PC16DBL, RK_PC32DBL, RK_PLT32DBL, RK_GOTENT, RK_ABS64
  , RK_TLS_IEENT, RK_TLS_LE64, RK_JMPSLOT, RK_TLS_IE64
  , RK_TLS_GDCALL, RK_TLS_LDCALL, RK_GOT20, RK_GOT64]

-- | @SHT_RELA@ entry point: an @RELA@ entry patches a 4-byte field,
-- except @R_390_64@ (@RK_ABS64@), @R_390_JMP_SLOT@ (@RK_JMPSLOT@),
-- @R_390_TLS_IE64@ (@RK_TLS_IE64@) and @R_390_GOT64@ (@RK_GOT64@) which
-- patch 8 bytes. The Slice 10 call tags (@R_390_TLS_GDCALL@,
-- @R_390_TLS_LDCALL@) patch the 4-byte @BRASL@ immediate like
-- @R_390_PLT32DBL@, and the Slice 11 @R_390_GOT20@ patches a 4-byte
-- even-displacement GOT-offset field.
relaFieldSize :: Word32 -> Int
relaFieldSize t
  | t == relocNumber RK_ABS64 = 8
  | t == relocNumber RK_JMPSLOT = 8
  | t == relocNumber RK_TLS_IE64 = 8
  | t == relocNumber RK_GOT64 = 8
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

-- | Relocation type numbers as a strict 'Set': built once,
-- @O(log n)@ membership per entry instead of a list scan.
-- See Note [B3 Arch Elf Perf].
knownRelocTypeSetB3 :: Set.Set Word32
knownRelocTypeSetB3 = Set.fromList knownRelocTypes

-- | Check one emitter @RELA@ entry against the @.text@ length and the
-- symbol count (including the implicit null entry).
checkRelaSpec :: Int -> Int -> RelaEntry -> Either String ()
checkRelaSpec textLen numSyms e = do
  if Set.member (relaType e) knownRelocTypeSetB3
    then Right ()
    else Left "s390x-reloc: unknown relocation type"
  if fromIntegral (relaSym e) >= numSyms
    then Left "s390x-reloc: symbol index out of range"
    else Right ()
  let size = relaFieldSize (relaType e)
  if toInteger (relaOffset e) + toInteger size > toInteger textLen
    then Left "s390x-reloc: relocation outside target"
    else Right ()
  -- 8-byte absolute slots (@R_390_64@, @R_390_JMP_SLOT@) need
  -- 8-alignment; the 4-byte @*DBL@ fields need halfword alignment.
  if toInteger size == 8
    then if relaOffset e `mod` 8 /= 0
         then Left "s390x-reloc: misaligned relocation offset"
         else Right ()
    else if relaOffset e `mod` 2 /= 0
         then Left "s390x-reloc: misaligned relocation offset"
         else Right ()
  if size == 4
    then if relaAddend e < -2147483648 || relaAddend e > 2147483647
         then Left "s390x-reloc: addend out of range"
         else checkRelaAddend (relaType e) (relaAddend e)
    else checkRelaAddend (relaType e) (relaAddend e)

-- | First duplicate global in definition order, via one strict
-- counting pass: definition counts are built once ('Map.fromListWith'),
-- then the first name with a count above one is reported, exactly as
-- the old @nub@\/@filter@ scan did. 'Nothing' means no duplicates.
-- See Note [B3 Arch Elf Perf].
dupGlobalB3 :: [String] -> Maybe String
dupGlobalB3 defined =
  case [n | n <- defined, Map.findWithDefault 0 n counts > 1] of
    (d : _) -> Just d
    [] -> Nothing
  where
    counts :: Map.Map String Int
    counts = Map.fromListWith (+) [(n, 1) | n <- defined]

-- | Total PLT\/GOT census over relocation entries: explicit strict
-- tail recursion counting @PLT32DBL@\/@JMPSLOT@\/@TLS_GDCALL@\/
-- @TLS_LDCALL@ entries and @GOTENT@\/@TLS_IE64@\/@GOT20@\/@GOT64@
-- entries (identical counts to the retired strict library fold on
-- every input). See Note [B3 Arch Elf Perf].
countRelaCensusB3 :: [RelaEntry] -> (Int, Int)
countRelaCensusB3 = goB3 0 0
  where
    goB3 p g [] = (p, g)
    goB3 p g (e : es) =
      let p' = p + (if isPltB3 (relaType e) then 1 else 0)
          g' = g + (if isGotB3 (relaType e) then 1 else 0)
      in p' `seq` g' `seq` goB3 p' g' es
    isPltB3 t = t == relocNumber RK_PLT32DBL
      || t == relocNumber RK_JMPSLOT
      || t == relocNumber RK_TLS_GDCALL
      || t == relocNumber RK_TLS_LDCALL
    isGotB3 t = t == relocNumber RK_GOTENT
      || t == relocNumber RK_TLS_IE64
      || t == relocNumber RK_GOT20
      || t == relocNumber RK_GOT64

-- | Check one @RELA@ addend against its relocation kind. Every
-- @*DBL@ kind halves @(S+A-P)@: the symbol value and the patch site
-- are both halfword-aligned inside the verifiable subset, so an odd
-- addend can never resolve to an aligned target and fails closed
-- here instead of at link time. Absolute (@R_390_64@,
-- @R_390_TLS_IE64@) and TP-relative (@R_390_TLS_LE64@) fields carry
-- no halving and admit any in-range addend. @R_390_JMP_SLOT@ is a
-- lazy @.got.plt@ slot: the dynamic linker writes the bound address
-- at bind time, so any nonzero static addend is a malformed entry and
-- fails closed, and the Slice 10 GD\/LD call tags likewise carry a
-- zero addend (the tag marks the call for relaxation). The Slice 11
-- @R_390_GOT20@ halves its even-displacement field like the @*DBL@
-- kinds, so an odd addend fails closed; the absolute @R_390_GOT64@
-- admits any addend like @R_390_64@.
checkRelaAddend :: Word32 -> Int64 -> Either String ()
checkRelaAddend t addend
  | t == relocNumber RK_PC16DBL
  , odd addend = Left "s390x-reloc: invalid relocation addend"
  | t == relocNumber RK_PC32DBL
  , odd addend = Left "s390x-reloc: invalid relocation addend"
  | t == relocNumber RK_PLT32DBL
  , odd addend = Left "s390x-reloc: invalid relocation addend"
  | t == relocNumber RK_GOTENT
  , odd addend = Left "s390x-reloc: invalid relocation addend"
  | t == relocNumber RK_GOT20
  , odd addend = Left "s390x-reloc: invalid relocation addend"
  | t == relocNumber RK_TLS_IEENT
  , odd addend = Left "s390x-reloc: invalid relocation addend"
  | t == relocNumber RK_JMPSLOT
  , addend /= 0 = Left "s390x-reloc: invalid relocation addend"
  | t == relocNumber RK_TLS_GDCALL
  , addend /= 0 = Left "s390x-reloc: invalid relocation addend"
  | t == relocNumber RK_TLS_LDCALL
  , addend /= 0 = Left "s390x-reloc: invalid relocation addend"
  | otherwise = Right ()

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

-- | Total big-endian 32-bit reader: explicit strict tail recursion
-- over the four octets (identical bytes to the retired lazy fold on
-- every input). See Note [B3 Arch Elf Perf].
getU32B3 :: B.ByteString -> Int -> Word32
getU32B3 bs off = goB3 0 0
  where
    goB3 acc 4 = acc
    goB3 acc k =
      let acc' = (acc `shiftL` 8) .|. fromIntegral (B.index bs (off + k))
      in acc' `seq` goB3 acc' (k + 1)

-- | Total big-endian 64-bit reader: explicit strict tail recursion
-- over the eight octets (identical bytes to the retired lazy fold on
-- every input). See Note [B3 Arch Elf Perf].
getU64B3 :: B.ByteString -> Int -> Word64
getU64B3 bs off = goB3 0 0
  where
    goB3 acc 8 = acc
    goB3 acc k =
      let acc' = (acc `shiftL` 8) .|. fromIntegral (B.index bs (off + k))
      in acc' `seq` goB3 acc' (k + 1)

-- | Big-endian file readers.
getU32 :: B.ByteString -> Int -> Either String Word32
getU32 bs off
  | off < 0 || off + 4 > B.length bs = Left "s390x-reloc: out of bounds (u32)"
  | otherwise = Right (getU32B3 bs off)

-- | Big-endian file readers.
getU64 :: B.ByteString -> Int -> Either String Word64
getU64 bs off
  | off < 0 || off + 8 > B.length bs = Left "s390x-reloc: out of bounds (u64)"
  | otherwise = Right (getU64B3 bs off)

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
      Right (getU32B3 content base)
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
      if toInteger size == 8
        then if relaOffset e `mod` 8 /= 0
             then Left "s390x-reloc: misaligned relocation offset"
             else Right ()
        else if relaOffset e `mod` 2 /= 0
             then Left "s390x-reloc: misaligned relocation offset"
             else Right ()
      if size == 4
        then if relaAddend e < -2147483648 || relaAddend e > 2147483647
             then Left "s390x-reloc: addend out of range"
             else checkRelaAddend (relaType e) (relaAddend e)
        else checkRelaAddend (relaType e) (relaAddend e)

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

-- ---------------------------------------------------------------------------
-- Slice 5 multi-object linker (symbol-level resolution).
-- ---------------------------------------------------------------------------

-- Note [s390x cross-object linking]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The verifiable subset has no @.got@ or @.plt@ sections: cross-object
-- dispatch is expressed entirely through @.rela.text@ entries whose
-- symbol is @UNDEF@ — an @R_390_PLT32DBL@ entry names the callee whose
-- PLT slot the linker will plant, and an @R_390_GOTENT@ entry names
-- the variable whose GOT entry the linker will plant. Linking is
-- therefore symbol resolution, not section surgery: 'linkRelocObjects'
-- collects every global definition (@STB_GLOBAL@, any live section),
-- rejects a name defined twice ('duplicate global symbol'), and
-- resolves every @UNDEF@ reference against another object's
-- definition ('unresolved UNDEF reference' otherwise). Null-symbol
-- (@r_sym == 0@) entries are absolute addends, already resolved, and
-- same-object references need no other object. The sibling tail-call
-- check (See Note [s390x sibling tail-call relaxation] in
-- S390xBinaryEncode) is the code-shape half of the same link: the
-- linker may only relax a call into a sibling @BRCL@ when the site
-- already tore its frame down.

-- | One linkable symbol: name, binding, section index, and value.
data LinkSym = LinkSym
  { linkName :: !String
  , linkBind :: !Word8
  , linkShndx :: !Word16
  , linkValue :: !Word64
  } deriving (Eq, Show)

-- | One parsed object for the linker: its @.text@ length, its symbol
-- table (null entry excluded), and its @.rela.text@ entries.
data LinkUnit = LinkUnit
  { unitTextLen :: !Int
  , unitSyms :: ![LinkSym]
  , unitRelas :: ![RelaEntry]
  } deriving (Eq, Show)

-- | Linked-image summary: input object count, global definitions,
-- resolved @UNDEF@ references, and the cross-object dispatch
-- relocations (@R_390_PLT32DBL@ call slots and @R_390_JMP_SLOT@
-- @.got.plt@ lazy slots counted together as PLT refs, plus
-- @R_390_GOTENT@ GOT slots, @R_390_TLS_IE64@ Initial-Exec GOT-entry
-- slots, and the Slice 11 @R_390_GOT20@\/@R_390_GOT64@ large-TOC slots
-- counted together as GOT refs) carried across @.rela.text@.
data LinkSummary = LinkSummary
  { linkUnits :: !Int
  , linkDefined :: !Int
  , linkResolved :: !Int
  , linkPltRefs :: !Int
  , linkGotRefs :: !Int
  } deriving (Eq, Show)

-- | Parse one object into link inputs. The 'verifyRelocObject' gate
-- runs first, so every section, name, and entry below is already
-- bounds-checked; the re-parse only projects the fields the linker
-- resolves.
extractLinkUnit :: B.ByteString -> Either String LinkUnit
extractLinkUnit bs = do
  _ <- verifyRelocObject bs
  shoff <- getU64 bs 40
  shnum <- getU16 bs 60
  shstrndx <- getU16 bs 62
  let shoffI = fromIntegral shoff :: Int
      shnumI = fromIntegral shnum :: Int
  hdrs <- mapM (parseSecHeader bs)
    [shoffI, shoffI + 64 .. shoffI + (shnumI - 1) * 64]
  shstrHdr <- atHdr hdrs (fromIntegral shstrndx)
  let shstrOff' = fromIntegral (secOff shstrHdr) :: Int
      shstrLen = fromIntegral (secSize shstrHdr) :: Int
  named <- mapM
    (\h -> fmap (, h) (secName bs shstrOff' shstrLen (secNameOff h))) hdrs
  textHdr <- singleSec ".text" [h | (n, h) <- named, n == ".text"]
  symHdr <- singleSec ".symtab" [h | (n, h) <- named, n == ".symtab"]
  strHdr <- singleSec ".strtab" [h | (n, h) <- named, n == ".strtab"]
  textBytes <- sliceBytes textHdr ".text"
  symtabBytes <- sliceBytes symHdr ".symtab"
  strBytes <- sliceBytes strHdr ".strtab"
  let nSyms = B.length symtabBytes `div` 24
  syms <- mapM (parseLinkSym strBytes)
    [B.take 24 (B.drop (i * 24) symtabBytes) | i <- [1 .. nSyms - 1]]
  let relaHdrs = [h | (_, h) <- named, secType h == shtRela]
  relaBytes <- fmap B.concat (mapM (`sliceBytes` ".rela section") relaHdrs)
  relas <- mapM (decodeRela . B.unpack)
    [B.take 24 (B.drop (i * 24) relaBytes)
    | i <- [0 .. B.length relaBytes `div` 24 - 1]]
  Right (LinkUnit (B.length textBytes) syms relas)
  where
    -- Total bounds-checked indexing: the guarded partial list index
    -- would throw an impure exception past the guard on any future
    -- edit, so the drop-match fails closed in 'Either' instead
    -- (INV-QUAL-004).
    atHdr :: [SecHeader] -> Int -> Either String SecHeader
    atHdr hs i = case drop i hs of
      (h : _) | i >= 0 -> Right h
      _ -> Left "s390x-link: section index out of range"
    singleSec :: String -> [SecHeader] -> Either String SecHeader
    singleSec _ [h] = Right h
    singleSec want _ = Left ("s390x-link: bad " ++ want ++ " section")
    sliceBytes :: SecHeader -> String -> Either String B.ByteString
    sliceBytes h what = do
      let off = fromIntegral (secOff h) :: Int
          len = fromIntegral (secSize h) :: Int
      if off < 0 || len < 0 || off + len > B.length bs
        then Left ("s390x-link: " ++ what ++ " outside file")
        else Right (B.take len (B.drop off bs))

-- | Parse one symbol-table entry into a 'LinkSym'.
parseLinkSym :: B.ByteString -> B.ByteString -> Either String LinkSym
parseLinkSym strBytes raw = do
  if B.length raw < 24
    then Left "s390x-link: truncated symbol entry"
    else Right ()
  nameOff <- getU32 raw 0
  shndx <- getU16 raw 6
  value <- getU64 raw 8
  name <- strAt strBytes (fromIntegral nameOff)
  Right (LinkSym name (B.index raw 4 `shiftR` 4) shndx value)

-- | Read a NUL-terminated name out of a string table.
strAt :: B.ByteString -> Int -> Either String String
strAt tab off = do
  if off < 0 || off >= B.length tab
    then Left "s390x-link: bad symbol name"
    else Right ()
  case B.elemIndex 0 (B.drop off tab) of
    Nothing -> Left "s390x-link: non-terminated symbol name"
    Just n ->
      Right (map (toEnum . fromIntegral) (B.unpack (B.take n (B.drop off tab))))

-- | Link verified objects together at the symbol level: global
-- definitions must be unique across objects, and every @UNDEF@
-- reference must resolve against another object's definition. Fails
-- closed on duplicate globals, unresolved references, and invalid
-- addends — never a half-linked image.
linkRelocObjects :: [B.ByteString] -> Either String LinkSummary
linkRelocObjects objs = do
  if null objs
    then Left "s390x-link: no input objects"
    else Right ()
  units <- mapM extractLinkUnit objs
  let defined =
        [ linkName s
        | u <- units
        , s <- unitSyms u
        , linkBind s == 1
        , linkShndx s /= 0
        ]
      defSet = Set.fromList defined
      symMaps = [Map.fromList (zip [1 ..] (unitSyms u)) | u <- units]
  case dupGlobalB3 defined of
    Just d -> Left ("s390x-link: duplicate global symbol `" ++ d ++ "`")
    Nothing -> Right ()
  resolved <- fmap sum
    (mapM (\(u, m) -> resolveUnit defSet u m) (zip units symMaps))
  let (plt, got) =
        countRelaCensusB3 [e | u <- units, e <- unitRelas u]
  Right (LinkSummary (length units) (length defined) resolved plt got)
  where
    resolveUnit :: Set.Set String -> LinkUnit -> Map.Map Int LinkSym -> Either String Int
    resolveUnit defs u symMap =
      fmap sum (mapM (resolveOne defs symMap) (unitRelas u))
    resolveOne :: Set.Set String -> Map.Map Int LinkSym -> RelaEntry -> Either String Int
    resolveOne defs symMap e = do
      let idx = fromIntegral (relaSym e) :: Int
      if idx == 0
        then Right 0
        else do
          s <- atSym symMap idx
          if linkShndx s /= 0
            then Right 0
            else if Set.member (linkName s) defs
              then Right 1
              else Left
                ("s390x-link: unresolved UNDEF reference `"
                  ++ linkName s ++ "`")
    -- Total bounds-checked indexing: one indexed 'Map' per unit replaces
    -- the per-entry @drop@ scan, failing closed in 'Either'
    -- (INV-QUAL-004; See Note [B3 Arch Elf Perf]).
    atSym :: Map.Map Int LinkSym -> Int -> Either String LinkSym
    atSym symMap idx = case Map.lookup idx symMap of
      Just s | idx >= 1 -> Right s
      _ -> Left "s390x-link: symbol index out of range"

-- ---------------------------------------------------------------------------
-- Slice 11 ELF64 @.init_array@\/@.fini_array@ and @.dynamic@ tags.
-- ---------------------------------------------------------------------------
--
-- See Note [s390x Slice 11 constructors and dynamic tags] in
-- S390xBinaryEncode.

-- | @SHT_INIT_ARRAY@: an array of function addresses the dynamic
-- loader calls in index order before @main@.
shtInitArray :: Word32
shtInitArray = 14

-- | @SHT_FINI_ARRAY@: an array of function addresses the dynamic
-- loader calls at shutdown, mirroring @.init_array@.
shtFiniArray :: Word32
shtFiniArray = 15

-- | @DT_NULL@: terminates the @.dynamic@ tag table.
dtNull :: Int64
dtNull = 0

-- | @DT_INIT_ARRAY@: address of the @.init_array@ constructor table.
dtInitArray :: Int64
dtInitArray = 25

-- | @DT_INIT_ARRAYSZ@: byte size of the @.init_array@ table.
dtInitArrsz :: Int64
dtInitArrsz = 27

-- | @DT_FINI_ARRAY@: address of the @.fini_array@ destructor table.
dtFiniArray :: Int64
dtFiniArray = 26

-- | @DT_FINI_ARRAYSZ@: byte size of the @.fini_array@ table.
dtFiniArrsz :: Int64
dtFiniArrsz = 28

-- | One @Elf64_Dyn@ entry: a signed tag and an address-or-value word.
data DynEntry = DynEntry
  { dynTag :: !Int64
  , dynVal :: !Word64
  } deriving (Eq, Show)

-- | Encode one 16-byte big-endian @Elf64_Dyn@ entry.
encodeDyn :: DynEntry -> [Word8]
encodeDyn e =
  be64 (fromIntegral (dynTag e)) ++ be64 (dynVal e)

-- | Decode one 16-byte @Elf64_Dyn@ entry. Fails closed on short input:
-- a short read is a truncated dynamic tag table, never an empty one.
decodeDyn :: [Word8] -> Either String DynEntry
decodeDyn bs = do
  if length bs < 16
    then Left "s390x-dyn: truncated dynamic tag table"
    else Right ()
  let tag = fromIntegral (beGet64 (take 8 bs)) :: Int64
      val = beGet64 (take 8 (drop 8 bs))
  Right (DynEntry tag val)

-- | Decode a whole @.dynamic@ image: its length must be a multiple of
-- the 16-byte @Elf64_Dyn@ entry, and every entry must decode. Fails
-- closed on truncated tables.
checkDynTable :: [Word8] -> Either String [DynEntry]
checkDynTable bs = do
  if length bs `mod` 16 /= 0
    then Left "s390x-dyn: truncated dynamic tag table"
    else Right ()
  mapM decodeDyn (chunksOf 16 bs)
  where
    chunksOf :: Int -> [a] -> [[a]]
    chunksOf _ [] = []
    chunksOf n xs = take n xs : chunksOf n (drop n xs)

-- | Emit an @.init_array@\/@.fini_array@ image: one big-endian
-- @R_390_64@ function address per entry, in call order.
emitInitArray :: [Word64] -> [Word8]
emitInitArray = concatMap be64

-- | Pin the dynamic size contract: @DT_INIT_ARRAYSZ@ must equal
-- @8 * entry count@, so a @DT_INIT_ARRAYSZ % 8 /= 0@ table (or any
-- other size mismatch) fails closed as an entry-count mismatch
-- instead of running a torn final entry.
checkInitArray :: Word64 -> [Word64] -> Either String ()
checkInitArray arrsz entries =
  if arrsz == fromIntegral (length entries) * 8
    then Right ()
    else Left ("s390x-dyn: init_array entry count mismatch "
      ++ show arrsz ++ " /= 8 * " ++ show (length entries))
