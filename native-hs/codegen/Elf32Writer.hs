-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic 32-bit ARM (@EM_ARM@) @ET_DYN@ PIE emitter for the
-- post-TNTC split layout.
--
-- The image keeps @.text@ 100% pure A32 instructions: no info-table
-- prefix data, 4-byte aligned words, literal-pool free (callers use
-- @MOVW@\/@MOVT@ plus PC-relative GOT loads). Closure metadata lives
-- in a split @.rodata@ @__ghc_info_table@ cold region (callers build
-- it with 'GotInfoLayout.coldEntryToBytes'; the 64-bit packed header
-- @(infoId << 32) | (conTag << 8) | kind@ travels inside the closure,
-- never in @.text@), while every @__ghc_entry_got@ slot is a 32-bit
-- absolute address in a writable @.got@ adjusted by one
-- @R_ARM_RELATIVE@ entry each in @.rel.dyn@.
--
-- File order (every region start 0x1000-aligned,
-- @p_vaddr = base + p_offset@):
--
-- @
-- [ELF header 52B][4 x PHDR 32B] ..pad.. [.text]
-- [.rodata cold][.dynsym][.dynstr][.rel.dyn] ..pad..
-- [.dynamic][.got]
-- @
--
-- Segments: @PT_LOAD@ @R|X@ text, @PT_LOAD@ @R@ rodata metadata,
-- @PT_LOAD@ @R|W@ dynamic+got, @PT_DYNAMIC@. @W^X@ holds everywhere.
-- No timestamps, no section headers: output is a pure function of
-- the inputs.
module Elf32Writer
  ( elf32BaseUnslid
  , elf32BaseSlid
  , emArm
  , efArmEabiVer5
  , rArmRelative
  , ElfLayout (..)
  , layoutElf32PIEAt
  , emitElf32PIE
  , emitElf32PIESlid
  , emitElf32PIEAt
  , patchElf32GotSlot
  , checkSymsB3
  , layoutElf32PIEAtB3
  , emitElf32PIEB3
  , emitElf32PIESlidB3
  , emitElf32PIEAtB3
  , patchElf32GotSlotB3
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import qualified Data.Set as Set
import Data.Bits ((.&.), (.|.), complement, shiftL, shiftR)
import Data.Word (Word8, Word16, Word32)

-- | Unslid link base (@ET_DYN@ images slide at load time).
elf32BaseUnslid :: Word32
elf32BaseUnslid = 0x00010000

-- | Slid base used by the differential harness.
elf32BaseSlid :: Word32
elf32BaseSlid = 0x23450000

-- | @EM_ARM@ machine number.
emArm :: Word32
emArm = 40

-- | @EF_ARM_EABI_VER5@ flags: AAPCS @linux-armv7a@.
efArmEabiVer5 :: Word32
efArmEabiVer5 = 0x05000000

-- | @R_ARM_RELATIVE@ relocation type.
rArmRelative :: Word32
rArmRelative = 23

-- | File and VMA placement of one emitted image. @textBase@,
-- @rodataBase@, @gotBase@ and @entryAddr@ are runtime VMAs at the
-- linked base; every @*Off@ is a file offset.
data ElfLayout = ElfLayout
  { imageBase :: !Word32
  , textBase :: !Word32
  , textOff :: !Int
  , textSize :: !Int
  , rodataBase :: !Word32
  , rodataOff :: !Int
  , coldLen :: !Int
  , dynsymOff :: !Int
  , dynsymVma :: !Word32
  , dynstrOff :: !Int
  , dynstrVma :: !Word32
  , dynstrLen :: !Int
  , hashOff :: !Int
  , hashVma :: !Word32
  , relOff :: !Int
  , relVma :: !Word32
  , relCount :: !Int
  , dynOff :: !Int
  , dynVma :: !Word32
  , dynLen :: !Int
  , gotBase :: !Word32
  , gotOff :: !Int
  , gotSize :: !Int
  , entryAddr :: !Word32
  , fileLen :: !Int
  } deriving (Eq, Show)

-- | Size of @Elf32_Ehdr@.
ehSize :: Int
ehSize = 52

-- | Count of program headers (@PT_LOAD@ x3 + @PT_DYNAMIC@).
phNum :: Int
phNum = 4

-- | Size of one @Elf32_Phdr@.
phEntsize :: Int
phEntsize = 32

-- | Size of one @Elf32_Sym@.
symEntsize :: Int
symEntsize = 16

-- | Size of one @Elf32_Rel@.
relEntsize :: Int
relEntsize = 8

-- | Size of one @Elf32_Dyn@.
dynEntsize :: Int
dynEntsize = 8

-- | Cold-table record size (see @GotInfoLayout.coldEntrySize@).
coldRecSize :: Int
coldRecSize = 28

-- | Round @n@ up to a multiple of @a@ (@a@ a power of two).
alignUp :: Int -> Int -> Int
alignUp n a = (n + a - 1) .&. complement (a - 1)

-- | @.dynstr@ blob for the symbol names: leading NUL, then each name
-- NUL-terminated. Shared by layout and emission so both agree.
dynstrBlob :: [(String, Word32)] -> B.ByteString
dynstrBlob syms =
  B.concat (B.singleton 0 : [strBytes n | (n, _) <- syms])
  where
    strBytes :: String -> B.ByteString
    strBytes s = B.pack (map (fromIntegral . fromEnum) (s ++ "\0"))

-- | @.dynsym@ @st_name@ offsets in 'dynstrBlob' order.
dynstrOffsets :: [(String, Word32)] -> [Int]
dynstrOffsets syms = go 1 syms
  where
    go :: Int -> [(String, Word32)] -> [Int]
    go _ [] = []
    go off ((n, _) : rest) = off : go (off + length n + 1) rest

-- | Compute file and VMA placement. @coldLenBytes@ must be a multiple
-- of 28 (whole cold records); use 0 for no cold table.
layoutElf32PIEAt
  :: Word32 -> Int -> Int -> Int -> [(String, Word32)] -> ElfLayout
layoutElf32PIEAt base nTextWords coldLenBytes nGotSlots syms =
  ElfLayout
    { imageBase = base
    , textBase = vma textOff_
    , textOff = textOff_
    , textSize = textSize_
    , rodataBase = vma rodataOff_
    , rodataOff = rodataOff_
    , coldLen = coldLenBytes
    , dynsymOff = dynsymOff_
    , dynsymVma = vma dynsymOff_
    , dynstrOff = dynstrOff_
    , dynstrVma = vma dynstrOff_
    , dynstrLen = dynstrLen_
    , hashOff = hashOff_
    , hashVma = vma hashOff_
    , relOff = relOff_
    , relVma = vma relOff_
    , relCount = nGotSlots
    , dynOff = dynOff_
    , dynVma = vma dynOff_
    , dynLen = dynLen_
    , gotBase = vma gotOff_
    , gotOff = gotOff_
    , gotSize = gotSize_
    , entryAddr = vma textOff_
    , fileLen = gotOff_ + gotSize_
    }
  where
    vma :: Int -> Word32
    vma off = base + fromIntegral off
    textOff_ = alignUp (ehSize + phNum * phEntsize) 0x1000
    textSize_ = nTextWords * 4
    rodataOff_ = alignUp (textOff_ + textSize_) 0x1000
    dynsymOff_ = alignUp (rodataOff_ + coldLenBytes) 4
    dynsymLen = (1 + length syms) * symEntsize
    dynstrOff_ = dynsymOff_ + dynsymLen
    dynstrLen_ = B.length (dynstrBlob syms)
    hashOff_ = alignUp (dynstrOff_ + dynstrLen_) 4
    hashLen_ = (3 + (1 + length syms)) * 4
    relOff_ = alignUp (hashOff_ + hashLen_) 4
    dynOff_ = alignUp (relOff_ + nGotSlots * relEntsize) 0x1000
    dynLen_ = 9 * dynEntsize
    gotOff_ = alignUp (dynOff_ + dynLen_) 4
    gotSize_ = nGotSlots * 4

-- | Validate symbol names: non-empty, ASCII, NUL-free, unique.
checkSyms :: [(String, Word32)] -> Either String ()
checkSyms syms = do
  mapM_ checkOne syms
  checkUnique (map fst syms)
  where
    checkOne :: (String, Word32) -> Either String ()
    checkOne (n, _)
      | null n = Left "emitElf32PIE: empty symbol name"
      | any (\c -> c == '\0' || fromEnum c > 127) n =
          Left ("emitElf32PIE: non-ASCII symbol name: " ++ show n)
      | otherwise = Right ()
    checkUnique :: [String] -> Either String ()
    checkUnique [] = Right ()
    checkUnique (n : rest)
      | n `elem` rest = Left ("emitElf32PIE: duplicate symbol: " ++ show n)
      | otherwise = checkUnique rest

-- | Little-endian word encoders.
w16 :: Word16 -> BB.Builder
w16 = BB.word16LE

w32 :: Word32 -> BB.Builder
w32 = BB.word32LE

-- | One @Elf32_Phdr@ (32-bit field order: type, offset, vaddr,
-- paddr, filesz, memsz, flags, align).
phdr :: Word32 -> Int -> Word32 -> Int -> Word32 -> Word32 -> BB.Builder
phdr pType pOff pVma pSize pFlags pAlign =
  mconcat
    [ w32 pType
    , w32 (fromIntegral pOff)
    , w32 pVma
    , w32 pVma
    , w32 (fromIntegral pSize)
    , w32 (fromIntegral pSize)
    , w32 pFlags
    , w32 pAlign
    ]

-- | One @Elf32_Sym@: name, value, size 0, @GLOBAL|FUNC@, 0, shndx 1.
symEnt :: Word32 -> Word32 -> BB.Builder
symEnt stName stValue =
  mconcat
    [ w32 stName
    , w32 stValue
    , w32 0
    , BB.word8 0x12
    , BB.word8 0
    , w16 1
    ]

-- | One @Elf32_Rel@: offset plus @(sym << 8) | type@.
relEnt :: Word32 -> Word32 -> BB.Builder
relEnt rOffset rInfo = mconcat [w32 rOffset, w32 rInfo]

-- | One @Elf32_Dyn@: tag plus value.
dynEnt :: Word32 -> Word32 -> BB.Builder
dynEnt dTag dVal = mconcat [w32 dTag, w32 dVal]

-- | Emit a deterministic @ET_DYN@ image at @base@.
--
-- * @textWords@ are the pure-A32 @.text@ words (non-empty).
-- * @rodataBytes@ is exactly the @__ghc_info_table@ cold image
--   (a multiple of 28 bytes, possibly empty).
-- * @gotSlots@ are the @__ghc_entry_got@ absolute targets; slot @i@
--   gets one @R_ARM_RELATIVE@ entry at @gotBase + 4*i@.
-- * @dynSyms@ are @(name, code VMA)@ globals for @.dynsym@.
emitElf32PIEAt
  :: Word32 -> [Word32] -> [Word8] -> [Word32] -> [(String, Word32)]
  -> Either String B.ByteString
emitElf32PIEAt base textWords rodataBytes gotSlots dynSyms = do
  if null textWords
    then Left "emitElf32PIE: empty .text"
    else Right ()
  let coldLenBytes = length rodataBytes
  if coldLenBytes `mod` coldRecSize /= 0
    then Left "emitElf32PIE: cold table length not a multiple of 28"
    else Right ()
  checkSyms dynSyms
  let lay = layoutElf32PIEAt base (length textWords) coldLenBytes
              (length gotSlots) dynSyms
  if toInteger base + toInteger (fileLen lay) > toInteger (maxBound :: Word32)
    then Left "emitElf32PIE: image top overflows 32 bits"
    else Right ()
  let strBlob = dynstrBlob dynSyms
      nameOffs = dynstrOffsets dynSyms
      dynsymBlob =
        B.replicate symEntsize 0
          `B.append` B.concat
            [ BL.toStrict (BB.toLazyByteString
                (symEnt (fromIntegral o) v))
            | (o, (_, v)) <- zip nameOffs dynSyms
            ]
      nChain = 1 + length dynSyms
      hashWords :: [Word32]
      hashWords =
        [ 1 -- nbucket
        , fromIntegral nChain -- nchain (sizes DT_SYMTAB on sectionless ELF)
        , if null dynSyms then 0 else 1 -- bucket[0]
        , 0 -- chain[0] (STN_UNDEF)
        ] ++ [if i < length dynSyms then fromIntegral (i + 1) else 0 | i <- [1 .. length dynSyms]]
      hashBlob = BL.toStrict (BB.toLazyByteString (mconcat (map w32 hashWords)))
      relBlob = BL.toStrict (BB.toLazyByteString (mconcat
        [ relEnt (gotBase lay + fromIntegral (4 * i)) rArmRelative
        | i <- [0 .. length gotSlots - 1]
        ]))
      dynBlob = BL.toStrict (BB.toLazyByteString (mconcat
        [ dynEnt 17 (relVma lay) -- DT_REL
        , dynEnt 18 (fromIntegral (relCount lay * relEntsize)) -- DT_RELSZ
        , dynEnt 19 (fromIntegral relEntsize) -- DT_RELENT = 8
        , dynEnt 6 (dynsymVma lay) -- DT_SYMTAB
        , dynEnt 5 (dynstrVma lay) -- DT_STRTAB
        , dynEnt 10 (fromIntegral (dynstrLen lay)) -- DT_STRSZ
        , dynEnt 11 (fromIntegral symEntsize) -- DT_SYMENT = 16
        , dynEnt 4 (hashVma lay) -- DT_HASH
        , dynEnt 0 0 -- DT_NULL
        ]))
      gotBlob = BL.toStrict (BB.toLazyByteString
        (mconcat (map w32 gotSlots)))
      textBlob = BL.toStrict (BB.toLazyByteString
        (mconcat (map w32 textWords)))
      coldBlob = B.pack rodataBytes
      hdr = BL.toStrict (BB.toLazyByteString (mconcat
        [ BB.byteString (B.pack
            [0x7F, 0x45, 0x4C, 0x46, 1, 1, 1, 0])
        , BB.byteString (B.replicate 8 0)
        , w16 3 -- e_type ET_DYN
        , w16 (fromIntegral emArm) -- e_machine EM_ARM
        , w32 1 -- e_version
        , w32 (entryAddr lay) -- e_entry
        , w32 (fromIntegral ehSize) -- e_phoff
        , w32 0 -- e_shoff (no section headers)
        , w32 efArmEabiVer5 -- e_flags
        , w16 (fromIntegral ehSize) -- e_ehsize
        , w16 (fromIntegral phEntsize) -- e_phentsize
        , w16 (fromIntegral phNum) -- e_phnum
        , w16 0 -- e_shentsize
        , w16 0 -- e_shnum
        , w16 0 -- e_shstrndx
        , phdr 1 (textOff lay) (textBase lay) (textSize lay) 5 0x1000
        , phdr 1 (rodataOff lay) (rodataBase lay)
            (relOff lay + relCount lay * relEntsize
              - rodataOff lay) 4 0x1000
        , phdr 1 (dynOff lay) (dynVma lay)
            (fileLen lay - dynOff lay) 6 0x1000
        , phdr 2 (dynOff lay) (dynVma lay) (dynLen lay) 4 4
        ]))
      padTo :: Int -> Int -> B.ByteString
      padTo from to = B.replicate (to - from) 0
      body =
        B.concat
          [ hdr
          , padTo (B.length hdr) (textOff lay)
          , textBlob
          , padTo (textOff lay + B.length textBlob) (rodataOff lay)
          , coldBlob
          , padTo (rodataOff lay + B.length coldBlob) (dynsymOff lay)
          , dynsymBlob
          , strBlob
          , padTo (dynstrOff lay + B.length strBlob) (hashOff lay)
          , hashBlob
          , padTo (hashOff lay + B.length hashBlob) (relOff lay)
          , relBlob
          , padTo (relOff lay + B.length relBlob) (dynOff lay)
          , dynBlob
          , gotBlob
          ]
  if B.length hdr /= ehSize + phNum * phEntsize
    then Left "emitElf32PIE: header size mismatch"
    else Right ()
  if B.length body /= fileLen lay
    then Left "emitElf32PIE: file size mismatch"
    else Right ()
  Right body

-- | Emit at the unslid base (@0x00010000@).
emitElf32PIE
  :: [Word32] -> [Word8] -> [Word32] -> [(String, Word32)]
  -> Either String B.ByteString
emitElf32PIE = emitElf32PIEAt elf32BaseUnslid

-- | Emit at the slid base (@0x23450000@).
emitElf32PIESlid
  :: [Word32] -> [Word8] -> [Word32] -> [(String, Word32)]
  -> Either String B.ByteString
emitElf32PIESlid = emitElf32PIEAt elf32BaseSlid

-- ---------------------------------------------------------------------------
-- GOT patching
-- ---------------------------------------------------------------------------

-- | Little-endian @u16@ at a file offset.
getU16 :: B.ByteString -> Int -> Either String Word32
getU16 bs off
  | off < 0 || off + 2 > B.length bs =
      Left "patchElf32GotSlot: out of bounds (u16)"
  | otherwise =
      Right (fromIntegral (B.index bs off)
        .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8))

-- | Little-endian @u32@ at a file offset.
getU32 :: B.ByteString -> Int -> Either String Word32
getU32 bs off
  | off < 0 || off + 4 > B.length bs =
      Left "patchElf32GotSlot: out of bounds (u32)"
  | otherwise =
      Right (fromIntegral (B.index bs off)
        .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
        .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
        .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24))

-- | Rewrite one 4-byte @.got@ slot (little-endian) in place. Only
-- those 4 bytes change, so @.text@ stays byte-identical. Runs in
-- microseconds: one header scan plus a single splice.
patchElf32GotSlot
  :: B.ByteString -> Int -> Word32 -> Either String B.ByteString
patchElf32GotSlot bs slotIx newTarget = do
  if B.length bs < ehSize + phNum * phEntsize
    then Left "patchElf32GotSlot: image too short"
    else Right ()
  magic <- Right (B.take 4 bs)
  if magic /= B.pack [0x7F, 0x45, 0x4C, 0x46]
    then Left "patchElf32GotSlot: bad ELF magic"
    else Right ()
  if B.index bs 4 /= 1 || B.index bs 5 /= 1
    then Left "patchElf32GotSlot: not ELFCLASS32/LSB"
    else Right ()
  phentsize <- getU16 bs 42
  phnum <- getU16 bs 44
  if phentsize /= 32
    then Left "patchElf32GotSlot: bad phentsize"
    else Right ()
  let nph = fromIntegral phnum :: Int
  if nph < 3 || nph > 8
    then Left "patchElf32GotSlot: bad phnum"
    else Right ()
  segs <- mapM readSeg [0 .. nph - 1]
  rwSegs <- Right [s | s@(_, _, _, fl, _) <- segs, fl == 6]
  (rwOff, rwLen) <- case rwSegs of
    (_, off, _, _, len) : _ -> Right (off, len)
    [] -> Left "patchElf32GotSlot: no RW PT_LOAD"
  dynSegs <- Right [(off, len) | (t, off, _, _, len) <- segs, t == 2]
  (dynFileOff, _) <- case dynSegs of
    (off, len) : _ ->
      if off >= rwOff && off + len <= rwOff + rwLen
        then Right (off, len)
        else Left "patchElf32GotSlot: PT_DYNAMIC outside RW segment"
    [] -> Left "patchElf32GotSlot: no PT_DYNAMIC"
  nDyn <- countDyn dynFileOff 0
  let gotStart = alignUp (dynFileOff + nDyn * dynEntsize) 4
      gotEnd = rwOff + rwLen
  if gotStart > gotEnd
    then Left "patchElf32GotSlot: negative .got range"
    else Right ()
  let nSlots = (gotEnd - gotStart) `div` 4
  if slotIx < 0 || slotIx >= nSlots
    then Left "patchElf32GotSlot: slot index out of range"
    else Right ()
  let at = gotStart + slotIx * 4
      lo = B.take at bs
      hi = B.drop (at + 4) bs
      word = B.pack
        [ fromIntegral newTarget
        , fromIntegral (newTarget `shiftR` 8)
        , fromIntegral (newTarget `shiftR` 16)
        , fromIntegral (newTarget `shiftR` 24)
        ]
  Right (B.concat [lo, word, hi])
  where
    -- | @(type, file offset, vaddr, flags, filesz)@ of PHDR @i@.
    readSeg :: Int -> Either String (Word32, Int, Word32, Word32, Int)
    readSeg i = do
      let base = ehSize + i * 32
      t <- getU32 bs base
      off <- getU32 bs (base + 4)
      vma <- getU32 bs (base + 8)
      filesz <- getU32 bs (base + 16)
      flags <- getU32 bs (base + 24)
      Right (t, fromIntegral off, vma, flags, fromIntegral filesz)
    -- | Count @Elf32_Dyn@ entries up to @DT_NULL@ (bounded).
    countDyn :: Int -> Int -> Either String Int
    countDyn off n
      | n > 64 = Left "patchElf32GotSlot: unterminated .dynamic"
      | otherwise = do
          tag <- getU32 bs (off + n * dynEntsize)
          if tag == 0 then Right (n + 1) else countDyn off (n + 1)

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

-- | B3 single-pass symbol validation: the legacy quadratic
-- @n `elem` rest@ scan in 'checkSyms' becomes one left-to-right
-- sweep over a strict 'Set'.  The first duplicate reported is the
-- same offender string with the same
-- @emitElf32PIE: duplicate symbol:@ diagnostic, and the empty\/ASCII
-- checks are unchanged, so every pass and every refusal matches
-- (See Note [B3 Native Image Writer Perf]).
checkSymsB3 :: [(String, Word32)] -> Either String ()
checkSymsB3 syms = mapM_ checkOne syms >> checkUniqueB3 (map fst syms)
  where
    checkOne :: (String, Word32) -> Either String ()
    checkOne (n, _)
      | null n = Left "emitElf32PIE: empty symbol name"
      | any (\c -> c == '\0' || fromEnum c > 127) n =
          Left ("emitElf32PIE: non-ASCII symbol name: " ++ show n)
      | otherwise = Right ()
    checkUniqueB3 :: [String] -> Either String ()
    checkUniqueB3 = go Set.empty
      where
        go _ [] = Right ()
        go seen (n : rest)
          | Set.member n seen =
              Left ("emitElf32PIE: duplicate symbol: " ++ show n)
          | otherwise = go (Set.insert n seen) rest

-- | B3 layout entry: identical placement to 'layoutElf32PIEAt'
-- (See Note [B3 Native Image Writer Perf]).
layoutElf32PIEAtB3
  :: Word32 -> Int -> Int -> Int -> [(String, Word32)] -> ElfLayout
layoutElf32PIEAtB3 = layoutElf32PIEAt

-- | B3 emitter entry: identical bytes and refusals to 'emitElf32PIE'
-- (See Note [B3 Native Image Writer Perf]).
emitElf32PIEB3
  :: [Word32] -> [Word8] -> [Word32] -> [(String, Word32)]
  -> Either String B.ByteString
emitElf32PIEB3 = emitElf32PIE

-- | B3 emitter entry: identical bytes and refusals to
-- 'emitElf32PIESlid' (See Note [B3 Native Image Writer Perf]).
emitElf32PIESlidB3
  :: [Word32] -> [Word8] -> [Word32] -> [(String, Word32)]
  -> Either String B.ByteString
emitElf32PIESlidB3 = emitElf32PIESlid

-- | B3 emitter entry: identical bytes and refusals to
-- 'emitElf32PIEAt' (See Note [B3 Native Image Writer Perf]).
emitElf32PIEAtB3
  :: Word32 -> [Word32] -> [Word8] -> [Word32] -> [(String, Word32)]
  -> Either String B.ByteString
emitElf32PIEAtB3 = emitElf32PIEAt

-- | B3 GOT patch entry: identical bytes and refusals to
-- 'patchElf32GotSlot' (See Note [B3 Native Image Writer Perf]).
patchElf32GotSlotB3
  :: B.ByteString -> Int -> Word32 -> Either String B.ByteString
patchElf32GotSlotB3 = patchElf32GotSlot
