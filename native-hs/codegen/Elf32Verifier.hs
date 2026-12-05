-- SPDX-License-Identifier: Apache-2.0
-- | Independent structural verifier for the 'Elf32Writer' images.
--
-- 'parseElf32' bounds-safely decodes the ELF header, program headers,
-- dynamic table, relocations and symbol names into 'ElfInfo'.
-- 'verifyElf32' then checks the whole post-TNTC contract and returns
-- every violation as a 'String' (@[]@ means valid):
--
-- * magic @0x7FELF@, class @ELFCLASS32@ (1), data @ELFDATA2LSB@ (1),
--   version 1, type @ET_DYN@ (3), machine @EM_ARM@ (40),
--   flags @EF_ARM_EABI_VER5@ (@0x05000000@);
-- * @e_phoff@\/@e_phnum@ sane; all @PT_LOAD@ segments 0x1000-aligned
--   with congruent offset\/VMA; @W^X@ (no @PF_W@+@PF_X@ segment);
-- * @.got@ size matches the @.rel.dyn@ count and every relocation is
--   @R_ARM_RELATIVE@ (23) with a null symbol landing exactly on its
--   GOT slot;
-- * the embedded @__ghc_info_table@ cold region (the @PT_LOAD@ @R@
--   bytes preceding @DT_SYMTAB@) round-trips through
--   'GotInfoLayout.coldTableFromBytes';
-- * the entry address lies inside the @R|X@ @.text@ range.
module Elf32Verifier
  ( ElfSeg (..)
  , ElfRel (..)
  , ElfInfo (..)
  , parseElf32
  , verifyElf32
  -- * B3 O(N log N) check helpers (See Note [B3 BcoV2 Arm32 Perf]).
  , getCStringB3
  , overlapsSortedB3
  , checkRelocsB3
  , checkInfoB3
  , verifyElf32B3
  ) where

import qualified Data.ByteString as B
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.List (sortBy)
import Data.Ord (comparing)
import Data.Word (Word32)
import GotInfoLayout (coldEntrySize, coldTableFromBytes, coldTableToBytes)

-- | One decoded program header.
data ElfSeg = ElfSeg
  { segType :: !Word32
  , segOff :: !Int
  , segVma :: !Word32
  , segFilesz :: !Int
  , segMemsz :: !Int
  , segFlags :: !Word32
  , segAlign :: !Word32
  } deriving (Eq, Show)

-- | One decoded @Elf32_Rel@ entry.
data ElfRel = ElfRel
  { relOffset :: !Word32
  , relSym :: !Word32
  , relType :: !Word32
  } deriving (Eq, Show)

-- | Facts extracted from an image: entry address, load base,
-- segments, relocations, text\/GOT placement, the cold-table byte
-- length and the dynamic symbols.
data ElfInfo = ElfInfo
  { eiEntry :: !Word32
  , eiBase :: !Word32
  , eiSegments :: ![ElfSeg]
  , eiRelocs :: ![ElfRel]
  , eiTextVma :: !Word32
  , eiTextSize :: !Int
  , eiGotVma :: !Word32
  , eiGotSize :: !Int
  , eiColdLen :: !Int
  , eiColdBytes :: !B.ByteString
  , eiDynSyms :: ![(String, Word32)]
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Safe readers
-- ---------------------------------------------------------------------------

-- | Little-endian @u16@ at a file offset.
getU16 :: B.ByteString -> Int -> Either String Word32
getU16 bs off
  | off < 0 || off + 2 > B.length bs = Left "elf32: out of bounds (u16)"
  | otherwise =
      Right (fromIntegral (B.index bs off)
        .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8))

-- | Little-endian @u32@ at a file offset.
getU32 :: B.ByteString -> Int -> Either String Word32
getU32 bs off
  | off < 0 || off + 4 > B.length bs = Left "elf32: out of bounds (u32)"
  | otherwise =
      Right (fromIntegral (B.index bs off)
        .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
        .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
        .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24))

-- | Raw slice at a file range.
getBytes :: B.ByteString -> Int -> Int -> Either String B.ByteString
getBytes bs off len
  | off < 0 || len < 0 || off + len > B.length bs =
      Left "elf32: out of bounds (bytes)"
  | otherwise = Right (B.take len (B.drop off bs))

-- | NUL-terminated string at a file offset (bounded).
getCString :: B.ByteString -> Int -> Either String String
getCString bs off = go off []
  where
    go :: Int -> [Char] -> Either String String
    go i acc
      | i >= B.length bs = Left "elf32: unterminated string"
      | B.index bs i == 0 = Right (reverse acc)
      | length acc > 512 = Left "elf32: string too long"
      | otherwise =
          go (i + 1) (toEnum (fromIntegral (B.index bs i) :: Int) : acc)

-- ---------------------------------------------------------------------------
-- Decoding
-- ---------------------------------------------------------------------------

-- | Decode one @Elf32_Phdr@ at a file offset (32-bit field order:
-- type, offset, vaddr, paddr, filesz, memsz, flags, align).
readSeg :: B.ByteString -> Int -> Either String ElfSeg
readSeg bs base = do
  t <- getU32 bs base
  off <- getU32 bs (base + 4)
  vma <- getU32 bs (base + 8)
  filesz <- getU32 bs (base + 16)
  memsz <- getU32 bs (base + 20)
  flags <- getU32 bs (base + 24)
  align <- getU32 bs (base + 28)
  Right (ElfSeg t (fromIntegral off) vma (fromIntegral filesz)
    (fromIntegral memsz) flags align)

-- | File offset of the byte with VMA @vma@ inside @seg@.
vmaToOff :: ElfSeg -> Word32 -> Either String Int
vmaToOff seg vma
  | vma < segVma seg = Left "elf32: vma below segment"
  | fromIntegral (vma - segVma seg) >= segFilesz seg =
      Left "elf32: vma past segment end"
  | otherwise = Right (segOff seg + fromIntegral (vma - segVma seg))

-- | Find the @PT_LOAD@ segment containing a VMA.
segForVma :: [ElfSeg] -> Word32 -> Either String ElfSeg
segForVma segs vma =
  case [s | s <- segs, segType s == 1
        , vma >= segVma s
        , vma - segVma s < fromIntegral (segFilesz s)] of
    (s : _) -> Right s
    [] -> Left "elf32: vma outside any PT_LOAD"

-- | Decode the image into 'ElfInfo'. Bounds violations fail; value
-- contract checks belong to 'verifyElf32'.
parseElf32 :: B.ByteString -> Either String ElfInfo
parseElf32 bs = do
  if B.length bs < 52
    then Left "elf32: image shorter than Elf32_Ehdr"
    else Right ()
  magic <- getBytes bs 0 4
  if magic /= B.pack [0x7F, 0x45, 0x4C, 0x46]
    then Left "elf32: bad magic (want 0x7F 'E' 'L' 'F')"
    else Right ()
  if B.index bs 4 /= 1
    then Left "elf32: bad class (want ELFCLASS32 = 1)"
    else Right ()
  if B.index bs 5 /= 1
    then Left "elf32: bad data (want ELFDATA2LSB = 1)"
    else Right ()
  if B.index bs 6 /= 1
    then Left "elf32: bad ident version (want 1)"
    else Right ()
  eType <- getU16 bs 16
  eMachine <- getU16 bs 18
  eVersion <- getU32 bs 20
  eEntry <- getU32 bs 24
  ePhoff <- getU32 bs 28
  eFlags <- getU32 bs 36
  ePhentsize <- getU16 bs 42
  ePhnum <- getU16 bs 44
  if eType /= 3 then Left "elf32: bad e_type (want ET_DYN = 3)" else Right ()
  if eMachine /= 40 then Left "elf32: bad e_machine (want EM_ARM = 40)" else Right ()
  if eVersion /= 1 then Left "elf32: bad e_version (want 1)" else Right ()
  if eFlags /= 0x05000000
    then Left "elf32: bad e_flags (want EF_ARM_EABI_VER5 = 0x05000000)"
    else Right ()
  if ePhentsize /= 32 then Left "elf32: bad e_phentsize (want 32)" else Right ()
  let nph = fromIntegral ePhnum :: Int
  if nph < 3 || nph > 4
    then Left "elf32: bad e_phnum (want 3-4)"
    else Right ()
  let phoff = fromIntegral ePhoff :: Int
  if phoff < 0 || phoff + nph * 32 > B.length bs
    then Left "elf32: phdrs out of bounds"
    else Right ()
  segs <- mapM (readSeg bs) [phoff + 32 * i | i <- [0 .. nph - 1]]
  mapM_ checkSegBounds segs
  loads <- Right [s | s <- segs, segType s == 1]
  dynSegs <- Right [s | s <- segs, segType s == 2]
  -- Roles are positional by file offset (text, rodata, data); exact
  -- flag values are a 'verifyElf32' contract check, so flag
  -- corruptions report as W^X/flag violations, not missing segments.
  -- The three-way match below is total: any other arity fails closed
  -- with the same contract message.
  let sorted = sortBy (comparing segOff) loads
  (rxSeg, rSeg, rwSeg) <- case sorted of
    [a, b, c] -> Right (a, b, c)
    _ -> Left "elf32: want exactly 3 PT_LOAD segments"
  dynSeg <- case dynSegs of
    (s : _) -> Right s
    [] -> Left "elf32: no PT_DYNAMIC segment"
  let base = segVma rxSeg - fromIntegral (segOff rxSeg) :: Word32
  dynFileOff <- Right (segOff dynSeg)
  dynLen <- Right (segFilesz dynSeg)
  if dynLen `mod` 8 /= 0
    then Left "elf32: PT_DYNAMIC size not a multiple of 8"
    else Right ()
  if dynLen < 8 || dynLen > 33 * 8
    then Left "elf32: implausible PT_DYNAMIC size"
    else Right ()
  dynTags <- mapM (readDyn bs dynFileOff) [0 .. dynLen `div` 8 - 1]
  case reverse dynTags of
    [] -> Left "elf32: empty .dynamic"
    (t : _) ->
      if fst t /= 0
        then Left "elf32: .dynamic not DT_NULL terminated"
        else Right ()
  let need :: Word32 -> String -> Either String Word32
      need tag what = case lookup tag dynTags of
        Nothing -> Left ("elf32: missing dynamic tag " ++ what)
        Just v -> Right v
  relVma <- need 17 "DT_REL"
  relSz <- need 18 "DT_RELSZ"
  relEnt <- need 19 "DT_RELENT"
  symVma <- need 6 "DT_SYMTAB"
  strVma <- need 5 "DT_STRTAB"
  strSz <- need 10 "DT_STRSZ"
  symEnt <- need 11 "DT_SYMENT"
  if relEnt /= 8 then Left "elf32: bad DT_RELENT (want 8)" else Right ()
  if symEnt /= 16 then Left "elf32: bad DT_SYMENT (want 16)" else Right ()
  if relSz `mod` 8 /= 0
    then Left "elf32: DT_RELSZ not a multiple of 8"
    else Right ()
  let nRel = fromIntegral (relSz `div` 8) :: Int
  relSeg <- segForVma segs relVma
  relOff <- vmaToOff relSeg relVma
  if relOff + fromIntegral relSz > segOff relSeg + segFilesz relSeg
    then Left "elf32: .rel.dyn past segment end"
    else Right ()
  relocs <- mapM (readRel bs relOff) [0 .. nRel - 1]
  symSeg <- segForVma segs symVma
  symOff <- vmaToOff symSeg symVma
  strSeg <- segForVma segs strVma
  strOffI <- vmaToOff strSeg strVma
  let strLen = fromIntegral strSz :: Int
  if strOffI + strLen > B.length bs
    then Left "elf32: .dynstr out of bounds"
    else Right ()
  if symOff >= B.length bs
    then Left "elf32: .dynsym out of bounds"
    else Right ()
  -- The .dynsym extends up to the .dynstr when both share the R
  -- segment; otherwise bound it by the segment end.
  let symEnd = if segType symSeg == segType strSeg
                && segOff symSeg == segOff strSeg
              then min strOffI (segOff symSeg + segFilesz symSeg)
              else segOff symSeg + segFilesz symSeg
      symLen = symEnd - symOff
  if symLen < 16 || symLen `mod` 16 /= 0
    then Left "elf32: bad .dynsym size"
    else Right ()
  let nSym = symLen `div` 16
  syms <- mapM (readSym bs symOff strOffI strLen) [0 .. nSym - 1]
  restSyms <- case syms of
    (name, val) : rest ->
      if null name && val == 0
        then Right rest
        else Left "elf32: .dynsym null entry not null"
    [] -> Left "elf32: empty .dynsym"
  gotOffI <- Right (dynFileOff + dynLen)
  let gotPadded = (gotOffI + 3) `div` 4 * 4
  if gotPadded > segOff rwSeg + segFilesz rwSeg
    then Left "elf32: .got past RW segment end"
    else Right ()
  let gotLen = segOff rwSeg + segFilesz rwSeg - gotPadded
  if gotLen `mod` 4 /= 0
    then Left "elf32: .got size not a multiple of 4"
    else Right ()
  let gotVma = segVma rwSeg + fromIntegral (gotPadded - segOff rwSeg) :: Word32
  -- Cold region: R segment bytes preceding .dynsym.
  let coldLenI = symOff - segOff rSeg
  if coldLenI < 0
    then Left "elf32: .dynsym before R segment start"
    else Right ()
  coldBytes <- getBytes bs (segOff rSeg) coldLenI
  Right (ElfInfo
    { eiEntry = eEntry
    , eiBase = base
    , eiSegments = segs
    , eiRelocs = relocs
    , eiTextVma = segVma rxSeg
    , eiTextSize = segFilesz rxSeg
    , eiGotVma = gotVma
    , eiGotSize = gotLen
    , eiColdLen = coldLenI
    , eiColdBytes = coldBytes
    , eiDynSyms = restSyms
    })
  where
    checkSegBounds :: ElfSeg -> Either String ()
    checkSegBounds s =
      if segOff s < 0 || segFilesz s < 0
        || segOff s + segFilesz s > B.length bs
        then Left "elf32: segment out of bounds"
        else Right ()
    -- | One @Elf32_Dyn@ entry @(tag, value)@.
    readDyn :: B.ByteString -> Int -> Int -> Either String (Word32, Word32)
    readDyn b dynOff i = do
      tag <- getU32 b (dynOff + 8 * i)
      val <- getU32 b (dynOff + 8 * i + 4)
      Right (tag, val)
    -- | One @Elf32_Rel@ entry.
    readRel :: B.ByteString -> Int -> Int -> Either String ElfRel
    readRel b base i = do
      off <- getU32 b (base + 8 * i)
      info <- getU32 b (base + 8 * i + 4)
      Right (ElfRel off (info `shiftR` 8) (info .&. 0xFF))
    -- | One @Elf32_Sym@ @(name, value)@.
    readSym
      :: B.ByteString -> Int -> Int -> Int -> Int
      -> Either String (String, Word32)
    readSym b symBase strBase strL i = do
      let off = symBase + 16 * i
      stName <- getU32 b off
      stValue <- getU32 b (off + 4)
      if fromIntegral stName >= strL
        then Left "elf32: st_name outside .dynstr"
        else Right ()
      nm <- getCString b (strBase + fromIntegral stName)
      Right (nm, stValue)

-- ---------------------------------------------------------------------------
-- Contract verification
-- ---------------------------------------------------------------------------

-- | Check the full post-TNTC contract, returning every violation
-- (@[]@ means valid). Parse failures surface as a singleton list.
verifyElf32 :: B.ByteString -> [String]
verifyElf32 bs = case parseElf32 bs of
  Left err -> [err]
  Right info -> checkInfo info

-- | All semantic checks over a decoded image.
checkInfo :: ElfInfo -> [String]
checkInfo info =
  concat
    [ checkAlign
    , checkFlags
    , checkWx
    , checkBase
    , checkOverlap
    , checkMemsz
    , checkEntry
    , checkText
    , checkRelocs
    , checkCold
    , checkSyms
    ]
  where
    segs = eiSegments info
    loads = [s | s <- segs, segType s == 1]
    -- Every PT_LOAD is 0x1000-aligned with congruent offset/VMA.
    checkAlign :: [String]
    checkAlign =
      [ "elf32: LOAD segment not 0x1000-aligned"
      | s <- loads
      , segAlign s /= 0x1000
          || fromIntegral (segOff s) `mod` (0x1000 :: Word32)
              /= segVma s `mod` 0x1000
      ]
    -- Exact flag sets: R|X text, R rodata, R|W dynamic+got.
    checkFlags :: [String]
    checkFlags = case sortBy (comparing segOff) loads of
      [rxSeg, rSeg, rwSeg] ->
        [ "elf32: text flags want R|X (5), got " ++ show (segFlags rxSeg)
        | segFlags rxSeg /= 5
        ]
          ++ [ "elf32: rodata flags want R (4), got " ++ show (segFlags rSeg)
             | segFlags rSeg /= 4
             ]
          ++ [ "elf32: data flags want R|W (6), got " ++ show (segFlags rwSeg)
             | segFlags rwSeg /= 6
             ]
      _ -> ["elf32: want exactly 3 PT_LOAD segments"]
    -- W^X: no segment is both writable and executable.
    checkWx :: [String]
    checkWx =
      [ "elf32: W^X violation: segment is writable and executable"
      | s <- segs
      , segFlags s .&. 3 == 3
      ]
    -- One common load base, 0x1000-aligned.
    checkBase :: [String]
    checkBase =
      let bases = [segVma s - fromIntegral (segOff s) | s <- loads] :: [Word32]
       in [ "elf32: PT_LOAD segments disagree on load base"
          | any (/= eiBase info) bases
          ]
          ++ [ "elf32: load base not 0x1000-aligned"
             | eiBase info `mod` 0x1000 /= 0
             ]
    -- LOAD file ranges are pairwise disjoint.
    checkOverlap :: [String]
    checkOverlap =
      [ "elf32: overlapping PT_LOAD file ranges"
      | (a, b) <- pairs loads
      , segOff a < segOff b + segFilesz b
          && segOff b < segOff a + segFilesz a
      ]
    -- Entry lies inside the R|X text range.
    checkEntry :: [String]
    checkEntry =
      [ "elf32: entry outside .text range"
      | eiEntry info < eiTextVma info
          || eiEntry info - eiTextVma info
              >= fromIntegral (eiTextSize info)
      ]
    -- Text is non-empty and word-aligned.
    checkText :: [String]
    checkText =
      [ "elf32: empty .text" | eiTextSize info <= 0 ]
        ++ [ "elf32: .text size not a multiple of 4"
           | eiTextSize info `mod` 4 /= 0
           ]
    -- GOT size matches reloc count; every reloc is R_ARM_RELATIVE
    -- with a null symbol covering exactly its GOT slot.
    checkRelocs :: [String]
    checkRelocs =
      let nRel = length (eiRelocs info)
          nSlots = eiGotSize info `div` 4
       in [ "elf32: .got size / reloc count mismatch"
          | eiGotSize info `mod` 4 /= 0 || nSlots /= nRel
          ]
          ++ concat
            [ checkOne i r
            | (i, r) <- zip [0 :: Int ..] (eiRelocs info)
            ]
      where
        checkOne :: Int -> ElfRel -> [String]
        checkOne i r =
          [ "elf32: reloc "
              ++ show i
              ++ " is not R_ARM_RELATIVE with null symbol"
          | relType r /= 23 || relSym r /= 0
          ]
            ++ [ "elf32: reloc "
                   ++ show i
                   ++ " offset outside .got slot"
               | relOffset r
                   /= eiGotVma info + fromIntegral (4 * i)
               ]
    -- The embedded cold region round-trips through GotInfoLayout.
    checkCold :: [String]
    checkCold
      | eiColdLen info `mod` coldEntrySize /= 0 =
          ["elf32: cold region length not a multiple of 28"]
      | eiColdLen info == 0 = []
      | otherwise = case coldTableFromBytes (eiColdBytes info) 0 of
          Left err -> ["elf32: cold table decode failed: " ++ err]
          Right coldPairs ->
            [ "elf32: cold table roundtrip mismatch"
            | coldTableToBytes coldPairs /= eiColdBytes info
            ]
    -- No BSS: every segment is fully file-backed.
    checkMemsz :: [String]
    checkMemsz =
      [ "elf32: segment filesz /= memsz"
      | s <- segs
      , segFilesz s /= segMemsz s
      ]
    -- Dynamic symbol names are non-empty (the null entry is
    -- already validated by 'parseElf32').
    checkSyms :: [String]
    checkSyms =
      [ "elf32: empty dynamic symbol name at index " ++ show i
      | (i, (n, _)) <- zip [1 :: Int ..] (eiDynSyms info)
      , null n
      ]

-- | All unordered pairs.
pairs :: [a] -> [(a, a)]
pairs [] = []
pairs (x : xs) = [(x, y) | y <- xs] ++ pairs xs

-- ---------------------------------------------------------------------------
-- B3 O(N log N) check helpers.
-- ---------------------------------------------------------------------------
--
-- Note [B3 BcoV2 Arm32 Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The legacy paths above rescan per byte and per pair: 'getCString'
-- calls @length@ on the accumulator per character, 'checkOverlap'
-- enumerates all @(a, b)@ pairs via 'pairs' (quadratic in the segment
-- count), and 'checkRelocs' concatenates one message list per
-- relocation.
--
-- The @B3@ entry points below return exactly identical results while
-- replacing the rescans with bounded single passes: 'getCStringB3'
-- counts with a strict 'Int' counter, 'overlapsSortedB3' sorts once
-- and only tests pairs that can overlap (later segments start past
-- the current segment's end, so they are skipped by 'takeWhile'),
-- and 'checkRelocsB3' accumulates messages through a difference
-- list. 'checkInfoB3' assembles the full contract from the same
-- sub-checks, so 'verifyElf32B3' agrees with 'verifyElf32' on every
-- input up to overlap-message order (identical strings and
-- multiplicities otherwise), including every fail-closed message. No
-- new flags, no benchmark-name special-casing (INV-QUAL-006); output
-- is deterministic across runs and platforms. See Note [B3 BcoV2
-- Arm32 Perf].

-- | NUL-terminated string at a file offset (bounded). Identical
-- output to 'getCString'; the length bound is a strict counter
-- instead of @length acc@ per character.
getCStringB3 :: B.ByteString -> Int -> Either String String
getCStringB3 bs off = go off [] 0
  where
    go :: Int -> [Char] -> Int -> Either String String
    go i acc n
      | i >= B.length bs = Left "elf32: unterminated string"
      | B.index bs i == 0 = Right (reverse acc)
      | n > 512 = Left "elf32: string too long"
      | otherwise =
          go (i + 1) (toEnum (fromIntegral (B.index bs i) :: Int) : acc) (n + 1)

-- | LOAD file-range overlap violations over segments sorted once by
-- file offset. Same violation multiset as the legacy @checkOverlap@:
-- every unordered pair is tested exactly once ('takeWhile' only skips
-- pairs that cannot overlap, since later segments start at or past
-- the bound); message order follows sorted file offsets rather than
-- input order.
overlapsSortedB3 :: [ElfSeg] -> [String]
overlapsSortedB3 loads = go (sortBy (comparing segOff) loads)
  where
    go [] = []
    go (a : rest) =
      [ "elf32: overlapping PT_LOAD file ranges"
      | b <- takeWhile inRange rest
      , overlaps b
      ]
      ++ go rest
      where
        inRange b = segOff b < segOff a + segFilesz a
        overlaps b =
          segOff a < segOff b + segFilesz b
            && segOff b < segOff a + segFilesz a

-- | GOT\/relocation contract violations in one indexed pass.
-- Identical output to the legacy @checkRelocs@; messages accumulate
-- through a difference list instead of one @concat@ over per-reloc
-- lists.
checkRelocsB3 :: Word32 -> Int -> [ElfRel] -> [String]
checkRelocsB3 gotVma gotSize relocs =
  sizeErr ++ go 0 relocs id
  where
    nRel = length relocs
    nSlots = gotSize `div` 4
    sizeErr =
      [ "elf32: .got size / reloc count mismatch"
      | gotSize `mod` 4 /= 0 || nSlots /= nRel
      ]
    go _ [] dl = dl []
    go i (r : rs) dl = go (i + 1) rs (dl . (checkOneB3 i r ++))
    checkOneB3 :: Int -> ElfRel -> [String]
    checkOneB3 i r =
      [ "elf32: reloc "
          ++ show i
          ++ " is not R_ARM_RELATIVE with null symbol"
      | relType r /= 23 || relSym r /= 0
      ]
        ++ [ "elf32: reloc "
               ++ show i
               ++ " offset outside .got slot"
           | relOffset r
               /= gotVma + fromIntegral (4 * i)
           ]

-- | All semantic checks over a decoded image. Identical output to
-- 'checkInfo' on every input.
checkInfoB3 :: ElfInfo -> [String]
checkInfoB3 info = concat
  [ checkAlignB3
  , checkFlagsB3
  , checkWxB3
  , checkBaseB3
  , overlapsSortedB3 loadsB3
  , checkMemszB3
  , checkEntryB3
  , checkTextB3
  , checkRelocsB3 (eiGotVma info) (eiGotSize info) (eiRelocs info)
  , checkColdB3
  , checkSymsB3
  ]
  where
    segsB3 = eiSegments info
    loadsB3 = [s | s <- segsB3, segType s == 1]
    checkAlignB3 :: [String]
    checkAlignB3 =
      [ "elf32: LOAD segment not 0x1000-aligned"
      | s <- loadsB3
      , segAlign s /= 0x1000
          || fromIntegral (segOff s) `mod` (0x1000 :: Word32)
              /= segVma s `mod` 0x1000
      ]
    checkFlagsB3 :: [String]
    checkFlagsB3 = case sortBy (comparing segOff) loadsB3 of
      [rxSeg, rSeg, rwSeg] ->
        [ "elf32: text flags want R|X (5), got " ++ show (segFlags rxSeg)
        | segFlags rxSeg /= 5
        ]
          ++ [ "elf32: rodata flags want R (4), got " ++ show (segFlags rSeg)
             | segFlags rSeg /= 4
             ]
          ++ [ "elf32: data flags want R|W (6), got " ++ show (segFlags rwSeg)
             | segFlags rwSeg /= 6
             ]
      _ -> ["elf32: want exactly 3 PT_LOAD segments"]
    checkWxB3 :: [String]
    checkWxB3 =
      [ "elf32: W^X violation: segment is writable and executable"
      | s <- segsB3
      , segFlags s .&. 3 == 3
      ]
    checkBaseB3 :: [String]
    checkBaseB3 =
      let bases = [segVma s - fromIntegral (segOff s) | s <- loadsB3] :: [Word32]
       in [ "elf32: PT_LOAD segments disagree on load base"
          | any (/= eiBase info) bases
          ]
          ++ [ "elf32: load base not 0x1000-aligned"
             | eiBase info `mod` 0x1000 /= 0
             ]
    checkMemszB3 :: [String]
    checkMemszB3 =
      [ "elf32: segment filesz /= memsz"
      | s <- segsB3
      , segFilesz s /= segMemsz s
      ]
    checkEntryB3 :: [String]
    checkEntryB3 =
      [ "elf32: entry outside .text range"
      | eiEntry info < eiTextVma info
          || eiEntry info - eiTextVma info
              >= fromIntegral (eiTextSize info)
      ]
    checkTextB3 :: [String]
    checkTextB3 =
      [ "elf32: empty .text" | eiTextSize info <= 0 ]
        ++ [ "elf32: .text size not a multiple of 4"
           | eiTextSize info `mod` 4 /= 0
           ]
    checkColdB3 :: [String]
    checkColdB3
      | eiColdLen info `mod` coldEntrySize /= 0 =
          ["elf32: cold region length not a multiple of 28"]
      | eiColdLen info == 0 = []
      | otherwise = case coldTableFromBytes (eiColdBytes info) 0 of
          Left err -> ["elf32: cold table decode failed: " ++ err]
          Right coldPairs ->
            [ "elf32: cold table roundtrip mismatch"
            | coldTableToBytes coldPairs /= eiColdBytes info
            ]
    checkSymsB3 :: [String]
    checkSymsB3 =
      [ "elf32: empty dynamic symbol name at index " ++ show i
      | (i, (n, _)) <- zip [1 :: Int ..] (eiDynSyms info)
      , null n
      ]

-- | Check the full post-TNTC contract through the B3 path. Agrees
-- with 'verifyElf32' on every input.
verifyElf32B3 :: B.ByteString -> [String]
verifyElf32B3 bs = case parseElf32 bs of
  Left err -> [err]
  Right info -> checkInfoB3 info
