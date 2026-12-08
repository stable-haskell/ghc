-- SPDX-License-Identifier: Apache-2.0
-- | Structural verifier for 'Rv64ElfEmit' images plus @.got@ hot-patching.
--
-- Checks the ELF magic\/class\/data\/version, @ET_DYN@, @EM_RISCV@, section
-- bounds, the cold table (size a multiple of 28 with a zero pad byte per
-- record), @.got@ 8-byte alignment with each slot inside a @.text@-resolved
-- @JAL@\/@AUIPC@ range or equal to a known symbol VMA, and @.rela.dyn@
-- coverage (one @R_RISCV_RELATIVE@ entry per slot with @r_addend@ equal to
-- the slot value). 'patchRv64GotSlot' rewrites a slot and its @.rela.dyn@
-- addend while leaving @.text@ untouched. Self-contained: only @base@ and
-- @bytestring@.
module Rv64ElfVerifier
  ( Rv64ElfInfo (..)
  , verifyRv64ElfPie
  , patchRv64GotSlot
  , slotCovered
  ) where

import qualified Data.ByteString as B
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8, Word32, Word64)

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
-- reorder output. In this module GOT-slot coverage consults one
-- strict symbol-VMA 'Set' built per image instead of scanning the
-- symbol list per slot, and the RELA addend audit consults one indexed
-- slot 'Map' instead of @drop j@ per entry. See Note [B3 Arch Elf Perf].

-- | Facts extracted from a verified image.
data Rv64ElfInfo = Rv64ElfInfo
  { reiEntry :: Word64
  , reiTextVma :: Word64
  , reiTextOff :: Int
  , reiTextSize :: Int
  , reiGotVma :: Word64
  , reiGotOff :: Int
  , reiGotSize :: Int
  , reiColdOff :: Int
  , reiColdSize :: Int
  , reiSymbols :: [(String, Word64)]
  }
  deriving (Eq, Show)

-- ------------------------------------------------------------ byte readers

getU16 :: B.ByteString -> Int -> Either String Word32
getU16 bs off
  | off < 0 || off + 2 > B.length bs = Left "rv64elf-pie: out of bounds (u16)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
        )

getU32 :: B.ByteString -> Int -> Either String Word32
getU32 bs off
  | off < 0 || off + 4 > B.length bs = Left "rv64elf-pie: out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

getU64 :: B.ByteString -> Int -> Either String Word64
getU64 bs off
  | off < 0 || off + 8 > B.length bs = Left "rv64elf-pie: out of bounds (u64)"
  | otherwise = do
      lo <- getU32 bs off
      hi <- getU32 bs (off + 4)
      Right (fromIntegral lo .|. (fromIntegral hi `shiftL` 32))

getBytes :: B.ByteString -> Int -> Int -> Either String B.ByteString
getBytes bs off len
  | off < 0 || len < 0 || off + len > B.length bs = Left "rv64elf-pie: out of bounds (bytes)"
  | otherwise = Right (B.take len (B.drop off bs))

getCString :: B.ByteString -> Int -> Either String String
getCString bs off = go off []
  where
    go i acc
      | i >= B.length bs = Left "rv64elf-pie: unterminated string"
      | B.index bs i == 0 = Right (reverse acc)
      | length acc > 512 = Left "rv64elf-pie: string too long"
      | otherwise = go (i + 1) (toEnum (fromIntegral (B.index bs i)) : acc)

word64LE :: Word64 -> B.ByteString
word64LE v = B.pack [fromIntegral ((v `shiftR` (8 * i)) .&. 0xFF) | i <- [0 .. 7 :: Int]]

replace64 :: B.ByteString -> Int -> Word64 -> Either String B.ByteString
replace64 bs off v
  | off < 0 || off + 8 > B.length bs = Left "rv64elf-pie: patch out of bounds"
  | otherwise = Right (B.concat [B.take off bs, word64LE v, B.drop (off + 8) bs])

expectEq :: (Eq a, Show a) => String -> a -> a -> Either String ()
expectEq what want got
  | want == got = Right ()
  | otherwise = Left ("rv64elf-pie: " ++ what ++ ": want " ++ show want ++ ", got " ++ show got)

-- Note [Total ByteString Head]:
-- 'B.head' is partial (it throws on an empty input), so every
-- single-byte field read goes through 'byteHead1', which matches on
-- 'B.uncons' and fails closed with 'Left' instead (See Note [Total
-- ByteString Head]). 'getBytes' always returns the requested length,
-- but the total match keeps that invariant checked rather than
-- assumed (INV-QUAL-004).
byteHead1 :: String -> B.ByteString -> Either String Word8
byteHead1 what bs = case B.uncons bs of
  Just (b, _) -> Right b
  Nothing -> Left ("rv64elf-pie: " ++ what ++ ": empty byte field")

-- ------------------------------------------------------------ section headers

-- | One parsed @Elf64_Shdr@ with its resolved name.
data Shdr = Shdr
  { shName :: String
  , shType :: Word32
  , shFlags :: Word64
  , shAddr :: Word64
  , shOff :: Word64
  , shSize :: Word64
  , shLink :: Word32
  , shInfo :: Word32
  , shAlign :: Word64
  , shEntsize :: Word64
  }
  deriving (Eq, Show)

readShdr :: B.ByteString -> Int -> Int -> Int -> Either String Shdr
readShdr bs shBase shstrOff i = do
  let base = shBase + i * 64
  nameOff <- getU32 bs base
  nm <- getCString bs (shstrOff + fromIntegral nameOff)
  stype <- getU32 bs (base + 4)
  sflags <- getU64 bs (base + 8)
  addr <- getU64 bs (base + 16)
  off <- getU64 bs (base + 24)
  size <- getU64 bs (base + 32)
  link <- getU32 bs (base + 40)
  info <- getU32 bs (base + 44)
  salign <- getU64 bs (base + 48)
  sentsize <- getU64 bs (base + 56)
  Right (Shdr nm stype sflags addr off size link info salign sentsize)

-- | Total section-header lookup. The image under check always carries
-- exactly the 10 headers 'verifyRv64ElfPie' parsed, addressed by literal
-- indices; this helper fails closed with 'Left' instead of partial list
-- indexing if that ever stops holding.
atShdr :: [Shdr] -> Int -> Either String Shdr
atShdr shs i = case drop i shs of
  (s : _) | i >= 0 -> Right s
  _ -> Left "rv64elf-pie: section index out of range"

-- | One parsed @Elf64_Sym@ (skipping the null entry): @(name, value)@.
readRv64Sym :: B.ByteString -> Int -> Int -> Int -> Either String (String, Word64)
readRv64Sym bs symOff strOff i = do
  let off = symOff + i * 24
  name <- getU32 bs off
  info <- getBytes bs (off + 4) 1
  infoB <- byteHead1 "symbol info" info -- See Note [Total ByteString Head]
  unless (infoB `shiftR` 4 == 1) (Left "rv64elf-pie: symbol is not STB_GLOBAL")
  shndx <- getU16 bs (off + 6)
  unless (shndx /= 0) (Left "rv64elf-pie: undefined symbol in image")
  val <- getU64 bs (off + 8)
  sname <- getCString bs (strOff + fromIntegral name)
  unless (not (null sname)) (Left "rv64elf-pie: empty symbol name")
  Right (sname, val)

-- ------------------------------------------------------------ JAL/AUIPC cover

-- | Decode a J-type word into its signed byte distance.
decodeJal :: Word32 -> Integer
decodeJal w =
  let i20 = toInteger ((w `shiftR` 31) .&. 1)
      i10_1 = toInteger ((w `shiftR` 21) .&. 0x3FF)
      i11 = toInteger ((w `shiftR` 20) .&. 1)
      i19_12 = toInteger ((w `shiftR` 12) .&. 0xFF)
      u = (i20 `shiftL` 20) .|. (i19_12 `shiftL` 12) .|. (i11 `shiftL` 11) .|. (i10_1 `shiftL` 1)
   in if u >= 2 ^ (20 :: Int) then u - 2 ^ (21 :: Int) else u

-- | Read one little-endian word of @.text@ (index bounds-checked by caller).
textWord :: B.ByteString -> Int -> Word32
textWord tb k =
  let b j = fromIntegral (B.index tb (k * 4 + j)) :: Word32
   in b 0 .|. (b 1 `shiftL` 8) .|. (b 2 `shiftL` 16) .|. (b 3 `shiftL` 24)

-- | A slot is covered when it equals a known symbol VMA or lies in the
-- resolved range of a @JAL@ (exact target) or @AUIPC@ (unsigned @%hi@ base
-- plus signed 12-bit @%lo@) word in @.text@. The symbol VMAs arrive as
-- one strict 'Set' built per image (See Note [B3 Arch Elf Perf]).
slotCovered :: B.ByteString -> Word64 -> Set.Set Word64 -> Word64 -> Bool
slotCovered textBytes textVma symSet slot
  | Set.member slot symSet = True
  | otherwise = any covers [0 .. B.length textBytes `div` 4 - 1]
  where
    covers k =
      let w = textWord textBytes k
          site = textVma + fromIntegral (k * 4)
       in case w .&. 0x7F of
            0x6F -> toInteger site + decodeJal w == toInteger slot -- JAL
            0x17 -> -- AUIPC: unsigned hi base, signed lo
              let hi = (w `shiftR` 12) .&. 0xFFFFF
                  base = site + (fromIntegral hi `shiftL` 12)
                  d = toInteger slot - toInteger base
               in d >= -2048 && d <= 2047
            _ -> False

-- ------------------------------------------------------------ verification

-- | Verify an image produced by 'Rv64ElfEmit'.
verifyRv64ElfPie :: B.ByteString -> Either String Rv64ElfInfo
verifyRv64ElfPie bs = do
  unless (B.length bs >= 64) (Left "rv64elf-pie: file too short")
  magic <- getBytes bs 0 4
  expectEq "magic" (B.pack [0x7F, 0x45, 0x4C, 0x46]) magic
  expectEq "class ELF64" 2 (B.index bs 4)
  expectEq "data LSB" 1 (B.index bs 5)
  expectEq "version" 1 (B.index bs 6)
  eType <- getU16 bs 16
  expectEq "e_type" 3 eType
  eMachine <- getU16 bs 18
  expectEq "e_machine" 243 eMachine
  eEntry <- getU64 bs 24
  ePhoff <- getU64 bs 32
  eShoff <- getU64 bs 40
  ePhentsize <- getU16 bs 54
  ePhnum <- getU16 bs 56
  eShentsize <- getU16 bs 58
  eShnum <- getU16 bs 60
  eShstrndx <- getU16 bs 62
  expectEq "e_phoff" 64 ePhoff
  expectEq "e_phentsize" 56 ePhentsize
  expectEq "e_phnum" 4 ePhnum
  expectEq "e_shentsize" 64 eShentsize
  expectEq "e_shnum" 10 eShnum
  expectEq "e_shstrndx" 9 eShstrndx
  let totalLen = B.length bs
      phAt i = fromIntegral ePhoff + i * 56
      shBase = fromIntegral eShoff :: Int
  unless (fromIntegral ePhoff + fromIntegral ePhnum * 56 <= totalLen)
    (Left "rv64elf-pie: phdrs out of bounds")
  unless (fromIntegral eShoff + fromIntegral eShnum * 64 <= totalLen)
    (Left "rv64elf-pie: shdrs out of bounds")
  -- Program headers: PT_LOAD RX, PT_LOAD R, PT_LOAD RW (.got), PT_DYNAMIC.
  lrxType <- getU32 bs (phAt 0)
  lrxFlags <- getU32 bs (phAt 0 + 4)
  lrxOff <- getU64 bs (phAt 0 + 8)
  lrxVma <- getU64 bs (phAt 0 + 16)
  lrxFilesz <- getU64 bs (phAt 0 + 32)
  lrxAlign <- getU64 bs (phAt 0 + 48)
  expectEq "PT_LOAD text" 1 lrxType
  expectEq "text flags R-X" 5 lrxFlags
  expectEq "text p_align" 0x1000 lrxAlign
  unless (lrxOff `mod` lrxAlign == lrxVma `mod` lrxAlign)
    (Left "rv64elf-pie: text offset/vaddr misaligned")
  lrType <- getU32 bs (phAt 1)
  lrFlags <- getU32 bs (phAt 1 + 4)
  lrOff <- getU64 bs (phAt 1 + 8)
  lrVma <- getU64 bs (phAt 1 + 16)
  lrFilesz <- getU64 bs (phAt 1 + 32)
  lrAlign <- getU64 bs (phAt 1 + 48)
  expectEq "PT_LOAD rodata" 1 lrType
  expectEq "rodata flags R--" 4 lrFlags
  expectEq "rodata p_align" 0x1000 lrAlign
  unless (lrOff `mod` lrAlign == lrVma `mod` lrAlign)
    (Left "rv64elf-pie: rodata offset/vaddr misaligned")
  gotPtType <- getU32 bs (phAt 2)
  gotPtFlags <- getU32 bs (phAt 2 + 4)
  gotPtOff <- getU64 bs (phAt 2 + 8)
  gotPtVma <- getU64 bs (phAt 2 + 16)
  gotPtFilesz <- getU64 bs (phAt 2 + 32)
  gotPtMemsz <- getU64 bs (phAt 2 + 40)
  expectEq "PT_LOAD got" 1 gotPtType
  expectEq "got flags RW-" 6 gotPtFlags
  expectEq "got filesz==memsz" gotPtFilesz gotPtMemsz
  unless (gotPtOff + gotPtFilesz <= fromIntegral totalLen)
    (Left "rv64elf-pie: PT_LOAD RW out of bounds")
  dynPtType <- getU32 bs (phAt 3)
  dynPtFlags <- getU32 bs (phAt 3 + 4)
  dynPtOff <- getU64 bs (phAt 3 + 8)
  dynPtVma <- getU64 bs (phAt 3 + 16)
  dynPtFilesz <- getU64 bs (phAt 3 + 32)
  dynPtMemsz <- getU64 bs (phAt 3 + 40)
  expectEq "PT_DYNAMIC" 2 dynPtType
  expectEq "dynamic flags R--" 4 dynPtFlags
  expectEq "dynamic filesz==memsz" dynPtFilesz dynPtMemsz
  unless (dynPtOff + dynPtFilesz <= fromIntegral totalLen)
    (Left "rv64elf-pie: PT_DYNAMIC out of bounds")
  -- Section headers.
  shstrOff <- getU64 bs (shBase + 9 * 64 + 24)
  shdrs <- mapM (readShdr bs shBase (fromIntegral shstrOff)) [0 .. 9]
  expectEq "section names" ["", ".text", ".rodata", ".rodata.ghc_info", ".got", ".rela.dyn", ".dynamic", ".symtab", ".strtab", ".shstrtab"] (map shName shdrs)
  let withinR what s = do
        unless (shOff s >= lrOff && shOff s + shSize s <= lrOff + lrFilesz)
          (Left ("rv64elf-pie: " ++ what ++ " outside PT_LOAD R"))
        expectEq (what ++ " vaddr") (lrVma + (shOff s - lrOff)) (shAddr s)
  -- .text matches the RX load; the entry lands inside.
  textSh <- atShdr shdrs 1
  expectEq ".text type" 1 (shType textSh)
  expectEq ".text flags" 6 (shFlags textSh)
  expectEq "text file range" (lrxOff, lrxFilesz) (shOff textSh, shSize textSh)
  expectEq "text vaddr" lrxVma (shAddr textSh)
  unless (eEntry >= shAddr textSh && eEntry < shAddr textSh + shSize textSh)
    (Left "rv64elf-pie: entry outside .text")
  -- .rodata and the cold table live in the R load.
  roSh <- atShdr shdrs 2
  expectEq ".rodata type" 1 (shType roSh)
  expectEq ".rodata flags" 2 (shFlags roSh)
  withinR ".rodata" roSh
  coldSh <- atShdr shdrs 3
  expectEq ".rodata.ghc_info type" 1 (shType coldSh)
  expectEq ".rodata.ghc_info flags" 2 (shFlags coldSh)
  withinR ".rodata.ghc_info" coldSh
  coldBlob <- getBytes bs (fromIntegral (shOff coldSh)) (fromIntegral (shSize coldSh))
  unless (B.length coldBlob `mod` 28 == 0)
    (Left "rv64elf-pie: cold table length not a multiple of 28")
  mapM_ (checkColdRecord coldBlob) [0 .. B.length coldBlob `div` 28 - 1]
  -- .got: 8-byte aligned slots inside the RW load.
  gotSh <- atShdr shdrs 4
  expectEq ".got type" 1 (shType gotSh)
  expectEq ".got flags" 3 (shFlags gotSh)
  expectEq ".got entsize" 8 (shEntsize gotSh)
  unless (shOff gotSh `mod` 8 == 0 && shAddr gotSh `mod` 8 == 0)
    (Left "rv64elf-pie: .got not 8-byte aligned")
  unless (shOff gotSh >= gotPtOff && shOff gotSh + shSize gotSh <= gotPtOff + gotPtFilesz)
    (Left "rv64elf-pie: .got outside PT_LOAD RW")
  expectEq ".got vaddr" (gotPtVma + (shOff gotSh - gotPtOff)) (shAddr gotSh)
  unless (shSize gotSh `mod` 8 == 0)
    (Left "rv64elf-pie: bad .got size")
  unless (shOff gotSh + shSize gotSh <= fromIntegral totalLen)
    (Left "rv64elf-pie: .got out of bounds")
  let nGot = fromIntegral (shSize gotSh `div` 8) :: Int
      gotOffI = fromIntegral (shOff gotSh) :: Int
  slots <- mapM (getU64 bs . (gotOffI +) . (* 8)) [0 .. nGot - 1]
  -- .symtab/.strtab linkage and symbols.
  symSh <- atShdr shdrs 7
  strSh <- atShdr shdrs 8
  expectEq ".symtab type" 2 (shType symSh)
  expectEq ".symtab link" 8 (shLink symSh)
  expectEq ".symtab info" 1 (shInfo symSh)
  expectEq ".symtab entsize" 24 (shEntsize symSh)
  unless (shOff symSh + shSize symSh <= fromIntegral totalLen)
    (Left "rv64elf-pie: .symtab out of bounds")
  unless (shOff strSh + shSize strSh <= fromIntegral totalLen)
    (Left "rv64elf-pie: .strtab out of bounds")
  let nSyms = shSize symSh `div` 24
  unless (shSize symSh `mod` 24 == 0 && nSyms >= 2)
    (Left "rv64elf-pie: bad .symtab size")
  syms <- mapM (readRv64Sym bs (fromIntegral (shOff symSh)) (fromIntegral (shOff strSh))) [1 .. fromIntegral nSyms - 1]
  unless (not (null syms)) (Left "rv64elf-pie: empty symtab")
  -- Every slot resolves through .text or a known symbol.
  textBlob <- getBytes bs (fromIntegral (shOff textSh)) (fromIntegral (shSize textSh))
  let symSet = Set.fromList (map snd syms)
  mapM_ (checkSlot textBlob (shAddr textSh) symSet) slots
  -- .rela.dyn: one RELATIVE entry per slot, addend equals the slot value.
  relaSh <- atShdr shdrs 5
  expectEq ".rela.dyn type" 4 (shType relaSh)
  expectEq ".rela.dyn flags" 2 (shFlags relaSh)
  expectEq ".rela.dyn link" 7 (shLink relaSh)
  expectEq ".rela.dyn info" 0 (shInfo relaSh)
  expectEq ".rela.dyn entsize" 24 (shEntsize relaSh)
  withinR ".rela.dyn" relaSh
  unless (shSize relaSh `mod` 24 == 0)
    (Left "rv64elf-pie: bad .rela.dyn size")
  unless (shOff relaSh + shSize relaSh <= fromIntegral totalLen)
    (Left "rv64elf-pie: .rela.dyn out of bounds")
  let nRela = fromIntegral (shSize relaSh `div` 24) :: Int
      relaOffI = fromIntegral (shOff relaSh) :: Int
  expectEq ".rela.dyn count" nGot nRela
  let slotMap = Map.fromList (zip ([0 ..] :: [Int]) slots)
  mapM_ (checkRela relaOffI (shAddr gotSh) nSyms slotMap) [0 .. nRela - 1]
  -- .dynamic: DT_NULL terminated with matching RELA tags.
  dynSh <- atShdr shdrs 6
  expectEq ".dynamic type" 6 (shType dynSh)
  expectEq ".dynamic link" 8 (shLink dynSh)
  expectEq ".dynamic info" 0 (shInfo dynSh)
  expectEq ".dynamic entsize" 16 (shEntsize dynSh)
  expectEq "dynamic file range" (dynPtOff, dynPtFilesz) (shOff dynSh, shSize dynSh)
  expectEq "dynamic vaddr" dynPtVma (shAddr dynSh)
  unless (shSize dynSh `mod` 16 == 0)
    (Left "rv64elf-pie: bad .dynamic size")
  unless (shOff dynSh + shSize dynSh <= fromIntegral totalLen)
    (Left "rv64elf-pie: .dynamic out of bounds")
  let nDyn = fromIntegral (shSize dynSh `div` 16) :: Int
      dynOffI = fromIntegral (shOff dynSh) :: Int
  tags <- mapM (readDyn dynOffI) [0 .. nDyn - 1]
  case tags of
    [] -> Left "rv64elf-pie: empty .dynamic"
    _ -> case reverse tags of
      ((tag0, _) : _) -> unless (tag0 == 0) (Left "rv64elf-pie: .dynamic not DT_NULL terminated")
      [] -> Left "rv64elf-pie: empty .dynamic"
  let need tag what want = case lookup tag tags of
        Nothing -> Left ("rv64elf-pie: missing dynamic tag " ++ what)
        Just got -> expectEq ("rv64elf-pie: bad " ++ what) want got
  need 7 "DT_RELA" (shAddr relaSh)
  need 8 "DT_RELASZ" (shSize relaSh)
  need 9 "DT_RELAENT" 24
  Right
    ( Rv64ElfInfo
        eEntry
        (shAddr textSh)
        (fromIntegral (shOff textSh))
        (fromIntegral (shSize textSh))
        (shAddr gotSh)
        gotOffI
        (fromIntegral (shSize gotSh))
        (fromIntegral (shOff coldSh))
        (fromIntegral (shSize coldSh))
        syms
    )
  where
    checkColdRecord :: B.ByteString -> Int -> Either String ()
    checkColdRecord blob i =
      unless (B.index blob (i * 28 + 27) == 0)
        (Left "rv64elf-pie: cold table has nonzero pad byte")
    checkSlot :: B.ByteString -> Word64 -> Set.Set Word64 -> Word64 -> Either String ()
    checkSlot textBytes textVma symSet slot =
      unless (slotCovered textBytes textVma symSet slot)
        (Left "rv64elf-pie: GOT slot outside JAL/AUIPC range and unknown symbol")
    checkRela :: Int -> Word64 -> Word64 -> Map.Map Int Word64 -> Int -> Either String ()
    checkRela base gotVma nSyms slotMap j = do
      ro <- getU64 bs (base + j * 24)
      ri <- getU64 bs (base + j * 24 + 8)
      addend <- getU64 bs (base + j * 24 + 16)
      let sym = ri `shiftR` 32
          rtype = ri .&. 0xFFFFFFFF
      unless (sym < nSyms) (Left "rv64elf-pie: rela sym out of bounds")
      expectEq "rv64elf-pie: rela type" 3 rtype
      expectEq "rv64elf-pie: rela offset" (gotVma + fromIntegral (j * 8)) ro
      want <- case Map.lookup j slotMap of
        Just w | j >= 0 -> Right w
        _ -> Left "rv64elf-pie: rela slot out of range"
      expectEq "rv64elf-pie: rela addend" want addend
    readDyn :: Int -> Int -> Either String (Word64, Word64)
    readDyn base j = do
      t <- getU64 bs (base + j * 16)
      v <- getU64 bs (base + j * 16 + 8)
      Right (t, v)

-- ------------------------------------------------------------ hot-patching

-- | Locate a section by name; returns @(file offset, size)@.
findSection :: B.ByteString -> String -> Either String (Int, Int)
findSection bs want = do
  unless (B.length bs >= 64) (Left "rv64elf-pie: file too short")
  eShoff <- getU64 bs 40
  eShnum <- getU16 bs 60
  eShstrndx <- getU16 bs 62
  let shBase = fromIntegral eShoff :: Int
      shnum = fromIntegral eShnum :: Int
      shstrndx = fromIntegral eShstrndx :: Int
  unless (shstrndx >= 0 && shstrndx < shnum) (Left "rv64elf-pie: bad e_shstrndx")
  unless (shBase + shnum * 64 <= B.length bs) (Left "rv64elf-pie: shdrs out of bounds")
  shstrOff <- getU64 bs (shBase + shstrndx * 64 + 24)
  go shBase (fromIntegral shstrOff) shnum 0
  where
    go :: Int -> Int -> Int -> Int -> Either String (Int, Int)
    go shBaseI shstrOffI shnumI i
      | i >= shnumI = Left ("rv64elf-pie: section not found: " ++ want)
      | otherwise = do
          nameOff <- getU32 bs (shBaseI + i * 64)
          nm <- getCString bs (shstrOffI + fromIntegral nameOff)
          if nm == want
            then do
              off <- getU64 bs (shBaseI + i * 64 + 24)
              size <- getU64 bs (shBaseI + i * 64 + 32)
              Right (fromIntegral off, fromIntegral size)
            else go shBaseI shstrOffI shnumI (i + 1)

-- | Rewrite one @.got@ slot and its @.rela.dyn@ addend. @.text@ is untouched.
patchRv64GotSlot :: B.ByteString -> Int -> Word64 -> Either String B.ByteString
patchRv64GotSlot bs slot val = do
  info <- verifyRv64ElfPie bs
  let nGot = reiGotSize info `div` 8
  unless (slot >= 0 && slot < nGot) (Left "rv64elf-pie: GOT slot out of range")
  (relaOff, relaSize) <- findSection bs ".rela.dyn"
  unless (relaSize == nGot * 24) (Left "rv64elf-pie: .rela.dyn size mismatch")
  bs1 <- replace64 bs (reiGotOff info + slot * 8) val
  bs2 <- replace64 bs1 (relaOff + slot * 24 + 16) val
  before <- getBytes bs (reiTextOff info) (reiTextSize info)
  after <- getBytes bs2 (reiTextOff info) (reiTextSize info)
  unless (before == after) (Left "rv64elf-pie: .text modified by patch")
  Right bs2
