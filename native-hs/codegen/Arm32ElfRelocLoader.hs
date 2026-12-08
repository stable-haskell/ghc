-- SPDX-License-Identifier: Apache-2.0
-- | Phase 0/4 (@liblink@ model): pure 32-bit EM_ARM ELF relocatable
-- object parser and relocation applier.
--
-- This module parses @ET_REL@ @EM_ARM@ @.o@ bytes (ELF header, section
-- headers, @.symtab@/@.strtab@, @.rel.*@ tables) and applies the
-- relocation kinds the NCG emits -- @R_ARM_CALL@, @R_ARM_JUMP24@,
-- @R_ARM_ABS32@, @R_ARM_REL32@, @R_ARM_MOVW_ABS_NC@, @R_ARM_MOVT_ABS@,
-- @R_ARM_MOVW_PREL_NC@, @R_ARM_MOVT_PREL@ and @R_ARM_GOT_PREL@ -- on top
-- of 'Arm32ElfInterwork.applyReloc'.  The arithmetic (sign-extended
-- 16-bit MOVW\/MOVT addends per AAELF32 S5.6.1.1, @P@-based @*_PREL@
-- math, Thumb @STT_FUNC@ bit-0 handling) lives there; this module owns
-- the file format.  Callers supply load addresses and external symbol
-- resolution, so the whole driver stays pure and testable.
module Arm32ElfRelocLoader
  ( ElfSection (..)
  , ElfSymbol (..)
  , ElfRel (..)
  , ParsedObject (..)
  , parseElf32Object
  , SectionBases
  , AppliedPatch (..)
  , VeneerRequest (..)
  , linkObject
  , relocTypeName
  , knownKind
  , relAddend
  , emArm
  , sttFunc
  ) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Char (chr)
import Data.Int (Int32)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.Word (Word8, Word16, Word32)

import Arm32BinaryEncode (decodeMovwAddend)
import Arm32ElfInterwork
  ( LinkResult (..)
  , SymInfo (..)
  , applyReloc
  )
import Arm32Instr (RelocKind (..))

-- | @EM_ARM@ machine number.
emArm :: Word32
emArm = 40

-- | @STT_FUNC@ symbol type: carries the Thumb state bit in bit 0.
sttFunc :: Word8
sttFunc = 2

-- HS-CODEGEN-REMAINING-AUDIT-TOTAL-INDEX: every list index in this
-- binary reader is total. 'atIndex' fails closed with 'Left' instead of
-- the partial '(!!)', so no guard can silently drift out of sync with
-- its indexing site.
atIndex :: [a] -> Int -> String -> Either String a
atIndex xs i what
  | i < 0 = Left ("index out of range (" ++ what ++ ")")
  | otherwise = case drop i xs of
      (x : _) -> Right x
      [] -> Left ("index out of range (" ++ what ++ ")")

-- | One section header plus its raw bytes.
data ElfSection = ElfSection
  { secIndex :: !Int -- ^ Section index
  , secName :: !String -- ^ Name via @e_shstrndx@
  , secType :: !Word32 -- ^ @sh_type@ (@9@ = @SHT_REL@, @2@ = symtab)
  , secFlags :: !Word32 -- ^ @sh_flags@
  , secAddr :: !Word32 -- ^ @sh_addr@ (0 in relocatable objects)
  , secBytes :: ![Word8] -- ^ Raw section content
  , secLink :: !Word32 -- ^ @sh_link@ (symtab for rel sections)
  , secInfo :: !Word32 -- ^ @sh_info@ (target section for rel sections)
  } deriving (Eq, Show)

-- | One symbol table entry.
data ElfSymbol = ElfSymbol
  { symName :: !String -- ^ Symbol name via linked strtab
  , symValue :: !Word32 -- ^ @st_value@ (may carry the Thumb bit)
  , symSize :: !Word32 -- ^ @st_size@
  , symBind :: !Word8 -- ^ @st_info >> 4@ (@0@ = @STB_LOCAL@)
  , symType :: !Word8 -- ^ @st_info .&. 0xF@ (@2@ = @STT_FUNC@)
  , symShndx :: !Word16 -- ^ @st_shndx@ (@0@ = undefined)
  } deriving (Eq, Show)

-- | One @Elf32_Rel@ entry (ARM objects use REL, not RELA).
data ElfRel = ElfRel
  { relSection :: !Int -- ^ Target section index
  , relOffset :: !Word32 -- ^ @r_offset@ within the target section
  , relSym :: !Int -- ^ @r_sym@ symbol table index
  , relType :: !Word32 -- ^ @r_type@ relocation number
  } deriving (Eq, Show)

-- | A parsed relocatable object.
data ParsedObject = ParsedObject
  { poSections :: ![ElfSection]
  , poSymbols :: ![ElfSymbol]
  , poRelocs :: ![ElfRel]
  } deriving (Eq, Show)

-- | Section index to load address.
type SectionBases = [(Int, Word32)]

-- | One relocated word to store.
data AppliedPatch = AppliedPatch
  { apSection :: !Int -- ^ Target section index
  , apOffset :: !Word32 -- ^ Offset within the section
  , apWord :: !Word32 -- ^ Final word
  } deriving (Eq, Show)

-- | One ARM->Thumb call that needs a linker veneer.
data VeneerRequest = VeneerRequest
  { vrSection :: !Int -- ^ Relocation site section index
  , vrOffset :: !Word32 -- ^ Relocation site offset
  , vrTarget :: !Word32 -- ^ Thumb target address (bit 0 set)
  } deriving (Eq, Show)

-- | Human name for the relocation numbers this loader accepts.
relocTypeName :: Word32 -> String
relocTypeName t = case t of
  2 -> "R_ARM_ABS32"
  3 -> "R_ARM_REL32"
  28 -> "R_ARM_CALL"
  29 -> "R_ARM_JUMP24"
  43 -> "R_ARM_MOVW_ABS_NC"
  44 -> "R_ARM_MOVT_ABS"
  45 -> "R_ARM_MOVW_PREL_NC"
  46 -> "R_ARM_MOVT_PREL"
  96 -> "R_ARM_GOT_PREL"
  -- Relocation numbers are an unbounded 'Word32' namespace: the
  -- fallthrough names its binding instead of discarding it.
  _other -> "R_ARM_UNKNOWN(" ++ show _other ++ ")"

-- | Parse @ET_REL@ @EM_ARM@ bytes.  Only little-endian 32-bit objects
-- are accepted; anything else (including @RELA@-only objects, which
-- carry no @.rel@ tables for us to read) is a 'Left'.
parseElf32Object :: [Word8] -> Either String ParsedObject
parseElf32Object bytes = do
  checkLen 52 "ELF header"
  let magic = take 4 bytes
  if magic /= [0x7f, 0x45, 0x4c, 0x46]
    then Left "not an ELF object (bad magic)"
    else Right ()
  eclass <- atIndex bytes 4 "ELF header class"
  if eclass /= 1 then Left "not a 32-bit (ELFCLASS32) object" else Right ()
  edata <- atIndex bytes 5 "ELF header data encoding"
  if edata /= 1 then Left "not a little-endian object" else Right ()
  if u16 16 /= 1 then Left ("not relocatable (e_type=" ++ show (u16 16) ++ ")") else Right ()
  if fromIntegral (u16 18) /= emArm then Left ("not EM_ARM (e_machine=" ++ show (u16 18) ++ ")") else Right ()
  let shoff = u32 32
      shentsize = u16 46
      shnum = u16 48
      shstrndx = u16 50
  if shentsize /= 40 then Left "bad section header size" else Right ()
  shdrs <- mapM (readShdr shoff) [0 .. fromIntegral shnum - 1]
  shstrBytes <- sectionBytes shdrs shstrndx
  sections <- mapM (mkSection shstrBytes) (zip [0 ..] shdrs)
  -- See Note [B3 Arm32 NCG Perf]: one strict section index shared by
  -- the linked-section probes below (was a linear scan per probe).
  let secByIdx = IntMap.fromList [(secIndex s, s) | s <- sections]
  let findType t = [s | s <- sections, secType s == t]
  symbols <- case findType 2 of
    [] -> Right []
    (symtab : _) -> do
      strtab <- sectionBytesByIndex secByIdx (fromIntegral (secLink symtab))
      parseSymbols (secBytes symtab) strtab
  relocs <- fmap concat (mapM (parseRelSection secByIdx) [s | s <- sections, secType s == 9])
  return (ParsedObject sections symbols relocs)
  where
    u16 off = le16 (drop off bytes)
    u32 off = le32 (drop off bytes)
    checkLen n what =
      if length bytes < n then Left ("truncated object (" ++ what ++ ")") else Right ()
    readShdr shoff i = do
      let off = fromIntegral shoff + i * 40
      if length bytes < off + 40
        then Left "truncated section header table"
        else
          let w o = le32 (drop (off + o) bytes)
          in Right (w 0, w 4, w 8, w 12, w 16, w 20, w 24, w 28, w 32, w 36)
    sectionBytes shdrs idx = do
      (_, _, _, _, off, size, _, _, _, _) <- atIndex shdrs (fromIntegral idx) "section header"
      sliceBytes (fromIntegral off) (fromIntegral size)
    sectionBytesByIndex secByIdx idx =
      case IntMap.lookup idx secByIdx of
        (Just s) -> Right (secBytes s)
        Nothing -> Left "linked section index out of range"
    sliceBytes off size =
      if length bytes < off + size
        then Left "section extends past end of file"
        else Right (take size (drop off bytes))
    mkSection shstrBytes (i, (name, typ, flags, addr, off, size, link, info, _, _)) = do
      raw <- sliceBytes (fromIntegral off) (fromIntegral size)
      return
        (ElfSection i (cstr shstrBytes (fromIntegral name)) typ flags addr raw link info)
    parseSymbols raw strtab = mapM (mkSymbol strtab) (chunksOf 16 raw)
    mkSymbol strtab ent = do
      if length ent < 16
        then Left "truncated symbol table"
        else do
          info <- atIndex ent 12 "symbol table entry"
          let name = cstr strtab (fromIntegral (le32 ent))
              value = le32 (drop 4 ent)
              size = le32 (drop 8 ent)
              shndx = le16 (drop 14 ent)
          Right (ElfSymbol name value size (info `shiftR` 4) (info .&. 0xF) shndx)
    parseRelSection secByIdx sec = do
      symtabIdx <- case IntMap.lookup (fromIntegral (secLink sec)) secByIdx of
        (Just _) -> Right ()
        Nothing -> Left "rel section links to missing symtab"
      _ <- symtabIdx `seq` Right ()
      mapM (mkRel (fromIntegral (secInfo sec))) (chunksOf 8 (secBytes sec))
    mkRel target ent =
      if length ent < 8
        then Left "truncated relocation table"
        else
          let off = le32 ent
              info = le32 (drop 4 ent)
          in Right (ElfRel target off (fromIntegral (info `shiftR` 8)) (info .&. 0xFF))

-- | Apply every relocation.  @secBase@ maps section indexes to load
-- addresses, @extSym@ resolves symbols not defined in this object and
-- @gotEntry@ resolves GOT slots for @R_ARM_GOT_PREL@.  Thumb targets
-- (@STT_FUNC@ with bit 0 set) are split into address plus @T@ exactly
-- like the RTS linker (@S &= ~1@); ARM->Thumb calls come back as
-- 'VeneerRequest's for the integrator's veneer emitter.
--
-- See Note [B3 Arm32 NCG Perf]: the pre-B3 driver resolved every
-- relocation's section and symbol with linear scans ('findSec' over
-- the section list, 'length' plus list-'drop' over the symbol table:
-- O(sections + symbols) per relocation). This version indexes sections
-- and symbols once into strict 'IntMap's in a single pass and reuses
-- them, so linking is O((relocs + symbols) log n). Diagnostics and
-- patch order are unchanged.
linkObject ::
     ParsedObject
  -> SectionBases
  -> (String -> Maybe Word32)
  -> (String -> Maybe Word32)
  -> Either String ([AppliedPatch], [VeneerRequest])
linkObject obj bases extSym gotEntry = go (poRelocs obj) [] []
  where
    -- Single-pass indexes shared by every relocation site below.
    secMap :: IntMap ElfSection
    secMap = IntMap.fromList [(secIndex s, s) | s <- poSections obj]
    symMap :: IntMap ElfSymbol
    symMap = IntMap.fromList (zip [0 ..] (poSymbols obj))
    go [] patches veneers = Right (reverse patches, reverse veneers)
    go (r : rs) patches veneers = do
      minimo <- applyOne r
      case minimo of
        Left patch -> go rs (patch : patches) veneers
        Right veneer -> go rs patches (veneer : veneers)
    applyOne r = do
      site <- sectionWord (relSection r) (relOffset r)
      base <- sectionBase (relSection r)
      let p = base + relOffset r
      (sAddr, thumb) <- symAddr (relSym r)
      let sym = SymInfo (if thumb then sAddr .|. 1 else sAddr) thumb
      case relType r of
        96 -> do
          -- R_ARM_GOT_PREL: GOT(S) + A - P; the addend is the full
          -- site word, matching rts/linker/Elf.c.
          let a = fromIntegral (fromIntegral site :: Int32) :: Word32
          g <- maybe (Left ("GOT slot missing for " ++ symNameOf (relSym r))) Right
            (gotEntry (symNameOf (relSym r)))
          Right (Left (AppliedPatch (relSection r) (relOffset r) (g + a - p)))
        t -> do
          kind <- knownKind t
          let a = relAddend kind site
          case applyReloc kind sym p a site of
            Patched w -> Right (Left (AppliedPatch (relSection r) (relOffset r) w))
            NeedsVeneer ->
              Right (Right (VeneerRequest (relSection r) (relOffset r) (symAddrOf sym)))
            RelocError e -> Left (relocTypeName t ++ " at " ++ show (relOffset r) ++ ": " ++ e)
    symAddr 0 = Right (0, False)
    symAddr i
      | i < 0 = Left "index out of range (symbol table)"
      | otherwise = case IntMap.lookup i symMap of
          Nothing -> Left ("symbol index out of range: " ++ show i)
          Just s -> do
            let isFunc = symType s == sttFunc
                thumb = isFunc && symValue s .&. 1 == 1
                addr = symValue s .&. 0xFFFFFFFE
            if symShndx s /= 0
              then do
                b <- sectionBase (fromIntegral (symShndx s))
                return (b + addr, thumb)
              else case extSym (symName s) of
                Just a -> Right (a .&. 0xFFFFFFFE, thumb || a .&. 1 == 1)
                Nothing -> Left ("unresolved symbol: " ++ symName s)
    symNameOf i =
      maybe ("<sym" ++ show i ++ ">") symName (IntMap.lookup i symMap)
    symAddrOf sym = symAddrOf' sym
      where
        symAddrOf' (SymInfo a _) = a
    sectionBase i = case lookup i bases of
      Just b -> Right b
      Nothing -> Left ("no load address for section " ++ show i)
    sectionWord si off = do
      sec <- maybe (Left ("relocation against missing section " ++ show si)) Right
        (IntMap.lookup si secMap)
      let i = fromIntegral off
      if length (secBytes sec) < i + 4
        then Left "relocation offset past end of section"
        else Right (le32 (drop i (secBytes sec)))

-- | Map a relocation number to the applier's kind.  @R_ARM_GOT_PREL@
-- (96) is handled separately in 'linkObject' and rejected here.
knownKind :: Word32 -> Either String RelocKind
knownKind t = case t of
  2 -> Right RK_ABS32
  3 -> Right RK_REL32
  28 -> Right RK_CALL
  29 -> Right RK_JUMP24
  43 -> Right RK_MOVW_ABS_NC
  44 -> Right RK_MOVT_ABS
  45 -> Right RK_MOVW_PREL_NC
  46 -> Right RK_MOVT_PREL
  -- Same unbounded-'Word32' argument as 'relocTypeName': an unknown
  -- number fails closed naming itself.
  _other -> Left ("unsupported relocation: " ++ relocTypeName _other)

-- | Extract the addend stored in the site word: the full word for
-- data relocations, the sign-extended 16-bit field for MOVW\/MOVT
-- (AAELF32 S5.6.1.1) and the sign-extended 26-bit field for branches.
relAddend :: RelocKind -> Word32 -> Int
relAddend k site = case k of
  RK_MOVW_ABS_NC -> decodeMovwAddend site
  RK_MOVT_ABS -> decodeMovwAddend site
  RK_MOVW_PREL_NC -> decodeMovwAddend site
  RK_MOVT_PREL -> decodeMovwAddend site
  RK_CALL -> branchAddend site
  RK_JUMP24 -> branchAddend site
  -- Data relocations carry the site word verbatim as the addend; both
  -- remaining 'RelocKind' heads are named so a new kind cannot silently
  -- inherit the identity decode.
  RK_ABS32 -> fromIntegral (fromIntegral site :: Int32)
  RK_REL32 -> fromIntegral (fromIntegral site :: Int32)
  where
    -- Oracle: @rts/linker/Elf.c@ @COMPAT_R_ARM_CALL@ computes
    -- @imm = (word & 0xFFFFFF) << 2@ then @A = signExtend32(26, imm)@.
    -- Converting the shifted word straight to @Int32@ is NOT that: bit 31
    -- stays clear for real sites (e.g. @0xEBFFFFFE@), so the negative
    -- 26-bit addend (@-8@) would decode as a huge positive and every real
    -- @R_ARM_CALL@ would fail with "branch out of range".
    branchAddend w =
      let imm = (w .&. 0xFFFFFF) `shiftL` 2
      in if imm .&. 0x02000000 /= 0
           then fromIntegral imm - 0x04000000
           else fromIntegral imm

-- Helpers ----------------------------------------------------------------

le16 :: [Word8] -> Word16
le16 (a : b : _) = fromIntegral a .|. (fromIntegral b `shiftL` 8)
le16 _ = 0

le32 :: [Word8] -> Word32
le32 (a : b : c : d : _) =
  fromIntegral a .|. (fromIntegral b `shiftL` 8)
    .|. (fromIntegral c `shiftL` 16)
    .|. (fromIntegral d `shiftL` 24)
le32 _ = 0

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = take n xs : chunksOf n (drop n xs)

cstr :: [Word8] -> Int -> String
cstr bytes off = map (chr . fromIntegral) (takeWhile (/= 0) (drop off bytes))
