-- SPDX-License-Identifier: Apache-2.0
-- | Cross-architecture DWARFv5 relocatable objects, two-object live
-- linking, and full-chain unwind verification (Class M).
--
-- This is the @ncg-cross-e2e-link@ slice: the closing leg of
-- @ncg-image-writer-depth@. It emits relocatable (@ET_REL@) objects for
-- @x86_64@ and @AArch64@, links two objects into one image
-- ('linkObjects': cross-object symbol resolution, @Abs64@\/@PC32@
-- relocation, merged @.eh_frame@ with CIE deduplication, rebased
-- @.debug_aranges@, rebased portable unwind index), and verifies every
-- artifact back, including under the external @llvm-readobj@ and
-- @llvm-dwarfdump@ readers and an @ld.lld -r@ partial link where
-- installed.
--
-- INV-QUAL-007 triad for the fixed defect class (first-record-only
-- @.eh_frame@ auditing, inherited from 'ImageWriterElfAudit'):
--
-- Regression: the exact inputs the old 'ImageWriterElfAudit.checkEhFrameBytes'
-- accepted silently (trailing garbage after a valid CIE, an FDE with a
-- dangling CIE pointer, an FDE before any CIE) are now refused
-- deterministically by 'auditEhFrameChain'.
--
-- Positive (+): valid boundary inputs verify through an independent
-- audit, namely per-arch @.eh_frame@ roundtrips, split-CIE objects, the
-- two-object caller\/callee link with pinned patched bytes, merged
-- unwind\/aranges tables, deterministic re-emission, and clean
-- third-party reader runs.
--
-- Negative (-): corrupt, truncated, and out-of-contract inputs are
-- refused fail-closed, namely bad CIE versions and augmentations,
-- dangling CIE pointers, overlapping or out-of-range FDEs, duplicate or
-- dangling symbols, out-of-bounds or overflowing relocations, arch
-- mismatches, and malformed @ET_REL@ headers.
--
-- The lane profiles live here:
-- See Note [Cross-arch live-link profile],
-- See Note [Lane .eh_frame profile],
-- See Note [Relocatable objects],
-- See Note [Two-object link],
-- See Note [Linked address ranges],
-- See Note [Portable unwind index], and
-- See Note [Lane ET_REL layout].
module NcgCrossE2ELink
  ( Arch (..)
  , archMachine
  , archCodeAlign
  , archRetCol
  , EhChainReport (..)
  , emitEhFrame
  , auditEhFrameChain
  , NcgRelKind (..)
  , NcgReloc (..)
  , encodePc32
  , NcgObject (..)
  , BuiltObject (..)
  , buildObject
  , LinkedImage (..)
  , linkObjects
  , emitLinkedAranges
  , auditLinkedAranges
  , UnwindIndex (..)
  , emitUnwindIndex
  , auditUnwindIndex
  , emitRelocElf
  , decodeRelocElfSections
  , dedupB3
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.Set as Set
import Data.Word (Word8, Word16, Word32, Word64)

-- Note [B3 Codegen Atoms Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- O(N log N) slice (@perf/native-codegen-atoms-b3@): the @.eh_frame@
-- auditor below scanned the accumulated CIE offset list once per FDE
-- (@cieStart `elem` cies@, O(CIEs) per FDE), and 'dedup' scanned the
-- accumulated output once per extern symbol. The audit now threads a
-- 'Set.Set' of CIE offsets (O(log N) per FDE, same dangling-pointer
-- refusals), and 'dedupB3' deduplicates externs through one membership
-- set while preserving first-occurrence order. Record bytes, range
-- order, and every @x2e-eh:@ diagnostic are unchanged.
-- See Note [B3 Codegen Atoms Perf].

-- Note [Cross-arch live-link profile]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The lane pins exactly two little-endian targets: @x86_64@
-- (@EM_X86_64@ 62, CIE code-alignment 1, return column 16) and
-- @AArch64@ (@EM_AARCH64@ 183, CIE code-alignment 4, return column 30).
-- Both share the @.eh_frame@ record shape (32-bit lengths only, one CIE
-- plus one FDE per function, empty augmentation), the @.debug_aranges@
-- v2\/addrsize-8 profile, and the @Abs64@\/@PC32@ relocation pair
-- (@R_X86_64_64@\/@R_X86_64_PC32@ = 1\/2,
-- @R_AARCH64_ABS64@\/@R_AARCH64_PREL32@ = 257\/261). Anything else is
-- outside the lane and refused at the boundary.
-- See Note [Cross-arch live-link profile].

-- | Lane target architecture.
data Arch
  = ArchX86_64
  | ArchAArch64
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | ELF machine number for the lane target.
archMachine :: Arch -> Word16
archMachine ArchX86_64 = 62
archMachine ArchAArch64 = 183

-- | @.eh_frame@ CIE code-alignment factor for the lane target.
archCodeAlign :: Arch -> Word8
archCodeAlign ArchX86_64 = 1
archCodeAlign ArchAArch64 = 4

-- | @.eh_frame@ CIE return-address column for the lane target.
archRetCol :: Arch -> Word8
archRetCol ArchX86_64 = 16
archRetCol ArchAArch64 = 30

-- ------------------------------------------------------------ readers

getU16 :: B.ByteString -> Int -> Either String Word16
getU16 bs off
  | off < 0 || off + 2 > B.length bs = Left "x2e: out of bounds (u16)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
        )

getU32 :: B.ByteString -> Int -> Either String Word32
getU32 bs off
  | off < 0 || off + 4 > B.length bs = Left "x2e: out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

getU64 :: B.ByteString -> Int -> Either String Word64
getU64 bs off
  | off < 0 || off + 8 > B.length bs = Left "x2e: out of bounds (u64)"
  | otherwise = do
      lo <- getU32 bs off
      hi <- getU32 bs (off + 4)
      Right (fromIntegral lo .|. (fromIntegral hi `shiftL` 32))

getBytes :: B.ByteString -> Int -> Int -> Either String B.ByteString
getBytes bs off len
  | off < 0 || len < 0 || off + len > B.length bs = Left "x2e: out of bounds (bytes)"
  | otherwise = Right (B.take len (B.drop off bs))

getCString :: B.ByteString -> Int -> Either String String
getCString bs off = go off []
  where
    go i acc
      | i >= B.length bs = Left "x2e: unterminated string"
      | B.index bs i == 0 = Right (reverse acc)
      | length acc > 256 = Left "x2e: string too long"
      | otherwise = go (i + 1) (toEnum (fromIntegral (B.index bs i)) : acc)

putU16 :: Word16 -> BB.Builder
putU16 v = BB.word16LE v

putU32 :: Word32 -> BB.Builder
putU32 v = BB.word32LE v

putU64 :: Word64 -> BB.Builder
putU64 v = BB.word64LE v

alignUp :: Int -> Int -> Int
alignUp n a = ((n + a - 1) `div` a) * a

-- ------------------------------------------------------------ extents

-- | Validate @(start, size)@ extents: every size is nonzero, nothing
-- wraps, everything sits inside @textSize@, and emission order is
-- sorted with pairwise-disjoint (adjacency allowed) ranges.
checkExtents :: String -> Word64 -> [(Word64, Word64)] -> Either String ()
checkExtents what textSize exts = go 0 exts
  where
    go _ [] = Right ()
    go prevEnd ((start, size) : rest) = do
      if size == 0
        then Left (what ++ ": empty extent")
        else Right ()
      if start + size < start
        then Left (what ++ ": extent address wraps")
        else Right ()
      if start + size > textSize
        then Left (what ++ ": extent out of range")
        else Right ()
      if start < prevEnd
        then Left (what ++ ": extents overlap or are unsorted")
        else Right ()
      go (start + size) rest

-- Note [Lane .eh_frame profile]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The lane pins one deterministic @.eh_frame@ profile per target: a
-- single CIE (32-bit length 12, id 0, version 1, empty augmentation,
-- per-target code-alignment and return column, data-alignment -8, three
-- @DW_CFA_nop@ pad bytes) followed by one FDE per function (32-bit
-- length 20, the standard @cieStart = fieldOff - ciePointer@
-- back-pointer, 8-byte initial location, 8-byte address range, no
-- instructions). Records are 4-byte aligned by construction, FDE ranges
-- are sorted and pairwise disjoint, and the section is consumed exactly.
-- The auditor ('auditEhFrameChain') additionally accepts split-CIE
-- objects (later CIEs under the same shape) but pins the empty
-- augmentation, the exact record lengths, version 1, and the FDE range
-- contract; anything else (extended lengths, versions, augmentations,
-- dangling pointers, overlaps, trailing bytes) fails closed.
-- See Note [Lane .eh_frame profile].

-- | Facts established by a successful @.eh_frame@ chain audit.
data EhChainReport = EhChainReport
  { ecrCies :: Int
  , ecrFdes :: Int
  , ecrRanges :: [(Word64, Word64)]
  }
  deriving (Eq, Show)

-- | CIE bytes (16 total: 4-byte length of 12 plus payload) for the lane
-- target under (See Note [Lane .eh_frame profile]).
cieBytes :: Arch -> B.ByteString
cieBytes arch =
  BL.toStrict
    ( BB.toLazyByteString
        ( putU32 12
            <> putU32 0
            <> BB.word8 1
            <> BB.word8 0
            <> BB.word8 (archCodeAlign arch)
            <> BB.word8 0x78
            <> BB.word8 (archRetCol arch)
            <> BB.word8 0
            <> BB.word8 0
            <> BB.word8 0
        )
    )

-- | FDE bytes (24 total: 4-byte length of 20 plus payload) covering
-- @(loc, range)@ with its CIE back-pointer at @fdeOff@.
fdeBytes :: Int -> Word64 -> Word64 -> B.ByteString
fdeBytes fdeOff loc range =
  BL.toStrict
    ( BB.toLazyByteString
        ( putU32 20
            <> putU32 (fromIntegral (fdeOff + 4))
            <> putU64 loc
            <> putU64 range
        )
    )

-- | Emit the lane @.eh_frame@ section for @(initialLocation,
-- addressRange)@ extents (See Note [Lane .eh_frame profile]).
emitEhFrame :: Arch -> [(Word64, Word64)] -> Either String B.ByteString
emitEhFrame arch exts = do
  checkExtents "emitEhFrame" maxBound exts
  let cie = cieBytes arch
      go _ [] = []
      go idx ((loc, range) : rest) =
        fdeBytes (B.length cie + idx * 24) loc range : go (idx + 1) rest
  Right (B.concat (cie : go 0 exts))

-- | Audit a lane @.eh_frame@ section against @textSize@: walk every
-- record, pin the CIE shape per target, resolve every FDE back-pointer
-- to a previously seen CIE, and pin the sorted-disjoint FDE range
-- contract (See Note [Lane .eh_frame profile]).
auditEhFrameChain :: Arch -> B.ByteString -> Word64 -> Either String EhChainReport
auditEhFrameChain arch bs textSize = do
  if B.length bs < 16
    then Left "x2e-eh: section too short for a CIE"
    else Right ()
  (ncies, nfdes, ranges) <- walk 0 Set.empty 0 0 []
  Right (EhChainReport ncies nfdes (reverse ranges))
  where
    total :: Int
    total = B.length bs
    walk
      :: Int -> Set.Set Int -> Int -> Int -> [(Word64, Word64)] -> Either String (Int, Int, [(Word64, Word64)])
    walk off cies ncies nfdes ranges = do
      len32 <- getU32 bs off
      if len32 == 0 || len32 == 0xFFFFFFFF
        then Left "x2e-eh: bad record length (zero or extended)"
        else Right ()
      let len = fromIntegral len32 :: Int
      if off + 4 + len > total
        then Left "x2e-eh: record length out of bounds"
        else Right ()
      cieId <- getU32 bs (off + 4)
      let next = off + 4 + len
      if cieId == 0
        then do
          if len /= 12
            then Left "x2e-eh: bad CIE length"
            else Right ()
          let version = B.index bs (off + 8)
          if version /= 1
            then Left "x2e-eh: bad CIE version"
            else Right ()
          let aug = B.index bs (off + 9)
          if aug /= 0
            then Left "x2e-eh: non-empty CIE augmentation"
            else Right ()
          let calign = B.index bs (off + 10)
          if calign /= archCodeAlign arch
            then Left "x2e-eh: bad CIE code alignment"
            else Right ()
          let dalign = B.index bs (off + 11)
          if dalign /= 0x78
            then Left "x2e-eh: bad CIE data alignment"
            else Right ()
          let retcol = B.index bs (off + 12)
          if retcol /= archRetCol arch
            then Left "x2e-eh: bad CIE return column"
            else Right ()
          if next == total
            then Right (ncies + 1, nfdes, ranges)
            else walk next (Set.insert off cies) (ncies + 1) nfdes ranges
        else do
          if len /= 20
            then Left "x2e-eh: bad FDE length"
            else Right ()
          if Set.null cies
            then Left "x2e-eh: FDE before any CIE"
            else Right ()
          let cieStart = off + 4 - fromIntegral cieId :: Int
          if cieStart `Set.member` cies
            then Right ()
            else Left "x2e-eh: FDE with dangling CIE pointer"
          loc <- getU64 bs (off + 8)
          range <- getU64 bs (off + 16)
          if range == 0
            then Left "x2e-eh: empty FDE range"
            else Right ()
          if loc + range < loc
            then Left "x2e-eh: FDE range wraps"
            else Right ()
          if loc + range > textSize
            then Left "x2e-eh: FDE range out of range"
            else Right ()
          case ranges of
            [] -> Right ()
            (prevLoc, prevRange) : _ ->
              if loc < prevLoc + prevRange
                then Left "x2e-eh: FDE ranges overlap or are unsorted"
                else Right ()
          let ranges' = (loc, range) : ranges
          if next == total
            then Right (ncies, nfdes + 1, ranges')
            else walk next cies ncies (nfdes + 1) ranges'

-- Note [Relocatable objects]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- A lane object owns one @.text@ byte string, a set of defined symbols
-- (unique non-empty names with offsets inside the text, the end offset
-- allowed for end labels), a relocation list ('NcgReloc': @Abs64@
-- absolute 64-bit stores and @PC32@ 32-bit PC-relative stores with zero
-- addend; both stores are byte deltas and addresses, so
-- target-specific instruction encodings stay with the NCG backend),
-- and function extents (sorted, disjoint, inside the text)
-- driving unwind emission. 'buildObject' validates the single object and
-- emits its @.eh_frame@, @.debug_aranges@, and portable unwind index;
-- any duplicate symbol, out-of-bounds store, or overlapping extent fails
-- closed before a single byte is emitted, while dangling relocation
-- targets fail closed at 'linkObjects' time against the union table.
-- See Note [Relocatable objects].

-- | Lane relocation kind: 8-byte absolute or 4-byte PC-relative store.
data NcgRelKind
  = RelAbs64
  | RelPc32
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | One relocation: patch the store at @rOff@ so it references
-- @rTarget@ (zero addend).
data NcgReloc = NcgReloc
  { rOff :: Int
  , rKind :: NcgRelKind
  , rTarget :: String
  }
  deriving (Eq, Show)

-- | One lane relocatable object (See Note [Relocatable objects]).
data NcgObject = NcgObject
  { oName :: String
  , oArch :: Arch
  , oText :: B.ByteString
  , oSyms :: [(String, Int)]
  , oRelocs :: [NcgReloc]
  , oFuncs :: [(Int, Int)]
  }
  deriving (Eq, Show)

-- | A validated object with its emitted unwind tables.
data BuiltObject = BuiltObject
  { boObject :: NcgObject
  , boEh :: B.ByteString
  , boAranges :: B.ByteString
  , boUnwind :: UnwindIndex
  }
  deriving (Eq, Show)

-- | Relocation store width in bytes.
relWidth :: NcgRelKind -> Int
relWidth RelAbs64 = 8
relWidth RelPc32 = 4

-- | Validate symbol definitions: unique non-empty names, offsets inside
-- the text (the end offset is a legal end label).
checkSyms :: String -> Int -> [(String, Int)] -> Either String ()
checkSyms _ _ [] = Right ()
checkSyms what textLen ((name, off) : rest) = do
  if null name
    then Left (what ++ ": empty symbol name")
    else Right ()
  if off < 0 || off > textLen
    then Left (what ++ ": symbol offset out of range: " ++ name)
    else Right ()
  case lookup name rest of
    Just _ -> Left (what ++ ": duplicate symbol: " ++ name)
    Nothing -> Right ()
  checkSyms what textLen rest

-- | Validate relocation stores against the text. Dangling targets are
-- a link-time error: relocatable objects routinely reference symbols
-- defined in sibling objects, and 'linkObjects' resolves every target
-- against the union symbol table ('applyReloc' fails closed on
-- unresolved names).
checkRelocs :: String -> Int -> [NcgReloc] -> Either String ()
checkRelocs _ _ [] = Right ()
checkRelocs what textLen (r : rest) = do
  if null (rTarget r)
    then Left (what ++ ": empty relocation target")
    else Right ()
  if rOff r < 0 || rOff r + relWidth (rKind r) > textLen
    then Left (what ++ ": relocation out of bounds: " ++ rTarget r)
    else Right ()
  checkRelocs what textLen rest

-- | Validate function extents (offsets inside the text).
checkFuncs :: String -> Int -> [(Int, Int)] -> Either String ()
checkFuncs what textLen funcs = do
  let exts = [(fromIntegral off :: Word64, fromIntegral size :: Word64) | (off, size) <- funcs]
  if any (\(off, _) -> off < 0) funcs
    then Left (what ++ ": negative function offset")
    else Right ()
  checkExtents what (fromIntegral textLen) exts

-- | Validate an object and emit its unwind tables
-- (See Note [Relocatable objects]).
buildObject :: NcgObject -> Either String BuiltObject
buildObject obj = do
  let textLen = B.length (oText obj)
  if null (oName obj)
    then Left "buildObject: empty object name"
    else Right ()
  if textLen == 0
    then Left ("buildObject: empty text: " ++ oName obj)
    else Right ()
  checkSyms ("buildObject:" ++ oName obj) textLen (oSyms obj)
  checkRelocs ("buildObject:" ++ oName obj) textLen (oRelocs obj)
  checkFuncs ("buildObject:" ++ oName obj) textLen (oFuncs obj)
  let exts =
        [ (fromIntegral off :: Word64, fromIntegral size :: Word64)
        | (off, size) <- oFuncs obj
        ]
  eh <- emitEhFrame (oArch obj) exts
  _ <- auditEhFrameChain (oArch obj) eh (fromIntegral textLen)
  ars <- emitLinkedAranges [(0, fromIntegral textLen)]
  _ <- auditLinkedAranges ars
  unwind <- emitUnwindIndex exts
  _ <- auditUnwindIndex unwind (fromIntegral textLen)
  Right (BuiltObject obj eh ars unwind)

-- Note [Two-object link]
-- ~~~~~~~~~~~~~~~~~~~~~~
-- 'linkObjects' lays any number of same-arch objects out with 16-byte
-- text alignment, resolves every relocation target across the whole
-- link (duplicates and dangling targets fail closed), applies @Abs64@
-- stores absolutely and @PC32@ stores PC-relatively with a signed-32
-- fit check, then re-emits the merged @.eh_frame@ (one CIE by
-- construction: CIE deduplication falls out of re-emission), the merged
-- @.debug_aranges@, and the rebased portable unwind index, auditing
-- each merged table back against the linked text size. The linked text
-- is fully determined by its inputs, so re-linking is byte-identical.
-- See Note [Two-object link].

-- | A linked image: merged text, global symbol addresses, and merged
-- verified unwind tables (See Note [Two-object link]).
data LinkedImage = LinkedImage
  { liArch :: Arch
  , liText :: B.ByteString
  , liSyms :: [(String, Word64)]
  , liEh :: B.ByteString
  , liAranges :: B.ByteString
  , liUnwind :: UnwindIndex
  }
  deriving (Eq, Show)

-- | Round @n@ up to a multiple of @a@.
alignWord :: Word64 -> Word64 -> Word64
alignWord n a = ((n + a - 1) `div` a) * a

-- | Insert a symbol address, refusing duplicates.
insertSym :: [(String, Word64)] -> (String, Word64) -> Either String [(String, Word64)]
insertSym acc (name, addr) =
  case lookup name acc of
    Just _ -> Left ("linkObjects: duplicate symbol: " ++ name)
    Nothing -> Right ((name, addr) : acc)

-- | Patch an 8-byte little-endian store.
patchLE64 :: B.ByteString -> Int -> Word64 -> Either String B.ByteString
patchLE64 bs off val = do
  if off < 0 || off + 8 > B.length bs
    then Left "linkObjects: Abs64 patch out of bounds"
    else Right ()
  let bytes =
        B.pack
          [ fromIntegral ((val `shiftR` (8 * i)) .&. (0xFF :: Word64))
          | i <- [0 .. 7 :: Int]
          ]
  Right (B.concat [B.take off bs, bytes, B.drop (off + 8) bs])

-- | Patch a 4-byte little-endian store.
patchLE32 :: B.ByteString -> Int -> Word32 -> Either String B.ByteString
patchLE32 bs off val = do
  if off < 0 || off + 4 > B.length bs
    then Left "linkObjects: PC32 patch out of bounds"
    else Right ()
  let bytes =
        B.pack
          [ fromIntegral (((val `shiftR` (8 * i)) .&. (0xFF :: Word32)) :: Word32)
          | i <- [0 .. 3 :: Int]
          ]
  Right (B.concat [B.take off bs, bytes, B.drop (off + 4) bs])

-- | Encode a @PC32@ store value: @target - siteAfter@ as signed 32-bit.
encodePc32 :: Word64 -> Word64 -> Either String Word32
encodePc32 siteAfter target = do
  let delta = toInteger target - toInteger siteAfter
  if delta < -2147483648 || delta > 2147483647
    then Left "encodePc32: PC32 relocation out of range"
    else Right (fromIntegral ((delta .&. 0xFFFFFFFF) :: Integer))

-- | Apply one relocation at linked-text @base@.
applyReloc :: [(String, Word64)] -> B.ByteString -> Word64 -> NcgReloc -> Either String B.ByteString
applyReloc syms text base rel = do
  addr <- case lookup (rTarget rel) syms of
    Just a -> Right a
    Nothing -> Left ("linkObjects: unresolved relocation: " ++ rTarget rel)
  case rKind rel of
    RelAbs64 -> patchLE64 text (fromIntegral base + rOff rel) addr
    RelPc32 -> do
      let siteAfter = base + fromIntegral (rOff rel) + 4
      val <- case encodePc32 siteAfter addr of
        Left _ -> Left ("linkObjects: PC32 relocation out of range: " ++ rTarget rel)
        Right v -> Right v
      patchLE32 text (fromIntegral base + rOff rel) val

-- | Link same-arch objects into one image (See Note [Two-object link]).
linkObjects :: [NcgObject] -> Either String LinkedImage
linkObjects [] = Left "linkObjects: no input objects"
linkObjects objs@(firstObj : _) = do
  let arch = oArch firstObj
  mapM_ (requireArch arch) objs
  bos <- mapM buildObject objs
  let pairs = [boObject bo | bo <- bos]
  -- Lay out: 16-byte aligned bases in input order.
  let bases = layOut 0 pairs
      layOut _ [] = []
      layOut base (o : rest) =
        base : layOut (alignWord (base + fromIntegral (B.length (oText o))) 16) rest
      textLen = foldBase 0 (zip bases pairs)
      foldBase acc [] = acc
      foldBase _ ((base, o) : rest) =
        foldBase (alignWord (base + fromIntegral (B.length (oText o))) 16) rest
  -- Global symbol table with duplicate refusal.
  syms <- foldSyms [] (zip bases pairs)
  -- Start from zeroed linked text, splice object bytes, apply relocs.
  let blank = B.replicate (fromIntegral textLen) 0
  spliced <- spliceAll blank (zip bases pairs)
  linked <- applyAll spliced syms (zip bases pairs)
  -- Rebased function extents stay sorted: bases increase and each
  -- object's extents sit inside its own text range.
  let funcs =
        concatMap
          (\(base, o) -> [(base + fromIntegral off, fromIntegral size) | (off, size) <- oFuncs o])
          (zip bases pairs)
  eh <- emitEhFrame arch funcs
  _ <- auditEhFrameChain arch eh textLen
  let ranges =
        [(base, fromIntegral (B.length (oText o))) | (base, o) <- zip bases pairs]
  ars <- emitLinkedAranges ranges
  arsRanges <- auditLinkedAranges ars
  if arsRanges /= ranges
    then Left "linkObjects: aranges roundtrip drift"
    else Right ()
  unwind <- emitUnwindIndex funcs
  _ <- auditUnwindIndex unwind textLen
  Right (LinkedImage arch linked syms eh ars unwind)
  where
    requireArch :: Arch -> NcgObject -> Either String ()
    requireArch want o =
      if oArch o == want
        then Right ()
        else Left ("linkObjects: arch mismatch: " ++ oName o)
    foldSyms :: [(String, Word64)] -> [(Word64, NcgObject)] -> Either String [(String, Word64)]
    foldSyms acc [] = Right acc
    foldSyms acc ((base, o) : rest) = do
      acc' <- foldOne acc [(n, base + fromIntegral off) | (n, off) <- oSyms o]
      foldSyms acc' rest
      where
        foldOne a [] = Right a
        foldOne a (s : ss) = do
          a' <- insertSym a s
          foldOne a' ss
    spliceAll :: B.ByteString -> [(Word64, NcgObject)] -> Either String B.ByteString
    spliceAll acc [] = Right acc
    spliceAll acc ((base, o) : rest) = do
      let off = fromIntegral base :: Int
          bytes = oText o
      if off < 0 || off + B.length bytes > B.length acc
        then Left "linkObjects: layout overflow"
        else Right ()
      spliceAll (B.concat [B.take off acc, bytes, B.drop (off + B.length bytes) acc]) rest
    applyAll
      :: B.ByteString -> [(String, Word64)] -> [(Word64, NcgObject)] -> Either String B.ByteString
    applyAll acc _ [] = Right acc
    applyAll acc syms ((base, o) : rest) = do
      acc' <- applyOne acc (oRelocs o)
      applyAll acc' syms rest
      where
        applyOne a [] = Right a
        applyOne a (r : rs) = do
          a' <- applyReloc syms a base r
          applyOne a' rs

-- Note [Linked address ranges]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The lane pins the deterministic @.debug_aranges@ v2\/addrsize-8
-- profile also used by 'ImageWriterDwarfDebug': @version@ 2,
-- @debug_info_offset@ 0 (the lane carries no @.debug_info@),
-- @address_size@ 8, @segment_size@ 0, four zero pad bytes, then
-- @(address, length)@ pairs sorted with nonzero length, no address
-- wrap, adjacency allowed but overlap refused, closed by the @(0,0)@
-- terminator with no trailing bytes. The auditor pins the header, the
-- terminator, and exact consumption; a nonzero pad, a zero-length
-- non-terminator entry, a backward or overlapping range, a missing
-- terminator, or any trailing bytes fail closed.
-- See Note [Linked address ranges].

-- | Emit the lane @.debug_aranges@ section for sorted address ranges
-- (See Note [Linked address ranges]).
emitLinkedAranges :: [(Word64, Word64)] -> Either String B.ByteString
emitLinkedAranges ranges = do
  checkExtents "emitLinkedAranges" maxBound ranges
  let n = length ranges
      body =
        putU16 2
          <> putU32 0
          <> BB.word8 8
          <> BB.word8 0
          <> BB.word8 0
          <> BB.word8 0
          <> BB.word8 0
          <> BB.word8 0
          <> mconcat [putU64 addr <> putU64 len | (addr, len) <- ranges]
          <> putU64 0
          <> putU64 0
      bodyLen = 12 + 16 * n + 16
  Right
    ( BL.toStrict
        ( BB.toLazyByteString
            (putU32 (fromIntegral bodyLen) <> body)
        )
    )

-- | Audit a lane @.debug_aranges@ section back to its ranges
-- (See Note [Linked address ranges]).
auditLinkedAranges :: B.ByteString -> Either String [(Word64, Word64)]
auditLinkedAranges bs = do
  if B.length bs < 28
    then Left "x2e-aranges: section too short"
    else Right ()
  len32 <- getU32 bs 0
  let len = fromIntegral len32 :: Int
  if 4 + len /= B.length bs
    then Left "x2e-aranges: length drift"
    else Right ()
  ver <- getU16 bs 4
  if ver /= 2
    then Left "x2e-aranges: bad version"
    else Right ()
  infoOff <- getU32 bs 6
  if infoOff /= 0
    then Left "x2e-aranges: bad debug_info offset"
    else Right ()
  let addrSize = B.index bs 10
  if addrSize /= 8
    then Left "x2e-aranges: bad address size"
    else Right ()
  let segSize = B.index bs 11
  if segSize /= 0
    then Left "x2e-aranges: bad segment size"
    else Right ()
  pad <- getU32 bs 12
  if pad /= 0
    then Left "x2e-aranges: nonzero pad"
    else Right ()
  let tupleCount = (len - 12 - 16) `div` 16
  if (len - 12 - 16) `mod` 16 /= 0 || tupleCount < 0
    then Left "x2e-aranges: bad tuple area"
    else Right ()
  tuples <- mapM (tupleAt 16) [0 .. tupleCount - 1]
  (termA, termL) <- tupleAt 16 tupleCount
  if termA /= 0 || termL /= 0
    then Left "x2e-aranges: missing terminator"
    else Right ()
  checkExtents "x2e-aranges" maxBound tuples
  Right tuples
  where
    tupleAt :: Int -> Int -> Either String (Word64, Word64)
    tupleAt base i = do
      addr <- getU64 bs (base + i * 16)
      len <- getU64 bs (base + i * 16 + 8)
      Right (addr, len)

-- Note [Portable unwind index]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Mach-O second-level-regular @__unwind_info@ pages and PE @.pdata@
-- records share one shape the lane keeps as a portable table: sorted,
-- pairwise-disjoint @(functionOffset, functionSize)@ entries with
-- nonzero sizes. 'emitUnwindIndex' pins emission order to address
-- order; 'auditUnwindIndex' pins the order, the disjointness, and the
-- text bound. The lane carries no personalities, encodings, or
-- chained-fixup payloads: those stay with 'ImageWriterUnwindBuildId'
-- and 'ImageWriterPeChained', which this table rebases at link time
-- alongside the @.eh_frame@ chains.
-- See Note [Portable unwind index].

-- | Portable unwind index: sorted disjoint function ranges.
newtype UnwindIndex = UnwindIndex
  { uiEntries :: [(Word64, Word64)]
  }
  deriving (Eq, Show)

-- | Emit the portable unwind index (See Note [Portable unwind index]).
emitUnwindIndex :: [(Word64, Word64)] -> Either String UnwindIndex
emitUnwindIndex exts = do
  checkExtents "emitUnwindIndex" maxBound exts
  Right (UnwindIndex exts)

-- | Audit the portable unwind index against @textSize@
-- (See Note [Portable unwind index]).
auditUnwindIndex :: UnwindIndex -> Word64 -> Either String [(Word64, Word64)]
auditUnwindIndex (UnwindIndex exts) textSize = do
  checkExtents "auditUnwindIndex" textSize exts
  Right exts

-- Note [Lane ET_REL layout]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'emitRelocElf' lays one object out as a minimal 64-bit little-endian
-- relocatable ELF: @ET_REL@ with eight sections (null, @.text@, the
-- lane @.eh_frame@, @.debug_aranges@, @.symtab@, @.strtab@,
-- @.shstrtab@, @.rela.text@). Symbols are the null entry, one
-- @STT_SECTION@ entry for @.text@, then the object's globals in
-- definition order; relocations reference those globals with the lane
-- @Abs64@\/@PC32@ type pair and zero addends. The section headers are
-- byte-exact under re-emission, which is what 'decodeRelocElfSections'
-- and the external @llvm-readobj@\/@llvm-dwarfdump@ oracles re-derive.
-- See Note [Lane ET_REL layout].

-- | Relocation type number for the lane target and kind.
relType :: Arch -> NcgRelKind -> Word32
relType ArchX86_64 RelAbs64 = 1
relType ArchX86_64 RelPc32 = 2
relType ArchAArch64 RelAbs64 = 257
relType ArchAArch64 RelPc32 = 261

-- | Section names in header order (index 0 is null).
laneSectionNames :: [String]
laneSectionNames =
  ["", ".text", ".eh_frame", ".debug_aranges", ".symtab", ".strtab", ".shstrtab", ".rela.text"]

-- | Byte offset of each section name inside the string table.
shstrOffsets :: [Int]
shstrOffsets = go 0 laneSectionNames
  where
    go _ [] = []
    go off (n : rest) = off : go (off + length n + 1) rest

-- | Emit a real relocatable ELF64 object for one lane object
-- (See Note [Lane ET_REL layout]).
emitRelocElf :: Arch -> NcgObject -> Either String B.ByteString
emitRelocElf arch obj = do
  if oArch obj /= arch
    then Left "emitRelocElf: arch mismatch"
    else Right ()
  bo <- buildObject obj
  let text = oText obj
      eh = boEh bo
      ars = boAranges bo
      textLen = B.length text
      ehLen = B.length eh
      arsLen = B.length ars
      globals = oSyms obj
      externals = dedup [rTarget r | r <- oRelocs obj, lookup (rTarget r) globals == Nothing]
      nSym = 2 + length globals + length externals
      strtab =
        B.concat
          ( B.singleton 0
              : [B.pack (map (fromIntegral . fromEnum) (name ++ "\0")) | (name, _) <- globals]
              ++ [B.pack (map (fromIntegral . fromEnum) (name ++ "\0")) | name <- externals]
          )
      strLen = B.length strtab
      symBytes = symtabBytes globals externals
      relaBytes = relaBytesFor arch obj globals externals
      offText = 64
      offEh = alignUp (offText + textLen) 8
      offArs = alignUp (offEh + ehLen) 8
      offSym = alignUp (offArs + arsLen) 8
      offStr = offSym + nSym * 24
      shstr =
        B.concat
          [B.pack (map (fromIntegral . fromEnum) (n ++ "\0")) | n <- laneSectionNames]
      offShstr = alignUp (offStr + strLen) 8
      offRela = alignUp (offShstr + B.length shstr) 8
      shoff = alignUp (offRela + B.length relaBytes) 8
      shName idx = case drop idx shstrOffsets of
        (off : _) -> off
        [] -> 0
      shdr :: Int -> Word32 -> Word64 -> Word64 -> Int -> Int -> Word32 -> Word32 -> Word64 -> Word64 -> BB.Builder
      shdr name typ flags addr off size link info align entsize =
        putU32 (fromIntegral name)
          <> putU32 typ
          <> putU64 flags
          <> putU64 addr
          <> putU64 (fromIntegral off)
          <> putU64 (fromIntegral size)
          <> putU32 link
          <> putU32 info
          <> putU64 align
          <> putU64 entsize
      hdr =
        BL.toStrict
          ( BB.toLazyByteString
              ( BB.byteString (B.pack [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0])
                  <> BB.byteString (B.replicate 8 0)
                  <> putU16 1
                  <> putU16 (archMachine arch)
                  <> putU32 1
                  <> putU64 0
                  <> putU64 0
                  <> putU64 (fromIntegral shoff)
                  <> putU32 0
                  <> putU16 64
                  <> putU16 0
                  <> putU16 0
                  <> putU16 64
                  <> putU16 8
                  <> putU16 6
              )
          )
      shdrs =
        BL.toStrict
          ( BB.toLazyByteString
              ( shdr 0 0 0 0 0 0 0 0 0 0
                  <> shdr (shName 1) 1 0x6 0 offText textLen 0 0 16 0
                  <> shdr (shName 2) 1 0x2 0 offEh ehLen 0 0 8 0
                  <> shdr (shName 3) 1 0x0 0 offArs arsLen 0 0 8 0
                  <> shdr (shName 4) 2 0x0 0 offSym (nSym * 24) 5 2 8 24
                  <> shdr (shName 5) 3 0x0 0 offStr strLen 0 0 1 0
                  <> shdr (shName 6) 3 0x0 0 offShstr (B.length shstr) 0 0 1 0
                  <> shdr (shName 7) 4 0x0 0 offRela (B.length relaBytes) 4 1 8 24
              )
          )
      padTo target acc
        | B.length acc >= target = acc
        | otherwise = B.concat [acc, B.replicate (target - B.length acc) 0]
  Right
    ( padTo
        shoff
        ( padTo
            offRela
            ( padTo
                offShstr
                ( padTo
                    offStr
                    ( padTo
                        offSym
                        (padTo offArs (padTo offEh (padTo offText hdr <> text) <> eh) <> ars)
                        <> symBytes
                    )
                    <> strtab
                )
                <> shstr
            )
            <> relaBytes
        )
        <> shdrs
    )

-- | Deduplicate preserving first-occurrence order.
-- See Note [B3 Codegen Atoms Perf].
dedup :: [String] -> [String]
dedup = dedupB3

-- | 'dedup' through one membership set: O(N log N), byte-identical
-- output (first-occurrence order preserved).
-- See Note [B3 Codegen Atoms Perf].
dedupB3 :: Ord a => [a] -> [a]
dedupB3 = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Symbol-table bytes: null, @.text@ section symbol, defined globals,
-- then undefined externals (relocation targets with no definition in
-- this object, @SHN_UNDEF@ so @ET_REL@ links resolve cross-object).
symtabBytes :: [(String, Int)] -> [String] -> B.ByteString
symtabBytes globals externals =
  BL.toStrict
    ( BB.toLazyByteString
        ( nullSym
            <> sectionSym
            <> mconcat [globalSym name off | (name, off) <- globals]
            <> mconcat [undefSym name | name <- externals]
        )
    )
  where
    nullSym :: BB.Builder
    nullSym = putU32 0 <> putU16 0 <> putU16 0 <> putU64 0 <> putU64 0
    sectionSym :: BB.Builder
    sectionSym = putU32 0 <> BB.word8 0x03 <> BB.word8 0 <> putU16 1 <> putU64 0 <> putU64 0
    globalSym :: String -> Int -> BB.Builder
    globalSym name off =
      putU32 (strOffset name)
        <> BB.word8 0x12
        <> BB.word8 0
        <> putU16 1
        <> putU64 (fromIntegral off)
        <> putU64 0
    undefSym :: String -> BB.Builder
    undefSym name =
      putU32 (strOffset name)
        <> BB.word8 0x10
        <> BB.word8 0
        <> putU16 0
        <> putU64 0
        <> putU64 0
    strOffset :: String -> Word32
    strOffset want = go 1 (map fst globals ++ externals)
      where
        go _ [] = 0
        go acc (name : rest)
          | name == want = fromIntegral acc
          | otherwise = go (acc + length name + 1) rest

-- | @.rela.text@ bytes for the object's relocations. Defined symbols
-- resolve to their table index; externals resolve to the appended
-- @SHN_UNDEF@ entries (never index 0: an unknown name is a lane bug
-- and fails closed here rather than emitting a null-symbol reloc).
relaBytesFor :: Arch -> NcgObject -> [(String, Int)] -> [String] -> B.ByteString
relaBytesFor arch obj globals externals =
  BL.toStrict
    ( BB.toLazyByteString
        (mconcat [oneReloc r | r <- oRelocs obj])
    )
  where
    oneReloc :: NcgReloc -> BB.Builder
    oneReloc r =
      putU64 (fromIntegral (rOff r))
        <> putU64 ((fromIntegral (symIndex (rTarget r)) `shiftL` 32) .|. fromIntegral (relType arch (rKind r)))
        <> putU64 0
    symIndex :: String -> Word32
    symIndex want = go 2 (map fst globals ++ externals)
      where
        go :: Int -> [String] -> Word32
        go _ [] = error ("relaBytesFor: unknown symbol: " ++ want)
        go idx (name : rest)
          | name == want = fromIntegral idx
          | otherwise = go (idx + 1) rest

-- | Decode the section headers of a lane object back to
-- @(name, fileOffset, fileSize)@ triples in header order
-- (See Note [Lane ET_REL layout]).
decodeRelocElfSections :: B.ByteString -> Either String [(String, Word64, Word64)]
decodeRelocElfSections bs = do
  magic <- getBytes bs 0 4
  if magic /= B.pack [0x7F, 0x45, 0x4C, 0x46]
    then Left "x2e-elf: bad magic"
    else Right ()
  let klass = B.index bs 4
  if klass /= 2
    then Left "x2e-elf: want ELFCLASS64"
    else Right ()
  let dat = B.index bs 5
  if dat /= 1
    then Left "x2e-elf: want ELFDATA2LSB"
    else Right ()
  eType <- getU16 bs 16
  if eType /= 1
    then Left "x2e-elf: want ET_REL"
    else Right ()
  eMachine <- getU16 bs 18
  if eMachine /= 62 && eMachine /= 183
    then Left "x2e-elf: unexpected machine"
    else Right ()
  eShoff <- getU64 bs 40
  eShentsize <- getU16 bs 58
  eShnum <- getU16 bs 60
  eShstrndx <- getU16 bs 62
  if eShentsize /= 64
    then Left "x2e-elf: bad shentsize"
    else Right ()
  let nsh = fromIntegral eShnum :: Int
  if nsh /= 8
    then Left "x2e-elf: want eight lane sections"
    else Right ()
  sects <- mapM (readShdr (fromIntegral eShoff)) [0 .. nsh - 1]
  let shstrIdx = fromIntegral eShstrndx :: Int
  (_, shstrOff, shstrSize) <- atIndex shstrIdx sects
  shstr <- getBytes bs (fromIntegral shstrOff) (fromIntegral shstrSize)
  mapM (nameSect shstr) sects
  where
    readShdr :: Int -> Int -> Either String (Int, Word64, Word64)
    readShdr shoff i = do
      let base = shoff + i * 64
      name <- getU32 bs base
      off <- getU64 bs (base + 24)
      size <- getU64 bs (base + 32)
      Right (fromIntegral name, off, size)
    atIndex :: Int -> [a] -> Either String a
    atIndex _ [] = Left "x2e-elf: section index out of range"
    atIndex 0 (x : _) = Right x
    atIndex n (_ : rest) = atIndex (n - 1) rest
    nameSect :: B.ByteString -> (Int, Word64, Word64) -> Either String (String, Word64, Word64)
    nameSect shstr (nameOff, off, size) = do
      name <- getCString shstr nameOff
      Right (name, off, size)
