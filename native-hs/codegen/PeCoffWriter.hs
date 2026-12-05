-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell deterministic 64-bit PE32+ emitter for ARM64 and AMD64.
--
-- Lowers linked 'CodeAtom' DAG order (entry first, as 'linkReachable'
-- returns) into a complete @PE32+@ image: an MS-DOS stub (@e_lfanew@ ->
-- @"PE\\0\\0"@), a COFF header (machine ARM64 @0xAA64@ \/ AMD64 @0x8664@),
-- a 240-byte PE32+ optional header (magic @0x20B@, @TimeDateStamp@ 0),
-- @.text@ (linked code), @.rdata@ (linked rodata, then the export
-- directory, then the import tables), and @.reloc@ (base relocations,
-- present only when @Abs64@ fixups exist, otherwise omitted and
-- @NumberOfSections@ drops from 3 to 2).
--
-- Conventions (documented here so the verifier and callers agree): the
-- subsystem is @WINDOWS_CUI@ (3) for both executables and DLLs (the
-- loader ignores the subsystem for DLLs); the entry RVA is always the
-- linked entry symbol, including for DLLs; export names are sorted
-- strictly ascending (binary-search order); import DLLs and their symbols
-- are sorted with duplicates merged; every timestamp is zero, so
-- rebuilding the same inputs yields byte-identical output.
module PeCoffWriter
  ( PeArch (..)
  , PeKind (..)
  , emitPe
  , emitPeWithGot
  , peImageBase
  , peSectionAlign
  , peFileAlign
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.|.), shiftL)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word16, Word32, Word64)
import CodeAtom
import GotImageSection (buildGotSlots, ghcColdTableSymbol, ghcEntryGotSymbol)

-- | Target architecture.
data PeArch = PeArm64 | PeAmd64
  deriving (Eq, Show, Enum, Bounded)

-- | Image flavour.
data PeKind = PeExe | PeDll
  deriving (Eq, Show, Enum, Bounded)

-- | Canonical image base: @0x140000000@ for executables (the default
-- Windows x64/ARM64 load address), @0x180000000@ for DLLs.
peImageBase :: PeKind -> Word64
peImageBase PeExe = 0x140000000
peImageBase PeDll = 0x180000000

-- | In-memory section alignment (4 KB pages).
peSectionAlign :: Int
peSectionAlign = 0x1000

-- | On-disk section alignment.
peFileAlign :: Int
peFileAlign = 0x200

-- ------------------------------------------------------------ constants

-- | File offset of @e_lfanew@'s target: the DOS stub is 64 bytes.
eLfanew :: Int
eLfanew = 0x40

-- | PE32+ optional header size in bytes.
optHeaderSize :: Int
optHeaderSize = 240

-- | One section header is 40 bytes.
sectHeaderSize :: Int
sectHeaderSize = 40

-- | COFF machine codes.
peMachine :: PeArch -> Word32
peMachine PeArm64 = 0xAA64
peMachine PeAmd64 = 0x8664

-- | COFF characteristics: @EXECUTABLE_IMAGE | LARGE_ADDRESS_AWARE@,
-- plus @DLL@ for shared libraries.
peCharacteristics :: PeKind -> Word32
peCharacteristics PeExe = 0x0022
peCharacteristics PeDll = 0x2022

-- | @HIGH_ENTROPY_VA | DYNAMIC_BASE | NX_COMPAT@.
peDllCharacteristics :: Word32
peDllCharacteristics = 0x0160

-- | @IMAGE_SUBSYSTEM_WINDOWS_CUI@, used for DLLs too (loader-ignored).
peSubsystem :: Word32
peSubsystem = 3

-- | @CNT_CODE | EXECUTE | READ@.
textChars :: Word32
textChars = 0x60000020

-- | @CNT_INITIALIZED_DATA | READ@.
rdataChars :: Word32
rdataChars = 0x40000040

-- | @CNT_INITIALIZED_DATA | READ | DISCARDABLE@.
relocChars :: Word32
relocChars = 0x42000040

-- | @CNT_INITIALIZED_DATA | READ | WRITE@ for the @__ghc_entry_got@ slot table.
dataChars :: Word32
dataChars = 0xC0000040

-- | Base-relocation type for 64-bit absolute addresses.
relTypeDir64 :: Int
relTypeDir64 = 10

-- ------------------------------------------------------------ small builders

-- | NUL-terminated ASCII string bytes (same truncation convention as the
-- sibling writers: callers pass loader names).
strBytes :: String -> B.ByteString
strBytes s = B.pack (map (fromIntegral . fromEnum) (s ++ "\0"))

-- | Little-endian builders from 'Int' quantities.
w16i :: Int -> BB.Builder
w16i v = BB.word16LE (fromIntegral v)

w32i :: Int -> BB.Builder
w32i v = BB.word32LE (fromIntegral v)

w64i :: Int -> BB.Builder
w64i v = BB.word64LE (fromIntegral v)

-- | Zero-extend a blob to exactly @n@ bytes (inputs are never longer by
-- construction; the linker fixes every code\/rodata length).
extend :: Int -> B.ByteString -> B.ByteString
extend n bs = B.concat [bs, B.replicate (n - B.length bs) 0]

-- | One section-header row.
data SectDesc = SectDesc
  { sdName :: String
  , sdVSize :: Int
  , sdRVA :: Int
  , sdRawSize :: Int
  , sdRaw :: Int
  , sdChars :: Word32
  }

-- ------------------------------------------------------------ emission

-- | Emit a complete PE32+ image.
--
-- Arguments: target architecture, image flavour, linked-order atoms
-- (entry first), the entry symbol, and imports as @(dllName, [symbol])@.
-- 'PeArm64' accepts @DarwinArm64@ atoms only; 'PeAmd64' accepts
-- @LinuxX86_64@ atoms only. Import DLLs are sorted by name, their symbols
-- sorted with duplicates merged; DLLs or symbols with empty names fail.
-- Exported symbols are every atom export, sorted ascending; duplicates
-- fail. The @.reloc@ section (and its data-directory entry) exists only
-- when some atom carries an 'Abs64' fixup.
emitPe :: PeArch -> PeKind -> [CodeAtom] -> String -> [(String, [String])] -> Either String B.ByteString
emitPe arch kind atoms entry imports = do
  let want = case arch of
        PeArm64 -> DarwinArm64
        PeAmd64 -> LinuxX86_64
  mapM_ (requireArch want) atoms
  lay <- layoutAtoms atoms
  expNames <- sortedExports atoms
  normImps <- normImports imports
  if null expNames then Left "emitPe: no exported symbols" else Right ()
  let base = peImageBase kind
      codeLen = alCodeSize lay
      rodataLen = alRodataSize lay
      nExp = length expNames
      edataLen = 40 + 10 * nExp + sum [length n + 1 | n <- expNames]
      idataLen = importSize normImps
      rdataVSize = rodataLen + edataLen + idataLen
      hasReloc = any (any (\r -> rfKind r == Abs64) . atomRelocs) atoms
      nSecs = if hasReloc then 3 else 2
      hdrEnd = eLfanew + 4 + 20 + optHeaderSize + sectHeaderSize * nSecs
      sizeHeaders = alignUp hdrEnd peFileAlign
      textRVA = alignUp sizeHeaders peSectionAlign
      textVma = base + fromIntegral textRVA
      rdataRVA = alignUp (textRVA + codeLen) peSectionAlign
      rdataVma = base + fromIntegral rdataRVA
  img <- placeAndPatch want textVma rdataVma entry lay
  let entryRVA = liEntryVma img - base
  funcRVAs <- mapM (funcRVA base (liSymbols img)) expNames
  let sites =
        sort
          [ textRVA + paCodeOff p + rfOffset r
          | p <- liPlaced img
          , r <- atomRelocs (paAtom p)
          , rfKind r == Abs64
          ]
      relocBytes = buildRelocBlocks sites
      relocVSize = B.length relocBytes
      relocRVA = alignUp (rdataRVA + rdataVSize) peSectionAlign
      lastEnd = if hasReloc then relocRVA + relocVSize else rdataRVA + rdataVSize
      sizeImage = alignUp lastEnd peSectionAlign
      textRawSize = alignUp codeLen peFileAlign
      rdataRawSize = alignUp rdataVSize peFileAlign
      relocRawSize = alignUp relocVSize peFileAlign
      textRaw = sizeHeaders
      rdataRaw = textRaw + textRawSize
      relocRaw = rdataRaw + rdataRawSize
      edataOff = rodataLen
      idataOff = rodataLen + edataLen
      expDir = (rdataRVA + edataOff, edataLen)
      impDir = if null normImps then (0, 0) else (rdataRVA + idataOff, idataLen)
      relDir = if hasReloc then (relocRVA, relocVSize) else (0, 0)
      secs =
        [ SectDesc ".text" codeLen textRVA textRawSize textRaw textChars
        , SectDesc ".rdata" rdataVSize rdataRVA rdataRawSize rdataRaw rdataChars
        ]
          ++ [SectDesc ".reloc" relocVSize relocRVA relocRawSize relocRaw relocChars | hasReloc]
  edata <- buildExport rdataRVA edataOff funcRVAs expNames
  let idata = buildImport rdataRVA idataOff normImps
  if B.length edata /= edataLen then Left "emitPe: export size drift" else Right ()
  if B.length idata /= idataLen then Left "emitPe: import size drift" else Right ()
  let hdr =
        buildHeaders
          arch
          kind
          sizeHeaders
          sizeImage
          (fromIntegral entryRVA)
          textRawSize
          (rdataRawSize + (if hasReloc then relocRawSize else 0))
          textRVA
          base
          expDir
          impDir
          relDir
          secs
  if B.length hdr /= hdrEnd then Left "emitPe: header size drift" else Right ()
  let body =
        B.concat
          ( [ extend sizeHeaders hdr
            , extend textRawSize (liCode img)
            , extend rdataRawSize (B.concat [liRodata img, edata, idata])
            ]
              ++ [extend relocRawSize relocBytes | hasReloc]
          )
  Right body

-- ------------------------------------------------------------ GOT images

-- | Emit a PE32+ image carrying the direct-@GOT@ contract sections.
--
-- Like 'emitPe' (same base, same @.text@\/@.rdata@ code and rodata
-- placement, same export\/import directories), plus:
--
-- * the @coldBytes@ cold-table image is appended to @.rdata@ just before
--   the export directory and exported as @__ghc_info_table@;
-- * a @.data@ section (@CNT_INITIALIZED_DATA | READ | WRITE@) holds one
--   resolved 8-byte slot VMA per ordered @gotSyms@ name ('Left' on the
--   first unresolvable name) and is exported as @__ghc_entry_got@;
-- * @.reloc@ carries @IMAGE_REL_BASED_DIR64@ entries covering every GOT
--   slot (plus any 'Abs64' sites) so loaders slide every slot under ASLR.
--
-- 'emitPe' is unchanged.
emitPeWithGot :: PeArch -> PeKind -> [CodeAtom] -> String -> [(String, [String])] -> B.ByteString -> [String] -> Either String B.ByteString
emitPeWithGot arch kind atoms entry imports coldBytes gotSyms = do
  let want = case arch of
        PeArm64 -> DarwinArm64
        PeAmd64 -> LinuxX86_64
  mapM_ (requireArch want) atoms
  lay <- layoutAtoms atoms
  atomExps <- sortedExports atoms
  -- Note [B3 Multi-Arch NCG Perf]
  -- Single-pass O(N log N) multi-arch NCG emission: every writer in this
  -- slice replaces quadratic @(++)@\/'nub'\/'elem' scans and repeated
  -- chunk copying with strict 'Map'\/'Set' single-pass folds. Here the
  -- table-clash gate probes one export 'Set', and every per-symbol
  -- resolution below ('resolveGot', 'funcRVA', 'funcRVA'') reuses one
  -- symbol 'Map' per image instead of a linear scan per symbol.
  let expSet = Set.fromList atomExps
  mapM_ (rejectTableClash expSet) [ghcEntryGotSymbol, ghcColdTableSymbol]
  let expNames = sort (atomExps ++ [ghcEntryGotSymbol, ghcColdTableSymbol])
  normImps <- normImports imports
  if null atomExps then Left "emitPeWithGot: no exported symbols" else Right ()
  let base = peImageBase kind
      codeLen = alCodeSize lay
      rodataLen = alRodataSize lay
      coldLen = B.length coldBytes
      nGot = length gotSyms
      gotLen = nGot * 8
      nExp = length expNames
      edataLen = 40 + 10 * nExp + sum [length n + 1 | n <- expNames]
      idataLen = importSize normImps
      rdataVSize = rodataLen + coldLen + edataLen + idataLen
      hasAbs = any (any (\r -> rfKind r == Abs64) . atomRelocs) atoms
      hasReloc = hasAbs || nGot > 0
      nSecs = if hasReloc then 4 else 3
      hdrEnd = eLfanew + 4 + 20 + optHeaderSize + sectHeaderSize * nSecs
      sizeHeaders = alignUp hdrEnd peFileAlign
      textRVA = alignUp sizeHeaders peSectionAlign
      textVma = base + fromIntegral textRVA
      rdataRVA = alignUp (textRVA + codeLen) peSectionAlign
      rdataVma = base + fromIntegral rdataRVA
      dataRVA = alignUp (rdataRVA + rdataVSize) peSectionAlign
  -- Table-section overrides win over any table-carrying atom with the same
  -- name (callers hitting 'rejectTableClash' pass the atoms without them, in
  -- which case the overrides simply add the names), so every @ADRP@\/@ADD@
  -- reference resolves to @.data@ even though linked atoms may still carry
  -- their own (identically ordered) slot image for the plain path.
  let coldRVA0 = rdataRVA + rodataLen
  img <- placeAndPatchWithOverrides want textVma rdataVma entry lay [(ghcEntryGotSymbol, base + fromIntegral dataRVA, SymCode), (ghcColdTableSymbol, base + fromIntegral coldRVA0, SymRodata)]
  gotVmas <- mapM (resolveGot img) gotSyms
  let gotBlob = buildGotSlots gotVmas
  if B.length gotBlob /= gotLen
    then Left "emitPeWithGot: GOT slot image has unexpected length"
    else Right ()
  let entryRVA = liEntryVma img - base
      coldRVA = coldRVA0
  funcRVAs <- mapM (funcRVA' base (liSymbols img) dataRVA coldRVA) expNames
  let sites =
        sort
          ( [ textRVA + paCodeOff p + rfOffset r
            | p <- liPlaced img
            , r <- atomRelocs (paAtom p)
            , rfKind r == Abs64
            ]
              ++ [dataRVA + 8 * i | i <- [0 .. nGot - 1]]
          )
      relocBytes = buildRelocBlocks sites
      relocVSize = B.length relocBytes
      relocRVA = alignUp (dataRVA + gotLen) peSectionAlign
      lastEnd = if hasReloc then relocRVA + relocVSize else dataRVA + gotLen
      sizeImage = alignUp lastEnd peSectionAlign
      textRawSize = alignUp codeLen peFileAlign
      rdataRawSize = alignUp rdataVSize peFileAlign
      dataRawSize = alignUp gotLen peFileAlign
      relocRawSize = alignUp relocVSize peFileAlign
      textRaw = sizeHeaders
      rdataRaw = textRaw + textRawSize
      dataRaw = rdataRaw + rdataRawSize
      relocRaw = dataRaw + dataRawSize
      edataOff = rodataLen + coldLen
      idataOff = rodataLen + coldLen + edataLen
      expDir = (rdataRVA + edataOff, edataLen)
      impDir = if null normImps then (0, 0) else (rdataRVA + idataOff, idataLen)
      relDir = if hasReloc then (relocRVA, relocVSize) else (0, 0)
      secs =
        [ SectDesc ".text" codeLen textRVA textRawSize textRaw textChars
        , SectDesc ".rdata" rdataVSize rdataRVA rdataRawSize rdataRaw rdataChars
        , SectDesc ".data" gotLen dataRVA dataRawSize dataRaw dataChars
        ]
          ++ [SectDesc ".reloc" relocVSize relocRVA relocRawSize relocRaw relocChars | hasReloc]
  edata <- buildExport rdataRVA edataOff funcRVAs expNames
  let idata = buildImport rdataRVA idataOff normImps
  if B.length edata /= edataLen then Left "emitPeWithGot: export size drift" else Right ()
  if B.length idata /= idataLen then Left "emitPeWithGot: import size drift" else Right ()
  let hdr =
        buildHeaders
          arch
          kind
          sizeHeaders
          sizeImage
          (fromIntegral entryRVA)
          textRawSize
          (rdataRawSize + dataRawSize + (if hasReloc then relocRawSize else 0))
          textRVA
          base
          expDir
          impDir
          relDir
          secs
  if B.length hdr /= hdrEnd then Left "emitPeWithGot: header size drift" else Right ()
  let body =
        B.concat
          ( [ extend sizeHeaders hdr
            , extend textRawSize (liCode img)
            , extend rdataRawSize (B.concat [liRodata img, coldBytes, edata, idata])
            , extend dataRawSize gotBlob
            ]
              ++ [extend relocRawSize relocBytes | hasReloc]
          )
  Right body
  where
    rejectTableClash expSet t =
      if Set.member t expSet
        then Left ("emitPeWithGot: table symbol already exported: " ++ t)
        else Right ()
    resolveGot li =
      let symMap = Map.fromList [(n, v) | (n, v, _) <- liSymbols li]
       in \s -> case Map.lookup s symMap of
            Just v -> Right v
            Nothing -> Left ("emitPeWithGot: unresolvable " ++ ghcEntryGotSymbol ++ " symbol: " ++ s)
    funcRVA' b syms gotRVA coldRVA =
      let fallback = funcRVA b syms
       in \n ->
              if n == ghcEntryGotSymbol
                then Right (fromIntegral gotRVA)
                else
                  if n == ghcColdTableSymbol
                    then Right (fromIntegral coldRVA)
                    else fallback n

-- | Reject atoms of the wrong architecture.
requireArch :: ArchABI -> CodeAtom -> Either String ()
requireArch want a =
  if atomArch a == want
    then Right ()
    else Left ("emitPe: arch mismatch in atom: " ++ atomId a)

-- | Every atom export, sorted ascending, duplicates rejected.
sortedExports :: [CodeAtom] -> Either String [String]
sortedExports atoms = do
  let names = sort (concatMap atomExports atoms)
  mapM_ (\n -> if null n then Left "emitPe: empty export name" else Right ()) names
  case findDup names of
    Just d -> Left ("emitPe: duplicate export: " ++ d)
    Nothing -> Right names
  where
    findDup (x : y : rest)
      | x == y = Just x
      | otherwise = findDup (y : rest)
    findDup _ = Nothing

-- | Sort DLLs by name, sort each symbol list, merge duplicate DLL
-- entries, drop duplicate symbols. Empty DLL or symbol names fail.
-- Duplicate DLL rows merge through one 'Set' union per DLL and emit
-- ascending symbol lists (See Note [B3 Multi-Arch NCG Perf]).
normImports :: [(String, [String])] -> Either String [(String, [String])]
normImports imps = do
  mapM_ checkDll imps
  let merged = Map.toList (Map.fromListWith Set.union [(d, Set.fromList ss) | (d, ss) <- imps])
  Right [(d, Set.toAscList s) | (d, s) <- merged]
  where
    checkDll (d, ss) = do
      if null d then Left "emitPe: empty DLL name" else Right ()
      mapM_ (\s -> if null s then Left "emitPe: empty import symbol" else Right ()) ss

-- | Absolute RVA of an exported symbol in the linked image.
-- The partial application @funcRVA base syms@ builds its symbol 'Map'
-- once and shares it across every per-name probe (See Note [B3
-- Multi-Arch NCG Perf]), so resolving @N@ exports costs O(N log N)
-- instead of O(N) linear scans per name.
funcRVA :: Word64 -> [(String, Word64, SymKind)] -> String -> Either String Word32
funcRVA base syms =
  let symMap = Map.fromList [(x, v) | (x, v, _) <- syms]
   in \n -> case Map.lookup n symMap of
        Just v -> Right (fromIntegral (v - base))
        Nothing -> Left ("emitPe: export missing from image: " ++ n)

-- ------------------------------------------------------------ .edata (exports)

-- | @IMAGE_EXPORT_DIRECTORY@ plus function/name/ordinal tables and name
-- strings. Names arrive sorted ascending with ordinals @0..n-1@, so the
-- name-pointer table is binary-search order by construction. @Base@ is 1.
buildExport :: Int -> Int -> [Word32] -> [String] -> Either String B.ByteString
buildExport rdataRVA edataOff funcRVAs names = do
  let n = length names
  if length funcRVAs /= n then Left "emitPe: export/function count drift" else Right ()
  let strLens = [length nm + 1 | nm <- names]
      strOffs = take n (scanl (+) (edataOff + 40 + 10 * n) strLens)
      dir =
        mconcat
          [ BB.word32LE 0 -- Characteristics
          , BB.word32LE 0 -- TimeDateStamp
          , BB.word16LE 0 -- MajorVersion
          , BB.word16LE 0 -- MinorVersion
          , BB.word32LE 0 -- Name (no DLL name)
          , BB.word32LE 1 -- Base
          , w32i n -- NumberOfFunctions
          , w32i n -- NumberOfNames
          , w32i (rdataRVA + edataOff + 40) -- AddressOfFunctions
          , w32i (rdataRVA + edataOff + 40 + 4 * n) -- AddressOfNames
          , w32i (rdataRVA + edataOff + 40 + 8 * n) -- AddressOfNameOrdinals
          ]
      funcs = mconcat [BB.word32LE f | f <- funcRVAs]
      namePtrs = mconcat [w32i (rdataRVA + o) | o <- strOffs]
      ords = mconcat [w16i i | i <- [0 .. n - 1]]
      strs = mconcat [BB.byteString (strBytes nm) | nm <- names]
  Right (BL.toStrict (BB.toLazyByteString (dir <> funcs <> namePtrs <> ords <> strs)))

-- ------------------------------------------------------------ .idata (imports)

-- | Byte size of one hint\/name entry: hint word plus NUL-terminated
-- name, padded to an even length.
hintSize :: String -> Int
hintSize s = let n = 2 + length s + 1 in n + (n `mod` 2)

-- | Total @.idata@ size: descriptors (plus null terminator), ILT\/IAT
-- arrays, hint\/name entries, and DLL name strings.
importSize :: [(String, [String])] -> Int
importSize dlls
  | null dlls = 0
  | otherwise =
      let counts = [length ss | (_, ss) <- dlls]
          arr = sum [8 * (c + 1) | c <- counts]
       in 20 * (length dlls + 1)
            + 2 * arr
            + sum [hintSize s | (_, ss) <- dlls, s <- ss]
            + sum [length dn + 1 | (dn, _) <- dlls]

-- | Import directory: one 20-byte descriptor per DLL plus a null
-- terminator, then per-DLL ILT and IAT arrays (each terminated by a zero
-- entry and initially pointing at the same hint\/name entry), hint\/name
-- entries, and DLL name strings. The data-directory size covers the whole
-- blob, so every table above is contained in it by construction.
buildImport :: Int -> Int -> [(String, [String])] -> B.ByteString
buildImport rdataRVA idataOff dlls
  | null dlls = B.empty
  | otherwise =
      BL.toStrict
        (BB.toLazyByteString (descs <> iltAll <> iatAll <> hints <> dllNames))
  where
    d = length dlls
    counts = [length ss | (_, ss) <- dlls]
    arrLens = [8 * (c + 1) | c <- counts]
    totalArr = sum arrLens
    iltBase = idataOff + 20 * (d + 1)
    iatBase = iltBase + totalArr
    iltOffs = take d (scanl (+) iltBase arrLens)
    iatOffs = take d (scanl (+) iatBase arrLens)
    allSyms = [(di, s) | (di, (_, ss)) <- zip [0 :: Int ..] dlls, s <- ss]
    hintLens = [hintSize s | (_, s) <- allSyms]
    hintBase = iatBase + totalArr
    hintOffs = take (length allSyms) (scanl (+) hintBase hintLens)
    nameBase = hintBase + sum hintLens
    dllNameOffs = take d (scanl (+) nameBase [length dn + 1 | (dn, _) <- dlls])
    -- One row per DLL pairs the entry with its own table offsets and
    -- its own slice of hint offsets, so no table is ever indexed
    -- positionally (hintOffs carries exactly one entry per imported
    -- symbol, and counts partitions them back per DLL).
    rows = zip3 dlls (zip3 iltOffs iatOffs dllNameOffs) (splitCounts counts hintOffs)
    splitCounts [] _ = []
    splitCounts (c : cs) xs = let (h, t) = splitAt c xs in h : splitCounts cs t
    descs =
      mconcat [desc ilt iat nmOff | (_, (ilt, iat, nmOff), _) <- rows]
        <> BB.byteString (B.replicate 20 0)
    desc ilt iat nmOff =
      mconcat
        [ w32i (rdataRVA + ilt) -- OriginalFirstThunk
        , BB.word32LE 0 -- TimeDateStamp
        , BB.word32LE 0 -- ForwarderChain
        , w32i (rdataRVA + nmOff) -- Name
        , w32i (rdataRVA + iat) -- FirstThunk
        ]
    iltAll = mconcat [thunkArray r | r <- rows]
    iatAll = mconcat [thunkArray r | r <- rows]
    thunkArray (_, _, hs) =
      mconcat [w64i (rdataRVA + h) | h <- hs]
        <> BB.word64LE 0
    hints = mconcat [hintEntry s | (_, s) <- allSyms]
    hintEntry s =
      BB.word16LE 0 <> BB.byteString (strBytes s)
        <> (if odd (2 + B.length (strBytes s)) then BB.word8 0 else mempty)
    dllNames = mconcat [BB.byteString (strBytes dn) | (dn, _) <- dlls]

-- ------------------------------------------------------------ .reloc

-- | @IMAGE_BASE_RELOCATION@ blocks covering every 'Abs64' site in
-- @.text@: sites are grouped by 4 KB page, each entry carries type
-- @DIR64@ (10) in the high 4 bits, and odd entry counts are padded with
-- an @ABSOLUTE@ (0) entry so every block size stays a multiple of 4.
-- No terminating zero block is emitted.
buildRelocBlocks :: [Int] -> B.ByteString
buildRelocBlocks sites = B.concat (map buildBlock (groupPages (sort sites)))
  where
    pageOf x = (x `div` 4096) * 4096
    groupPages [] = []
    groupPages (s : rest) =
      let pg = pageOf s
          (here, there) = span (\x -> pageOf x == pg) (s : rest)
       in (pg, here) : groupPages there
    buildBlock (pg, ss) =
      let raw = [fromIntegral ((relTypeDir64 `shiftL` 12) .|. (s - pg)) :: Word16 | s <- ss]
          padded = if odd (length raw) then raw ++ [0] else raw
          size = 8 + 2 * length padded
       in BL.toStrict
            ( BB.toLazyByteString
                ( w32i pg <> w32i size
                    <> mconcat (map BB.word16LE padded)
                )
            )

-- ------------------------------------------------------------ headers

-- | DOS stub, PE signature, COFF header, PE32+ optional header, and
-- section headers. Data directories: export at index 0, import at index
-- 1, base relocations at index 5 (each covering its whole blob); all
-- others are zero.
buildHeaders
  :: PeArch
  -> PeKind
  -> Int -- ^ SizeOfHeaders
  -> Int -- ^ SizeOfImage
  -> Int -- ^ entry RVA
  -> Int -- ^ SizeOfCode (.text raw size)
  -> Int -- ^ SizeOfInitializedData (.rdata + .reloc raw sizes)
  -> Int -- ^ BaseOfCode (.text RVA)
  -> Word64 -- ^ image base
  -> (Int, Int) -- ^ export directory (rva, size)
  -> (Int, Int) -- ^ import directory (rva, size)
  -> (Int, Int) -- ^ base-reloc directory (rva, size)
  -> [SectDesc] -- ^ sections in RVA order
  -> B.ByteString
buildHeaders arch kind sizeHeaders sizeImage entryRVA sizeCode sizeInit baseOfCode imgBase expDir impDir relDir secs =
  BL.toStrict (BB.toLazyByteString (dosPart <> sigPart <> coffPart <> optPart <> secsPart))
  where
    dosPart =
      BB.byteString (B.pack [0x4D, 0x5A])
        <> BB.byteString (B.replicate 58 0)
        <> BB.word32LE (fromIntegral eLfanew)
    sigPart = BB.byteString (B.pack [0x50, 0x45, 0, 0])
    coffPart =
      mconcat
        [ BB.word16LE (fromIntegral (peMachine arch))
        , w16i (length secs)
        , BB.word32LE 0 -- TimeDateStamp
        , BB.word32LE 0 -- PointerToSymbolTable
        , BB.word32LE 0 -- NumberOfSymbols
        , w16i optHeaderSize -- SizeOfOptionalHeader
        , BB.word16LE (fromIntegral (peCharacteristics kind))
        ]
    optPart =
      mconcat
        [ BB.word16LE 0x20B -- Magic: PE32+
        , BB.word8 0 -- MajorLinkerVersion
        , BB.word8 0 -- MinorLinkerVersion
        , w32i sizeCode -- SizeOfCode
        , w32i sizeInit -- SizeOfInitializedData
        , BB.word32LE 0 -- SizeOfUninitializedData
        , w32i entryRVA -- AddressOfEntryPoint
        , w32i baseOfCode -- BaseOfCode
        , BB.word64LE imgBase -- ImageBase
        , w32i peSectionAlign -- SectionAlignment
        , w32i peFileAlign -- FileAlignment
        , BB.word16LE 6 -- MajorOperatingSystemVersion
        , BB.word16LE 0 -- MinorOperatingSystemVersion
        , BB.word16LE 0 -- MajorImageVersion
        , BB.word16LE 0 -- MinorImageVersion
        , BB.word16LE 6 -- MajorSubsystemVersion
        , BB.word16LE 0 -- MinorSubsystemVersion
        , BB.word32LE 0 -- Win32VersionValue
        , w32i sizeImage -- SizeOfImage
        , w32i sizeHeaders -- SizeOfHeaders
        , BB.word32LE 0 -- CheckSum
        , BB.word16LE (fromIntegral peSubsystem) -- SubSystem
        , BB.word16LE (fromIntegral peDllCharacteristics) -- DllCharacteristics
        , BB.word64LE 0x100000 -- SizeOfStackReserve
        , BB.word64LE 0x1000 -- SizeOfStackCommit
        , BB.word64LE 0x100000 -- SizeOfHeapReserve
        , BB.word64LE 0x1000 -- SizeOfHeapCommit
        , BB.word32LE 0 -- LoaderFlags
        , BB.word32LE 16 -- NumberOfRvaAndSizes
        , dirPart expDir -- 0: export table
        , dirPart impDir -- 1: import table
        , dirPart (0, 0) -- 2: resource table
        , dirPart (0, 0) -- 3: exception table
        , dirPart (0, 0) -- 4: certificate table
        , dirPart relDir -- 5: base relocation table
        , mconcat (replicate 10 (dirPart (0, 0))) -- 6..15
        ]
    dirPart (r, s) = w32i r <> w32i s
    secsPart = mconcat (map sectPart secs)
    sectPart sd =
      mconcat
        [ BB.byteString (sectName (sdName sd))
        , w32i (sdVSize sd) -- VirtualSize
        , w32i (sdRVA sd) -- VirtualAddress
        , w32i (sdRawSize sd) -- SizeOfRawData
        , w32i (sdRaw sd) -- PointerToRawData
        , BB.word32LE 0 -- PointerToRelocations
        , BB.word32LE 0 -- PointerToLinenumbers
        , BB.word16LE 0 -- NumberOfRelocations
        , BB.word16LE 0 -- NumberOfLinenumbers
        , BB.word32LE (sdChars sd) -- Characteristics
        ]
    sectName n = B.take 8 (B.concat [B.pack (map (fromIntegral . fromEnum) n), B.replicate 8 0])
