-- SPDX-License-Identifier: Apache-2.0
-- | Batch 32 Slot 5A (Class M): WasmGC custom @name@ section, static
-- reloc linking metadata, and module deduplication.
--
-- Covers the multi-module linking shapes the core 'WasmModule' (see
-- 'WasmGcAst') carries only as bare functions, globals, and exports:
--
-- * the Wasm custom @name@ section (section id @0@, section name
--   @\"name\"@) with the module-name subsection (id @0@), the function
--   name map (id @1@: @vec (funcidx, name)@), and the local name map
--   (id @2@: @vec (funcidx, vec (localidx, name))@), framed as
--   @id + u32 length + vec payload@ with fail-closed decoders
--   refusing truncation, trailing bytes, duplicate entries, and
--   out-of-range function\/local indices;
-- * the @linking@ custom section (version @2@) carrying the symbol
--   table subsection (id @8@: @vec (kind, flags, index, name)@) for
--   cross-module symbol resolution, plus the @reloc.CODE@ and
--   @reloc.DATA@ custom sections (@target section index + vec
--   (type, offset, index, addend)@) describing position-dependent
--   fixups against the function-index and data-offset spaces;
-- * the pure-Haskell 'WasmGcStaticLink' pass ('staticLinkUnits')
--   merging two link units: structurally identical @rec@ type
--   definitions deduplicate (second-unit indices remap onto the first
--   occurrence), function exports rebase by the first unit's function
--   count, and reloc offsets rebase by the first unit's code\/data
--   sizes.  Duplicate exported symbol collisions, reloc offsets past
--   their section size, reloc indices past the function space, and
--   truncated custom sub-sections all fail closed with a
--   @link-section:@ refusal (INV-TEST-002 reachability discipline:
--   linking never invents symbols or silently drops fixups).
--
-- The binary layouts follow the Wasm tool-conventions @linking@
-- ('lld' \/ 'llvm' \/ 'wabt') field order (kind, flags, index, name;
-- reloc entries as type, offset, index, addend) and mirror
-- 'WasmGcAbiImport' (sections as @id + u32 length + vec payload@,
-- names as UTF-8 'WasmGcLeb128.encodeName') byte-for-byte on the
-- shared shapes.  Pure specification\/emitter module only: no live
-- runtimes and no hand-coded benchmark kernels (INV-TEST-004 scope
-- discipline).
module WasmGcLinkSection
  ( NameSection (..)
  , LinkSymbolKind (..)
  , LinkSymbol (..)
  , LinkingSection (..)
  , RelocEntry (..)
  , RelocSection (..)
  , LinkUnit (..)
  , LinkedUnit (..)
  , customSectionId
  , nameSectionName
  , linkingSectionName
  , relocCodeSectionName
  , relocDataSectionName
  , linkingVersion
  , linkingSymtabSubsection
  , relocFunctionIndexLeb
  , relocMemoryAddrLeb
  , relocTypeIndexLeb
  , relocGlobalIndexLeb
  , encodeNameSection
  , decodeNameSection
  , checkNameSection
  , encodeLinkingSection
  , decodeLinkingSection
  , encodeRelocSection
  , decodeRelocSection
  , checkRelocSection
  , canonRelocEntries
  , canonLinkUnit
  , checkLinkedUnit
  , staticLinkUnits
  , checkExportDupesB3
  , internAllB3
  , staticLinkUnitsB3
  ) where

import Data.Bits ((.&.), (.|.), shiftL)
import Data.Char (chr)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8, Word32)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import WasmGcAst (SubType (..))
import qualified WasmGcLeb128 as L

-- ---------------------------------------------------------------------------
-- Error prefix
-- ---------------------------------------------------------------------------

-- | Attach the @link-section:@ prefix to any linking refusal.
linkErr :: String -> Either String a
linkErr msg = Left ("link-section: " ++ msg)

-- ---------------------------------------------------------------------------
-- Section constants
-- ---------------------------------------------------------------------------

-- | The custom-section id shared by the @name@, @linking@, and
-- @reloc.*@ sections.
customSectionId :: Word8
customSectionId = 0

-- | The custom section name carrying debug names.
nameSectionName :: String
nameSectionName = "name"

-- | The custom section name carrying static-link metadata.
linkingSectionName :: String
linkingSectionName = "linking"

-- | The custom section name carrying @CODE@ (function-body) relocs.
relocCodeSectionName :: String
relocCodeSectionName = "reloc.CODE"

-- | The custom section name carrying @DATA@ (data-segment) relocs.
relocDataSectionName :: String
relocDataSectionName = "reloc.DATA"

-- | The @linking@ section version this slice emits and accepts (the
-- tool-conventions version pinned by 'lld' \/ 'wabt').
linkingVersion :: Word32
linkingVersion = 2

-- | The @linking@ symbol-table subsection id.
linkingSymtabSubsection :: Word32
linkingSymtabSubsection = 8

-- | Reloc type: function-index LEB fixup.
relocFunctionIndexLeb :: Word8
relocFunctionIndexLeb = 0

-- | Reloc type: linear-memory address LEB fixup.
relocMemoryAddrLeb :: Word8
relocMemoryAddrLeb = 2

-- | Reloc type: type-index LEB fixup.
relocTypeIndexLeb :: Word8
relocTypeIndexLeb = 4

-- | Reloc type: global-index LEB fixup.
relocGlobalIndexLeb :: Word8
relocGlobalIndexLeb = 6

-- ---------------------------------------------------------------------------
-- Cursor readers
-- ---------------------------------------------------------------------------

-- | Read one byte at an offset, failing closed on truncation.
atOff :: ByteString -> Int -> Either String Word8
atOff bs off
  | off < 0 = linkErr "truncated immediate"
  | off >= BS.length bs = linkErr "truncated immediate"
  | otherwise = Right (BS.index bs off)

-- | Read an unsigned LEB128, relabelling codec failures as linking
-- refusals.
readU32At :: ByteString -> Int -> Either String (Word32, Int)
readU32At bs off = case L.decodeU32 bs off of
  Right pair -> Right pair
  Left err -> linkErr ("bad u32 (" ++ err ++ ")")

-- ---------------------------------------------------------------------------
-- UTF-8 name codec (mirrors 'L.encodeName' byte-for-byte)
-- ---------------------------------------------------------------------------

-- | Decode one UTF-8 code point starting at an offset inside a bounded
-- slice, returning the character and the next offset.  Overlong
-- forms, surrogates, out-of-range code points, and truncated tails
-- fail closed.
decodeCharAt :: ByteString -> Int -> Int -> Either String (Char, Int)
decodeCharAt bs end off = do
  first <- sliceAt bs end off
  if first < 0x80
    then Right (chr (fromIntegral first), off + 1)
    else if first < 0xC0
      then linkErr "invalid UTF-8 continuation lead"
      else if first < 0xE0
        then do
          second <- sliceAt bs end (off + 1)
          checkCont second
          let value = (fromIntegral (first .&. 0x1F) `shiftL` 6)
                .|. fromIntegral (second .&. 0x3F) :: Int
          if value < 0x80
            then linkErr "overlong UTF-8 sequence"
            else Right (chr value, off + 2)
        else if first < 0xF0
          then do
            second <- sliceAt bs end (off + 1)
            third <- sliceAt bs end (off + 2)
            checkCont second
            checkCont third
            let value = (fromIntegral (first .&. 0x0F) `shiftL` 12)
                  .|. (fromIntegral (second .&. 0x3F) `shiftL` 6)
                  .|. fromIntegral (third .&. 0x3F) :: Int
            if value < 0x800 || (value >= 0xD800 && value <= 0xDFFF)
              then linkErr "invalid UTF-8 sequence"
              else Right (chr value, off + 3)
          else if first < 0xF5
            then do
              second <- sliceAt bs end (off + 1)
              third <- sliceAt bs end (off + 2)
              fourth <- sliceAt bs end (off + 3)
              checkCont second
              checkCont third
              checkCont fourth
              let value = (fromIntegral (first .&. 0x07) `shiftL` 18)
                    .|. (fromIntegral (second .&. 0x3F) `shiftL` 12)
                    .|. (fromIntegral (third .&. 0x3F) `shiftL` 6)
                    .|. fromIntegral (fourth .&. 0x3F) :: Int
              if value < 0x10000 || value > 0x10FFFF
                then linkErr "invalid UTF-8 sequence"
                else Right (chr value, off + 4)
            else linkErr "invalid UTF-8 lead byte"
  where
    checkCont byte
      | byte .&. 0xC0 == 0x80 = Right ()
      | otherwise = linkErr "invalid UTF-8 continuation byte"

-- | Read one byte inside a bounded slice.
sliceAt :: ByteString -> Int -> Int -> Either String Word8
sliceAt bs end off
  | off < 0 || off >= end || off >= BS.length bs =
      linkErr "truncated name"
  | otherwise = Right (BS.index bs off)

-- | Decode a length-prefixed UTF-8 name at an offset.
decodeNameAt :: ByteString -> Int -> Either String (String, Int)
decodeNameAt bs off = do
  (len, afterLen) <- readU32At bs off
  let end = afterLen + fromIntegral len
  if end > BS.length bs
    then linkErr "truncated name"
    else do
      chars <- decodeCharsAt bs end afterLen
      Right (chars, end)

-- | Decode every character up to a slice end.
decodeCharsAt :: ByteString -> Int -> Int -> Either String String
decodeCharsAt bs end off
  | off == end = Right []
  | off > end = linkErr "name length overrun"
  | otherwise = do
      (ch, next) <- decodeCharAt bs end off
      rest <- decodeCharsAt bs end next
      Right (ch : rest)

-- ---------------------------------------------------------------------------
-- The @name@ custom section
-- ---------------------------------------------------------------------------

-- | The decoded @name@ section: an optional module name, the function
-- name map, and the local name map (per function, the @(localidx,
-- name)@ pairs).
data NameSection = NameSection
  { nsModule :: Maybe String
  , nsFuncNames :: [(Word32, String)]
  , nsLocalNames :: [(Word32, [(Word32, String)])]
  } deriving (Eq, Show)

-- | Encode one subsection as @id + u32 length + payload@.
encodeSubsection :: Word32 -> [Word8] -> [Word8]
encodeSubsection subId payload =
  L.encodeU32 subId ++ L.encodeU32 (fromIntegral (length payload)) ++ payload

-- | Encode one @(index, name)@ association.
encodeNamedIdx :: (Word32, String) -> [Word8]
encodeNamedIdx (idx, name) = L.encodeU32 idx ++ L.encodeName name

-- | Encode one local-name entry: the function index plus its local
-- name vector.
encodeLocalEntry :: (Word32, [(Word32, String)]) -> [Word8]
encodeLocalEntry (funcIdx, locals) =
  L.encodeU32 funcIdx
    ++ L.encodeU32 (fromIntegral (length locals))
    ++ concatMap encodeNamedIdx locals

-- | Encode the @name@ custom section for one name map triple.  Empty
-- trailing maps still encode their subsection when a later map is
-- non-empty, so subsection ids stay unambiguous; a fully empty
-- 'NameSection' encodes no subsections.
encodeNameSection :: NameSection -> ByteString
encodeNameSection names = BS.pack section
  where
    modSub = case nsModule names of
      Nothing -> []
      Just modName -> [encodeSubsection 0 (L.encodeName modName)]
    funcSub
      | null (nsFuncNames names) && null (nsLocalNames names) = []
      | otherwise =
          [ encodeSubsection 1
              ( L.encodeU32 (fromIntegral (length (nsFuncNames names)))
                  ++ concatMap encodeNamedIdx (nsFuncNames names)
              )
          ]
    localSub
      | null (nsLocalNames names) = []
      | otherwise =
          [ encodeSubsection 2
              ( L.encodeU32 (fromIntegral (length (nsLocalNames names)))
                  ++ concatMap encodeLocalEntry (nsLocalNames names)
              )
          ]
    content = L.encodeName nameSectionName ++ concat (modSub ++ funcSub ++ localSub)
    section =
      [customSectionId]
        ++ L.encodeU32 (fromIntegral (length content))
        ++ content

-- | Decode one @(index, name)@ association at an offset.
decodeNamedIdxAt :: ByteString -> Int -> Either String ((Word32, String), Int)
decodeNamedIdxAt bs off = do
  (idx, afterIdx) <- readU32At bs off
  (name, next) <- decodeNameAt bs afterIdx
  Right ((idx, name), next)

-- | Decode @count@ indexed entries with an entry decoder, threading
-- the offset through a bounded slice end.
decodeVecAt
  :: (ByteString -> Int -> Either String (a, Int))
  -> ByteString
  -> Int
  -> Int
  -> Word32
  -> Either String ([a], Int)
decodeVecAt _ _ end off 0
  | off <= end = Right ([], off)
  | otherwise = linkErr "name subsection overrun"
decodeVecAt dec bs end off count = do
  (item, mid) <- dec bs off
  if mid > end
    then linkErr "truncated name subsection"
    else do
      (items, final) <- decodeVecAt dec bs end mid (count - 1)
      Right (item : items, final)

-- | Decode one local-name entry at an offset inside its subsection
-- payload slice.
decodeLocalEntryAt
  :: ByteString -> Int -> Either String ((Word32, [(Word32, String)]), Int)
decodeLocalEntryAt bs off = do
  (funcIdx, afterIdx) <- readU32At bs off
  (count, afterCount) <- readU32At bs afterIdx
  (locals, next) <-
    decodeVecAt decodeNamedIdxAt bs (BS.length bs) afterCount count
  Right ((funcIdx, locals), next)

-- | Decode the subsection payload slice for one subsection id.
applyNameSubsection
  :: Word32 -> ByteString -> NameSection -> Either String NameSection
applyNameSubsection 0 payload names = do
  (modName, next) <- decodeNameAt payload 0
  if next == BS.length payload
    then case nsModule names of
      Nothing -> Right (names { nsModule = Just modName })
      Just _ -> linkErr "duplicate module name subsection"
    else linkErr "trailing bytes in module name subsection"
applyNameSubsection 1 payload names = do
  (count, afterCount) <- readU32At payload 0
  (entries, final) <-
    decodeVecAt decodeNamedIdxAt payload (BS.length payload) afterCount count
  if final == BS.length payload
    then Right (names { nsFuncNames = nsFuncNames names ++ entries })
    else linkErr "trailing bytes in function name subsection"
applyNameSubsection 2 payload names = do
  (count, afterCount) <- readU32At payload 0
  (entries, final) <-
    decodeVecAt decodeLocalEntryAt
      payload
      (BS.length payload)
      afterCount
      count
  if final == BS.length payload
    then Right (names { nsLocalNames = nsLocalNames names ++ entries })
    else linkErr "trailing bytes in local name subsection"
applyNameSubsection subId _ _ =
  linkErr ("unknown name subsection " ++ show subId)

-- | Decode one subsection (@id + length + payload@) and fold it into
-- the accumulator.
decodeOneSubsectionAt
  :: ByteString -> Int -> NameSection -> Either String (NameSection, Int)
decodeOneSubsectionAt bs off names = do
  (subId, afterId) <- readU32At bs off
  (len, afterLen) <- readU32At bs afterId
  let end = afterLen + fromIntegral len
  if end > BS.length bs
    then linkErr "truncated name subsection"
    else do
      let payload = BS.take (fromIntegral len) (BS.drop afterLen bs)
      namesNext <- applyNameSubsection subId payload names
      Right (namesNext, end)

-- | Decode every subsection up to a section end.
decodeSubsectionsAt
  :: ByteString -> Int -> NameSection -> Either String NameSection
decodeSubsectionsAt bs off names
  | off == BS.length bs = Right names
  | off > BS.length bs = linkErr "name section overrun"
  | otherwise = do
      (namesNext, next) <- decodeOneSubsectionAt bs off names
      decodeSubsectionsAt bs next namesNext

-- | Decode a @name@ custom section, refusing wrong section ids,
-- wrong section names, truncation, and trailing bytes.
decodeNameSection :: ByteString -> Either String NameSection
decodeNameSection bs = do
  gotId <- atOff bs 0
  if gotId /= customSectionId
    then linkErr ("want custom section id 0, got " ++ show gotId)
    else do
      (payloadLen, afterLen) <- readU32At bs 1
      let end = afterLen + fromIntegral payloadLen
      if end > BS.length bs
        then linkErr "truncated name section"
        else if end < BS.length bs
          then linkErr "trailing bytes after name section"
          else do
            (secName, afterName) <- decodeNameAt bs afterLen
            if secName /= nameSectionName
              then linkErr ("want section name \"name\", got " ++ show secName)
              else do
                let rest = BS.take (end - afterName) (BS.drop afterName bs)
                decodeSubsectionsAt rest 0 emptyNames
  where
    emptyNames = NameSection Nothing [] []

-- | Check one decoded @name@ section against the function and local
-- counts: no duplicate function entries, every function index below
-- the function count, and every local index below the matching
-- function's local count (given as a per-function bound list).
checkNameSection :: Word32 -> [Word32] -> NameSection -> Either String ()
checkNameSection funcCount localBounds names = do
  checkDup fst "duplicate function name entry" (nsFuncNames names)
  mapM_ checkFunc (nsFuncNames names)
  checkDup fst "duplicate local name function entry" (nsLocalNames names)
  mapM_ checkLocalEntry (nsLocalNames names)
  where
    checkFunc (funcIdx, _)
      | funcIdx < funcCount = Right ()
      | otherwise = linkErr "function name index out of range"
    checkLocalEntry (funcIdx, locals) = do
      checkFunc (funcIdx, "")
      bound <- case indexBound localBounds funcIdx of
        Just bound -> Right bound
        Nothing -> linkErr "local name function without bound entry"
      checkDup fst "duplicate local name entry" locals
      mapM_ (checkLocal bound) locals
    checkLocal bound (localIdx, _)
      | localIdx < bound = Right ()
      | otherwise = linkErr "local name index out of range"
    indexBound [] _ = Nothing
    indexBound (bound : _) 0 = Just bound
    indexBound (_ : rest) n = indexBound rest (n - 1)

-- | Refuse duplicate keys selected by a projection.
checkDup :: Eq k => (a -> k) -> String -> [a] -> Either String ()
checkDup _ _ [] = Right ()
checkDup proj msg (entry : rest)
  | any (\other -> proj other == proj entry) rest = linkErr msg
  | otherwise = checkDup proj msg rest

-- ---------------------------------------------------------------------------
-- The @linking@ custom section (symbol table)
-- ---------------------------------------------------------------------------

-- | The symbol kind carried by one linking entry: a defined function,
-- a data object, or a type reference.
data LinkSymbolKind
  = SymFunc
  | SymData
  | SymType
  deriving (Eq, Show)

-- | One linking symbol: kind, binding flags, index in its space, and
-- visible name.  Flags bit @0@ marks a binding as weak; all other
-- bits must be clear in this slice.
data LinkSymbol = LinkSymbol
  { lsKind :: LinkSymbolKind
  , lsFlags :: Word32
  , lsIndex :: Word32
  , lsName :: String
  } deriving (Eq, Show)

-- | The decoded @linking@ section: version plus symbol table.
data LinkingSection = LinkingSection
  { lkVersion :: Word32
  , lkSymbols :: [LinkSymbol]
  } deriving (Eq, Show)

-- | The kind byte for one symbol kind.
symbolKindByte :: LinkSymbolKind -> Word8
symbolKindByte SymFunc = 0
symbolKindByte SymData = 1
symbolKindByte SymType = 2

-- | Decode one symbol kind byte, refusing anything outside @0@-@2@.
symbolKindOfByte :: Word8 -> Either String LinkSymbolKind
symbolKindOfByte 0 = Right SymFunc
symbolKindOfByte 1 = Right SymData
symbolKindOfByte 2 = Right SymType
symbolKindOfByte byte = linkErr ("unknown symbol kind " ++ show byte)

-- | Encode one symbol: kind byte, flags, index, name.
encodeLinkSymbol :: LinkSymbol -> [Word8]
encodeLinkSymbol sym =
  [symbolKindByte (lsKind sym)]
    ++ L.encodeU32 (lsFlags sym)
    ++ L.encodeU32 (lsIndex sym)
    ++ L.encodeName (lsName sym)

-- | Decode one symbol at an offset.
decodeLinkSymbolAt :: ByteString -> Int -> Either String (LinkSymbol, Int)
decodeLinkSymbolAt bs off = do
  kindByte <- atOff bs off
  kind <- symbolKindOfByte kindByte
  (flags, afterFlags) <- readU32At bs (off + 1)
  if flags > 1
    then linkErr "unknown symbol flags"
    else do
      (idx, afterIdx) <- readU32At bs afterFlags
      (name, next) <- decodeNameAt bs afterIdx
      Right (LinkSymbol kind flags idx name, next)

-- | Encode the @linking@ section for one symbol table.
encodeLinkingSection :: [LinkSymbol] -> ByteString
encodeLinkingSection syms = BS.pack section
  where
    symPayload =
      L.encodeU32 (fromIntegral (length syms)) ++ concatMap encodeLinkSymbol syms
    sub = encodeSubsection linkingSymtabSubsection symPayload
    content =
      L.encodeName linkingSectionName ++ L.encodeU32 linkingVersion ++ sub
    section =
      [customSectionId]
        ++ L.encodeU32 (fromIntegral (length content))
        ++ content

-- | Decode a @linking@ section, refusing wrong versions, unknown
-- subsections, bad flags, and truncation.
decodeLinkingSection :: ByteString -> Either String LinkingSection
decodeLinkingSection bs = do
  gotId <- atOff bs 0
  if gotId /= customSectionId
    then linkErr ("want custom section id 0, got " ++ show gotId)
    else do
      (payloadLen, afterLen) <- readU32At bs 1
      let end = afterLen + fromIntegral payloadLen
      if end > BS.length bs
        then linkErr "truncated linking section"
        else if end < BS.length bs
          then linkErr "trailing bytes after linking section"
          else do
            (secName, afterName) <- decodeNameAt bs afterLen
            if secName /= linkingSectionName
              then linkErr ("want section name \"linking\", got " ++ show secName)
              else do
                (version, afterVersion) <- readU32At bs afterName
                if version /= linkingVersion
                  then linkErr ("unsupported linking version " ++ show version)
                  else do
                    let rest = BS.take (end - afterVersion) (BS.drop afterVersion bs)
                    syms <- decodeLinkingSubs rest 0 Nothing
                    case syms of
                      Nothing -> linkErr "linking section without symbol table"
                      Just entries -> Right (LinkingSection version entries)

-- | Decode every @linking@ subsection; exactly one symbol table is
-- required and any other subsection id is refused.
decodeLinkingSubs
  :: ByteString -> Int -> Maybe [LinkSymbol] -> Either String (Maybe [LinkSymbol])
decodeLinkingSubs bs off found
  | off == BS.length bs = Right found
  | off > BS.length bs = linkErr "linking section overrun"
  | otherwise = do
      (subId, afterId) <- readU32At bs off
      (len, afterLen) <- readU32At bs afterId
      let end = afterLen + fromIntegral len
      if end > BS.length bs
        then linkErr "truncated linking subsection"
        else if subId /= linkingSymtabSubsection
          then linkErr ("unknown linking subsection " ++ show subId)
          else case found of
            Just _ -> linkErr "duplicate symbol table subsection"
            Nothing -> do
              let payload = BS.take (fromIntegral len) (BS.drop afterLen bs)
              (count, afterCount) <- readU32At payload 0
              (entries, final) <-
                decodeVecAt decodeLinkSymbolAt payload (BS.length payload) afterCount count
              if final == BS.length payload
                then decodeLinkingSubs bs end (Just entries)
                else linkErr "trailing bytes in symbol table subsection"

-- ---------------------------------------------------------------------------
-- @reloc.CODE@ \/ @reloc.DATA@ custom sections
-- ---------------------------------------------------------------------------

-- | One static reloc entry: fixup type, byte offset inside the target
-- section's payload, symbol\/index referenced, and addend.
data RelocEntry = RelocEntry
  { reType :: Word8
  , reOffset :: Word32
  , reIndex :: Word32
  , reAddend :: Word32
  } deriving (Eq, Show)

-- | A decoded reloc section: the target section index plus entries.
-- The 'rsTargetName' records which section name (@reloc.CODE@ or
-- @reloc.DATA@) framed the bytes.
data RelocSection = RelocSection
  { rsTargetName :: String
  , rsTargetIndex :: Word32
  , rsEntries :: [RelocEntry]
  } deriving (Eq, Show)

-- | True for the four reloc types this slice emits.
knownRelocType :: Word8 -> Bool
knownRelocType type_ =
  type_ == relocFunctionIndexLeb
    || type_ == relocMemoryAddrLeb
    || type_ == relocTypeIndexLeb
    || type_ == relocGlobalIndexLeb

-- | Encode one reloc entry.
encodeRelocEntry :: RelocEntry -> [Word8]
encodeRelocEntry entry =
  [reType entry]
    ++ L.encodeU32 (reOffset entry)
    ++ L.encodeU32 (reIndex entry)
    ++ L.encodeU32 (reAddend entry)

-- | Decode one reloc entry at an offset, refusing unknown types.
decodeRelocEntryAt :: ByteString -> Int -> Either String (RelocEntry, Int)
decodeRelocEntryAt bs off = do
  type_ <- atOff bs off
  if knownRelocType type_
    then do
      (relOff, afterOff) <- readU32At bs (off + 1)
      (idx, afterIdx) <- readU32At bs afterOff
      (addend, next) <- readU32At bs afterIdx
      Right (RelocEntry type_ relOff idx addend, next)
    else linkErr ("unknown reloc type " ++ show type_)

-- | Encode one reloc section under @reloc.CODE@ or @reloc.DATA@.
encodeRelocSection :: String -> Word32 -> [RelocEntry] -> ByteString
encodeRelocSection targetName targetIdx entries = BS.pack section
  where
    content =
      L.encodeName targetName
        ++ L.encodeU32 targetIdx
        ++ L.encodeU32 (fromIntegral (length entries))
        ++ concatMap encodeRelocEntry entries
    section =
      [customSectionId]
        ++ L.encodeU32 (fromIntegral (length content))
        ++ content

-- | Decode one reloc section, refusing section names outside
-- @reloc.CODE@\/@reloc.DATA@, truncation, and trailing bytes.
decodeRelocSection :: ByteString -> Either String RelocSection
decodeRelocSection bs = do
  gotId <- atOff bs 0
  if gotId /= customSectionId
    then linkErr ("want custom section id 0, got " ++ show gotId)
    else do
      (payloadLen, afterLen) <- readU32At bs 1
      let end = afterLen + fromIntegral payloadLen
      if end > BS.length bs
        then linkErr "truncated reloc section"
        else if end < BS.length bs
          then linkErr "trailing bytes after reloc section"
          else do
            (secName, afterName) <- decodeNameAt bs afterLen
            if secName /= relocCodeSectionName && secName /= relocDataSectionName
              then linkErr ("want reloc section name, got " ++ show secName)
              else do
                (targetIdx, afterTarget) <- readU32At bs afterName
                (count, afterCount) <- readU32At bs afterTarget
                (entries, final) <-
                  decodeVecAt decodeRelocEntryAt bs end afterCount count
                if final == end
                  then Right (RelocSection secName targetIdx entries)
                  else linkErr "trailing bytes in reloc section"

-- | Check one reloc section against its target payload size and the
-- function-index space: every offset must land strictly inside the
-- payload and every referenced index must land inside the index
-- bound.  Duplicate @(type, offset)@ fixups collide and are refused.
checkRelocSection :: Word32 -> Word32 -> RelocSection -> Either String ()
checkRelocSection payloadSize indexBound sec = do
  mapM_ checkEntry (rsEntries sec)
  checkDup (\entry -> (reType entry, reOffset entry))
    "duplicate reloc fixup offset"
    (rsEntries sec)
  where
    checkEntry entry
      | reOffset entry >= payloadSize =
          linkErr "reloc offset out of range"
      | reIndex entry >= indexBound =
          linkErr "reloc index out of range"
      | otherwise = Right ()

-- ---------------------------------------------------------------------------
-- B3 packing: reloc canonicalization and linked-unit validation
-- ---------------------------------------------------------------------------

-- Note [B3 link section packing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Reloc entries are order-sensitive only through their offsets, so two
-- units carrying the same fixups in different orders link identically:
-- 'canonRelocEntries' sorts by @(type, offset)@ for deterministic
-- emission (a stable pure function of the fixup set), and
-- 'canonLinkUnit' applies it to both reloc lists. Sorting never drops
-- entries: a duplicate @(type, offset)@ fixup stays a corrupt-input
-- refusal under 'checkRelocSection'. 'checkLinkedUnit' re-admits a
-- linked output against its own concatenated sizes, so a corrupted
-- 'LinkedUnit' fails closed before it reaches the writer.
-- See Note [B3 link section packing].
--
-- | Sort reloc entries by @(type, offset)@ for deterministic emission
-- (See Note [B3 link section packing]).
canonRelocEntries :: [RelocEntry] -> [RelocEntry]
canonRelocEntries = sortOn (\entry -> (reType entry, reOffset entry))

-- | Canonicalize both reloc lists of a link unit
-- (See Note [B3 link section packing]).
canonLinkUnit :: LinkUnit -> LinkUnit
canonLinkUnit unit =
  unit
    { luCodeRelocs = canonRelocEntries (luCodeRelocs unit)
    , luDataRelocs = canonRelocEntries (luDataRelocs unit)
    }

-- | Re-admit a linked unit against its own concatenated sizes: every
-- export index lands in the function space and every CODE\/DATA fixup
-- lands in its payload with an in-bounds index
-- (See Note [B3 link section packing]).
checkLinkedUnit :: LinkedUnit -> Either String ()
checkLinkedUnit linked = do
  checkExportBounds (linkedFuncCount linked) (linkedExports linked)
  checkRelocSection
    (linkedCodeSize linked)
    (linkedFuncCount linked)
    (RelocSection relocCodeSectionName 10 (linkedCodeRelocs linked))
  checkRelocSection
    (linkedDataSize linked)
    (linkedFuncCount linked)
    (RelocSection relocDataSectionName 11 (linkedDataRelocs linked))

-- ---------------------------------------------------------------------------
-- Pure-Haskell static link pass
-- ---------------------------------------------------------------------------

-- | One static-link input unit: the flattened structural @rec@ type
-- definitions, the @(export name, function index)@ pairs, the
-- function count sizing the function-index space, the code\/data
-- payload sizes sizing the reloc offset spaces, and the CODE\/DATA
-- reloc entries to rebase.
data LinkUnit = LinkUnit
  { luTypes :: [SubType]
  , luExports :: [(String, Word32)]
  , luFuncCount :: Word32
  , luCodeSize :: Word32
  , luDataSize :: Word32
  , luCodeRelocs :: [RelocEntry]
  , luDataRelocs :: [RelocEntry]
  } deriving (Eq, Show)

-- | The linked output: deduplicated types with per-unit remap tables
-- (position @i@ names the merged index of unit index @i@), the
-- rebased export table, the concatenated payload sizes, and the
-- rebased reloc entries.
data LinkedUnit = LinkedUnit
  { linkedTypes :: [SubType]
  , linkedRemapA :: [Word32]
  , linkedRemapB :: [Word32]
  , linkedExports :: [(String, Word32)]
  , linkedFuncCount :: Word32
  , linkedCodeSize :: Word32
  , linkedDataSize :: Word32
  , linkedCodeRelocs :: [RelocEntry]
  , linkedDataRelocs :: [RelocEntry]
  } deriving (Eq, Show)

-- | Refuse duplicate export names inside one table.
checkExportDupes :: [(String, Word32)] -> Either String ()
checkExportDupes [] = Right ()
checkExportDupes ((name, _) : rest)
  | any (\(other, _) -> other == name) rest =
      linkErr ("duplicate export symbol " ++ show name)
  | otherwise = checkExportDupes rest

-- | Check one unit's own relocs before linking: CODE offsets against
-- the code size, DATA offsets against the data size, and every
-- referenced index against the function-index space.
checkUnitRelocs :: LinkUnit -> Either String ()
checkUnitRelocs unit = do
  checkRelocSection (luCodeSize unit) (luFuncCount unit)
    (RelocSection relocCodeSectionName 10 (luCodeRelocs unit))
  checkRelocSection (luDataSize unit) (luFuncCount unit)
    (RelocSection relocDataSectionName 11 (luDataRelocs unit))

-- | Extend the merged type list with one candidate, returning the
-- extended list and the merged index (an identical structural
-- definition reuses its first occurrence).
internType :: [SubType] -> SubType -> ([SubType], Word32)
internType merged cand = case findIndexEq merged cand 0 of
  Just idx -> (merged, idx)
  Nothing -> (merged ++ [cand], fromIntegral (length merged))
  where
    findIndexEq [] _ _ = Nothing
    findIndexEq (entry : rest) want idx
      | entry == want = Just idx
      | otherwise = findIndexEq rest want (idx + 1)

-- | Intern every candidate of the second unit, threading the merged
-- list through and collecting the remap table.
internAll :: [SubType] -> [SubType] -> ([SubType], [Word32])
internAll merged [] = (merged, [])
internAll merged (cand : rest) =
  let (mergedNext, idx) = internType merged cand
      (mergedFinal, idxs) = internAll mergedNext rest
   in (mergedFinal, idx : idxs)

-- | Add two sizes, refusing overflow past the @u32@ range.
addSize :: String -> Word32 -> Word32 -> Either String Word32
addSize what first second =
  let total = toInteger first + toInteger second
   in if total <= toInteger (maxBound :: Word32)
        then Right (fromIntegral total)
        else linkErr (what ++ " size overflow")

-- | Merge two link units: deduplicate structurally identical @rec@
-- type definitions, rebase the second unit's export indices and
-- reloc fixups past the first unit's function count and payload
-- sizes, and concatenate the reloc tables.  Duplicate exported
-- symbols across the units, intra-unit duplicate exports, invalid
-- reloc offsets\/indices, and size overflow all fail closed.
staticLinkUnits :: LinkUnit -> LinkUnit -> Either String LinkedUnit
staticLinkUnits unitA unitB = do
  checkExportDupes (luExports unitA)
  checkExportDupes (luExports unitB)
  checkUnitRelocs unitA
  checkUnitRelocs unitB
  let dupes =
        [ name
        | (name, _) <- luExports unitB
        , any (\(other, _) -> other == name) (luExports unitA)
        ]
  case dupes of
    name : _ -> linkErr ("duplicate export symbol " ++ show name)
    [] -> Right ()
  let (mergedTypes, remapB) = internAll (luTypes unitA) (luTypes unitB)
      remapA = map fromIntegral [0 .. length (luTypes unitA) - 1]
      rebasedExportsB =
        [ (name, idx + luFuncCount unitA) | (name, idx) <- luExports unitB ]
  totalFuncs <- addSize "function" (luFuncCount unitA) (luFuncCount unitB)
  totalCode <- addSize "code" (luCodeSize unitA) (luCodeSize unitB)
  totalData <- addSize "data" (luDataSize unitA) (luDataSize unitB)
  checkExportBounds totalFuncs (luExports unitA ++ rebasedExportsB)
  let rebasedCodeB =
        [ entry
            { reOffset = reOffset entry + luCodeSize unitA
            , reIndex = reIndex entry + luFuncCount unitA
            }
        | entry <- luCodeRelocs unitB
        ]
      rebasedDataB =
        [ entry
            { reOffset = reOffset entry + luDataSize unitA
            , reIndex = reIndex entry + luFuncCount unitA
            }
        | entry <- luDataRelocs unitB
        ]
  Right
    ( LinkedUnit
        { linkedTypes = mergedTypes
        , linkedRemapA = remapA
        , linkedRemapB = remapB
        , linkedExports = luExports unitA ++ rebasedExportsB
        , linkedFuncCount = totalFuncs
        , linkedCodeSize = totalCode
        , linkedDataSize = totalData
        , linkedCodeRelocs = luCodeRelocs unitA ++ rebasedCodeB
        , linkedDataRelocs = luDataRelocs unitA ++ rebasedDataB
        }
    )

-- Note [B3 WasmGC Emit Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'checkExportDupes' re-scans the trailing exports with 'any' per
-- entry, 'internType' re-scans the merged type list per candidate
-- while growing it with a @(++ [cand])@ snoc, and
-- 'staticLinkUnits' re-scans unit A's exports per unit-B export:
-- all three are quadratic in the table sizes. The B3 twins index
-- one strict 'Set'\/'Map' up front and probe it per entry, so
-- every entry is processed once: 'checkExportDupesB3' refuses the
-- same duplicate export symbol, 'internAllB3' reuses the same
-- first-occurrence merged indices (keyed by the structural 'show'
-- rendering, which coincides with '(==)' on these derived
-- instances), and 'staticLinkUnitsB3' links byte-identically to
-- 'staticLinkUnits' with the same fail-closed prefix.
--
-- | Refuse duplicate export names in one strict set pass:
-- identical verdicts to 'checkExportDupes'
-- (See Note [B3 WasmGC Emit Perf]).
checkExportDupesB3 :: [(String, Word32)] -> Either String ()
checkExportDupesB3 = go Set.empty
  where
    go _ [] = Right ()
    go seen ((name, _) : rest)
      | Set.member name seen = linkErr ("duplicate export symbol " ++ show name)
      | otherwise = go (Set.insert name seen) rest

-- | Intern every candidate of the second unit through one strict
-- map: identical @(merged, remap)@ output to 'internAll'
-- (See Note [B3 WasmGC Emit Perf]).
internAllB3 :: [SubType] -> [SubType] -> ([SubType], [Word32])
internAllB3 merged cands = (merged ++ reverse extraRev, reverse idxsRev)
  where
    seed :: Map.Map String Word32
    seed = Map.fromListWith (\_ old -> old) (zip (map show merged) [0 ..])
    (_, _, extraRev, idxsRev) = go seed (length merged) [] [] cands
    go table next extras idxs [] = (table, next, extras, idxs)
    go table next extras idxs (cand : rest) =
      case Map.lookup (show cand) table of
        Just idx ->
          let idxs' = idx : idxs
          in idxs' `seq` go table next extras idxs' rest
        Nothing ->
          let idx = fromIntegral next :: Word32
              table' = Map.insert (show cand) idx table
              next' = next + 1
              extras' = cand : extras
              idxs' = idx : idxs
          in table' `seq` next' `seq` extras' `seq` idxs' `seq`
               go table' next' extras' idxs' rest

-- | Merge two link units through the B3 type interning and export
-- checks: identical output and refusals to 'staticLinkUnits'
-- (See Note [B3 WasmGC Emit Perf]).
staticLinkUnitsB3 :: LinkUnit -> LinkUnit -> Either String LinkedUnit
staticLinkUnitsB3 unitA unitB = do
  checkExportDupesB3 (luExports unitA)
  checkExportDupesB3 (luExports unitB)
  checkUnitRelocs unitA
  checkUnitRelocs unitB
  let seenA = Set.fromList (map fst (luExports unitA))
      dupes = [name | (name, _) <- luExports unitB, Set.member name seenA]
  case dupes of
    name : _ -> linkErr ("duplicate export symbol " ++ show name)
    [] -> Right ()
  let (mergedTypes, remapB) = internAllB3 (luTypes unitA) (luTypes unitB)
      remapA = map fromIntegral [0 .. length (luTypes unitA) - 1]
      rebasedExportsB =
        [(name, idx + luFuncCount unitA) | (name, idx) <- luExports unitB]
  totalFuncs <- addSize "function" (luFuncCount unitA) (luFuncCount unitB)
  totalCode <- addSize "code" (luCodeSize unitA) (luCodeSize unitB)
  totalData <- addSize "data" (luDataSize unitA) (luDataSize unitB)
  checkExportBounds totalFuncs (luExports unitA ++ rebasedExportsB)
  let rebasedCodeB =
        [ entry
            { reOffset = reOffset entry + luCodeSize unitA
            , reIndex = reIndex entry + luFuncCount unitA
            }
        | entry <- luCodeRelocs unitB
        ]
      rebasedDataB =
        [ entry
            { reOffset = reOffset entry + luDataSize unitA
            , reIndex = reIndex entry + luFuncCount unitA
            }
        | entry <- luDataRelocs unitB
        ]
  Right
    ( LinkedUnit
        { linkedTypes = mergedTypes
        , linkedRemapA = remapA
        , linkedRemapB = remapB
        , linkedExports = luExports unitA ++ rebasedExportsB
        , linkedFuncCount = totalFuncs
        , linkedCodeSize = totalCode
        , linkedDataSize = totalData
        , linkedCodeRelocs = luCodeRelocs unitA ++ rebasedCodeB
        , linkedDataRelocs = luDataRelocs unitA ++ rebasedDataB
        }
    )

-- | Every export index must land inside the linked function space.
checkExportBounds :: Word32 -> [(String, Word32)] -> Either String ()
checkExportBounds _ [] = Right ()
checkExportBounds bound ((name, idx) : rest)
  | idx < bound = checkExportBounds bound rest
  | otherwise = linkErr ("export index out of range for " ++ show name)
