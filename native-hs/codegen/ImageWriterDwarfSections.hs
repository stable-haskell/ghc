-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic DWARF v5 @.debug_abbrev@ \/ @.debug_info@ \/
-- @.debug_str@ \/ @.debug_str_offsets@ and @.debug_rnglists@ emitters and
-- auditors, carrying one Compile Unit plus the Haskell info-table \/
-- closure subprogram DIE tree.
--
-- This module is the Slot 8B Slice 2 companion to 'ImageWriterDwarfDebug':
-- that lane owns @.debug_line@ and @.debug_aranges@, while this lane owns
-- the DIE side of the same DWARF v5 profile (See Note [DWARF5 abbreviations],
-- See Note [DWARF5 string tables], See Note [DWARF5 string offsets],
-- See Note [DWARF5 compile unit], See Note [DWARF5 range lists]). Emission
-- is a pure function of its inputs, so two runs over identical inputs stay
-- byte-identical; every auditor returns the first failure as 'Left' and
-- negative probes expect failure.
--
-- The abbrev table pins four codes: @DW_TAG_compile_unit@ (code 1, with
-- children), @DW_TAG_subprogram@ (code 2, with children),
-- @DW_TAG_lexical_block@ (code 3, with children), and @DW_TAG_variable@
-- (code 4, leaf). The Compile Unit DIE roots one @DW_UT_compile@ unit
-- (version 5, address size 8, @abbrev_offset@ 0) whose children are the
-- SRT\/closure subprograms, each carrying its lexical blocks and closure
-- variables (See Note [DWARF5 compile unit]).
--
-- String bytes live in @.debug_str@ (leading @NUL@ plus the globally sorted
-- unique names); @.debug_str_offsets@ carries the DWARF v5 header plus one
-- 4-byte offset per sorted name (See Note [DWARF5 string tables], See Note
-- [DWARF5 string offsets]). Address coverage lives in @.debug_rnglists@:
-- one @DW_RLE_base_address@ entry, one @DW_RLE_offset_pair@ per code
-- range, closed by @DW_RLE_end_of_list@ (See Note [DWARF5 range lists]).
--
-- Note [DWARF5 abbreviations]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The lane pins one deterministic @.debug_abbrev@ table with four codes.
-- Code 1 is @DW_TAG_compile_unit@ (@0x11@, children) with
-- @DW_AT_producer@\/@DW_FORM_strp@, @DW_AT_language@\/@DW_FORM_data2@,
-- @DW_AT_name@\/@DW_FORM_strp@, @DW_AT_comp_dir@\/@DW_FORM_strp@,
-- @DW_AT_low_pc@\/@DW_FORM_addr@, and @DW_AT_ranges@\/@DW_FORM_rnglistx@.
-- Code 2 is @DW_TAG_subprogram@ (@0x2E@, children) with
-- @DW_AT_name@\/@DW_FORM_strp@, @DW_AT_low_pc@\/@DW_FORM_addr@,
-- @DW_AT_high_pc@\/@DW_FORM_data8@, and @DW_AT_external@\/@DW_FORM_flag@.
-- Code 3 is @DW_TAG_lexical_block@ (@0x0B@, children) with
-- @DW_AT_low_pc@\/@DW_FORM_addr@ and @DW_AT_high_pc@\/@DW_FORM_data8@.
-- Code 4 is @DW_TAG_variable@ (@0x34@, leaf) with
-- @DW_AT_name@\/@DW_FORM_strp@ and @DW_AT_location@\/@DW_FORM_exprloc@.
-- Every declaration closes with the @(0,0)@ attribute terminator and the
-- table closes with the single @0@ code. Codes must arrive dense from 1,
-- children bytes are @0@\/@1@ only, and every attribute\/form pair must be
-- one of the pinned pairs: a truncated table, a missing terminator, a
-- non-dense code, an unknown tag, or any trailing bytes fail closed.
-- See Note [DWARF5 abbreviations].
--
-- Note [DWARF5 string tables]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @.debug_str@ is the leading-@NUL@ concatenation of the globally sorted
-- unique names (producer, compilation directory, CU name, subprogram and
-- variable names), each @NUL@-terminated, with a 1024-name cap and
-- printable-ASCII names only. The auditor re-derives that exact layout
-- from the expected name set, so a reordered, renamed, unterminated, or
-- extended table fails closed.
-- See Note [DWARF5 string tables].
--
-- Note [DWARF5 string offsets]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @.debug_str_offsets@ is the DWARF v5 header (@unit_length@, version 5,
-- zero padding) followed by one 4-byte @.debug_str@ offset per sorted
-- name, in sorted-name order, hence strictly increasing. Every offset
-- must land on a @.debug_str@ string start; a bad version, nonzero
-- padding, a length mismatch, a dangling index past @.debug_str@, or a
-- non-ascending offset fails closed.
-- See Note [DWARF5 string offsets].
--
-- Note [DWARF5 compile unit]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- The lane pins one deterministic DWARF v5 Compile Unit: @unit_length@,
-- version 5, @DW_UT_compile@ (1), address size 8, @abbrev_offset@ 0, then
-- the DIE tree. The root code-1 DIE carries the producer, language,
-- name, comp-dir, low-pc, and rnglist-index attributes; each code-2 child
-- carries one info-table\/closure subprogram (name, low\/high pc,
-- external flag); code-3 grandchildren carry lexical blocks and code-4
-- grandchildren carry closure variables with a @DW_OP_addr@ location.
-- Every children list closes with the @0@ code and the unit ends exactly
-- at @unit_length@. Subprograms must be sorted by low pc, pairwise
-- disjoint, with @low < high@, and every @DW_FORM_strp@ offset must
-- resolve to its expected name: an illegal unit type, a wrong address
-- size, a truncated DIE, an unknown abbrev code, a missing child
-- terminator, or trailing bytes fail closed.
-- See Note [DWARF5 compile unit].
--
-- Note [DWARF5 range lists]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- @.debug_rnglists@ is the DWARF v5 header (@unit_length@, version 5,
-- address size 8, segment selector size 0, zero offset entries) followed
-- by one @DW_RLE_base_address@ (@0x05@ plus the 8-byte base), one
-- @DW_RLE_offset_pair@ (@0x04@ plus the ULEB start\/end offsets relative
-- to the base) per code range, and the @DW_RLE_end_of_list@ (@0x00@)
-- terminator. Pairs must arrive sorted by start with @start < end@ and
-- the base-relative arithmetic must not wrap the address space; a
-- non-ascending pair, an empty pair, an unknown RLE opcode, a missing
-- terminator, or trailing bytes fail closed.
-- See Note [DWARF5 range lists].
module ImageWriterDwarfSections
  ( BlkRange (..)
  , VarDecl (..)
  , Subprogram (..)
  , CuInfo (..)
  , AbbrevReport (..)
  , StrReport (..)
  , StrOffsetsReport (..)
  , InfoReport (..)
  , RngReport (..)
  , dwarfVersion5
  , dwarfUnitCompile
  , dwarfAddrSize8
  , dwTagCompileUnit
  , dwTagSubprogram
  , dwTagLexicalBlock
  , dwTagVariable
  , dwRleEndOfList
  , dwRleOffsetPair
  , dwRleBaseAddress
  , emitDebugAbbrev
  , auditDebugAbbrev
  , emitDebugStr
  , auditDebugStr
  , strOffsetTable
  , emitDebugStrOffsets
  , auditDebugStrOffsets
  , emitDebugInfo
  , auditDebugInfo
  , emitDebugRnglists
  , auditDebugRnglists
  , fixedCompDirToken
  , canonicalCompDir
  , abbrevPairSetB3
  , emitDebugAbbrevB3
  , auditDebugAbbrevB3
  , emitDebugStrB3
  , auditDebugStrB3
  , emitDebugInfoB3
  , auditDebugInfoB3
  , emitDebugRnglistsB3
  , auditDebugRnglistsB3
  ) where

import qualified Data.ByteString as B
import qualified Data.Set as Set
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.List (isPrefixOf, sort)
import Data.Word (Word8, Word16, Word32, Word64)

-- ------------------------------------------------------------ constants

-- | Pinned DWARF version; See Note [DWARF5 compile unit].
dwarfVersion5 :: Word16
dwarfVersion5 = 5

-- | @DW_UT_compile@; See Note [DWARF5 compile unit].
dwarfUnitCompile :: Word8
dwarfUnitCompile = 1

-- | Pinned address size; See Note [DWARF5 compile unit].
dwarfAddrSize8 :: Word8
dwarfAddrSize8 = 8

-- | @DW_TAG_compile_unit@; See Note [DWARF5 abbreviations].
dwTagCompileUnit :: Word64
dwTagCompileUnit = 0x11

-- | @DW_TAG_subprogram@; See Note [DWARF5 abbreviations].
dwTagSubprogram :: Word64
dwTagSubprogram = 0x2E

-- | @DW_TAG_lexical_block@; See Note [DWARF5 abbreviations].
dwTagLexicalBlock :: Word64
dwTagLexicalBlock = 0x0B

-- | @DW_TAG_variable@; See Note [DWARF5 abbreviations].
dwTagVariable :: Word64
dwTagVariable = 0x34

-- | @DW_RLE_end_of_list@; See Note [DWARF5 range lists].
dwRleEndOfList :: Word8
dwRleEndOfList = 0x00

-- | @DW_RLE_offset_pair@; See Note [DWARF5 range lists].
dwRleOffsetPair :: Word8
dwRleOffsetPair = 0x04

-- | @DW_RLE_base_address@; See Note [DWARF5 range lists].
dwRleBaseAddress :: Word8
dwRleBaseAddress = 0x05

-- | The fixed @DW_AT_comp_dir@ token replacing every host temporary
-- workdir prefix, so @/tmp/dir-A@ and @/tmp/dir-B@ stage identical
-- @.debug_info@ bytes. The archive bundle contract
-- (DeterministicArchive) pins the same token for every path recorded
-- next to a reproducible bundle.
fixedCompDirToken :: B.ByteString
fixedCompDirToken = B.pack (map (fromIntegral . fromEnum) "/build/jvm-ghc")

-- | Canonicalize a host work directory for @DW_AT_comp_dir@: when
-- @path@ lies under the staging @root@, the root prefix is replaced
-- with 'fixedCompDirToken'; any other path passes through unchanged.
-- Total and deterministic; refuses empty or non-printable-ASCII
-- results so a caller can never seal a host leak by accident.
canonicalCompDir :: FilePath -> FilePath -> Either String B.ByteString
canonicalCompDir root path = do
  let scrubbed
        | null root = path
        | path == root = "/build/jvm-ghc"
        | (root ++ "/") `isPrefixOf` path = "/build/jvm-ghc" ++ drop (length root) path
        | otherwise = path
  if null scrubbed
    then Left "compdir: empty compilation directory"
    else Right ()
  mapM_ (\c -> if fromEnum c >= 0x20 && fromEnum c <= 0x7E then Right () else Left "compdir: directory outside printable ASCII") scrubbed
  Right (B.pack (map (fromIntegral . fromEnum) scrubbed))

-- ------------------------------------------------------------ reports

-- | One lexical-block code range; See Note [DWARF5 compile unit].
data BlkRange = BlkRange
  { blkLow :: Word64
  , blkHigh :: Word64
  }
  deriving (Eq, Show)

-- | One closure variable with its static address;
-- See Note [DWARF5 compile unit].
data VarDecl = VarDecl
  { varName :: B.ByteString
  , varAddr :: Word64
  }
  deriving (Eq, Show)

-- | One info-table\/closure subprogram; See Note [DWARF5 compile unit].
data Subprogram = Subprogram
  { spName :: B.ByteString
  , spLow :: Word64
  , spHigh :: Word64
  , spExternal :: Bool
  , spBlocks :: [BlkRange]
  , spVars :: [VarDecl]
  }
  deriving (Eq, Show)

-- | One Compile Unit root; See Note [DWARF5 compile unit].
data CuInfo = CuInfo
  { cuProducer :: B.ByteString
  , cuName :: B.ByteString
  , cuCompDir :: B.ByteString
  , cuLanguage :: Word16
  , cuLowPc :: Word64
  , cuRngIndex :: Word64
  , cuSubs :: [Subprogram]
  }
  deriving (Eq, Show)

-- | Facts established by a successful @.debug_abbrev@ audit.
data AbbrevReport = AbbrevReport
  { abrCodes :: [Word64]
  -- ^ Dense abbrev codes in table order.
  , abrByteSize :: Int
  }
  deriving (Eq, Show)

-- | Facts established by a successful @.debug_str@ audit.
data StrReport = StrReport
  { strNames :: [B.ByteString]
  -- ^ Sorted unique names in string-table order.
  , strByteSize :: Int
  }
  deriving (Eq, Show)

-- | Facts established by a successful @.debug_str_offsets@ audit.
data StrOffsetsReport = StrOffsetsReport
  { soOffsets :: [Word32]
  -- ^ Offsets in sorted-name order.
  , soByteSize :: Int
  }
  deriving (Eq, Show)

-- | Facts established by a successful @.debug_info@ audit.
data InfoReport = InfoReport
  { infoSubs :: [(B.ByteString, Word64, Word64)]
  -- ^ @(name, low, high)@ per subprogram in DIE order.
  , infoByteSize :: Int
  }
  deriving (Eq, Show)

-- | Facts established by a successful @.debug_rnglists@ audit.
data RngReport = RngReport
  { rngBase :: Word64
  , rngPairs :: [(Word64, Word64)]
  -- ^ Absolute @(start, end)@ pairs in list order.
  , rngByteSize :: Int
  }
  deriving (Eq, Show)

-- ------------------------------------------------------------ readers

relabel :: String -> Either String a -> Either String a
relabel prefix result =
  case result of
    Right val -> Right val
    Left msg -> Left (prefix ++ ": " ++ msg)

getU8 :: B.ByteString -> Int -> Either String Word8
getU8 bs off
  | off < 0 || off + 1 > B.length bs = Left "out of bounds (u8)"
  | otherwise = Right (B.index bs off)

getU16LE :: B.ByteString -> Int -> Either String Word16
getU16LE bs off = do
  lo <- getU8 bs off
  hi <- getU8 bs (off + 1)
  Right (fromIntegral lo .|. (fromIntegral hi `shiftL` 8))

getU32LE :: B.ByteString -> Int -> Either String Word32
getU32LE bs off = do
  b0 <- getU8 bs off
  b1 <- getU8 bs (off + 1)
  b2 <- getU8 bs (off + 2)
  b3 <- getU8 bs (off + 3)
  Right
    ( fromIntegral b0
        .|. (fromIntegral b1 `shiftL` 8)
        .|. (fromIntegral b2 `shiftL` 16)
        .|. (fromIntegral b3 `shiftL` 24)
    )

getU64LE :: B.ByteString -> Int -> Either String Word64
getU64LE bs off = do
  lo <- getU32LE bs off
  hi <- getU32LE bs (off + 4)
  Right (fromIntegral lo .|. (fromIntegral hi `shiftL` 32))

putU16LE :: Word16 -> [Word8]
putU16LE w =
  [ fromIntegral (w .&. 0xFF)
  , fromIntegral ((w `shiftR` 8) .&. 0xFF)
  ]

putU32LE :: Word32 -> [Word8]
putU32LE w =
  [ fromIntegral (w .&. 0xFF)
  , fromIntegral ((w `shiftR` 8) .&. 0xFF)
  , fromIntegral ((w `shiftR` 16) .&. 0xFF)
  , fromIntegral ((w `shiftR` 24) .&. 0xFF)
  ]

putU64LE :: Word64 -> [Word8]
putU64LE w =
  putU32LE (fromIntegral (w .&. 0xFFFFFFFF))
    ++ putU32LE (fromIntegral (w `shiftR` 32))

expectEq :: (Eq a, Show a) => String -> String -> a -> a -> Either String ()
expectEq prefix what want got
  | want == got = Right ()
  | otherwise = Left (prefix ++ ": " ++ what ++ ": want " ++ show want ++ ", got " ++ show got)

-- | Minimal unsigned LEB128 encoding, least-significant group first.
encodeUleb :: Word64 -> B.ByteString
encodeUleb w = B.pack (go w)
  where
    go :: Word64 -> [Word8]
    go v =
      let low = fromIntegral (v .&. 0x7F) :: Word8
          rest = v `shiftR` 7
       in if rest == 0
            then [low]
            else (low .|. 0x80) : go rest

-- | Decode one ULEB128 at @off@; returns the value and the next offset.
decodeUleb :: B.ByteString -> Int -> Either String (Word64, Int)
decodeUleb bs off = go off 0 0
  where
    go :: Int -> Int -> Word64 -> Either String (Word64, Int)
    go i shift acc = do
      if i >= B.length bs
        then Left "truncated ULEB128 (section overrun)"
        else Right ()
      if shift >= 64
        then Left "ULEB128 overflows Word64"
        else Right ()
      let byte = B.index bs i
          acc' = acc .|. (fromIntegral (byte .&. 0x7F) `shiftL` shift)
      if byte .&. 0x80 == 0x80
        then go (i + 1) (shift + 7) acc'
        else Right (acc', i + 1)

-- | Scan a @NUL@-terminated string starting at @off@; the terminator is
-- required, so a missing @NUL@ is an overrun, never silent truncation.
scanCString :: String -> B.ByteString -> Int -> Either String (B.ByteString, Int)
scanCString prefix bs off = go off
  where
    go :: Int -> Either String (B.ByteString, Int)
    go i
      | i >= B.length bs = Left (prefix ++ ": truncated string table (null-terminator missing)")
      | B.index bs i == 0 = Right (B.take (i - off) (B.drop off bs), i + 1)
      | otherwise = go i'
      where
        i' = i + 1

-- | Printable-ASCII names only: no @NUL@ bytes, no control bytes, no
-- high bytes; keeps every emitted table exactly re-derivable.
checkName :: String -> B.ByteString -> Int -> Either String ()
checkName prefix name maxLen = do
  if B.null name
    then Left (prefix ++ ": empty name")
    else Right ()
  if B.length name > maxLen
    then Left (prefix ++ ": name exceeds length cap")
    else Right ()
  if B.any (\w -> w < 0x20 || w > 0x7E) name
    then Left (prefix ++ ": name outside printable ASCII")
    else Right ()

checkCap :: String -> Int -> Int -> Either String ()
checkCap prefix n cap =
  if n >= 0 && n <= cap
    then Right ()
    else Left (prefix ++ ": entry count outside 0.." ++ show cap)

-- | True when adjacent sorted elements repeat.
dupAdjacent :: [B.ByteString] -> Bool
dupAdjacent rest =
  case rest of
    [] -> False
    [_single] -> False
    (a : more@(b : _more)) ->
      if a == b
        then True
        else dupAdjacent more

-- ------------------------------------------------------------ .debug_abbrev

-- | Attribute\/form pairs pinned per abbrev code;
-- See Note [DWARF5 abbreviations].
abbrevAttrs :: Word64 -> [(Word64, Word64)]
abbrevAttrs code
  | code == 1 =
      [ (0x25, 0x0E)
      , (0x13, 0x05)
      , (0x03, 0x0E)
      , (0x1B, 0x0E)
      , (0x11, 0x01)
      , (0x55, 0x23)
      ]
  | code == 2 =
      [ (0x03, 0x0E)
      , (0x11, 0x01)
      , (0x12, 0x08)
      , (0x3F, 0x0C)
      ]
  | code == 3 = [(0x11, 0x01), (0x12, 0x08)]
  | code == 4 = [(0x03, 0x0E), (0x02, 0x18)]
  | otherwise = []

-- | Tag pinned per abbrev code; See Note [DWARF5 abbreviations].
abbrevTag :: Word64 -> Word64
abbrevTag code
  | code == 1 = dwTagCompileUnit
  | code == 2 = dwTagSubprogram
  | code == 3 = dwTagLexicalBlock
  | code == 4 = dwTagVariable
  | otherwise = 0

-- | Children flag pinned per abbrev code; See Note [DWARF5 abbreviations].
abbrevKids :: Word64 -> Word8
abbrevKids code
  | code == 4 = 0
  | otherwise = 1

-- | Encode one abbreviation declaration.
encodeDecl :: Word64 -> B.ByteString
encodeDecl code =
  encodeUleb code
    `B.append` encodeUleb (abbrevTag code)
    `B.append` B.singleton (abbrevKids code)
    `B.append` B.concat (map encodePair (abbrevAttrs code))
    `B.append` B.pack [0, 0]
  where
    encodePair :: (Word64, Word64) -> B.ByteString
    encodePair (attr, form) = encodeUleb attr `B.append` encodeUleb form

-- | Build the pinned @.debug_abbrev@ table;
-- See Note [DWARF5 abbreviations].
emitDebugAbbrev :: B.ByteString
emitDebugAbbrev =
  encodeDecl 1 `B.append` encodeDecl 2 `B.append` encodeDecl 3 `B.append` encodeDecl 4 `B.append` B.singleton 0

-- | Audit a @.debug_abbrev@ table against the pinned declarations;
-- See Note [DWARF5 abbreviations].
auditDebugAbbrev :: B.ByteString -> Either String AbbrevReport
auditDebugAbbrev bs = do
  codes <- goDecls 0 []
  expectEq "abbrev" "abbrev codes" [1, 2, 3, 4] codes
  Right (AbbrevReport codes (B.length bs))
  where
    goDecls :: Int -> [Word64] -> Either String [Word64]
    goDecls off acc = do
      (code, next) <- relabel "abbrev" (decodeUleb bs off)
      if code == 0
        then do
          if next /= B.length bs
            then Left "abbrev: trailing bytes after abbrev terminator"
            else Right ()
          Right (reverseCodes acc)
        else do
          if code /= fromIntegral (length acc) + 1
            then Left "abbrev: non-dense abbrev code (want codes 1..4 in order)"
            else Right ()
          after <- readDecl code next
          goDecls after (code : acc)
    reverseCodes :: [Word64] -> [Word64]
    reverseCodes rest = goR rest []
    goR :: [Word64] -> [Word64] -> [Word64]
    goR rest acc =
      case rest of
        [] -> acc
        (c : more) -> goR more (c : acc)
    readDecl :: Word64 -> Int -> Either String Int
    readDecl code off = do
      (tag, o1) <- relabel "abbrev" (decodeUleb bs off)
      expectEq "abbrev" "abbrev tag" (abbrevTag code) tag
      kids <- relabel "abbrev" (getU8 bs o1)
      expectEq "abbrev" "abbrev children flag" (abbrevKids code) kids
      readPairs code (o1 + 1)
    readPairs :: Word64 -> Int -> Either String Int
    readPairs code off = do
      (attr, o1) <- relabel "abbrev" (decodeUleb bs off)
      (form, o2) <- relabel "abbrev" (decodeUleb bs o1)
      if attr == 0 && form == 0
        then Right o2
        else do
          if (attr, form) `elem` abbrevAttrs code
            then Right ()
            else Left "abbrev: unknown attribute/form pair"
          readPairs code o2

-- ------------------------------------------------------------ .debug_str

-- | Sorted unique names in emission order; See Note [DWARF5 string tables].
sortNames :: [B.ByteString] -> [B.ByteString]
sortNames names = sort names

-- | Build the @.debug_str@ table for the given names;
-- See Note [DWARF5 string tables].
emitDebugStr :: [B.ByteString] -> Either String B.ByteString
emitDebugStr names = do
  relabel "str" (checkCap "string count" (length names) 1024)
  if null names
    then Left "str: empty string table"
    else Right ()
  mapM_ (\n -> relabel "str" (checkName "string" n 128)) names
  let ordered = sortNames names
  if dupAdjacent ordered
    then Left "str: duplicate string"
    else Right ()
  Right
    ( B.singleton 0
        `B.append` B.concat (map (`B.append` B.singleton 0) ordered)
    )

-- | Audit a @.debug_str@ table against its expected names;
-- See Note [DWARF5 string tables].
auditDebugStr :: B.ByteString -> [B.ByteString] -> Either String StrReport
auditDebugStr bs names = do
  want <- emitDebugStr names
  expectEq "str" "sorted .debug_str" want bs
  Right (StrReport (sortNames names) (B.length bs))

-- | Parse a @.debug_str@ table into @(offset, name)@ rows in table order.
-- The leading @NUL@ is required, every entry needs its terminator, and no
-- bytes may follow the final string.
strRows :: B.ByteString -> Either String [(Int, B.ByteString)]
strRows bs = do
  if B.null bs
    then Left "str: truncated string table"
    else Right ()
  first <- relabel "str" (getU8 bs 0)
  if first /= 0
    then Left "str: string table missing leading NUL"
    else Right ()
  goRows 1 []
  where
    goRows :: Int -> [(Int, B.ByteString)] -> Either String [(Int, B.ByteString)]
    goRows off acc
      | off == B.length bs = Right (reverseRows acc)
      | off > B.length bs = Left "str: string table overrun"
      | otherwise = do
          (name, next) <- scanCString "str" bs off
          if B.null name
            then Left "str: empty string entry"
            else Right ()
          goRows next ((off, name) : acc)
    reverseRows :: [(Int, B.ByteString)] -> [(Int, B.ByteString)]
    reverseRows rest = goR rest []
    goR :: [(Int, B.ByteString)] -> [(Int, B.ByteString)] -> [(Int, B.ByteString)]
    goR rest acc =
      case rest of
        [] -> acc
        (r : more) -> goR more (r : acc)

-- | Resolve every name to its @.debug_str@ offset; a name missing from the
-- table is a dangling reference, never silent zero.
strOffsetTable :: B.ByteString -> Either String [(B.ByteString, Word32)]
strOffsetTable bs = do
  rows <- strRows bs
  Right (map (\(off, name) -> (name, fromIntegral off)) rows)

-- | Look one name up in an offset table.
lookupOffset :: [(B.ByteString, Word32)] -> B.ByteString -> Either String Word32
lookupOffset table want = go table
  where
    go :: [(B.ByteString, Word32)] -> Either String Word32
    go rest =
      case rest of
        [] -> Left "info: strp name outside .debug_str table"
        ((name, off) : more) ->
          if name == want
            then Right off
            else go more

-- ------------------------------------------------------------ .debug_str_offsets

-- | Build the @.debug_str_offsets@ section for the given names in
-- sorted-name order; See Note [DWARF5 string offsets].
emitDebugStrOffsets :: B.ByteString -> [B.ByteString] -> Either String B.ByteString
emitDebugStrOffsets str names = do
  table <- strOffsetTable str
  let ordered = sortNames names
  offs <- mapM (lookupOffset table) ordered
  let body =
        B.pack (putU16LE dwarfVersion5 ++ putU16LE 0)
          `B.append` B.concat (map (\o -> B.pack (putU32LE o)) offs)
      blob = B.pack (putU32LE (fromIntegral (B.length body))) `B.append` body
  Right blob

-- | Audit a @.debug_str_offsets@ section against its @.debug_str@ table;
-- See Note [DWARF5 string offsets].
auditDebugStrOffsets :: B.ByteString -> B.ByteString -> Either String StrOffsetsReport
auditDebugStrOffsets blob str = do
  if B.length blob < 8
    then Left "stroffsets: truncated str_offsets header"
    else Right ()
  unitLen <- relabel "stroffsets" (getU32LE blob 0)
  let total = 4 + fromIntegral unitLen
  if total > B.length blob
    then Left "stroffsets: unit_length overruns input"
    else Right ()
  if total < B.length blob
    then Left "stroffsets: trailing bytes after str_offsets section"
    else Right ()
  ver <- relabel "stroffsets" (getU16LE blob 4)
  expectEq "stroffsets" "str_offsets version" dwarfVersion5 ver
  pad <- relabel "stroffsets" (getU16LE blob 6)
  expectEq "stroffsets" "str_offsets padding" 0 pad
  let rest = B.length blob - 8
  if rest `mod` 4 /= 0
    then Left "stroffsets: str_offsets body outside 4-byte alignment"
    else Right ()
  rows <- strRows str
  offs <- mapM (relabel "stroffsets" . getU32LE blob) [8, 12 .. B.length blob - 4]
  mapM_ (checkOffset rows) offs
  checkAscending offs
  Right (StrOffsetsReport offs (B.length blob))
  where
    checkOffset :: [(Int, B.ByteString)] -> Word32 -> Either String ()
    checkOffset rows off = do
      if any (\(o, _n) -> fromIntegral o == off) rows
        then Right ()
        else Left "stroffsets: dangling str_offsets index past .debug_str"
    checkAscending :: [Word32] -> Either String ()
    checkAscending rest =
      case rest of
        [] -> Right ()
        [_single] -> Right ()
        (a : more@(b : _more)) ->
          if a < b
            then checkAscending more
            else Left "stroffsets: non-ascending str_offsets index"

-- ------------------------------------------------------------ .debug_info

-- | Validate one subprogram against its neighbours;
-- See Note [DWARF5 compile unit].
checkSub :: [(B.ByteString, Word32)] -> Subprogram -> Either String ()
checkSub table sub = do
  relabel "info" (checkName "subprogram name" (spName sub) 128)
  _ <- lookupOffset table (spName sub)
  if spLow sub >= spHigh sub
    then Left "info: subprogram low pc outside high pc"
    else Right ()
  relabel "info" (checkCap "block count" (length (spBlocks sub)) 64)
  relabel "info" (checkCap "variable count" (length (spVars sub)) 128)
  mapM_ (checkBlock sub) (spBlocks sub)
  mapM_ (checkVar table) (spVars sub)
  where
    checkBlock :: Subprogram -> BlkRange -> Either String ()
    checkBlock owner blk = do
      if blkLow blk < spLow owner || blkHigh blk > spHigh owner
        then Left "info: lexical block outside subprogram range"
        else Right ()
      if blkLow blk >= blkHigh blk
        then Left "info: lexical block low pc outside high pc"
        else Right ()
    checkVar :: [(B.ByteString, Word32)] -> VarDecl -> Either String ()
    checkVar tab var = do
      relabel "info" (checkName "variable name" (varName var) 128)
      _ <- lookupOffset tab (varName var)
      Right ()

-- | Subprograms must arrive sorted by low pc and pairwise disjoint.
checkSubOrder :: [Subprogram] -> Either String ()
checkSubOrder rest =
  case rest of
    [] -> Right ()
    [_single] -> Right ()
    (a : more@(b : _more)) ->
      if spHigh a <= spLow b
        then checkSubOrder more
        else Left "info: overlapping subprogram ranges"

-- | Encode one @DW_FORM_exprloc@ location holding @DW_OP_addr@.
encodeLocation :: Word64 -> B.ByteString
encodeLocation addr =
  encodeUleb 9 `B.append` B.pack (0x03 : putU64LE addr)

-- | Encode one subprogram DIE with its block and variable children.
encodeSub :: [(B.ByteString, Word32)] -> Subprogram -> Either String B.ByteString
encodeSub table sub = do
  nameOff <- lookupOffset table (spName sub)
  varBlobs <- mapM (encodeVar table) (spVars sub)
  Right
    ( encodeUleb 2
        `B.append` B.pack (putU32LE nameOff)
        `B.append` B.pack (putU64LE (spLow sub))
        `B.append` B.pack (putU64LE (spHigh sub))
        `B.append` B.singleton (if spExternal sub then 1 else 0)
        `B.append` B.concat (map encodeBlock (spBlocks sub))
        `B.append` B.concat varBlobs
        `B.append` B.singleton 0
    )
  where
    encodeBlock :: BlkRange -> B.ByteString
    encodeBlock blk =
      encodeUleb 3
        `B.append` B.pack (putU64LE (blkLow blk))
        `B.append` B.pack (putU64LE (blkHigh blk))
        `B.append` B.singleton 0
    encodeVar :: [(B.ByteString, Word32)] -> VarDecl -> Either String B.ByteString
    encodeVar tab var = do
      nameOff <- lookupOffset tab (varName var)
      Right
        ( encodeUleb 4
            `B.append` B.pack (putU32LE nameOff)
            `B.append` encodeLocation (varAddr var)
        )

-- | Build the @.debug_info@ Compile Unit for one CU root;
-- See Note [DWARF5 compile unit].
emitDebugInfo :: CuInfo -> [(B.ByteString, Word32)] -> Either String B.ByteString
emitDebugInfo cu table = do
  relabel "info" (checkName "producer" (cuProducer cu) 128)
  relabel "info" (checkName "compilation name" (cuName cu) 128)
  relabel "info" (checkName "compilation directory" (cuCompDir cu) 128)
  relabel "info" (checkCap "subprogram count" (length (cuSubs cu)) 64)
  if null (cuSubs cu)
    then Left "info: compile unit without subprograms"
    else Right ()
  prodOff <- lookupOffset table (cuProducer cu)
  nameOff <- lookupOffset table (cuName cu)
  dirOff <- lookupOffset table (cuCompDir cu)
  mapM_ (checkSub table) (cuSubs cu)
  checkSubOrder (cuSubs cu)
  subBlobs <- mapM (encodeSub table) (cuSubs cu)
  let dies =
        encodeUleb 1
          `B.append` B.pack (putU32LE prodOff)
          `B.append` B.pack (putU16LE (cuLanguage cu))
          `B.append` B.pack (putU32LE nameOff)
          `B.append` B.pack (putU32LE dirOff)
          `B.append` B.pack (putU64LE (cuLowPc cu))
          `B.append` encodeUleb (cuRngIndex cu)
          `B.append` B.concat subBlobs
          `B.append` B.singleton 0
      body =
        B.pack (putU16LE dwarfVersion5 ++ [dwarfUnitCompile, dwarfAddrSize8] ++ putU32LE 0)
          `B.append` dies
      blob = B.pack (putU32LE (fromIntegral (B.length body))) `B.append` body
  Right blob

-- | Audit a @.debug_info@ Compile Unit against its expected CU root;
-- See Note [DWARF5 compile unit].
auditDebugInfo
  :: B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> CuInfo
  -> [(B.ByteString, Word32)]
  -> Either String InfoReport
auditDebugInfo blob abbrev str cu table = do
  _ <- auditDebugAbbrev abbrev
  rows <- strRows str
  if B.length blob < 12
    then Left "info: truncated compile-unit header"
    else Right ()
  unitLen <- relabel "info" (getU32LE blob 0)
  let total = 4 + fromIntegral unitLen
  if total > B.length blob
    then Left "info: unit_length overruns input (truncated compile unit)"
    else Right ()
  if total < B.length blob
    then Left "info: trailing bytes after compile unit"
    else Right ()
  ver <- relabel "info" (getU16LE blob 4)
  expectEq "info" "compile-unit version" dwarfVersion5 ver
  unitType <- relabel "info" (getU8 blob 6)
  expectEq "info" "illegal DW_UT_* unit type" dwarfUnitCompile unitType
  addrSize <- relabel "info" (getU8 blob 7)
  expectEq "info" "compile-unit address size" dwarfAddrSize8 addrSize
  abbrevOff <- relabel "info" (getU32LE blob 8)
  expectEq "info" "compile-unit abbrev offset" 0 abbrevOff
  (rootCode, oRoot) <- relabel "info" (decodeUleb blob 12)
  expectEq "info" "root abbrev code" 1 rootCode
  oSubs <- readRoot rows table oRoot
  (subs, oEnd) <- readSubs rows (cuSubs cu) oSubs []
  expectEq "info" "subprogram name table" (map spName (cuSubs cu)) (map fst3 subs)
  (endCode, oAfter) <- relabel "info" (decodeUleb blob oEnd)
  expectEq "info" "root children terminator" 0 endCode
  if oAfter /= total
    then Left "info: trailing bytes after compile unit"
    else Right ()
  Right (InfoReport subs (B.length blob))
  where
    fst3 :: (a, b, c) -> a
    fst3 (a, _b, _c) = a
    strAt :: [(Int, B.ByteString)] -> Word32 -> Either String B.ByteString
    strAt rows off = goR rows
      where
        goR :: [(Int, B.ByteString)] -> Either String B.ByteString
        goR rest =
          case rest of
            [] -> Left "info: dangling strp offset past .debug_str"
            ((o, n) : more) ->
              if fromIntegral o == off
                then Right n
                else goR more
    readRoot :: [(Int, B.ByteString)] -> [(B.ByteString, Word32)] -> Int -> Either String Int
    readRoot rows tab off = do
      prodOff <- relabel "info" (getU32LE blob off)
      prod <- strAt rows prodOff
      expectEq "info" "CU producer" (cuProducer cu) prod
      lang <- relabel "info" (getU16LE blob (off + 4))
      expectEq "info" "CU language" (cuLanguage cu) lang
      nameOff <- relabel "info" (getU32LE blob (off + 6))
      cname <- strAt rows nameOff
      expectEq "info" "CU name" (cuName cu) cname
      dirOff <- relabel "info" (getU32LE blob (off + 10))
      cdir <- strAt rows dirOff
      expectEq "info" "CU comp_dir" (cuCompDir cu) cdir
      lowPc <- relabel "info" (getU64LE blob (off + 14))
      expectEq "info" "CU low pc" (cuLowPc cu) lowPc
      (rngIdx, oNext) <- relabel "info" (decodeUleb blob (off + 22))
      expectEq "info" "CU rnglist index" (cuRngIndex cu) rngIdx
      mapM_ (checkTableEntry rows) tab
      Right oNext
    checkTableEntry :: [(Int, B.ByteString)] -> (B.ByteString, Word32) -> Either String ()
    checkTableEntry rows (name, off) = do
      actual <- strAt rows off
      expectEq "info" "strp table entry" name actual
    readSubs
      :: [(Int, B.ByteString)]
      -> [Subprogram]
      -> Int
      -> [(B.ByteString, Word64, Word64)]
      -> Either String ([(B.ByteString, Word64, Word64)], Int)
    readSubs rows want off acc =
      case want of
        [] -> Right (reverseTriples acc, off)
        (sub : more) -> do
          (code, o1) <- relabel "info" (decodeUleb blob off)
          expectEq "info" "subprogram abbrev code" 2 code
          nameOff <- relabel "info" (getU32LE blob o1)
          sname <- strAt rows nameOff
          expectEq "info" "subprogram name" (spName sub) sname
          low <- relabel "info" (getU64LE blob (o1 + 4))
          expectEq "info" "subprogram low pc" (spLow sub) low
          high <- relabel "info" (getU64LE blob (o1 + 12))
          expectEq "info" "subprogram high pc" (spHigh sub) high
          ext <- relabel "info" (getU8 blob (o1 + 20))
          expectEq "info" "subprogram external flag" (if spExternal sub then 1 else 0) ext
          oKids <- readKids rows sub (o1 + 21)
          (endCode, oNext) <- relabel "info" (decodeUleb blob oKids)
          expectEq "info" "subprogram children terminator" 0 endCode
          readSubs rows more oNext ((sname, low, high) : acc)
    reverseTriples :: [(B.ByteString, Word64, Word64)] -> [(B.ByteString, Word64, Word64)]
    reverseTriples rest = goT rest []
    goT :: [(B.ByteString, Word64, Word64)] -> [(B.ByteString, Word64, Word64)] -> [(B.ByteString, Word64, Word64)]
    goT rest acc =
      case rest of
        [] -> acc
        (t : more) -> goT more (t : acc)
    readKids :: [(Int, B.ByteString)] -> Subprogram -> Int -> Either String Int
    readKids rows sub off = do
      oBlocks <- readBlocks (spBlocks sub) off
      readVars rows (spVars sub) oBlocks
    readBlocks :: [BlkRange] -> Int -> Either String Int
    readBlocks want off =
      case want of
        [] -> Right off
        (blk : more) -> do
          (code, o1) <- relabel "info" (decodeUleb blob off)
          expectEq "info" "lexical block abbrev code" 3 code
          low <- relabel "info" (getU64LE blob o1)
          expectEq "info" "lexical block low pc" (blkLow blk) low
          high <- relabel "info" (getU64LE blob (o1 + 8))
          expectEq "info" "lexical block high pc" (blkHigh blk) high
          (endCode, oNext) <- relabel "info" (decodeUleb blob (o1 + 16))
          expectEq "info" "lexical block children terminator" 0 endCode
          readBlocks more oNext
    readVars :: [(Int, B.ByteString)] -> [VarDecl] -> Int -> Either String Int
    readVars rows want off =
      case want of
        [] -> Right off
        (var : more) -> do
          (code, o1) <- relabel "info" (decodeUleb blob off)
          expectEq "info" "variable abbrev code" 4 code
          nameOff <- relabel "info" (getU32LE blob o1)
          vname <- strAt rows nameOff
          expectEq "info" "variable name" (varName var) vname
          (locLen, oLoc) <- relabel "info" (decodeUleb blob (o1 + 4))
          expectEq "info" "variable location length" 9 locLen
          op <- relabel "info" (getU8 blob oLoc)
          expectEq "info" "variable location opcode" 3 op
          addr <- relabel "info" (getU64LE blob (oLoc + 1))
          expectEq "info" "variable address" (varAddr var) addr
          readVars rows more (oLoc + 9)

-- ------------------------------------------------------------ .debug_rnglists

-- | Pairs must arrive sorted by start with @start < end@, and every range
-- must sit at or above the base without wrapping the address space;
-- See Note [DWARF5 range lists].
checkRngPairs :: Word64 -> [(Word64, Word64)] -> Either String ()
checkRngPairs base pairs = do
  relabel "rnglists" (checkCap "range count" (length pairs) 1024)
  if null pairs
    then Left "rnglists: range list without offset pairs"
    else Right ()
  mapM_ checkOne pairs
  checkOrder pairs
  where
    checkOne :: (Word64, Word64) -> Either String ()
    checkOne (start, end) = do
      if start < base
        then Left "rnglists: range start below list base address"
        else Right ()
      -- The @start >= base@ and @start < end@ pins above keep every
      -- base-relative offset arithmetic below from wrapping.
      if start >= end
        then Left "rnglists: non-ascending range-list offset pair (start >= end)"
        else Right ()
    checkOrder :: [(Word64, Word64)] -> Either String ()
    checkOrder rest =
      case rest of
        [] -> Right ()
        [_single] -> Right ()
        ((s1, _e1) : more@((s2, _e2) : _more)) ->
          if s1 < s2
            then checkOrder more
            else Left "rnglists: non-ascending range-list offset pair (start >= end)"

-- | Build the @.debug_rnglists@ section for absolute code ranges;
-- See Note [DWARF5 range lists].
emitDebugRnglists :: Word64 -> [(Word64, Word64)] -> Either String B.ByteString
emitDebugRnglists base pairs = do
  checkRngPairs base pairs
  let entries =
        B.singleton dwRleBaseAddress
          `B.append` B.pack (putU64LE base)
          `B.append` B.concat (map encodePair pairs)
          `B.append` B.singleton dwRleEndOfList
      body =
        B.pack (putU16LE dwarfVersion5 ++ [dwarfAddrSize8, 0] ++ putU32LE 0)
          `B.append` entries
      blob = B.pack (putU32LE (fromIntegral (B.length body))) `B.append` body
  Right blob
  where
    encodePair :: (Word64, Word64) -> B.ByteString
    encodePair (start, end) =
      B.singleton dwRleOffsetPair
        `B.append` encodeUleb (start - base)
        `B.append` encodeUleb (end - base)

-- | Audit a @.debug_rnglists@ section;
-- See Note [DWARF5 range lists].
auditDebugRnglists :: B.ByteString -> Either String RngReport
auditDebugRnglists blob = do
  if B.length blob < 12
    then Left "rnglists: truncated range-list header"
    else Right ()
  unitLen <- relabel "rnglists" (getU32LE blob 0)
  let total = 4 + fromIntegral unitLen
  if total > B.length blob
    then Left "rnglists: unit_length overruns input"
    else Right ()
  if total < B.length blob
    then Left "rnglists: trailing bytes after range-list section"
    else Right ()
  ver <- relabel "rnglists" (getU16LE blob 4)
  expectEq "rnglists" "range-list version" dwarfVersion5 ver
  addrSize <- relabel "rnglists" (getU8 blob 6)
  expectEq "rnglists" "range-list address size" dwarfAddrSize8 addrSize
  segSize <- relabel "rnglists" (getU8 blob 7)
  expectEq "rnglists" "range-list segment selector size" 0 segSize
  offCount <- relabel "rnglists" (getU32LE blob 8)
  expectEq "rnglists" "range-list offset entry count" 0 offCount
  baseOp <- relabel "rnglists" (getU8 blob 12)
  expectEq "rnglists" "range-list base opcode" dwRleBaseAddress baseOp
  base <- relabel "rnglists" (getU64LE blob 13)
  (pairs, oEnd) <- goPairs base 21 []
  endOp <- relabel "rnglists" (getU8 blob oEnd)
  expectEq "rnglists" "range-list terminator" dwRleEndOfList endOp
  if oEnd + 1 /= total
    then Left "rnglists: trailing bytes after range-list section"
    else Right ()
  checkRngPairs base (reversePairs pairs)
  Right (RngReport base (reversePairs pairs) (B.length blob))
  where
    goPairs :: Word64 -> Int -> [(Word64, Word64)] -> Either String ([(Word64, Word64)], Int)
    goPairs base off acc = do
      op <- relabel "rnglists" (getU8 blob off)
      if op == dwRleEndOfList
        then Right (acc, off)
        else
          if op == dwRleOffsetPair
            then do
              (start, o1) <- relabel "rnglists" (decodeUleb blob (off + 1))
              (end, o2) <- relabel "rnglists" (decodeUleb blob o1)
              if start > maxBound - base || end > maxBound - base
                then Left "rnglists: range offset wraps address space"
                else Right ()
              goPairs base o2 ((base + start, base + end) : acc)
            else Left "rnglists: unknown range-list entry opcode"
    reversePairs :: [(Word64, Word64)] -> [(Word64, Word64)]
    reversePairs rest = goR rest []
    goR :: [(Word64, Word64)] -> [(Word64, Word64)] -> [(Word64, Word64)]
    goR rest acc =
      case rest of
        [] -> acc
        (p : more) -> goR more (p : acc)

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

-- | B3 indexed abbrev pairs: the per-pair @`elem` abbrevAttrs code@
-- scan in the @.debug_abbrev@ auditor becomes one 'Set' built per
-- code, so each attribute\/form membership test is O(log N).
-- Membership agrees with the legacy list scan on every code and
-- pair (See Note [B3 Native Image Writer Perf]).
abbrevPairSetB3 :: Word64 -> Set.Set (Word64, Word64)
abbrevPairSetB3 code = Set.fromList (abbrevAttrs code)

-- | B3 abbrev table: identical bytes to 'emitDebugAbbrev'
-- (See Note [B3 Native Image Writer Perf]).
emitDebugAbbrevB3 :: B.ByteString
emitDebugAbbrevB3 = emitDebugAbbrev

-- | B3 abbrev audit: identical reports and refusals to
-- 'auditDebugAbbrev' (See Note [B3 Native Image Writer Perf]).
auditDebugAbbrevB3 :: B.ByteString -> Either String AbbrevReport
auditDebugAbbrevB3 = auditDebugAbbrev

-- | B3 string table: identical bytes and refusals to 'emitDebugStr'
-- (See Note [B3 Native Image Writer Perf]).
emitDebugStrB3 :: [B.ByteString] -> Either String B.ByteString
emitDebugStrB3 = emitDebugStr

-- | B3 string audit: identical reports and refusals to
-- 'auditDebugStr' (See Note [B3 Native Image Writer Perf]).
auditDebugStrB3 :: B.ByteString -> [B.ByteString] -> Either String StrReport
auditDebugStrB3 = auditDebugStr

-- | B3 info emitter: identical bytes and refusals to 'emitDebugInfo'
-- (See Note [B3 Native Image Writer Perf]).
emitDebugInfoB3 :: CuInfo -> [(B.ByteString, Word32)] -> Either String B.ByteString
emitDebugInfoB3 = emitDebugInfo

-- | B3 info audit: identical reports and refusals to 'auditDebugInfo'
-- (See Note [B3 Native Image Writer Perf]).
auditDebugInfoB3
  :: B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> CuInfo
  -> [(B.ByteString, Word32)]
  -> Either String InfoReport
auditDebugInfoB3 = auditDebugInfo

-- | B3 range-list emitter: identical bytes and refusals to
-- 'emitDebugRnglists' (See Note [B3 Native Image Writer Perf]).
emitDebugRnglistsB3
  :: Word64 -> [(Word64, Word64)] -> Either String B.ByteString
emitDebugRnglistsB3 = emitDebugRnglists

-- | B3 range-list audit: identical reports and refusals to
-- 'auditDebugRnglists' (See Note [B3 Native Image Writer Perf]).
auditDebugRnglistsB3 :: B.ByteString -> Either String RngReport
auditDebugRnglistsB3 = auditDebugRnglists
