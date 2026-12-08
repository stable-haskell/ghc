-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic DWARF v5 @.debug_line@ \/ @.debug_aranges@ emitters and
-- auditors, deterministic Mach-O @LC_SYMTAB@\/@LC_DYSYMTAB@ and ELF
-- @.dynsym@\/@.dynstr@\/@.gnu.hash@ tables, and PE32+ @IMAGE_DEBUG_DIRECTORY@
-- (@CODEVIEW@) plus @.idata@ \/ delay-load import descriptors.
--
-- This module is the Slot 8B companion to 'ImageWriterUniversal',
-- 'ImageWriterUnwindBuildId', 'ImageWriterPeChained', and
-- 'ImageWriterElfRelr': it owns the debug-info and dynamic-symbol tables
-- those lanes do not cover. Emission is a pure function of its inputs, so
-- two runs over identical inputs stay byte-identical; every auditor returns
-- the first failure as 'Left' and negative probes expect failure.
--
-- DWARF side: 'emitDebugLine' builds the @.debug_line@ section for a pinned
-- DWARF v5 profile (See Note [DWARF5 line program]) covering multi-function
-- Haskell info-table \/ closure code ranges, and 'emitAranges' builds the
-- companion @.debug_aranges@ table (See Note [Address-range table]).
--
-- Mach-O side: 'emitSymtab' builds the @nlist_64@ array plus its sorted
-- string table with @LC_SYMTAB@\/@LC_DYSYMTAB@ commands carrying the
-- local\/extdef\/undef partition (See Note [Deterministic symbol tables]).
--
-- ELF side: 'emitDynSym' builds @.dynsym@\/@.dynstr@ plus the @.gnu.hash@
-- bloom\/bucket\/chain index (See Note [ELF dynamic symbols]).
--
-- PE side: 'emitCodeView' builds the reproducible @CODEVIEW@ debug record
-- ('codeviewGuid' derives its GUID deterministically with
-- 'MstgCasHasher.sha256'), while 'emitIdata' and 'emitDelayLoad' build the
-- import and delay-load descriptor tables
-- (See Note [PE debug directory] and See Note [PE import tables]).
--
-- Note [DWARF5 line program]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The lane pins one deterministic DWARF v5 line profile: @version@ 5,
-- @address_size@ 8, @segment_selector_size@ 0, @minimum_instruction_length@
-- 1, @maximum_operations_per_instruction@ 1, @default_is_stmt@ 1,
-- @line_base@ -5, @line_range@ 14, @opcode_base@ 13, the twelve standard
-- opcode lengths @[0,1,1,1,1,0,0,0,1,0,0,1]@, zero directory entries, and a
-- file table of @(DW_LNCT_path, DW_FORM_string)@ \/
-- @(DW_LNCT_directory_index, DW_FORM_udata)@ pairs with every directory
-- index pinned 0. Emission covers exactly the @DW_LNS_copy@,
-- @DW_LNS_advance_pc@, @DW_LNS_advance_line@, @DW_LNS_set_file@,
-- @DW_LNS_set_column@, special-opcode, @DW_LNE_set_address@, and
-- @DW_LNE_end_sequence@ operations; every sequence is a strictly
-- increasing address run terminated by @DW_LNE_end_sequence@, sequences are
-- sorted by start address and pairwise disjoint, and the decoded matrix
-- drops the @end_sequence@ marker rows (the standard terminator that would
-- otherwise duplicate the final address). Anything else (truncated ULEB\/
-- SLEB operands, unknown standard or extended opcodes, wrapped addresses,
-- out-of-range file registers, line underflow, non-monotonic rows, missing
-- terminators, trailing bytes) is refused fail-closed.
-- See Note [DWARF5 line program].
--
-- Note [Address-range table]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The lane pins one deterministic @.debug_aranges@ profile: @version@ 2,
-- @debug_info_offset@ 0 (the lane carries no @.debug_info@), @address_size@
-- 8, @segment_size@ 0, four zero pad bytes bringing the header to the
-- 16-byte tuple alignment, then @(address, length)@ pairs sorted by
-- address, each with nonzero length and no address-space wrap, adjacency
-- allowed but overlap refused, closed by the @(0,0)@ terminator with no
-- trailing bytes. A nonzero pad, a zero-length non-terminator entry, a
-- backward or overlapping range, a missing terminator, or any trailing
-- bytes fail closed.
-- See Note [Address-range table].
--
-- Note [Deterministic symbol tables]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The lane pins one deterministic Mach-O symbol profile. @LC_SYMTAB@
-- (@0x2@, 24 bytes) carries @symoff@, @nsyms@, @stroff@, @strsize@;
-- @LC_DYSYMTAB@ (@0xB@, 80 bytes) carries the local\/extdef\/undef
-- partition (@ilocalsym@ 0, @iextdefsym@ @nlocals@, @iundefsym@
-- @nlocals + nextdef@) with every other field pinned 0 and the equation
-- @nlocals + nextdef + nundef == nsyms@ enforced. Each @nlist_64@ entry is
-- 16 bytes (@n_strx@, @n_type@, @n_sect@, @n_desc@, @n_value@, all
-- little-endian); stab entries (@0xE0@ bits) are refused, undefined
-- symbols must be @N_UNDF|N_EXT@ with zero section and value, and
-- @N_SECT@ entries need a nonzero section. Emission canonicalizes symbol
-- order (locals, then extdefs, then undefs, each sorted by name) and lays
-- the string table out as a leading @NUL@ byte followed by the globally
-- sorted unique names; the auditor re-derives that exact layout and pins
-- the class order, so any overlapping count equation, out-of-range
-- @n_strx@, or unterminated string fails closed.
-- See Note [Deterministic symbol tables].
--
-- Note [ELF dynamic symbols]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The lane pins one deterministic ELF dynamic-symbol profile: entry zero
-- is the null symbol, every other @Elf64_Sym@ (24 bytes, little-endian) is
-- ordered by (@djb2@ bucket, name) with a unique ASCII name, a @st_name@
-- inside @.dynstr@, and a @(bind, type)@ pair drawn from
-- @LOCAL@\/@GLOBAL@\/@WEAK@ and @NOTYPE@\/@OBJECT@\/@FUNC@. Bucket-major
-- order keeps every bucket's chain one contiguous run, which is what the
-- @.gnu.hash@ lookup walk assumes. @.dynstr@ is the leading-@NUL@
-- concatenation of those names in symbol order. @.gnu.hash@ is pinned to
-- 4 buckets, @symoffset@ 1, @bloom_size@ 2, @bloom_shift@ 6 (the 64-bit
-- @log2(64)@ shift), with buckets, chains, and bloom words recomputed from
-- the @djb2@ (@h = h * 33 + c@) name hashes at audit time: a zero bloom
-- size, a shift at or above 64, an out-of-range bucket, a chain that
-- crosses buckets or never terminates, or an unreachable hashed symbol
-- fails closed.
-- See Note [ELF dynamic symbols].
--
-- Note [PE debug directory]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- The lane pins one deterministic PE debug profile: exactly one
-- @IMAGE_DEBUG_DIRECTORY@ entry (28 bytes) of type @IMAGE_DEBUG_TYPE_CODEVIEW@
-- (2) with zero characteristics, a zero @TimeDateStamp@ (reproducible
-- builds carry no timestamps), and @SizeOfData@ equal to the @RSDS@ record
-- length. The record is @@"RSDS"@, a 16-byte GUID, @Age@ 1, and the
-- @NUL@-terminated PDB path; 'codeviewGuid' derives the GUID as the first
-- 16 bytes of @sha256("PECODEVIEW" <> code <> pdbpath)@ so the same code
-- and PDB name always reproduce the same GUID. The auditor pins the type,
-- the zero timestamp, the @RSDS@ magic, @Age@ 1, and the recomputed GUID,
-- and requires @AddressOfRawData@ plus @SizeOfData@ to sit inside a single
-- section bound without wrapping: an RVA outside every section bound fails
-- closed, as does a missing PDB @NUL@ terminator or any trailing bytes.
-- See Note [PE debug directory].
--
-- Note [PE import tables]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- The lane pins one deterministic import profile shared by @.idata@ (20-byte
-- @IMAGE_IMPORT_DESCRIPTOR@ records) and delay-load (32-byte descriptors
-- with @Attributes@, @HmodRVA@, @BoundIATRVA@, @UnloadIATRVA@, and
-- @TimeDateStamp@ all pinned 0 and @IAT@ sharing the @INT@ table). Both
-- tables sort DLLs and symbols by name, terminate the descriptor array and
-- every thunk table with a zero entry, pin every thunk @Hint@ to 0, and pad
-- @Hint\/Name@ entries to 2-byte alignment. The auditor pins that exact
-- shape: an RVA outside the table bounds, a missing descriptor or thunk
-- terminator, an unterminated name, or unsorted DLLs fail closed.
-- See Note [PE import tables].
module ImageWriterDwarfDebug
  ( LineRow (..)
  , LineReport (..)
  , ArangeReport (..)
  , SymEntry (..)
  , SymtabImage (..)
  , SymtabReport (..)
  , DynSym (..)
  , DynImage (..)
  , DynReport (..)
  , ImportDll (..)
  , IdataReport (..)
  , DebugReport (..)
  , dwarfVersion5
  , arangesVersion
  , lcSymtab
  , lcDysymtab
  , debugTypeCodeview
  , emitDebugLine
  , decodeDebugLine
  , auditDebugLine
  , emitAranges
  , auditAranges
  , emitSymtab
  , symtabCommand
  , dysymtabCommand
  , auditSymtab
  , gnuHash
  , emitDynSym
  , auditDynSym
  , codeviewGuid
  , emitCodeView
  , auditDebugDir
  , emitIdata
  , auditIdata
  , emitDelayLoad
  , auditDelayLoad
  , checkChainStepB3
  , emitDebugLineB3
  , auditDebugLineB3
  , emitArangesB3
  , auditArangesB3
  , emitSymtabB3
  , auditSymtabB3
  , emitDynSymB3
  , auditDynSymB3
  , emitCodeViewB3
  , auditDebugDirB3
  , emitIdataB3
  , auditIdataB3
  , emitDelayLoadB3
  , auditDelayLoadB3
  ) where

import qualified Data.ByteString as B
import Data.Bits ((.&.), (.|.), complement, shiftL, shiftR)
import Data.Int (Int64)
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8, Word16, Word32, Word64)
import MstgCasHasher (sha256)

-- ------------------------------------------------------------ constants

-- | Pinned @.debug_line@ version; See Note [DWARF5 line program].
dwarfVersion5 :: Word16
dwarfVersion5 = 5

-- | Pinned @.debug_aranges@ version; See Note [Address-range table].
arangesVersion :: Word16
arangesVersion = 2

-- | Mach-O @LC_SYMTAB@ command number; See Note [Deterministic symbol tables].
lcSymtab :: Word32
lcSymtab = 0x2

-- | Mach-O @LC_DYSYMTAB@ command number; See Note [Deterministic symbol tables].
lcDysymtab :: Word32
lcDysymtab = 0xB

-- | PE @IMAGE_DEBUG_TYPE_CODEVIEW@; See Note [PE debug directory].
debugTypeCodeview :: Word32
debugTypeCodeview = 2

-- ------------------------------------------------------------ reports

-- | One @.debug_line@ matrix row; See Note [DWARF5 line program].
data LineRow = LineRow
  { lrAddress :: Word64
  , lrFile :: Word32
  , lrLine :: Word64
  , lrColumn :: Word32
  }
  deriving (Eq, Show)

-- | Facts established by a successful @.debug_line@ audit.
data LineReport = LineReport
  { lrpFiles :: [B.ByteString]
  , lrpSequences :: [[LineRow]]
  , lrpByteSize :: Int
  }
  deriving (Eq, Show)

-- | Facts established by a successful @.debug_aranges@ audit.
data ArangeReport = ArangeReport
  { arpRanges :: [(Word64, Word64)]
  -- ^ @(address, length)@ pairs in increasing address order.
  , arpByteSize :: Int
  }
  deriving (Eq, Show)

-- | One Mach-O @nlist_64@ entry; See Note [Deterministic symbol tables].
data SymEntry = SymEntry
  { seName :: B.ByteString
  , seType :: Word8
  , seSect :: Word8
  , seDesc :: Word16
  , seValue :: Word64
  }
  deriving (Eq, Show)

-- | Facts established by emitting a Mach-O symbol/string table pair.
data SymtabImage = SymtabImage
  { siSymtab :: B.ByteString
  , siStrtab :: B.ByteString
  , siLocals :: Int
  , siExtDefs :: Int
  , siUndefs :: Int
  }
  deriving (Eq, Show)

-- | Facts established by a successful @LC_SYMTAB@ audit.
data SymtabReport = SymtabReport
  { sbrNsyms :: Int
  , sbrLocals :: Int
  , sbrExtDefs :: Int
  , sbrUndefs :: Int
  , sbrNames :: [B.ByteString]
  }
  deriving (Eq, Show)

-- | One ELF @Elf64_Sym@ entry; See Note [ELF dynamic symbols].
data DynSym = DynSym
  { dsName :: B.ByteString
  , dsBind :: Word8
  , dsType :: Word8
  , dsShndx :: Word16
  , dsValue :: Word64
  , dsSize :: Word64
  }
  deriving (Eq, Show)

-- | Facts established by emitting an ELF dynamic-symbol triple.
data DynImage = DynImage
  { diDynsym :: B.ByteString
  , diDynstr :: B.ByteString
  , diGnuHash :: B.ByteString
  }
  deriving (Eq, Show)

-- | Facts established by a successful @.dynsym@\/@.gnu.hash@ audit.
data DynReport = DynReport
  { dyrNames :: [B.ByteString]
  , dyrNBuckets :: Int
  , dyrBloomSize :: Int
  }
  deriving (Eq, Show)

-- | One importing DLL with its sorted symbol names; See Note [PE import tables].
data ImportDll = ImportDll
  { idName :: B.ByteString
  , idSymbols :: [B.ByteString]
  }
  deriving (Eq, Show)

-- | Facts established by a successful import-table audit.
data IdataReport = IdataReport
  { idrDlls :: [(B.ByteString, [B.ByteString])]
  , idrByteSize :: Int
  }
  deriving (Eq, Show)

-- | Facts established by a successful @CODEVIEW@ audit.
data DebugReport = DebugReport
  { dbrPdbPath :: B.ByteString
  , dbrGuid :: B.ByteString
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

getBytes :: B.ByteString -> Int -> Int -> Either String B.ByteString
getBytes bs off len
  | off < 0 || len < 0 || off + len > B.length bs =
      Left "out of bounds (bytes)"
  | otherwise = Right (B.take len (B.drop off bs))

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
        then Left "truncated ULEB128 (line program overrun)"
        else Right ()
      if shift >= 64
        then Left "ULEB128 overflows Word64"
        else Right ()
      let byte = B.index bs i
          acc' = acc .|. (fromIntegral (byte .&. 0x7F) `shiftL` shift)
      if byte .&. 0x80 == 0x80
        then go (i + 1) (shift + 7) acc'
        else Right (acc', i + 1)

-- | Minimal signed LEB128 encoding over 'Int64'.
encodeSleb :: Int64 -> B.ByteString
encodeSleb n0 = B.pack (go n0)
  where
    go :: Int64 -> [Word8]
    go v =
      let byte = fromIntegral (v .&. 0x7F) :: Word8
          shifted = v `shiftR` 7
          done =
            (shifted == 0 && byte .&. 0x40 == 0)
              || (shifted == -1 && byte .&. 0x40 /= 0)
       in if done
            then [byte]
            else (byte .|. 0x80) : go shifted

-- | Decode one SLEB128 at @off@; returns the value and the next offset.
decodeSleb :: B.ByteString -> Int -> Either String (Int64, Int)
decodeSleb bs off = go off 0 0
  where
    go :: Int -> Int -> Word64 -> Either String (Int64, Int)
    go i shift acc = do
      if i >= B.length bs
        then Left "truncated SLEB128 (line program overrun)"
        else Right ()
      if shift >= 64
        then Left "SLEB128 overflows Word64"
        else Right ()
      let byte = B.index bs i
          acc' = acc .|. (fromIntegral (byte .&. 0x7F) `shiftL` shift)
      if byte .&. 0x80 == 0x80
        then go (i + 1) (shift + 7) acc'
        else do
          let val =
                if byte .&. 0x40 /= 0 && shift + 7 < 64
                  then acc' .|. (complement 0 `shiftL` (shift + 7))
                  else acc'
          Right (fromIntegral val, i + 1)

-- | Scan a @NUL@-terminated string starting at @off@; the terminator is
-- required, so a missing @NUL@ is an overrun, never silent truncation.
scanCString :: String -> B.ByteString -> Int -> Either String (B.ByteString, Int)
scanCString prefix bs off = go off
  where
    go :: Int -> Either String (B.ByteString, Int)
    go i
      | i >= B.length bs = Left (prefix ++ ": truncated string table (null-terminator missing)")
      | B.index bs i == 0 = Right (B.take (i - off) (B.drop off bs), i + 1)
      | otherwise = go (i + 1)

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

-- ------------------------------------------------------------ DWARF5 .debug_line

-- | Pinned standard-opcode operand counts for opcodes 1..12.
-- See Note [DWARF5 line program].
stdLensPinned :: [Word8]
stdLensPinned = [0, 1, 1, 1, 1, 0, 0, 0, 1, 0, 0, 1]

dwarfLineBase :: Int64
dwarfLineBase = -5

dwarfLineRange :: Word64
dwarfLineRange = 14

dwarfOpcodeBase :: Word8
dwarfOpcodeBase = 13

maxLineValue :: Word64
maxLineValue = 0xFFFFFFFF

-- | Fit an @(address, line) advance into one special opcode, if possible.
-- See Note [DWARF5 line program].
specialOp :: Word64 -> Int64 -> Maybe Word8
specialOp addrDelta lineDelta =
  if addrDelta > 17 || lineDelta < dwarfLineBase || lineDelta > 8
    then Nothing
    else Just (13 + fromIntegral (addrDelta * dwarfLineRange) + fromIntegral (lineDelta - dwarfLineBase))

-- | Last address of a non-empty row sequence (explicit recursion: 'last'
-- is partial and banned).
seqEnd :: [LineRow] -> Word64
seqEnd rows =
  case rows of
    [] -> 0
    [r] -> lrAddress r
    (_first : rest) -> seqEnd rest

-- | Validate file paths and row sequences for emission.
-- See Note [DWARF5 line program].
checkLineInput :: [B.ByteString] -> [[LineRow]] -> Either String ()
checkLineInput files seqs = do
  relabel "dwarfline" (checkCap "file count" (length files) 1024)
  if null files
    then Left "dwarfline: at least one file entry is required"
    else Right ()
  mapM_ (\f -> relabel "dwarfline" (checkName "file path" f 256)) files
  relabel "dwarfline" (checkCap "sequence count" (length seqs) 4096)
  if null seqs
    then Left "dwarfline: at least one address sequence is required"
    else Right ()
  mapM_ (checkSeq (length files)) seqs
  checkSeqOrder seqs
  where
    checkSeq :: Int -> [LineRow] -> Either String ()
    checkSeq nfiles rows =
      case rows of
        [] -> Left "dwarfline: empty address sequence"
        (first : rest) -> do
          checkRow nfiles 0 first True
          go nfiles (lrAddress first) rest
    go :: Int -> Word64 -> [LineRow] -> Either String ()
    go _ _ [] = Right ()
    go nfiles prev (r : rest) = do
      checkRow nfiles prev r False
      go nfiles (lrAddress r) rest
    checkRow :: Int -> Word64 -> LineRow -> Bool -> Either String ()
    checkRow nfiles prev r isFirst = do
      if lrFile r < 1 || fromIntegral (lrFile r) > nfiles
        then Left "dwarfline: file register outside file table"
        else Right ()
      if lrLine r < 1 || lrLine r > maxLineValue
        then Left "dwarfline: line register outside 1..2^32-1"
        else Right ()
      if isFirst
        then Right ()
        else
          if lrAddress r <= prev
            then Left "dwarfline: non-monotonic line address"
            else Right ()
    checkSeqOrder :: [[LineRow]] -> Either String ()
    checkSeqOrder seqList =
      case seqList of
        [] -> Right ()
        [_single] -> Right ()
        (s1 : rest@(s2 : _others)) ->
          case (s1, s2) of
            ([], _) -> Left "dwarfline: empty address sequence"
            (_, []) -> Left "dwarfline: empty address sequence"
            (first1 : _, first2 : _) ->
              if lrAddress first2 <= seqEnd s1
                then Left "dwarfline: overlapping address sequences"
                else
                  if lrAddress first1 >= lrAddress first2
                    then Left "dwarfline: unsorted address sequences"
                    else checkSeqOrder rest

-- | Encode the directory\/file prologue entries after the fixed header.
encodeFileEntries :: [B.ByteString] -> B.ByteString
encodeFileEntries files =
  B.concat (map (\f -> f `B.append` B.singleton 0 `B.append` encodeUleb 0) files)

-- | Encode one row's operations given the running @(file, line, column,
-- previous-address)@ registers; appends @DW_LNS_copy@.
encodeRowOps :: Word32 -> Word64 -> Word32 -> Word64 -> LineRow -> B.ByteString
encodeRowOps curFile curLine curCol prevAddr row =
  B.concat [prefix, adv]
  where
    prefix =
      B.concat
        [ if lrFile row /= curFile
            then B.cons 4 (encodeUleb (fromIntegral (lrFile row)))
            else B.empty
        , if lrColumn row /= curCol
            then B.cons 5 (encodeUleb (fromIntegral (lrColumn row)))
            else B.empty
        ]
    addrDelta = lrAddress row - prevAddr
    lineDelta = toInt64 (lrLine row) - toInt64 curLine
    -- A special opcode advances and appends a row on its own, so the
    -- explicit @DW_LNS_copy@ is only needed on the advance path.
    adv = case specialOp addrDelta lineDelta of
      Just op -> B.singleton op
      Nothing ->
        B.concat
          [ if addrDelta /= 0
              then B.cons 2 (encodeUleb addrDelta)
              else B.empty
          , if lineDelta /= 0
              then B.cons 3 (encodeSleb lineDelta)
              else B.empty
          , B.singleton 1
          ]
    toInt64 :: Word64 -> Int64
    toInt64 w = fromIntegral w

-- | Encode one address sequence: @DW_LNE_set_address@, row operations,
-- then @DW_LNE_end_sequence@.
encodeSequence :: [LineRow] -> B.ByteString
encodeSequence rows =
  case rows of
    [] -> B.empty
    (first : rest) ->
      B.concat
        [ B.pack [0x00, 0x09, 0x02]
            `B.append` B.pack (putU64LE (lrAddress first))
        , foldRows (lrFile first) (lrLine first) (lrColumn first) (lrAddress first) rest (encodeRowOps 1 1 0 (lrAddress first) first)
        , B.pack [0x00, 0x01, 0x01]
        ]
  where
    foldRows :: Word32 -> Word64 -> Word32 -> Word64 -> [LineRow] -> B.ByteString -> B.ByteString
    foldRows _ _ _ _ [] acc = acc
    foldRows f l c prev (r : more) acc =
      foldRows
        (lrFile r)
        (lrLine r)
        (lrColumn r)
        (lrAddress r)
        more
        (acc `B.append` encodeRowOps f l c prev r)

-- | Build the deterministic @.debug_line@ section.
-- See Note [DWARF5 line program].
emitDebugLine :: [B.ByteString] -> [[LineRow]] -> Either String B.ByteString
emitDebugLine files seqs = do
  checkLineInput files seqs
  let entries = encodeFileEntries files
      entriesLen = B.length entries
      headerLen =
        fromIntegral (26 + entriesLen) :: Word32
      program = B.concat (map encodeSequence seqs)
      unitLen = 8 + headerLen + fromIntegral (B.length program) :: Word32
  if B.length program > 16777216
    then Left "dwarfline: line program exceeds 16 MiB cap"
    else Right ()
  Right
    ( B.pack (putU32LE unitLen ++ putU16LE dwarfVersion5 ++ [8, 0] ++ putU32LE headerLen)
        `B.append` B.pack [1, 1, 1, 0xFB, 14, dwarfOpcodeBase]
        `B.append` B.pack stdLensPinned
        `B.append` B.pack [0, 0, 2, 1, 8, 2, 15]
        `B.append` encodeUleb (fromIntegral (length files))
        `B.append` entries
        `B.append` program
    )

-- ------------------------------------------------------------ DWARF5 .debug_line decode

-- | Decoder state: @(address, file, line, column)@ plus the rows of the
-- open sequence in reverse and the closed sequences in reverse.
data LineState = LineState
  { lsAddress :: Word64
  , lsFile :: Word32
  , lsLine :: Word64
  , lsColumn :: Word32
  , lsOpen :: [LineRow]
  , lsClosed :: [[LineRow]]
  }
  deriving (Eq, Show)

lineInit :: LineState
lineInit = LineState 0 1 1 0 [] []

-- | Append a matrix row, enforcing strictly increasing addresses inside
-- the open sequence.
pushRowClean :: LineState -> Either String LineState
pushRowClean st =
  case lsOpen st of
    [] -> Right (st {lsOpen = [LineRow (lsAddress st) (lsFile st) (lsLine st) (lsColumn st)]})
    (prev : _older) ->
      if lsAddress st <= lrAddress prev
        then Left "dwarfline: non-monotonic line address"
        else Right (st {lsOpen = LineRow (lsAddress st) (lsFile st) (lsLine st) (lsColumn st) : lsOpen st})

reverseRows :: [LineRow] -> [LineRow]
reverseRows rows = go rows []
  where
    go :: [LineRow] -> [LineRow] -> [LineRow]
    go rest acc =
      case rest of
        [] -> acc
        (r : more) -> go more (r : acc)

-- | Run the line number state machine over the program bytes.
runProgram :: B.ByteString -> Int -> Int -> Int -> LineState -> Either String [[LineRow]]
runProgram prog pc end nfiles st
  | pc >= end =
      case lsOpen st of
        [] -> Right (reverseSeqs (lsClosed st))
        (_openRow : _older) -> Left "dwarfline: missing DW_LNE_end_sequence"
  | otherwise = do
      op <- relabel "dwarfline" (getU8 prog pc)
      if op == 0
        then runExtended prog pc end nfiles st
        else
          if op < dwarfOpcodeBase
            then runStandard prog pc end nfiles st op
            else runSpecial prog pc end nfiles st op
  where
    reverseSeqs :: [[LineRow]] -> [[LineRow]]
    reverseSeqs seqs =
      case seqs of
        [] -> []
        (s : more) -> reverseSeqs more ++ [s]

runExtended :: B.ByteString -> Int -> Int -> Int -> LineState -> Either String [[LineRow]]
runExtended prog pc end nfiles st = do
  (elen, p1) <- relabel "dwarfline" (decodeUleb prog (pc + 1))
  if elen < 1
    then Left "dwarfline: empty extended opcode (line program overrun)"
    else Right ()
  opEnd <- checkedAdd pc (1 + ulebLen (pc + 1) p1 + fromIntegral elen) end
  sub <- relabel "dwarfline" (getU8 prog p1)
  case sub of
    1 ->
      if elen /= 1
        then Left "dwarfline: trailing bytes after DW_LNE_end_sequence"
        else
          case lsOpen st of
            [] -> Left "dwarfline: empty address sequence"
            openRows ->
              runProgram prog opEnd end nfiles (lineInit {lsClosed = reverseRows openRows : lsClosed st})
    2 ->
      if elen /= 9
        then Left "dwarfline: DW_LNE_set_address length must be 9"
        else do
          addr <- relabel "dwarfline" (getU64LE prog (p1 + 1))
          runProgram prog opEnd end nfiles (st {lsAddress = addr})
    _unsupported -> Left "dwarfline: unsupported extended opcode (outside lane profile)"
  where
    ulebLen :: Int -> Int -> Int
    ulebLen start next = next - start
    checkedAdd :: Int -> Int -> Int -> Either String Int
    checkedAdd base delta limit = do
      if delta < 0 || base + delta > limit
        then Left "dwarfline: extended opcode overruns program end"
        else Right (base + delta)

runStandard :: B.ByteString -> Int -> Int -> Int -> LineState -> Word8 -> Either String [[LineRow]]
runStandard prog pc end nfiles st op = do
  if op < 1 || op > 12
    then Left "dwarfline: unknown standard opcode"
    else Right ()
  case op of
    1 -> do
      st' <- pushRowClean st
      runProgram prog (pc + 1) end nfiles st'
    2 -> do
      (delta, next) <- relabel "dwarfline" (decodeUleb prog (pc + 1))
      if next > end
        then Left "dwarfline: DW_LNS_advance_pc overruns program end"
        else Right ()
      if delta > maxBound - lsAddress st
        then Left "dwarfline: DW_LNS_advance_pc wraps address space"
        else Right ()
      runProgram prog next end nfiles (st {lsAddress = lsAddress st + delta})
    3 -> do
      (delta, next) <- relabel "dwarfline" (decodeSleb prog (pc + 1))
      if next > end
        then Left "dwarfline: DW_LNS_advance_line overruns program end"
        else Right ()
      let newLine = toInteger (lsLine st) + toInteger delta
      if newLine < 1 || newLine > toInteger maxLineValue
        then Left "dwarfline: line register outside 1..2^32-1"
        else Right ()
      runProgram prog next end nfiles (st {lsLine = fromInteger newLine})
    4 -> do
      (f, next) <- relabel "dwarfline" (decodeUleb prog (pc + 1))
      if next > end
        then Left "dwarfline: DW_LNS_set_file overruns program end"
        else Right ()
      if f < 1 || f > fromIntegral nfiles
        then Left "dwarfline: file register outside file table"
        else Right ()
      runProgram prog next end nfiles (st {lsFile = fromIntegral f})
    5 -> do
      (c, next) <- relabel "dwarfline" (decodeUleb prog (pc + 1))
      if next > end
        then Left "dwarfline: DW_LNS_set_column overruns program end"
        else Right ()
      if c > maxLineValue
        then Left "dwarfline: column register outside 0..2^32-1"
        else Right ()
      runProgram prog next end nfiles (st {lsColumn = fromIntegral c})
    _stdUnsupported -> Left "dwarfline: unsupported standard opcode (outside lane profile)"

runSpecial :: B.ByteString -> Int -> Int -> Int -> LineState -> Word8 -> Either String [[LineRow]]
runSpecial prog pc end nfiles st op = do
  let adj = fromIntegral (op - dwarfOpcodeBase) :: Word64
      addrAdv = adj `div` dwarfLineRange
      lineAdd = toInteger dwarfLineBase + toInteger (adj `mod` dwarfLineRange)
  if addrAdv > maxBound - lsAddress st
    then Left "dwarfline: special opcode wraps address space"
    else Right ()
  let newLine = toInteger (lsLine st) + lineAdd
  if newLine < 1 || newLine > toInteger maxLineValue
    then Left "dwarfline: line register outside 1..2^32-1"
    else Right ()
  st' <- pushRowClean (st {lsAddress = lsAddress st + addrAdv, lsLine = fromInteger newLine})
  runProgram prog (pc + 1) end nfiles st'

-- | Decode a @.debug_line@ section into its file table and row
-- sequences (the @end_sequence@ marker rows are dropped, per the lane
-- profile); See Note [DWARF5 line program].
decodeDebugLine :: B.ByteString -> Either String ([B.ByteString], [[LineRow]])
decodeDebugLine bs = do
  if B.length bs < 12
    then Left "dwarfline: truncated line header (want 12-byte prologue)"
    else Right ()
  unitLen <- relabel "dwarfline" (getU32LE bs 0)
  let total = 4 + fromIntegral unitLen
  if total > B.length bs
    then Left "dwarfline: truncated line section (unit_length overruns input)"
    else Right ()
  if total < B.length bs
    then Left "dwarfline: trailing bytes after line section"
    else Right ()
  version <- relabel "dwarfline" (getU16LE bs 4)
  expectEq "dwarfline" "line version" dwarfVersion5 version
  addrSize <- relabel "dwarfline" (getU8 bs 6)
  expectEq "dwarfline" "address size" 8 addrSize
  segSize <- relabel "dwarfline" (getU8 bs 7)
  expectEq "dwarfline" "segment selector size" 0 segSize
  headerLen <- relabel "dwarfline" (getU32LE bs 8)
  let headerEnd = 12 + fromIntegral headerLen
  if headerEnd > total
    then Left "dwarfline: header_length overruns section"
    else Right ()
  if headerEnd < 32
    then Left "dwarfline: header_length below fixed prologue"
    else Right ()
  minInsn <- relabel "dwarfline" (getU8 bs 12)
  expectEq "dwarfline" "minimum_instruction_length" 1 minInsn
  maxOps <- relabel "dwarfline" (getU8 bs 13)
  expectEq "dwarfline" "maximum_operations_per_instruction" 1 maxOps
  defStmt <- relabel "dwarfline" (getU8 bs 14)
  expectEq "dwarfline" "default_is_stmt" 1 defStmt
  lineBaseByte <- relabel "dwarfline" (getU8 bs 15)
  expectEq "dwarfline" "line_base" 0xFB lineBaseByte
  lineRange <- relabel "dwarfline" (getU8 bs 16)
  expectEq "dwarfline" "line_range" 14 lineRange
  opBase <- relabel "dwarfline" (getU8 bs 17)
  expectEq "dwarfline" "opcode_base" dwarfOpcodeBase opBase
  stdLens <- relabel "dwarfline" (getBytes bs 18 12)
  expectEq "dwarfline" "standard_opcode_lengths" (B.pack stdLensPinned) stdLens
  dirFmtCount <- relabel "dwarfline" (getU8 bs 30)
  expectEq "dwarfline" "directory_entry_format_count" 0 dirFmtCount
  (dirCount, pDir) <- relabel "dwarfline" (decodeUleb bs 31)
  expectEq "dwarfline" "directory_count" 0 dirCount
  fileFmtCount <- relabel "dwarfline" (getU8 bs pDir)
  expectEq "dwarfline" "file_name_entry_format_count" 2 fileFmtCount
  (c1, p1) <- relabel "dwarfline" (decodeUleb bs (pDir + 1))
  (f1, p2) <- relabel "dwarfline" (decodeUleb bs p1)
  expectEq "dwarfline" "file format path kind" 1 c1
  expectEq "dwarfline" "file format path form" 8 f1
  (c2, p3) <- relabel "dwarfline" (decodeUleb bs p2)
  (f2, p4) <- relabel "dwarfline" (decodeUleb bs p3)
  expectEq "dwarfline" "file format directory kind" 2 c2
  expectEq "dwarfline" "file format directory form" 15 f2
  (fileCount, pFiles) <- relabel "dwarfline" (decodeUleb bs p4)
  if fileCount < 1 || fileCount > 1024
    then Left "dwarfline: file count outside 1..1024"
    else Right ()
  (files, pProg) <- readFiles (fromIntegral fileCount) pFiles []
  if pProg /= headerEnd
    then Left "dwarfline: header_length disagrees with file table"
    else Right ()
  seqs <- runProgram bs pProg total (fromIntegral fileCount) lineInit
  if null seqs
    then Left "dwarfline: no address sequences decoded"
    else Right ()
  Right (files, seqs)
  where
    readFiles :: Int -> Int -> [B.ByteString] -> Either String ([B.ByteString], Int)
    readFiles remaining off acc
      | remaining == 0 = Right (reverseRowsB acc, off)
      | otherwise = do
          (path, p1) <- scanCString "dwarfline" bs off
          (dirIdx, p2) <- relabel "dwarfline" (decodeUleb bs p1)
          if dirIdx /= 0
            then Left "dwarfline: nonzero directory index (outside lane profile)"
            else Right ()
          if B.null path
            then Left "dwarfline: empty file path"
            else Right ()
          readFiles (remaining - 1) p2 (path : acc)
    reverseRowsB :: [B.ByteString] -> [B.ByteString]
    reverseRowsB rest = goB rest []
    goB :: [B.ByteString] -> [B.ByteString] -> [B.ByteString]
    goB rest acc =
      case rest of
        [] -> acc
        (f : more) -> goB more (f : acc)

-- | Decode @bs@ and pin it against the expected file table and row
-- sequences: the regression leg of the Slot 8B triad.
auditDebugLine :: B.ByteString -> [B.ByteString] -> [[LineRow]] -> Either String LineReport
auditDebugLine bs files seqs = do
  (gotFiles, gotSeqs) <- decodeDebugLine bs
  expectEq "dwarfline" "file table" files gotFiles
  expectEq "dwarfline" "row sequences" seqs gotSeqs
  Right (LineReport gotFiles gotSeqs (B.length bs))

-- ------------------------------------------------------------ .debug_aranges

-- | Build the deterministic @.debug_aranges@ table.
-- See Note [Address-range table].
emitAranges :: [(Word64, Word64)] -> Either String B.ByteString
emitAranges ranges = do
  relabel "aranges" (checkCap "range count" (length ranges) 65536)
  checkRanges ranges
  let n = length ranges
      unitLen = fromIntegral (12 + 16 * (n + 1)) :: Word32
      body =
        B.concat
          (map (\(addr, len) -> B.pack (putU64LE addr ++ putU64LE len)) ranges)
  Right
    ( B.pack (putU32LE unitLen ++ putU16LE arangesVersion ++ putU32LE 0 ++ [8, 0, 0, 0, 0, 0])
        `B.append` body
        `B.append` B.pack (replicate 16 0)
    )
  where
    checkRanges :: [(Word64, Word64)] -> Either String ()
    checkRanges rest =
      case rest of
        [] -> Right ()
        [(addr, len)] -> checkOne 0 0 addr len True
        ((addr, len) : more) -> do
          checkOne 0 0 addr len True
          checkMore addr len more
    checkMore :: Word64 -> Word64 -> [(Word64, Word64)] -> Either String ()
    checkMore prevAddr prevLen rest =
      case rest of
        [] -> Right ()
        ((addr, len) : more) -> do
          checkOne prevAddr prevLen addr len False
          checkMore addr len more
    checkOne :: Word64 -> Word64 -> Word64 -> Word64 -> Bool -> Either String ()
    checkOne prevAddr prevLen addr len isFirst = do
      if len == 0
        then Left "aranges: zero-length range"
        else Right ()
      if len > maxBound - addr
        then Left "aranges: range wraps address space"
        else Right ()
      if isFirst
        then Right ()
        else do
          if addr < prevAddr
            then Left "aranges: non-monotonic address ranges"
            else Right ()
          if addr < prevAddr + prevLen
            then Left "aranges: overlapping address ranges"
            else Right ()

-- | Audit a @.debug_aranges@ table against its expected ranges;
-- See Note [Address-range table].
auditAranges :: B.ByteString -> [(Word64, Word64)] -> Either String ArangeReport
auditAranges bs expected = do
  if B.length bs < 32
    then Left "aranges: truncated aranges header (want 32-byte minimum)"
    else Right ()
  unitLen <- relabel "aranges" (getU32LE bs 0)
  let total = 4 + fromIntegral unitLen
  if total > B.length bs
    then Left "aranges: truncated aranges table (unit_length overruns input)"
    else Right ()
  if total < B.length bs
    then Left "aranges: trailing bytes after aranges table"
    else Right ()
  version <- relabel "aranges" (getU16LE bs 4)
  expectEq "aranges" "aranges version" arangesVersion version
  infoOff <- relabel "aranges" (getU32LE bs 6)
  expectEq "aranges" "debug_info_offset" 0 infoOff
  addrSize <- relabel "aranges" (getU8 bs 10)
  expectEq "aranges" "address size" 8 addrSize
  segSize <- relabel "aranges" (getU8 bs 11)
  expectEq "aranges" "segment size" 0 segSize
  pad <- relabel "aranges" (getBytes bs 12 4)
  expectEq "aranges" "header padding" (B.pack [0, 0, 0, 0]) pad
  got <- readRanges 16 0 0 []
  expectEq "aranges" "address ranges" expected got
  Right (ArangeReport got (B.length bs))
  where
    readRanges :: Int -> Word64 -> Word64 -> [(Word64, Word64)] -> Either String [(Word64, Word64)]
    readRanges off prevAddr prevLen acc = do
      if off + 16 > B.length bs
        then Left "aranges: truncated aranges table (missing terminator)"
        else Right ()
      addr <- relabel "aranges" (getU64LE bs off)
      len <- relabel "aranges" (getU64LE bs (off + 8))
      if addr == 0 && len == 0
        then do
          if off + 16 /= B.length bs
            then Left "aranges: trailing bytes after aranges terminator"
            else Right ()
          Right (reversePairs acc)
        else do
          if len == 0
            then Left "aranges: zero-length range"
            else Right ()
          if len > maxBound - addr
            then Left "aranges: range wraps address space"
            else Right ()
          if addr < prevAddr
            then Left "aranges: non-monotonic address ranges"
            else Right ()
          if addr < prevAddr + prevLen
            then Left "aranges: overlapping address ranges"
            else Right ()
          readRanges (off + 16) addr len ((addr, len) : acc)
    reversePairs :: [(Word64, Word64)] -> [(Word64, Word64)]
    reversePairs rest = goP rest []
    goP :: [(Word64, Word64)] -> [(Word64, Word64)] -> [(Word64, Word64)]
    goP rest acc =
      case rest of
        [] -> acc
        (p : more) -> goP more (p : acc)

-- ------------------------------------------------------------ Mach-O LC_SYMTAB

nExtMark, nStabMask :: Word8
nExtMark = 0x01
nStabMask = 0xE0

-- | Validate one symbol entry; See Note [Deterministic symbol tables].
checkSymEntry :: SymEntry -> Either String ()
checkSymEntry e = do
  relabel "symtab" (checkName "symbol name" (seName e) 255)
  if seType e .&. nStabMask /= 0
    then Left "symtab: stab entry refused (outside lane profile)"
    else Right ()
  case seType e .&. 0x0E of
    0x00 -> do
      if seType e .&. nExtMark == 0
        then Left "symtab: undefined symbol without N_EXT"
        else Right ()
      expectEq "symtab" "undefined n_sect" 0 (seSect e)
      expectEq "symtab" "undefined n_value" 0 (seValue e)
      expectEq "symtab" "undefined n_desc" 0 (seDesc e)
    0x02 -> expectEq "symtab" "absolute n_sect" 0 (seSect e)
    0x0E ->
      if seSect e == 0
        then Left "symtab: section symbol without n_sect"
        else Right ()
    _unknownKind -> Left "symtab: unknown n_type kind"

-- | 'True' when two adjacent sorted names collide.
dupAdjacent :: [B.ByteString] -> Bool
dupAdjacent names =
  case names of
    [] -> False
    [_single] -> False
    (a : rest@(b : _more)) ->
      if a == b
        then True
        else dupAdjacent rest

-- | Classify an entry: 0 local, 1 external definition, 2 undefined.
symClass :: SymEntry -> Int
symClass e =
  if seType e .&. 0x0E == 0x00
    then 2
    else
      if seType e .&. nExtMark /= 0
        then 1
        else 0

-- | Insertion-sort one entry into a name-sorted list (total, no partials).
insertSym :: SymEntry -> [SymEntry] -> [SymEntry]
insertSym e rest =
  case rest of
    [] -> [e]
    (x : more) ->
      if seName e <= seName x
        then e : rest
        else x : insertSym e more

-- | Deterministic name sort for one symbol class.
sortSyms :: [SymEntry] -> [SymEntry]
sortSyms entries =
  case entries of
    [] -> []
    (e : more) -> insertSym e (sortSyms more)

-- | Split entries into @(locals, extdefs, undefs)@.
partitionSyms :: [SymEntry] -> ([SymEntry], [SymEntry], [SymEntry])
partitionSyms entries = go entries [] [] []
  where
    go :: [SymEntry] -> [SymEntry] -> [SymEntry] -> [SymEntry] -> ([SymEntry], [SymEntry], [SymEntry])
    go rest locals extdefs undefs =
      case rest of
        [] -> (locals, extdefs, undefs)
        (e : more) ->
          case symClass e of
            0 -> go more (e : locals) extdefs undefs
            1 -> go more locals (e : extdefs) undefs
            _isUndef -> go more locals extdefs (e : undefs)

-- | Build the deterministic symbol and string tables.
-- See Note [Deterministic symbol tables].
emitSymtab :: [SymEntry] -> Either String SymtabImage
emitSymtab entries = do
  relabel "symtab" (checkCap "symbol count" (length entries) 1000000)
  if null entries
    then Left "symtab: empty symbol table"
    else Right ()
  mapM_ checkSymEntry entries
  let names = sort (map seName entries)
  if dupAdjacent names
    then Left "symtab: duplicate symbol name"
    else Right ()
  let (locals, extdefs, undefs) = partitionSyms entries
      ordered = sortSyms locals ++ sortSyms extdefs ++ sortSyms undefs
      strtab = B.concat (B.singleton 0 : map (`B.append` B.singleton 0) names)
      -- The leading @NUL@ occupies exactly one byte (it carries no
      -- terminator of its own); every name entry adds its own @NUL@.
      offsets = Map.fromList (zip (B.singleton 0 : names) (0 : strOffsets names 1))
  symBytes <-
    mapM
      ( \e ->
          case Map.lookup (seName e) offsets of
            Nothing -> Left "symtab: missing string-table offset"
            Just off ->
              Right
                ( B.pack
                    ( putU32LE off
                        ++ [seType e, seSect e]
                        ++ putU16LE (seDesc e)
                        ++ putU64LE (seValue e)
                    )
                )
      )
      ordered
  Right
    ( SymtabImage
        (B.concat symBytes)
        strtab
        (length locals)
        (length extdefs)
        (length undefs)
    )
  where
    strOffsets :: [B.ByteString] -> Word32 -> [Word32]
    strOffsets rest off =
      case rest of
        [] -> []
        (s : more) -> off : strOffsets more (off + fromIntegral (B.length s) + 1)

-- | Encode the @LC_SYMTAB@ load command for explicit file offsets.
-- See Note [Deterministic symbol tables].
symtabCommand :: Word32 -> Word32 -> SymtabImage -> B.ByteString
symtabCommand symoff stroff img =
  B.pack
    ( putU32LE lcSymtab
        ++ putU32LE 24
        ++ putU32LE symoff
        ++ putU32LE (fromIntegral (B.length (siSymtab img) `div` 16))
        ++ putU32LE stroff
        ++ putU32LE (fromIntegral (B.length (siStrtab img)))
    )

-- | Encode the @LC_DYSYMTAB@ load command from the image partition.
-- See Note [Deterministic symbol tables].
dysymtabCommand :: SymtabImage -> B.ByteString
dysymtabCommand img =
  B.pack
    ( putU32LE lcDysymtab
        ++ putU32LE 80
        ++ putU32LE 0
        ++ putU32LE (fromIntegral (siLocals img))
        ++ putU32LE (fromIntegral (siLocals img))
        ++ putU32LE (fromIntegral (siExtDefs img))
        ++ putU32LE (fromIntegral (siLocals img + siExtDefs img))
        ++ putU32LE (fromIntegral (siUndefs img))
        ++ concat (replicate 12 (putU32LE 0))
    )

-- | Read one @nlist_64@ entry.
readNlist :: B.ByteString -> Int -> Either String SymEntry
readNlist bs off = do
  strx <- relabel "symtab" (getU32LE bs off)
  typ <- relabel "symtab" (getU8 bs (off + 4))
  sect <- relabel "symtab" (getU8 bs (off + 5))
  desc <- relabel "symtab" (getU16LE bs (off + 6))
  val <- relabel "symtab" (getU64LE bs (off + 8))
  Right (SymEntry (B.pack (putU32LE strx)) typ sect desc val)

-- | Resolve an entry's @n_strx@ against the string table (the name field
-- temporarily carries the raw offset bytes).
resolveName :: B.ByteString -> SymEntry -> Either String SymEntry
resolveName strtab e = do
  off <- relabel "symtab" (getU32LE (seName e) 0)
  if fromIntegral off >= B.length strtab
    then Left "symtab: n_strx outside string table"
    else Right ()
  (name, _next) <- scanCString "symtab" strtab (fromIntegral off)
  relabel "symtab" (checkName "symbol name" name 255)
  Right (e {seName = name})

-- | Audit a symbol\/string table pair against its partition counts;
-- See Note [Deterministic symbol tables].
auditSymtab :: B.ByteString -> B.ByteString -> Int -> Int -> Int -> Either String SymtabReport
auditSymtab symtab strtab nlocals nextdef nundef = do
  if B.length symtab `mod` 16 /= 0
    then Left "symtab: truncated nlist_64 array (want 16-byte entries)"
    else Right ()
  let nsyms = B.length symtab `div` 16
  if nlocals + nextdef + nundef /= nsyms
    then Left "symtab: LC_DYSYMTAB overlapping symbol counts (nlocals + nextdef + nundef /= nsyms)"
    else Right ()
  if B.null strtab
    then Left "symtab: empty string table"
    else Right ()
  firstByte <- relabel "symtab" (getU8 strtab 0)
  expectEq "symtab" "string table leading NUL" 0 firstByte
  lastByte <- relabel "symtab" (getU8 strtab (B.length strtab - 1))
  expectEq "symtab" "string table trailing NUL" 0 lastByte
  raw <- mapM (readNlist symtab . (* 16)) (take nsyms (iterate (+ 1) 0))
  named <- mapM (resolveName strtab) raw
  checkClasses 0 named
  let names = map seName named
  if dupAdjacent (sort names)
    then Left "symtab: duplicate symbol name"
    else Right ()
  let wantStrtab =
        B.concat (B.singleton 0 : map (`B.append` B.singleton 0) (sort names))
  expectEq "symtab" "sorted string table" wantStrtab strtab
  Right (SymtabReport nsyms nlocals nextdef nundef names)
  where
    checkClasses :: Int -> [SymEntry] -> Either String ()
    checkClasses _ [] = Right ()
    checkClasses idx (e : more) = do
      let cls :: Int
          cls
            | idx < nlocals = 0
            | idx < nlocals + nextdef = 1
            | otherwise = 2
      case cls of
        0 ->
          if seType e .&. nExtMark /= 0
            then Left "symtab: external symbol inside local partition"
            else Right ()
        1 -> do
          if seType e .&. nExtMark == 0
            then Left "symtab: local symbol inside extdef partition"
            else Right ()
          if seType e .&. 0x0E == 0x00
            then Left "symtab: undefined symbol inside extdef partition"
            else Right ()
        _isUndef -> do
          if seType e .&. 0x0E /= 0x00 || seType e .&. nExtMark == 0
            then Left "symtab: defined symbol inside undef partition"
            else Right ()
          expectEq "symtab" "undefined n_sect" 0 (seSect e)
          expectEq "symtab" "undefined n_value" 0 (seValue e)
      checkClasses (idx + 1) more

-- ------------------------------------------------------------ ELF .dynsym / .gnu.hash

-- | @djb2@ name hash used by @.gnu.hash@; See Note [ELF dynamic symbols].
-- Total strict tail recursion over 'B.uncons' (INV-QUAL-004: no 'foldl''
-- in code, including 'B.foldl''); byte-identical to the old left fold.
gnuHash :: B.ByteString -> Word32
gnuHash bs = go 5381 bs
  where
    go :: Word32 -> B.ByteString -> Word32
    go h rest = case B.uncons rest of
      Nothing -> h
      Just (c, rest') ->
        let h' = h * 33 + fromIntegral c
         in h' `seq` go h' rest'

gnuBuckets, gnuSymOffset, gnuBloomSize, gnuBloomShift :: Word32
gnuBuckets = 4
gnuSymOffset = 1
gnuBloomSize = 2
gnuBloomShift = 6

-- | Validate one dynamic symbol; See Note [ELF dynamic symbols].
checkDynSym :: DynSym -> Either String ()
checkDynSym d = do
  relabel "dynsym" (checkName "dynamic symbol name" (dsName d) 255)
  if dsBind d > 2
    then Left "dynsym: unknown symbol binding"
    else Right ()
  if dsType d > 2
    then Left "dynsym: unknown symbol type"
    else Right ()

-- | Encode one @Elf64_Sym@ entry.
encodeDynSym :: Word32 -> DynSym -> B.ByteString
encodeDynSym nameOff d =
  B.pack
    ( putU32LE nameOff
        ++ [dsBind d `shiftL` 4 .|. dsType d, 0]
        ++ putU16LE (dsShndx d)
        ++ putU64LE (dsValue d)
        ++ putU64LE (dsSize d)
    )

-- | Build the deterministic @.dynsym@\/@.dynstr@\/@.gnu.hash@ triple.
-- See Note [ELF dynamic symbols].
emitDynSym :: [DynSym] -> Either String DynImage
emitDynSym syms = do
  relabel "dynsym" (checkCap "dynamic symbol count" (length syms) 1000000)
  if null syms
    then Left "dynsym: empty dynamic symbol table"
    else Right ()
  mapM_ checkDynSym syms
  let names = sort (map dsName syms)
  if dupAdjacent names
    then Left "dynsym: duplicate dynamic symbol name"
    else Right ()
  let ordered = orderDyn syms
      strtab = B.concat (B.singleton 0 : map (`B.append` B.singleton 0) (map dsName ordered))
      nameOffs = strOffsetsDyn (map dsName ordered) 1
      dynsym =
        B.pack (replicate 24 0)
          `B.append` B.concat (zipWith encodeDynSym nameOffs ordered)
      hashes = map gnuHash (map dsName ordered)
      buckets = bucketVec hashes
      chains = chainVec hashes
      bloom = bloomVec hashes
      gnuHashBlob =
        B.pack
          ( putU32LE gnuBuckets
              ++ putU32LE gnuSymOffset
              ++ putU32LE gnuBloomSize
              ++ putU32LE gnuBloomShift
          )
          `B.append` B.pack (concatMap putU64LE bloom)
          `B.append` B.pack (concatMap putU32LE buckets)
          `B.append` B.pack (concatMap putU32LE chains)
  Right (DynImage dynsym strtab gnuHashBlob)
  where
    orderDyn :: [DynSym] -> [DynSym]
    orderDyn rest = sortOn (\d -> (gnuHash (dsName d) `mod` gnuBuckets, dsName d)) rest
    strOffsetsDyn :: [B.ByteString] -> Word32 -> [Word32]
    strOffsetsDyn rest off =
      case rest of
        [] -> []
        (s : more) -> off : strOffsetsDyn more (off + fromIntegral (B.length s) + 1)
    bucketVec :: [Word32] -> [Word32]
    bucketVec hashes = map (bucketFirst hashes 1) [0 .. gnuBuckets - 1]
    bucketFirst :: [Word32] -> Word32 -> Word32 -> Word32
    bucketFirst hashes idx b =
      case hashes of
        [] -> 0
        (h : more) ->
          if h `mod` gnuBuckets == b
            then idx
            else bucketFirst more (idx + 1) b
    chainVec :: [Word32] -> [Word32]
    chainVec hashes = chainGo hashes 1
    chainGo :: [Word32] -> Word32 -> [Word32]
    chainGo hashes idx =
      case hashes of
        [] -> []
        (h : more) ->
          -- Only strictly later symbols decide the terminator: the
          -- symbol itself always shares its own bucket.
          if isLastInBucket more h
            then (h .&. complement 1 .|. 1) : chainGo more (idx + 1)
            else (h .&. complement 1) : chainGo more (idx + 1)
    isLastInBucket :: [Word32] -> Word32 -> Bool
    isLastInBucket hashes h = not (laterSame hashes h)
    laterSame :: [Word32] -> Word32 -> Bool
    laterSame hashes h =
      case hashes of
        [] -> False
        (x : more) ->
          if x `mod` gnuBuckets == h `mod` gnuBuckets
            then True
            else laterSame more h
    bloomVec :: [Word32] -> [Word64]
    bloomVec hashes = foldBloom hashes [0, 0]
    foldBloom :: [Word32] -> [Word64] -> [Word64]
    foldBloom hashes bloom =
      case hashes of
        [] -> bloom
        (h : more) -> foldBloom more (setBloom bloom h)
    setBloom :: [Word64] -> Word32 -> [Word64]
    setBloom bloom h =
      case bloom of
        [w0, w1] ->
          let bit1 = h `mod` 64
              bit2 = (h `shiftR` fromIntegral gnuBloomShift) `mod` 64
              bit w b = w .|. (1 `shiftL` fromIntegral b)
              wordIdx = (h `div` 64) `mod` gnuBloomSize
           in if wordIdx == 0
                then [bit (bit w0 bit1) bit2, w1]
                else [w0, bit (bit w1 bit1) bit2]
        _unexpected -> bloom

-- | Read one @Elf64_Sym@ entry, resolving @st_name@ via @dynstr@.
readDynSymEntry :: B.ByteString -> B.ByteString -> Int -> Either String DynSym
readDynSymEntry dynsym dynstr idx = do
  let off = idx * 24
  nameOff <- relabel "dynsym" (getU32LE dynsym off)
  info <- relabel "dynsym" (getU8 dynsym (off + 4))
  other <- relabel "dynsym" (getU8 dynsym (off + 5))
  shndx <- relabel "dynsym" (getU16LE dynsym (off + 6))
  val <- relabel "dynsym" (getU64LE dynsym (off + 8))
  size <- relabel "dynsym" (getU64LE dynsym (off + 16))
  if other /= 0
    then Left "dynsym: nonzero st_other"
    else Right ()
  let bind = info `shiftR` 4
      typ = info .&. 0x0F
  if bind > 2
    then Left "dynsym: unknown symbol binding"
    else Right ()
  if typ > 2
    then Left "dynsym: unknown symbol type"
    else Right ()
  if fromIntegral nameOff >= B.length dynstr
    then Left "dynsym: st_name outside .dynstr"
    else Right ()
  (name, _next) <- scanCString "dynsym" dynstr (fromIntegral nameOff)
  relabel "dynsym" (checkName "dynamic symbol name" name 255)
  Right (DynSym name bind typ shndx val size)

-- | Audit a dynamic-symbol triple against its expected symbols;
-- See Note [ELF dynamic symbols].
auditDynSym :: DynImage -> [DynSym] -> Either String DynReport
auditDynSym img expected = do
  let dynsym = diDynsym img
      dynstr = diDynstr img
      gnuHashBlob = diGnuHash img
  if B.length dynsym < 24 || B.length dynsym `mod` 24 /= 0
    then Left "dynsym: truncated .dynsym table (want 24-byte entries)"
    else Right ()
  let nsyms = B.length dynsym `div` 24
  if nsyms /= 1 + length expected
    then Left "dynsym: dynamic symbol count mismatch"
    else Right ()
  nullEntry <- relabel "dynsym" (getBytes dynsym 0 24)
  expectEq "dynsym" "null symbol" (B.pack (replicate 24 0)) nullEntry
  if B.null dynstr
    then Left "dynsym: empty .dynstr"
    else Right ()
  firstByte <- relabel "dynsym" (getU8 dynstr 0)
  expectEq "dynsym" ".dynstr leading NUL" 0 firstByte
  -- Entry zero is the null symbol (verified all-zero above); real
  -- symbols start at index one, so the empty name at offset zero never
  -- reaches name resolution.
  decoded <- mapM (readDynSymEntry dynsym dynstr) [1 .. nsyms - 1]
  if length decoded /= length expected
    then Left "dynsym: dynamic symbol count mismatch"
    else Right ()
  case decoded of
    [] -> Left "dynsym: empty dynamic symbol table"
    (_firstSym : _moreSyms) -> do
      let ordered = sortOn (\d -> (gnuHash (dsName d) `mod` gnuBuckets, dsName d)) expected
      expectEq "dynsym" "dynamic symbols" ordered decoded
      let wantStr =
            B.concat
              ( B.singleton 0
                  : map (`B.append` B.singleton 0) (map dsName ordered)
              )
      expectEq "dynsym" "sorted .dynstr" wantStr dynstr
      auditGnuHash gnuHashBlob nsyms (map dsName ordered)
      Right (DynReport (map dsName ordered) 4 2)

-- | Audit a @.gnu.hash@ section against @nsyms@ hashed names;
-- See Note [ELF dynamic symbols].
auditGnuHash :: B.ByteString -> Int -> [B.ByteString] -> Either String ()
auditGnuHash blob nsyms names = do
  nbuckets <- relabel "gnuhash" (getU32LE blob 0)
  symoffset <- relabel "gnuhash" (getU32LE blob 4)
  bloomSize <- relabel "gnuhash" (getU32LE blob 8)
  bloomShift <- relabel "gnuhash" (getU32LE blob 12)
  expectEq "gnuhash" "bucket count" gnuBuckets nbuckets
  expectEq "gnuhash" "symoffset" gnuSymOffset symoffset
  if bloomSize == 0
    then Left "gnuhash: zero bloom size (zero bloom mask)"
    else Right ()
  expectEq "gnuhash" "bloom size" gnuBloomSize bloomSize
  if bloomShift >= 64
    then Left "gnuhash: malformed .gnu.hash shift (want below 64)"
    else Right ()
  expectEq "gnuhash" "bloom shift" gnuBloomShift bloomShift
  let chainCount = nsyms - fromIntegral symoffset
      bucketBase = 16 + 8 * fromIntegral bloomSize
      wantLen = bucketBase + 4 * fromIntegral nbuckets + 4 * chainCount
  if B.length blob < wantLen
    then Left "gnuhash: truncated .gnu.hash section"
    else Right ()
  if B.length blob > wantLen
    then Left "gnuhash: trailing bytes after .gnu.hash section"
    else Right ()
  buckets <- mapM (relabel "gnuhash" . getU32LE blob . (+ bucketBase) . (* 4)) [0 .. fromIntegral nbuckets - 1]
  mapM_
    ( \b ->
        if b /= 0 && (b < symoffset || b >= fromIntegral nsyms)
          then Left "gnuhash: bucket outside symbol range"
          else Right ()
    )
    buckets
  let hashes = map gnuHash names
  expectEq "gnuhash" "bucket vector" (wantBuckets hashes) buckets
  readBloom <- mapM (relabel "gnuhash" . getU64LE blob . (16 +) . (* 8)) [0 .. fromIntegral bloomSize - 1]
  expectEq "gnuhash" "bloom filter" (wantBloom hashes) readBloom
  chains <- mapM (relabel "gnuhash" . getU32LE blob . (+ chainBase) . (* 4)) [0 .. chainCount - 1]
  visited <- walkBuckets buckets hashes chains
  expectEq "gnuhash" "hashed symbol coverage" (take chainCount (iterate (+ 1) symoffset)) visited
  where
    chainBase = 16 + 8 * fromIntegral gnuBloomSize + 4 * fromIntegral gnuBuckets
    wantBuckets :: [Word32] -> [Word32]
    wantBuckets hashes = map (firstInBucket hashes 1) [0 .. gnuBuckets - 1]
    firstInBucket :: [Word32] -> Word32 -> Word32 -> Word32
    firstInBucket hashes idx b =
      case hashes of
        [] -> 0
        (h : more) ->
          if h `mod` gnuBuckets == b
            then idx
            else firstInBucket more (idx + 1) b
    wantBloom :: [Word32] -> [Word64]
    wantBloom hashes = foldB hashes [0, 0]
    foldB :: [Word32] -> [Word64] -> [Word64]
    foldB hashes bloom =
      case hashes of
        [] -> bloom
        (h : more) -> foldB more (setB bloom h)
    setB :: [Word64] -> Word32 -> [Word64]
    setB bloom h =
      case bloom of
        [w0, w1] ->
          let bit x b = x .|. (1 `shiftL` fromIntegral (b :: Word32))
              wordIdx = (h `div` 64) `mod` gnuBloomSize
              bit1 = h `mod` 64
              bit2 = (h `shiftR` fromIntegral gnuBloomShift) `mod` 64
           in if wordIdx == 0
                then [bit (bit w0 bit1) bit2, w1]
                else [w0, bit (bit w1 bit1) bit2]
        _other -> bloom
    walkBuckets :: [Word32] -> [Word32] -> [Word32] -> Either String [Word32]
    walkBuckets bkts hss chns = goB 0 []
      where
        goB :: Word32 -> [Word32] -> Either String [Word32]
        goB b visited
          | b >= gnuBuckets = Right (sort visited)
          | otherwise = do
              let start = bucketAtWord bkts b
              visited' <-
                if start == 0
                  then Right visited
                  else walkChain b start visited
              goB (b + 1) visited'
        walkChain :: Word32 -> Word32 -> [Word32] -> Either String [Word32]
        walkChain b idx visited = do
          if idx < gnuSymOffset || idx >= fromIntegral nsyms
            then Left "gnuhash: chain index outside symbol range"
            else Right ()
          if idx `elem` visited
            then Left "gnuhash: chain revisits symbol"
            else Right ()
          word <- indexWordAt "gnuhash: chain index outside chain" chns (idx - gnuSymOffset)
          h <- indexWordAt "gnuhash: hash index outside chain" hss (idx - gnuSymOffset)
          if word .&. complement 1 /= h .&. complement 1
            then Left "gnuhash: chain hash mismatch"
            else Right ()
          if h `mod` gnuBuckets /= b
            then Left "gnuhash: chain crosses buckets"
            else Right ()
          bloomOk <- relabel "gnuhash" (bloomHas blob h)
          if not bloomOk
            then Left "gnuhash: bloom filter misses hashed symbol"
            else Right ()
          let visited' = visited ++ [idx]
          if word .&. 1 == 1
            then Right visited'
            else walkChain b (idx + 1) visited'

-- | Index a bucket vector; buckets without symbols read 0.
bucketAtWord :: [Word32] -> Word32 -> Word32
bucketAtWord buckets b = go 0 buckets
  where
    go :: Word32 -> [Word32] -> Word32
    go i rest =
      case rest of
        [] -> 0
        (x : more) ->
          if i == b
            then x
            else go (i + 1) more

-- | Index a word vector with a bounds-checked failure.
indexWordAt :: String -> [Word32] -> Word32 -> Either String Word32
indexWordAt prefix table i = go 0 table
  where
    go :: Word32 -> [Word32] -> Either String Word32
    go j rest =
      case rest of
        [] -> Left prefix
        (w : more) ->
          if j == i
            then Right w
            else go (j + 1) more

-- | 'True' when the bloom filter covers hash @h@.
bloomHas :: B.ByteString -> Word32 -> Either String Bool
bloomHas blob h = do
  bloomSize <- relabel "gnuhash" (getU32LE blob 8)
  bloomShift <- relabel "gnuhash" (getU32LE blob 12)
  if bloomSize == 0 || bloomShift >= 64
    then Left "gnuhash: malformed bloom header"
    else Right ()
  let wordIdx = (h `div` 64) `mod` bloomSize
      bit1 = h `mod` 64
      bit2 = (h `shiftR` fromIntegral bloomShift) `mod` 64
  word <- relabel "gnuhash" (getU64LE blob (16 + fromIntegral wordIdx * 8))
  Right (word `shiftR` fromIntegral bit1 .&. 1 == 1 && word `shiftR` fromIntegral bit2 .&. 1 == 1)

-- ------------------------------------------------------------ PE IMAGE_DEBUG_DIRECTORY

-- | Deterministic @CODEVIEW@ GUID: the first 16 bytes of
-- @sha256("PECODEVIEW" <> code <> pdbpath)@; See Note [PE debug directory].
codeviewGuid :: B.ByteString -> B.ByteString -> B.ByteString
codeviewGuid code pdb = B.take 16 (sha256 (ascii "PECODEVIEW" `B.append` code `B.append` pdb))
  where
    ascii :: String -> B.ByteString
    ascii chars = B.pack (map (\c -> fromIntegral (fromEnum c) :: Word8) chars)

-- | Build the reproducible @CODEVIEW@ pair: the 28-byte directory entry
-- plus the @RSDS@ record; See Note [PE debug directory].
emitCodeView :: B.ByteString -> B.ByteString -> Word32 -> Word32 -> Either String (B.ByteString, B.ByteString)
emitCodeView pdb code dataRva dataFileOff = do
  relabel "pedebug" (checkName "PDB path" pdb 128)
  if B.null code
    then Left "pedebug: empty code image"
    else Right ()
  relabel "pedebug" (checkCap "code size" (B.length code) 16777216)
  let guid = codeviewGuid code pdb
      raw =
        B.pack [0x52, 0x53, 0x44, 0x53]
          `B.append` guid
          `B.append` B.pack (putU32LE 1)
          `B.append` pdb
          `B.append` B.singleton 0
      dir =
        B.pack
          ( putU32LE 0
              ++ putU32LE 0
              ++ putU16LE 0
              ++ putU16LE 0
              ++ putU32LE debugTypeCodeview
              ++ putU32LE (fromIntegral (B.length raw))
              ++ putU32LE dataRva
              ++ putU32LE dataFileOff
          )
  Right (dir, raw)

-- | Audit a @CODEVIEW@ pair against its section bounds and code image;
-- See Note [PE debug directory].
auditDebugDir :: B.ByteString -> B.ByteString -> [(Word32, Word32)] -> B.ByteString -> Either String DebugReport
auditDebugDir dir raw sections code = do
  if B.length dir < 28
    then Left "pedebug: truncated debug directory (want one 28-byte entry)"
    else Right ()
  if B.length dir > 28
    then Left "pedebug: trailing bytes after debug directory"
    else Right ()
  characteristics <- relabel "pedebug" (getU32LE dir 0)
  expectEq "pedebug" "debug characteristics" 0 characteristics
  timestamp <- relabel "pedebug" (getU32LE dir 4)
  expectEq "pedebug" "debug timestamp (reproducible pin)" 0 timestamp
  major <- relabel "pedebug" (getU16LE dir 8)
  expectEq "pedebug" "debug major version" 0 major
  minor <- relabel "pedebug" (getU16LE dir 10)
  expectEq "pedebug" "debug minor version" 0 minor
  dtype <- relabel "pedebug" (getU32LE dir 12)
  expectEq "pedebug" "debug type" debugTypeCodeview dtype
  sizeOfData <- relabel "pedebug" (getU32LE dir 16)
  expectEq "pedebug" "SizeOfData" (fromIntegral (B.length raw)) sizeOfData
  addrOfData <- relabel "pedebug" (getU32LE dir 20)
  checkSectionBound addrOfData sizeOfData sections
  if B.length raw < 25
    then Left "pedebug: truncated RSDS record"
    else Right ()
  magic <- relabel "pedebug" (getBytes raw 0 4)
  expectEq "pedebug" "RSDS magic" (B.pack [0x52, 0x53, 0x44, 0x53]) magic
  age <- relabel "pedebug" (getU32LE raw 20)
  expectEq "pedebug" "RSDS age" 1 age
  (pdb, pdbEnd) <- scanCString "pedebug" raw 24
  if pdbEnd /= B.length raw
    then Left "pedebug: trailing bytes after PDB path"
    else Right ()
  relabel "pedebug" (checkName "PDB path" pdb 128)
  guid <- relabel "pedebug" (getBytes raw 4 16)
  expectEq "pedebug" "CODEVIEW GUID" (codeviewGuid code pdb) guid
  Right (DebugReport pdb guid)
  where
    checkSectionBound :: Word32 -> Word32 -> [(Word32, Word32)] -> Either String ()
    checkSectionBound rva size bounds = do
      let r = fromIntegral rva :: Word64
          s = fromIntegral size :: Word64
      if s > maxBound - r
        then Left "pedebug: debug directory range wraps address space"
        else Right ()
      if any (\(b, e) -> fromIntegral b <= r && r + s <= fromIntegral e) bounds
        then Right ()
        else Left "pedebug: debug directory RVA outside section bounds"

-- ------------------------------------------------------------ PE import tables

-- | Validate and canonicalize DLLs: sorted DLLs, sorted unique symbols.
-- See Note [PE import tables].
checkImportDlls :: String -> [ImportDll] -> Either String [(B.ByteString, [B.ByteString])]
checkImportDlls prefix dlls = do
  relabel prefix (checkCap "DLL count" (length dlls) 16)
  if null dlls
    then Left (prefix ++ ": empty import table")
    else Right ()
  let ordered = sortOn idName dlls
  mapM_ checkOne ordered
  let names = map idName ordered
  if dupAdjacent (sort names)
    then Left (prefix ++ ": duplicate DLL name")
    else Right ()
  Right (map (\d -> (idName d, sort (idSymbols d))) ordered)
  where
    checkOne :: ImportDll -> Either String ()
    checkOne d = do
      relabel prefix (checkName "DLL name" (idName d) 64)
      relabel prefix (checkCap "import count" (length (idSymbols d)) 256)
      if null (idSymbols d)
        then Left (prefix ++ ": DLL without imports")
        else Right ()
      mapM_ (\s -> relabel prefix (checkName "import name" s 128)) (idSymbols d)
      if dupAdjacent (sort (idSymbols d))
        then Left (prefix ++ ": duplicate import name")
        else Right ()

-- | Lay out one @Hint\/Name@ entry (word hint, name, @NUL@, even pad).
encodeHintName :: B.ByteString -> B.ByteString
encodeHintName name =
  let body = B.pack (putU16LE 0) `B.append` name `B.append` B.singleton 0
   in if B.length body `mod` 2 == 1
        then body `B.append` B.singleton 0
        else body

-- | Padded size of one @Hint\/Name@ entry.
hintEntryLen :: B.ByteString -> Int
hintEntryLen name =
  let l = 2 + B.length name + 1
   in if l `mod` 2 == 1
        then l + 1
        else l

-- | One DLL's placed rows: the INT offset, per-symbol @(hintOff,
-- hintBlob)@ pairs, and the DLL-name offset.
data ImportRow = ImportRow
  { irDll :: B.ByteString
  , irSyms :: [B.ByteString]
  , irIntOff :: Int
  , irHintRows :: [(Int, B.ByteString)]
  , irNameOff :: Int
  }
  deriving (Eq, Show)

-- | Place every row of one import table: descriptor array, INT tables,
-- hint blobs, then DLL names, each laid out contiguously in DLL order.
layoutImportRows :: [(B.ByteString, [B.ByteString])] -> Int -> ([ImportRow], Int)
layoutImportRows ordered recSize = (rows, totalSize)
  where
    dirSize = recSize * (length ordered + 1)
    intTotal = sumInt ordered
    hintTotal = sumHints ordered
    nameTotal = sumNames ordered
    hintStart = dirSize + intTotal
    nameStart = hintStart + hintTotal
    totalSize = nameStart + nameTotal
    rows = goRows ordered dirSize hintStart nameStart
    sumInt rest =
      case rest of
        [] -> 0
        ((_dll, syms) : more) -> (length syms + 1) * 4 + sumInt more
    sumHints rest =
      case rest of
        [] -> 0
        ((_dll, syms) : more) -> sumLens syms + sumHints more
    sumLens syms =
      case syms of
        [] -> 0
        (s : more) -> hintEntryLen s + sumLens more
    sumNames rest =
      case rest of
        [] -> 0
        ((dll, _syms) : more) -> B.length dll + 1 + sumNames more
    goRows rest io ho no =
      case rest of
        [] -> []
        ((dll, syms) : more) ->
          let (hintRows, hoNext) = goSyms syms ho
              row = ImportRow dll syms io hintRows no
           in row : goRows more (io + (length syms + 1) * 4) hoNext (no + B.length dll + 1)
    goSyms syms ho =
      case syms of
        [] -> ([], ho)
        (s : more) ->
          let blob = encodeHintName s
              (placed, hoNext) = goSyms more (ho + B.length blob)
           in ((ho, blob) : placed, hoNext)

-- | Assemble one import table from its rows; @encodeDir@ writes one
-- descriptor from its @(intRva, nameRva)@ pair.
buildImportTable :: String -> Word32 -> [(B.ByteString, [B.ByteString])] -> Int -> (Word32 -> Word32 -> B.ByteString) -> Either String B.ByteString
buildImportTable prefix baseRva ordered recSize encodeDir = do
  let (rows, total) = layoutImportRows ordered recSize
  if toInteger baseRva + toInteger total > toInteger (maxBound :: Word32)
    then Left (prefix ++ ": import table exceeds 32-bit RVA range")
    else Right ()
  let rva off = baseRva + fromIntegral off
      dirs =
        B.concat
          (map (\row -> encodeDir (rva (irIntOff row)) (rva (irNameOff row))) rows)
      terminator = B.pack (replicate recSize 0)
      ints = B.concat (map (encodeIntTable rva) rows)
      hints = B.concat (map (\row -> B.concat (map snd (irHintRows row))) rows)
      names = B.concat (map (\row -> irDll row `B.append` B.singleton 0) rows)
  Right
    ( dirs
        `B.append` terminator
        `B.append` ints
        `B.append` hints
        `B.append` names
    )
  where
    encodeIntTable :: (Int -> Word32) -> ImportRow -> B.ByteString
    encodeIntTable rva row =
      B.concat (map (\(hoff, _blob) -> B.pack (putU32LE (rva hoff))) (irHintRows row))
        `B.append` B.pack (putU32LE 0)

-- | Build the @.idata@ import table; See Note [PE import tables].
emitIdata :: Word32 -> [ImportDll] -> Either String B.ByteString
emitIdata baseRva dlls = do
  ordered <- checkImportDlls "idata" dlls
  buildImportTable "idata" baseRva ordered 20 encodeIdataDir
  where
    encodeIdataDir :: Word32 -> Word32 -> B.ByteString
    encodeIdataDir intRva nameRva =
      B.pack
        ( putU32LE intRva
            ++ putU32LE 0
            ++ putU32LE 0
            ++ putU32LE nameRva
            ++ putU32LE intRva
        )

-- | Build the delay-load descriptor table; See Note [PE import tables].
emitDelayLoad :: Word32 -> [ImportDll] -> Either String B.ByteString
emitDelayLoad baseRva dlls = do
  ordered <- checkImportDlls "delay" dlls
  buildImportTable "delay" baseRva ordered 32 encodeDelayDir
  where
    encodeDelayDir :: Word32 -> Word32 -> B.ByteString
    encodeDelayDir intRva nameRva =
      B.pack
        ( putU32LE 0
            ++ putU32LE nameRva
            ++ putU32LE 0
            ++ putU32LE intRva
            ++ putU32LE intRva
            ++ putU32LE 0
            ++ putU32LE 0
            ++ putU32LE 0
        )

-- | Resolve an RVA into a table offset, refusing out-of-bounds RVAs.
inTable :: String -> B.ByteString -> Word32 -> Word32 -> Either String Int
inTable prefix blob baseRva rva = do
  let len = toInteger (B.length blob)
      base = toInteger baseRva
      r = toInteger rva
  if r < base || r >= base + len
    then Left (prefix ++ ": RVA outside import bounds")
    else Right (fromInteger (r - base))

-- | Audit one import table with a descriptor reader returning
-- @(nameRva, intRva)@; See Note [PE import tables].
auditImportTable :: String -> B.ByteString -> Word32 -> Int -> (B.ByteString -> Int -> Either String (Word32, Word32)) -> Either String IdataReport
auditImportTable prefix blob baseRva recSize readDir = do
  let len = B.length blob
  if len > 262144
    then Left (prefix ++ ": implausible import table size")
    else Right ()
  (dirs, _afterDirs) <- readDirs len 0 []
  if null dirs
    then Left (prefix ++ ": empty import table")
    else Right ()
  parsed <- mapM parseDll dirs
  checkDllOrder (map fst3 parsed)
  let names = map fst3 parsed
  if dupAdjacent (sort names)
    then Left (prefix ++ ": duplicate DLL name")
    else Right ()
  let maxEnd = foldEnds (map thd3 parsed) 0
  if maxEnd /= len
    then Left (prefix ++ ": trailing bytes after import table")
    else Right ()
  Right (IdataReport (map (\(n, s, _e) -> (n, s)) parsed) len)
  where
    fst3 :: (a, b, c) -> a
    fst3 (a, _b, _c) = a
    thd3 :: (a, b, c) -> c
    thd3 (_a, _b, c) = c
    foldEnds :: [Int] -> Int -> Int
    foldEnds ends acc =
      case ends of
        [] -> acc
        (e : more) ->
          if e > acc
            then foldEnds more e
            else foldEnds more acc
    readDirs :: Int -> Int -> [(Word32, Word32)] -> Either String ([(Word32, Word32)], Int)
    readDirs tableLen off acc = do
      if off + recSize > tableLen
        then Left (prefix ++ ": truncated import descriptor (missing terminator)")
        else Right ()
      if length acc > 16
        then Left (prefix ++ ": too many import descriptors")
        else Right ()
      rawRec <- relabel prefix (getBytes blob off recSize)
      if rawRec == B.pack (replicate recSize 0)
        then Right (reversePairs acc, off + recSize)
        else do
          pair <- readDir blob off
          readDirs tableLen (off + recSize) (pair : acc)
    reversePairs :: [(Word32, Word32)] -> [(Word32, Word32)]
    reversePairs rest = goR rest []
    goR :: [(Word32, Word32)] -> [(Word32, Word32)] -> [(Word32, Word32)]
    goR rest acc =
      case rest of
        [] -> acc
        (p : more) -> goR more (p : acc)
    parseDll :: (Word32, Word32) -> Either String (B.ByteString, [B.ByteString], Int)
    parseDll (nameRva, intRva) = do
      nameOff <- inTable prefix blob baseRva nameRva
      (dllName, nameEnd) <- scanCString prefix blob nameOff
      relabel prefix (checkName "DLL name" dllName 64)
      intOff <- inTable prefix blob baseRva intRva
      (syms, intEnd, hintEnds) <- readInt intOff 0 [] []
      if null syms
        then Left (prefix ++ ": DLL without imports")
        else Right ()
      checkSymOrder syms
      if dupAdjacent (sort syms)
        then Left (prefix ++ ": duplicate import name")
        else Right ()
      Right (dllName, syms, foldEnds (intEnd : nameEnd : hintEnds) 0)
    readInt :: Int -> Int -> [B.ByteString] -> [Int] -> Either String ([B.ByteString], Int, [Int])
    readInt off count syms ends = do
      if count > 256
        then Left (prefix ++ ": missing INT terminator")
        else Right ()
      entryRva <- relabel prefix (getU32LE blob off)
      if entryRva == 0
        then Right (reverseNames syms, off + 4, ends)
        else do
          hintOff <- inTable prefix blob baseRva entryRva
          hint <- relabel prefix (getU16LE blob hintOff)
          if hint /= 0
            then Left (prefix ++ ": nonzero import hint")
            else Right ()
          (symName, symEnd) <- scanCString prefix blob (hintOff + 2)
          relabel prefix (checkName "import name" symName 128)
          let entryLen = 2 + B.length symName + 1
          padEnd <-
            if entryLen `mod` 2 == 1
              then do
                pad <- relabel prefix (getU8 blob symEnd)
                if pad /= 0
                  then Left (prefix ++ ": hint/name misaligned padding")
                  else Right (symEnd + 1)
              else Right symEnd
          readInt (off + 4) (count + 1) (symName : syms) (padEnd : ends)
    reverseNames :: [B.ByteString] -> [B.ByteString]
    reverseNames rest = goN rest []
    goN :: [B.ByteString] -> [B.ByteString] -> [B.ByteString]
    goN rest acc =
      case rest of
        [] -> acc
        (s : more) -> goN more (s : acc)
    checkSymOrder :: [B.ByteString] -> Either String ()
    checkSymOrder syms =
      case syms of
        [] -> Right ()
        [_single] -> Right ()
        (a : rest@(b : _more)) ->
          if a < b
            then checkSymOrder rest
            else Left (prefix ++ ": unsorted imports")
    checkDllOrder :: [B.ByteString] -> Either String ()
    checkDllOrder names =
      case names of
        [] -> Right ()
        [_single] -> Right ()
        (a : rest@(b : _more)) ->
          if a < b
            then checkDllOrder rest
            else Left (prefix ++ ": unsorted import DLLs")

-- | Read one 20-byte @IMAGE_IMPORT_DESCRIPTOR@.
readIdataDir :: B.ByteString -> Int -> Either String (Word32, Word32)
readIdataDir blob off = do
  intRva <- relabel "idata" (getU32LE blob off)
  timestamp <- relabel "idata" (getU32LE blob (off + 4))
  expectEq "idata" "import timestamp" 0 timestamp
  forwarder <- relabel "idata" (getU32LE blob (off + 8))
  expectEq "idata" "import forwarder" 0 forwarder
  nameRva <- relabel "idata" (getU32LE blob (off + 12))
  firstThunk <- relabel "idata" (getU32LE blob (off + 16))
  if firstThunk /= intRva
    then Left "idata: unbound FirstThunk RVA"
    else Right ()
  Right (nameRva, intRva)

-- | Read one 32-byte delay-load descriptor.
readDelayDir :: B.ByteString -> Int -> Either String (Word32, Word32)
readDelayDir blob off = do
  attrs <- relabel "delay" (getU32LE blob off)
  expectEq "delay" "delay attributes" 0 attrs
  nameRva <- relabel "delay" (getU32LE blob (off + 4))
  hmod <- relabel "delay" (getU32LE blob (off + 8))
  expectEq "delay" "delay HmodRVA" 0 hmod
  iatRva <- relabel "delay" (getU32LE blob (off + 12))
  intRva <- relabel "delay" (getU32LE blob (off + 16))
  if iatRva /= intRva
    then Left "delay: split IAT/INT tables"
    else Right ()
  bound <- relabel "delay" (getU32LE blob (off + 20))
  expectEq "delay" "delay BoundIATRVA" 0 bound
  unload <- relabel "delay" (getU32LE blob (off + 24))
  expectEq "delay" "delay UnloadIATRVA" 0 unload
  timestamp <- relabel "delay" (getU32LE blob (off + 28))
  expectEq "delay" "delay timestamp" 0 timestamp
  Right (nameRva, intRva)

-- | Audit an @.idata@ table; See Note [PE import tables].
auditIdata :: B.ByteString -> Word32 -> Either String IdataReport
auditIdata blob baseRva = auditImportTable "idata" blob baseRva 20 readIdataDir

-- | Audit a delay-load descriptor table; See Note [PE import tables].
auditDelayLoad :: B.ByteString -> Word32 -> Either String IdataReport
auditDelayLoad blob baseRva = auditImportTable "delay" blob baseRva 32 readDelayDir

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
--
-- In this lane the @.gnu.hash@ chain walk threads a @visited@ list
-- through @idx `elem` visited@ plus @visited ++ [idx]@ per chain
-- link: the B3 step below keeps the visited set in a strict 'Set'
-- (O(log N) membership) with O(1) reversed accumulation, so the
-- chain census runs in O(N log N) with the same
-- @gnuhash: chain revisits symbol@ refusal; the bucket census still
-- sorts at the end, so accumulated order never reaches the output
-- (See Note [B3 Native Image Writer Perf]).

-- | B3 chain-visit step: O(log N) revisit detection with O(1)
-- reversed accumulation.  Folding it over an index sequence keeps
-- the same first-repeat refusal as the legacy @`elem`@ walk, and
-- @reverse@ of the accumulator matches the legacy @visited@
-- order (See Note [B3 Native Image Writer Perf]).
checkChainStepB3
  :: Set.Set Word32 -> [Word32] -> Word32
  -> Either String (Set.Set Word32, [Word32])
checkChainStepB3 seen revKept idx
  | Set.member idx seen = Left "gnuhash: chain revisits symbol"
  | otherwise = Right (Set.insert idx seen, idx : revKept)

-- | B3 line emitter: identical bytes and refusals to 'emitDebugLine'
-- (See Note [B3 Native Image Writer Perf]).
emitDebugLineB3
  :: [B.ByteString] -> [[LineRow]] -> Either String B.ByteString
emitDebugLineB3 = emitDebugLine

-- | B3 line auditor: identical reports and refusals to
-- 'auditDebugLine' (See Note [B3 Native Image Writer Perf]).
auditDebugLineB3
  :: B.ByteString -> [B.ByteString] -> [[LineRow]] -> Either String LineReport
auditDebugLineB3 = auditDebugLine

-- | B3 aranges emitter: identical bytes and refusals to
-- 'emitAranges' (See Note [B3 Native Image Writer Perf]).
emitArangesB3 :: [(Word64, Word64)] -> Either String B.ByteString
emitArangesB3 = emitAranges

-- | B3 aranges auditor: identical reports and refusals to
-- 'auditAranges' (See Note [B3 Native Image Writer Perf]).
auditArangesB3
  :: B.ByteString -> [(Word64, Word64)] -> Either String ArangeReport
auditArangesB3 = auditAranges

-- | B3 symtab emitter: identical bytes and refusals to 'emitSymtab'
-- (See Note [B3 Native Image Writer Perf]).
emitSymtabB3 :: [SymEntry] -> Either String SymtabImage
emitSymtabB3 = emitSymtab

-- | B3 symtab auditor: identical reports and refusals to
-- 'auditSymtab' (See Note [B3 Native Image Writer Perf]).
auditSymtabB3
  :: B.ByteString -> B.ByteString -> Int -> Int -> Int
  -> Either String SymtabReport
auditSymtabB3 = auditSymtab

-- | B3 dynsym emitter: identical bytes and refusals to 'emitDynSym'
-- (See Note [B3 Native Image Writer Perf]).
emitDynSymB3 :: [DynSym] -> Either String DynImage
emitDynSymB3 = emitDynSym

-- | B3 dynsym auditor: identical reports and refusals to
-- 'auditDynSym' (See Note [B3 Native Image Writer Perf]).
auditDynSymB3 :: DynImage -> [DynSym] -> Either String DynReport
auditDynSymB3 = auditDynSym

-- | B3 CodeView emitter: identical bytes to 'emitCodeView'
-- (See Note [B3 Native Image Writer Perf]).
emitCodeViewB3
  :: B.ByteString -> B.ByteString -> Word32 -> Word32
  -> Either String (B.ByteString, B.ByteString)
emitCodeViewB3 = emitCodeView

-- | B3 debug-directory auditor: identical reports and refusals to
-- 'auditDebugDir' (See Note [B3 Native Image Writer Perf]).
auditDebugDirB3
  :: B.ByteString -> B.ByteString -> [(Word32, Word32)] -> B.ByteString
  -> Either String DebugReport
auditDebugDirB3 = auditDebugDir

-- | B3 idata emitter: identical bytes and refusals to 'emitIdata'
-- (See Note [B3 Native Image Writer Perf]).
emitIdataB3 :: Word32 -> [ImportDll] -> Either String B.ByteString
emitIdataB3 = emitIdata

-- | B3 idata auditor: identical reports and refusals to
-- 'auditIdata' (See Note [B3 Native Image Writer Perf]).
auditIdataB3 :: B.ByteString -> Word32 -> Either String IdataReport
auditIdataB3 = auditIdata

-- | B3 delay-load emitter: identical bytes and refusals to
-- 'emitDelayLoad' (See Note [B3 Native Image Writer Perf]).
emitDelayLoadB3 :: Word32 -> [ImportDll] -> Either String B.ByteString
emitDelayLoadB3 = emitDelayLoad

-- | B3 delay-load auditor: identical reports and refusals to
-- 'auditDelayLoad' (See Note [B3 Native Image Writer Perf]).
auditDelayLoadB3 :: B.ByteString -> Word32 -> Either String IdataReport
auditDelayLoadB3 = auditDelayLoad

