-- SPDX-License-Identifier: Apache-2.0
-- | Batch 30 Slot 5A (Class M): canonical WasmGC JSFFI/WASI import-export
-- ABI boundary encoding.
--
-- The base 'WasmModule' (see 'WasmGcAst') carries function-only imports
-- and function/global exports: the WasmGC heap lives in GC objects, not
-- linear memory, so it has no table, memory, or data section.  The
-- @JavaScriptFFI@ boundary needs three more descriptor shapes on top of
-- that core:
--
-- * @externref@ imports/exports: opaque @JSVal@ host handles.  A handle
--   only crosses the boundary while it is pinned ('PinTable');
--   'escapeExternRef' refuses an unpinned escape fail-closed
--   (INV-HEAP-005: raw 'Closure' references never escape into
--   arbitrary host code);
-- * @i31ref@ immediates: unboxed 31-bit integers.  'boxI31' refuses
--   out-of-range values instead of silently wrapping them;
-- * @funcref@ tables: callback tables backing @foreign export
--   javascript@ and higher-order imports.  'mkTableDesc' bounds the
--   table and 'tableSlotOk' refuses out-of-range slots.
--
-- 'checkWasiEnvelope' gates the WASI side of the boundary to a safe
-- Preview 1 / Preview 2 stdio, clock, and exit envelope with exact
-- signature contracts: anything outside the allowlist (extra syscalls,
-- wrong signatures, out-of-range fds or exit codes) is refused with an
-- @abi-import:@ error.  All section serialization is deterministic:
-- sections emit in ascending section-id order with exact LEB128 length
-- prefixes, and decoders refuse truncated input, trailing bytes, and
-- out-of-order sections fail-closed.
--
-- The binary encoding mirrors 'WasmGcBinaryWriter' byte-for-byte for
-- the shared immediates (value types, reference types, abstract heap
-- type bytes, limits flags, section framing): @0x7F@ i32, @0x7E@ i64,
-- @0x7C@ f64, @0x6F@ extern, @0x70@ func, @0x6C@ i31, limits flag
-- @0x00@ min-only / @0x01@ min+max, sections as @id + u32 length +
-- payload with a @u32@ entry count.  Names encode with 'encodeName'
-- (UTF-8); decoding accepts the ASCII subset the JS/WASI boundary
-- identifiers use and refuses anything else.
module WasmGcAbiImport
  ( AbiExternKind (..)
  , AbiDesc (..)
  , AbiImport (..)
  , AbiExport (..)
  , TableDesc (..)
  , ExternCounts (..)
  , WasiProfile (..)
  , HandleId (..)
  , PinTable
  , abiKindByte
  , decodeAbiKind
  , mkTableDesc
  , tableBound
  , tableSlotOk
  , emptyPinTable
  , pinHandle
  , unpinHandle
  , escapeExternRef
  , validateExportsB11
  , lookupSigB11
  , checkWasiEnvelopeB11
  , boxI31
  , unboxI31
  , encodeAbiImport
  , decodeAbiImportAt
  , encodeImportSection
  , decodeImportSection
  , encodeAbiExport
  , decodeAbiExportAt
  , encodeExportSection
  , decodeExportSection
  , validateExports
  , encodeFuncType
  , wasiP1Module
  , lookupSig
  , checkWasiEnvelope
  , checkFdArg
  , checkExitCode
  , serializeSections
  , deserializeSections
  , sortAbiImports
  , sortAbiExports
  , mergeAbiImports
  , encodeImportSectionDeterministic
  , encodeExportSectionDeterministic
  , checkImportSigs
  , checkAbiRefBound
  ) where

import Data.Bits ((.&.))
import Data.Int (Int32)
import Data.List (sortBy, sortOn)
import Data.Ord (comparing)
import Data.Word (Word8, Word32)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.Set as Set

import WasmGcAst (FuncType (..), HeapType (..), RefType (..), ValType (..))
import qualified WasmGcLeb128 as L

-- ---------------------------------------------------------------------------
-- Error prefix
-- ---------------------------------------------------------------------------

-- | Attach the @abi-import:@ prefix to any boundary refusal.
abiErr :: String -> Either String a
abiErr msg = Left ("abi-import: " ++ msg)

-- ---------------------------------------------------------------------------
-- Extern kinds
-- ---------------------------------------------------------------------------

-- | Import/export extern kinds: function, table, memory, global.
data AbiExternKind
  = EkFunc
  | EkTable
  | EkMem
  | EkGlobal
  deriving (Eq, Show)

-- | Canonical kind byte: func @0x00@, table @0x01@, memory @0x02@,
-- global @0x03@.
abiKindByte :: AbiExternKind -> Word8
abiKindByte EkFunc = 0x00
abiKindByte EkTable = 0x01
abiKindByte EkMem = 0x02
abiKindByte EkGlobal = 0x03

-- | Decode a kind byte, refusing anything outside @0x00@-@0x03@.
decodeAbiKind :: Word8 -> Either String AbiExternKind
decodeAbiKind 0x00 = Right EkFunc
decodeAbiKind 0x01 = Right EkTable
decodeAbiKind 0x02 = Right EkMem
decodeAbiKind 0x03 = Right EkGlobal
decodeAbiKind byte = abiErr ("unknown extern kind " ++ show byte)

-- ---------------------------------------------------------------------------
-- Descriptors
-- ---------------------------------------------------------------------------

-- | A function-table descriptor: element reference type plus declared
-- bounds.  The boundary slice only admits @externref@ and @funcref@
-- tables; anything else is refused at construction.
data TableDesc = TableDesc
  { tdRef :: RefType
  , tdMin :: Word32
  , tdMax :: Maybe Word32
  } deriving (Eq, Show)

-- | Refuse a non-null reference to an empty heap type
-- (@nofunc@\/@noextern@): no boundary value can inhabit it, so a
-- descriptor naming it is corrupt (See Note [ABI import signature
-- and reference bounds]).
checkAbiRefBound :: RefType -> Either String ()
checkAbiRefBound r
  | rtNullable r = Right ()
  | otherwise = case rtHeap r of
      HT_NoFunc -> abiErr "non-null reference to empty heap type"
      HT_NoExtern -> abiErr "non-null reference to empty heap type"
      _ -> Right ()

-- | Build a table descriptor, refusing non-@externref@\/@funcref@
-- element types and inverted bounds.
mkTableDesc :: RefType -> Word32 -> Maybe Word32 -> Either String TableDesc
mkTableDesc ref mn mx = do
  checkAbiRefBound ref
  case rtHeap ref of
    HT_Extern -> Right ()
    HT_Func -> Right ()
    _ -> abiErr "table reftype must be externref or funcref"
  case mx of
    Nothing -> Right (TableDesc ref mn Nothing)
    Just hi
      | mn <= hi -> Right (TableDesc ref mn (Just hi))
      | otherwise -> abiErr "table min exceeds max"

-- | The effective static bound of a table: the declared maximum, or
-- the minimum for a fixed (ungrowable) table.
tableBound :: TableDesc -> Word32
tableBound td = case tdMax td of
  Just hi -> hi
  Nothing -> tdMin td

-- | Validate a static table slot against the declared bound.
tableSlotOk :: TableDesc -> Word32 -> Either String ()
tableSlotOk td idx
  | idx < tableBound td = Right ()
  | otherwise = abiErr "table index out of declared bounds"

-- | An import descriptor: function type index, table descriptor,
-- memory limits, or global type plus mutability.
data AbiDesc
  = DescFunc Word32
  | DescTable TableDesc
  | DescMem Word32 (Maybe Word32)
  | DescGlobal ValType Bool
  deriving (Eq, Show)

-- | An import: module name, field name, descriptor.
data AbiImport = AbiImport
  { aiModule :: String
  , aiName :: String
  , aiDesc :: AbiDesc
  } deriving (Eq, Show)

-- | An export: visible name, extern kind, absolute index.
data AbiExport = AbiExport
  { aeName :: String
  , aeKind :: AbiExternKind
  , aeIndex :: Word32
  } deriving (Eq, Show)

-- | Per-kind element counts used to validate export targets.
data ExternCounts = ExternCounts Word32 Word32 Word32 Word32
  deriving (Eq, Show)

-- | Project the bound for one extern kind out of 'ExternCounts'
-- (funcs, tables, memories, globals).
countFor :: ExternCounts -> AbiExternKind -> Word32
countFor (ExternCounts nFuncs _ _ _) EkFunc = nFuncs
countFor (ExternCounts _ nTables _ _) EkTable = nTables
countFor (ExternCounts _ _ nMems _) EkMem = nMems
countFor (ExternCounts _ _ _ nGlobals) EkGlobal = nGlobals

-- | Validate exports: names must be unique and every index must land
-- inside the matching per-kind count.
validateExports :: ExternCounts -> [AbiExport] -> Either String ()
validateExports counts = go []
  where
    go _ [] = Right ()
    go seen (exp_ : rest)
      | aeName exp_ `elem` seen =
          abiErr ("duplicate export name " ++ aeName exp_)
      | aeIndex exp_ >= countFor counts (aeKind exp_) =
          abiErr ("export index out of range for " ++ aeName exp_)
      | otherwise = go (aeName exp_ : seen) rest

-- ---------------------------------------------------------------------------
-- Value / reference type codecs (mirror of the core writer)
-- ---------------------------------------------------------------------------

-- | Abstract heap type single byte.  This mirrors the core writer
-- mapping exactly: any @0x6E@, eq @0x6D@, i31 @0x6C@, struct @0x6B@,
-- array @0x6A@, func @0x70@, nofunc @0x73@, extern @0x6F@,
-- noextern @0x72@.
absHeapByte :: HeapType -> Either String Word8
absHeapByte HT_Any = Right 0x6E
absHeapByte HT_Eq = Right 0x6D
absHeapByte HT_I31 = Right 0x6C
absHeapByte HT_Struct = Right 0x6B
absHeapByte HT_Array = Right 0x6A
absHeapByte HT_Func = Right 0x70
absHeapByte HT_NoFunc = Right 0x73
absHeapByte HT_Extern = Right 0x6F
absHeapByte HT_NoExtern = Right 0x72
absHeapByte HT_Exn = Right 0x69
absHeapByte (HT_Var _) = abiErr "concrete heap type has no abstract byte"

-- | Decode an abstract heap type byte.
heapOfByte :: Word8 -> Either String HeapType
heapOfByte 0x6A = Right HT_Array
heapOfByte 0x6B = Right HT_Struct
heapOfByte 0x6C = Right HT_I31
heapOfByte 0x6D = Right HT_Eq
heapOfByte 0x6E = Right HT_Any
heapOfByte 0x6F = Right HT_Extern
heapOfByte 0x70 = Right HT_Func
heapOfByte 0x72 = Right HT_NoExtern
heapOfByte 0x73 = Right HT_NoFunc
heapOfByte 0x69 = Right HT_Exn
heapOfByte byte = abiErr ("bad heap type byte " ++ show byte)

-- | True for the nine abstract heap type bytes above.
isAbsHeapByte :: Word8 -> Bool
isAbsHeapByte byte = case heapOfByte byte of
  Right _ -> True
  Left _ -> False

-- | Encode a value type: numeric single bytes, references as below.
encodeAbiVal :: ValType -> [Word8]
encodeAbiVal VT_I32 = [0x7F]
encodeAbiVal VT_I64 = [0x7E]
encodeAbiVal VT_F64 = [0x7C]
encodeAbiVal (VT_Ref ref) = encodeAbiRef ref

-- | Encode a reference type: nullable concrete @(0x63, s33)@,
-- non-null concrete @(0x64, s33)@, nullable abstract as a single
-- byte, non-null abstract @(0x64, byte)@.  Mirrors the core writer.
encodeAbiRef :: RefType -> [Word8]
encodeAbiRef (RefType True (HT_Var t)) = [0x63] ++ L.encodeS33 (fromIntegral t)
encodeAbiRef (RefType False (HT_Var t)) = [0x64] ++ L.encodeS33 (fromIntegral t)
encodeAbiRef (RefType True heap) = case absHeapByte heap of
  Right byte -> [byte]
  Left _ -> [0x6E]
encodeAbiRef (RefType False heap) = case absHeapByte heap of
  Right byte -> [0x64, byte]
  Left _ -> [0x64, 0x6E]

-- | Encode a function signature: @0x60@, parameter vec, result vec.
encodeFuncType :: FuncType -> [Word8]
encodeFuncType sig =
  [0x60]
    ++ L.encodeU32 (fromIntegral (length (ftParams sig)))
    ++ concatMap encodeAbiVal (ftParams sig)
    ++ L.encodeU32 (fromIntegral (length (ftResults sig)))
    ++ concatMap encodeAbiVal (ftResults sig)

-- ---------------------------------------------------------------------------
-- Cursor readers
-- ---------------------------------------------------------------------------

-- | Read one byte at an offset, failing closed on truncation.
atOff :: ByteString -> Int -> Either String Word8
atOff bs off
  | off < 0 = abiErr "truncated descriptor"
  | off >= BS.length bs = abiErr "truncated descriptor"
  | otherwise = Right (BS.index bs off)

-- | Read an unsigned LEB128, relabeling codec failures as boundary
-- refusals.
readU32At :: ByteString -> Int -> Either String (Word32, Int)
readU32At bs off = case L.decodeU32 bs off of
  Right pair -> Right pair
  Left err -> abiErr ("bad u32 (" ++ err ++ ")")

-- | Read a signed type index, refusing negative or out-of-range
-- values.
readS33At :: ByteString -> Int -> Either String (Word32, Int)
readS33At bs off = case L.decodeS33 bs off of
  Right (v, next)
    | v >= 0 && v < toInteger (maxBound :: Word32) ->
        Right (fromIntegral v, next)
    | otherwise -> abiErr "type index out of range"
  Left err -> abiErr ("bad s33 (" ++ err ++ ")")

-- | Read a length-prefixed ASCII name.  The JS/WASI boundary only
-- uses ASCII identifiers; anything else is refused.
decodeNameAt :: ByteString -> Int -> Either String (String, Int)
decodeNameAt bs off = do
  (len, afterLen) <- readU32At bs off
  let end = afterLen + fromIntegral len
  if end > BS.length bs
    then abiErr "truncated name"
    else do
      let bytes = [BS.index bs i | i <- [afterLen .. end - 1]]
      if all (< 0x80) bytes
        then Right ([toEnum (fromIntegral byte) | byte <- bytes], end)
        else abiErr "non-ASCII name on the ABI boundary"

-- | Read limits: flag @0x00@ (min only) or @0x01@ (min and max).
decodeLimitsAt :: ByteString -> Int -> Either String ((Word32, Maybe Word32), Int)
decodeLimitsAt bs off = do
  flag <- atOff bs off
  case flag of
    0x00 -> do
      (mn, next) <- readU32At bs (off + 1)
      Right ((mn, Nothing), next)
    0x01 -> do
      (mn, mid) <- readU32At bs (off + 1)
      (mx, next) <- readU32At bs mid
      if mn <= mx
        then Right ((mn, Just mx), next)
        else abiErr "limits min exceeds max"
    _ -> abiErr ("bad limits flag " ++ show flag)

-- | Encode limits with the canonical flag bytes.
encodeLimits :: Word32 -> Maybe Word32 -> [Word8]
encodeLimits mn Nothing = [0x00] ++ L.encodeU32 mn
encodeLimits mn (Just mx) = [0x01] ++ L.encodeU32 mn ++ L.encodeU32 mx

-- | Decode a reference type at an offset.
decodeAbiRefAt :: ByteString -> Int -> Either String (RefType, Int)
decodeAbiRefAt bs off = do
  byte <- atOff bs off
  case byte of
    0x63 -> do
      (idx, next) <- readS33At bs (off + 1)
      Right (RefType True (HT_Var idx), next)
    0x64 -> do
      (heap, next) <- decodeHeapTailAt bs (off + 1)
      let ref = RefType False heap
      checkAbiRefBound ref
      Right (ref, next)
    _
      | isAbsHeapByte byte -> do
          heap <- heapOfByte byte
          Right (RefType True heap, off + 1)
      | otherwise -> abiErr ("bad reftype byte " ++ show byte)

-- | Decode the heap type tail after a @0x64@ non-null prefix: an
-- abstract heap byte, or a concrete @s33@ type index.
decodeHeapTailAt :: ByteString -> Int -> Either String (HeapType, Int)
decodeHeapTailAt bs off = do
  byte <- atOff bs off
  if isAbsHeapByte byte
    then do
      heap <- heapOfByte byte
      Right (heap, off + 1)
    else do
      (idx, next) <- readS33At bs off
      Right (HT_Var idx, next)

-- | Decode a value type at an offset.
decodeAbiValAt :: ByteString -> Int -> Either String (ValType, Int)
decodeAbiValAt bs off = do
  byte <- atOff bs off
  case byte of
    0x7F -> Right (VT_I32, off + 1)
    0x7E -> Right (VT_I64, off + 1)
    0x7C -> Right (VT_F64, off + 1)
    0x63 -> do
      (ref, next) <- decodeAbiRefAt bs off
      Right (VT_Ref ref, next)
    0x64 -> do
      (ref, next) <- decodeAbiRefAt bs off
      Right (VT_Ref ref, next)
    _
      | isAbsHeapByte byte -> do
          (ref, next) <- decodeAbiRefAt bs off
          Right (VT_Ref ref, next)
      | otherwise -> abiErr ("bad valtype byte " ++ show byte)

-- ---------------------------------------------------------------------------
-- Import / export codecs
-- ---------------------------------------------------------------------------

-- | Encode one import descriptor with its kind byte.
encodeAbiDesc :: AbiDesc -> [Word8]
encodeAbiDesc (DescFunc tidx) = [abiKindByte EkFunc] ++ L.encodeU32 tidx
encodeAbiDesc (DescTable td) =
  [abiKindByte EkTable]
    ++ encodeAbiRef (tdRef td)
    ++ encodeLimits (tdMin td) (tdMax td)
encodeAbiDesc (DescMem mn mx) = [abiKindByte EkMem] ++ encodeLimits mn mx
encodeAbiDesc (DescGlobal vt mut) =
  [abiKindByte EkGlobal] ++ encodeAbiVal vt ++ [if mut then 0x01 else 0x00]

-- | Decode one import descriptor at an offset.
decodeAbiDescAt :: ByteString -> Int -> Either String (AbiDesc, Int)
decodeAbiDescAt bs off = do
  byte <- atOff bs off
  kind <- decodeAbiKind byte
  case kind of
    EkFunc -> do
      (tidx, next) <- readU32At bs (off + 1)
      Right (DescFunc tidx, next)
    EkTable -> do
      (ref, afterRef) <- decodeAbiRefAt bs (off + 1)
      ((mn, mx), next) <- decodeLimitsAt bs afterRef
      case rtHeap ref of
        HT_Extern -> Right (DescTable (TableDesc ref mn mx), next)
        HT_Func -> Right (DescTable (TableDesc ref mn mx), next)
        _ -> abiErr "table reftype must be externref or funcref"
    EkMem -> do
      ((mn, mx), next) <- decodeLimitsAt bs (off + 1)
      Right (DescMem mn mx, next)
    EkGlobal -> do
      (vt, afterVal) <- decodeAbiValAt bs (off + 1)
      mutByte <- atOff bs afterVal
      case mutByte of
        0x00 -> Right (DescGlobal vt False, afterVal + 1)
        0x01 -> Right (DescGlobal vt True, afterVal + 1)
        _ -> abiErr ("bad global mutability " ++ show mutByte)

-- | Encode one import: module name, field name, descriptor.
encodeAbiImport :: AbiImport -> [Word8]
encodeAbiImport imp =
  L.encodeName (aiModule imp)
    ++ L.encodeName (aiName imp)
    ++ encodeAbiDesc (aiDesc imp)

-- | Decode one import at an offset.
decodeAbiImportAt :: ByteString -> Int -> Either String (AbiImport, Int)
decodeAbiImportAt bs off = do
  (modName, afterMod) <- decodeNameAt bs off
  (field, afterField) <- decodeNameAt bs afterMod
  (desc, next) <- decodeAbiDescAt bs afterField
  Right (AbiImport modName field desc, next)

-- | Encode one export: name, kind byte, absolute index.
encodeAbiExport :: AbiExport -> [Word8]
encodeAbiExport exp_ =
  L.encodeName (aeName exp_)
    ++ [abiKindByte (aeKind exp_)]
    ++ L.encodeU32 (aeIndex exp_)

-- | Decode one export at an offset.
decodeAbiExportAt :: ByteString -> Int -> Either String (AbiExport, Int)
decodeAbiExportAt bs off = do
  (name, afterName) <- decodeNameAt bs off
  kindByte <- atOff bs afterName
  kind <- decodeAbiKind kindByte
  (idx, next) <- readU32At bs (afterName + 1)
  Right (AbiExport name kind idx, next)

-- ---------------------------------------------------------------------------
-- Sections (deterministic framing)
-- ---------------------------------------------------------------------------

-- | Frame entries as one section: @id + u32 byte-length + vec payload@.
encodeSection :: Word8 -> [[Word8]] -> [Word8]
encodeSection sid entries =
  [sid] ++ L.encodeU32 (fromIntegral (length payload)) ++ payload
  where
    payload = L.encodeU32 (fromIntegral (length entries)) ++ concat entries

-- | Decode @count@ entries with an entry decoder, threading the
-- offset through the payload slice.
decodeEntriesAt
  :: (ByteString -> Int -> Either String (a, Int))
  -> ByteString
  -> Int
  -> Word32
  -> Either String ([a], Int)
decodeEntriesAt _ _ off 0 = Right ([], off)
decodeEntriesAt dec bs off count = do
  (item, mid) <- dec bs off
  (items, final) <- decodeEntriesAt dec bs mid (count - 1)
  Right (item : items, final)

-- | Decode one full section: check the section id and length bound,
-- then decode the entry vec inside the exact payload slice so no
-- entry can read past the section end.  Trailing bytes are refused.
decodeSection
  :: Word8
  -> (ByteString -> Int -> Either String (a, Int))
  -> ByteString
  -> Either String [a]
decodeSection wantId dec bs = do
  gotId <- atOff bs 0
  if gotId /= wantId
    then abiErr ("want section id " ++ show wantId ++ ", got " ++ show gotId)
    else do
      (payloadLen, afterLen) <- readU32At bs 1
      let end = afterLen + fromIntegral payloadLen
      if end > BS.length bs
        then abiErr "truncated section"
        else if end < BS.length bs
          then abiErr "trailing bytes after section"
          else do
            let payload = BS.take (fromIntegral payloadLen) (BS.drop afterLen bs)
            (count, afterCount) <- readU32At payload 0
            (items, final) <- decodeEntriesAt dec payload afterCount count
            if final == BS.length payload
              then Right items
              else abiErr "trailing bytes in section"

-- | The import section id.
secImportId :: Word8
secImportId = 2

-- | The export section id.
secExportId :: Word8
secExportId = 7

-- | Encode the import section for a declaration-ordered import list.
encodeImportSection :: [AbiImport] -> ByteString
encodeImportSection imps =
  BS.pack (encodeSection secImportId (map encodeAbiImport imps))

-- | Decode an import section, refusing truncation and trailing bytes.
decodeImportSection :: ByteString -> Either String [AbiImport]
decodeImportSection = decodeSection secImportId decodeAbiImportAt

-- | Encode the export section for a declaration-ordered export list.
encodeExportSection :: [AbiExport] -> ByteString
encodeExportSection exps =
  BS.pack (encodeSection secExportId (map encodeAbiExport exps))

-- | Decode an export section, refusing truncation and trailing bytes.
decodeExportSection :: ByteString -> Either String [AbiExport]
decodeExportSection = decodeSection secExportId decodeAbiExportAt

-- ---------------------------------------------------------------------------
-- Deterministic multi-section serialization
-- ---------------------------------------------------------------------------

-- | Serialize section fragments deterministically: fragments are
-- re-emitted in strictly ascending section-id order (stable for equal
-- ids), each framed as @id + u32 byte-length + payload@, so any input
-- permutation of the same fragments yields byte-identical output.
serializeSections :: [(Word8, [Word8])] -> ByteString
serializeSections frags = BS.pack (concatMap encFrag ordered)
  where
    -- Payload tiebreak (See Note [W276 deterministic multi-module
    -- linking]): permuted fragments sharing an id (custom sections)
    -- frame byte-identically instead of preserving input order.
    ordered = sortOn id frags
    encFrag (sid, payload) =
      [sid] ++ L.encodeU32 (fromIntegral (length payload)) ++ payload

-- Note [ABI import signature and reference bounds]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'decodeImportSection' alone cannot bound a @DescFunc@ type index:
-- the signature table lives with the linking module. 'checkImportSigs'
-- is that table check: every function descriptor must resolve in
-- the table, the resolved signature must satisfy the reference
-- bounds of 'checkAbiRefBound' lane-wise, table\/global descriptors
-- must satisfy their constructors' rules, and one
-- @(module, name)@ pair imported twice with incompatible resolved
-- signatures refuses fail-closed (mirroring 'mergeAbiImports' and
-- the verifier's import-compatibility check). Corrupt custom
-- sections in 'deserializeSections' likewise refuse: a custom
-- section (id @0x00@) payload must begin with a well-formed
-- boundary name inside the payload; custom sections may repeat and
-- interleave (as 'serializeSections' can emit them) while numeric
-- section ids stay strictly ascending (See Note [ABI import
-- signature and reference bounds]).

-- | Deserialize sections, requiring strictly ascending numeric
-- section ids, exact length bounds, no trailing bytes, and a
-- well-formed name at the head of every custom section payload.
-- Custom sections (id @0x00@) may repeat and appear at any position
-- without disturbing the numeric order check.
deserializeSections :: ByteString -> Either String [(Word8, [Word8])]
deserializeSections bs = walk 0 (-1)
  where
    walk :: Int -> Int -> Either String [(Word8, [Word8])]
    walk off prev
      | off == BS.length bs = Right []
      | otherwise = do
          sid <- atOff bs off
          if sid /= 0 && fromIntegral sid <= prev
            then abiErr "sections out of order"
            else do
              (payloadLen, afterLen) <- readU32At bs (off + 1)
              let end = afterLen + fromIntegral payloadLen
              if end > BS.length bs
                then abiErr "truncated section"
                else do
                  let payloadBs = BS.take (fromIntegral payloadLen) (BS.drop afterLen bs)
                  checkCustom sid payloadBs
                  let payload = BS.unpack payloadBs
                      prev' = if sid == 0 then prev else fromIntegral sid
                  rest <- walk end prev'
                  Right ((sid, payload) : rest)
    checkCustom 0 payloadBs = case decodeNameAt payloadBs 0 of
      Right _ -> Right ()
      Left err -> abiErr ("corrupt custom section (" ++ err ++ ")")
    checkCustom _ _ = Right ()

-- ---------------------------------------------------------------------------
-- externref handle pinning (INV-HEAP-005)
-- ---------------------------------------------------------------------------

-- | An opaque host handle: the index into the pinned-handle set.
newtype HandleId = HandleId Word32
  deriving (Eq, Show)

-- | The pinned-handle set: live pinned ids plus the next fresh id.
-- The 'Closure' heap is never exposed; only pinned ids cross.
data PinTable = PinTable [Word32] Word32
  deriving (Eq, Show)

-- | The empty pin set.
emptyPinTable :: PinTable
emptyPinTable = PinTable [] 0

-- | Pin a fresh handle, returning the updated table and its id.
pinHandle :: PinTable -> (PinTable, HandleId)
pinHandle (PinTable live fresh) =
  (PinTable (fresh : live) (fresh + 1), HandleId fresh)

-- | Release a pinned handle, refusing unknown or already-released ids.
unpinHandle :: PinTable -> HandleId -> Either String PinTable
unpinHandle (PinTable live fresh) (HandleId wid)
  | wid `elem` live = Right (PinTable (filter (/= wid) live) fresh)
  | otherwise = abiErr "unpin of unknown handle"

-- | Authorize an @externref@ boundary crossing, refusing unpinned
-- ids fail-closed.
escapeExternRef :: PinTable -> HandleId -> Either String ()
escapeExternRef (PinTable live _) (HandleId wid)
  | wid `elem` live = Right ()
  | otherwise = abiErr "unpinned externref escape"

-- ---------------------------------------------------------------------------
-- i31ref immediates
-- ---------------------------------------------------------------------------

-- | Box an integer as an @i31ref@ payload, refusing values outside
-- the signed 31-bit range instead of silently wrapping them.
boxI31 :: Int32 -> Either String Word32
boxI31 val
  | toInteger val < -(2 ^ (30 :: Int)) = abiErr "i31 value out of range"
  | toInteger val > 2 ^ (30 :: Int) - 1 = abiErr "i31 value out of range"
  | otherwise = Right (fromIntegral val .&. (0x7FFFFFFF :: Word32))

-- | Unbox an @i31ref@ payload, refusing values that do not fit in
-- 31 bits.
unboxI31 :: Word32 -> Either String Int32
unboxI31 payload
  | payload >= 0x80000000 = abiErr "i31 payload out of range"
  | payload < 0x40000000 = Right (fromIntegral payload)
  | otherwise = Right (fromIntegral (payload - 0x80000000))

-- ---------------------------------------------------------------------------
-- WASI Preview 1 / Preview 2 safe envelope
-- ---------------------------------------------------------------------------

-- | Which WASI profile an import belongs to.
data WasiProfile
  = WasiP1
  | WasiP2
  deriving (Eq, Show)

-- | WASI Preview 1 host module name.
wasiP1Module :: String
wasiP1Module = "wasi_snapshot_preview1"

-- | Allowed Preview 1 stdio/clock/exit imports with their exact
-- signatures: @fd_write@\/@fd_read@ (stdio),
-- @clock_time_get@\/@clock_res_get@ (clock), @proc_exit@ (exit).
p1Contracts :: [(String, FuncType)]
p1Contracts =
  [ ("fd_write", FuncType [VT_I32, VT_I32, VT_I32, VT_I32] [VT_I32])
  , ("fd_read", FuncType [VT_I32, VT_I32, VT_I32, VT_I32] [VT_I32])
  , ("clock_time_get", FuncType [VT_I32, VT_I64, VT_I32] [VT_I32])
  , ("clock_res_get", FuncType [VT_I32, VT_I32] [VT_I32])
  , ("proc_exit", FuncType [VT_I32] [])
  ]

-- | Allowed Preview 2 stdio/clock/exit imports with their exact
-- core-module signatures.
p2Contracts :: [(String, String, FuncType)]
p2Contracts =
  [ ("wasi:cli/stdout@0.2.0", "get-stdout", FuncType [] [VT_I32])
  , ("wasi:clocks/wall-clock@0.2.0", "now", FuncType [] [VT_I64, VT_I32])
  , ("wasi:clocks/monotonic-clock@0.2.0", "now", FuncType [] [VT_I64])
  , ("wasi:cli/exit@0.2.0", "exit", FuncType [VT_I32] [])
  ]

-- | Look up a function type index in the ambient signature table.
-- Total: a single recursive descent (no partial @(!!)@); out-of-range
-- indices are refused fail-closed.
lookupSig :: [FuncType] -> Word32 -> Either String FuncType
lookupSig sigs tidx = go sigs tidx
  where
    go :: [FuncType] -> Word32 -> Either String FuncType
    go [] _ = abiErr "wasi type index out of range"
    go (sig : _) 0 = Right sig
    go (_ : rest) idx = go rest (idx - 1)

-- | Gate an import against the safe WASI envelope: the import must be
-- a function import from the Preview 1 module with an allowlisted
-- stdio/clock/exit name and exact signature, or from an allowlisted
-- Preview 2 @wasi:@ module interface.  Everything else is refused.
checkWasiEnvelope :: [FuncType] -> AbiImport -> Either String WasiProfile
checkWasiEnvelope sigs imp = case aiDesc imp of
  DescFunc tidx -> do
    sig <- lookupSig sigs tidx
    if aiModule imp == wasiP1Module
      then case lookup (aiName imp) p1Contracts of
        Nothing ->
          abiErr ("wasi envelope rejects preview1 " ++ aiName imp)
        Just want
          | sig == want -> Right WasiP1
          | otherwise ->
              abiErr ("wasi signature mismatch for " ++ aiName imp)
      else case [want | (modName, field, want) <- p2Contracts
                      , modName == aiModule imp
                      , field == aiName imp] of
        (want : _)
          | sig == want -> Right WasiP2
          | otherwise ->
              abiErr ("wasi signature mismatch for " ++ aiName imp)
        [] ->
          abiErr
            ("not a WASI envelope import " ++ aiModule imp ++ "." ++ aiName imp)
  _ -> abiErr "wasi envelope requires a func import"

-- | Validate a WASI file descriptor argument: only stdio 0, 1, 2.
checkFdArg :: Word32 -> Either String ()
checkFdArg fd
  | fd <= 2 = Right ()
  | otherwise = abiErr "fd out of stdio range"

-- | Validate a @proc_exit@\/@exit@ code: only 0-255.
checkExitCode :: Word32 -> Either String ()
checkExitCode code
  | code <= 255 = Right ()
  | otherwise = abiErr "exit code out of range"

-- Note [B11 linear ABI boundary validation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'validateExports' threads a growing @seen@ name list and tests
-- membership with 'elem': each export re-scans every earlier name,
-- so validation is quadratic in the export count.  'lookupSig' is
-- total (a single recursive descent, never partial @(!!)@), and the
-- Preview 2 contract search builds a filtered intermediate list
-- only to inspect its head.
-- The B11 validators below keep
-- every refusal byte-identical while running in one linear pass:
-- 'validateExportsB11' carries a 'Set' of already-seen names,
-- 'lookupSigB11' resolves the type index with a single recursive
-- descent, and 'checkWasiEnvelopeB11' searches the Preview 2
-- contracts with an explicit loop that allocates no intermediate
-- list (See Note [B11 linear ABI boundary validation]).

-- | Validate exports in one linear pass: names must be unique and
-- every index must land inside the matching per-kind count.
-- Refusals are byte-identical to 'validateExports'
-- (See Note [B11 linear ABI boundary validation]).
validateExportsB11 :: ExternCounts -> [AbiExport] -> Either String ()
validateExportsB11 counts = go Set.empty
  where
    go :: Set.Set String -> [AbiExport] -> Either String ()
    go _ [] = Right ()
    go seen (exp_ : rest)
      | Set.member (aeName exp_) seen =
          abiErr ("duplicate export name " ++ aeName exp_)
      | aeIndex exp_ >= countFor counts (aeKind exp_) =
          abiErr ("export index out of range for " ++ aeName exp_)
      | otherwise = go (Set.insert (aeName exp_) seen) rest

-- | Resolve one function type index with a single recursive
-- descent, matching the total reference 'lookupSig' exactly.
-- Refusals match 'lookupSig'
-- (See Note [B11 linear ABI boundary validation]).
lookupSigB11 :: [FuncType] -> Word32 -> Either String FuncType
lookupSigB11 sigs tidx = go sigs tidx
  where
    go :: [FuncType] -> Word32 -> Either String FuncType
    go [] _ = abiErr "wasi type index out of range"
    go (sig : rest) idx
      | idx == 0 = Right sig
      | otherwise = go rest (idx - 1)

-- | Gate an import against the safe WASI envelope with the same
-- accept\/refuse contract as 'checkWasiEnvelope', but the Preview
-- 2 search is an explicit loop over the contract table: no
-- filtered intermediate list is allocated and matching stops at
-- the first contract naming the same module and field
-- (See Note [B11 linear ABI boundary validation]).
checkWasiEnvelopeB11 :: [FuncType] -> AbiImport -> Either String WasiProfile
checkWasiEnvelopeB11 sigs imp = case aiDesc imp of
  DescFunc tidx -> do
    sig <- lookupSigB11 sigs tidx
    if aiModule imp == wasiP1Module
      then case lookup (aiName imp) p1Contracts of
        Nothing ->
          abiErr ("wasi envelope rejects preview1 " ++ aiName imp)
        Just want
          | sig == want -> Right WasiP1
          | otherwise ->
              abiErr ("wasi signature mismatch for " ++ aiName imp)
      else case findP2 (aiModule imp) (aiName imp) p2Contracts of
        Nothing ->
          abiErr
            ("not a WASI envelope import " ++ aiModule imp ++ "." ++ aiName imp)
        Just want
          | sig == want -> Right WasiP2
          | otherwise ->
              abiErr ("wasi signature mismatch for " ++ aiName imp)
  _ -> abiErr "wasi envelope requires a func import"
  where
    findP2 :: String -> String -> [(String, String, FuncType)] -> Maybe FuncType
    findP2 _ _ [] = Nothing
    findP2 modName field ((m, f, want) : rest)
      | m == modName && f == field = Just want
      | otherwise = findP2 modName field rest

-- Note [W276 deterministic multi-module linking]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Imports gathered from several linked modules arrive in collection
-- order, so declaration-order section emission (kept byte-identical
-- in 'encodeImportSection'\/'encodeExportSection' for their pinned
-- goldens) is not a function of the linked program.  The
-- deterministic twins sort imports by @(module, name, encoded
-- descriptor)@ and exports by @(name, kind byte, index)@.
-- 'mergeAbiImports' is the cross-module merge: exact duplicate
-- imports (same module, name, and descriptor, the same requirement
-- stated by two linked modules) collapse to one, while the same
-- @(module, name)@ with a different descriptor is a conflicting
-- link and refuses fail-closed with the @abi-import:@ prefix.
-- Duplicate export names refuse likewise (See Note [W276
-- deterministic multi-module linking] in 'WasmGcBinaryWriter' for
-- the module-level twin that also remaps function indices).

-- | Canonical ABI import order: @(module, name, encoded bytes)@.
sortAbiImports :: [AbiImport] -> [AbiImport]
sortAbiImports =
  sortBy (comparing (\imp -> (aiModule imp, aiName imp, encodeAbiImport imp)))

-- | Canonical ABI export order: @(name, kind byte, index)@.
sortAbiExports :: [AbiExport] -> [AbiExport]
sortAbiExports =
  sortBy (comparing (\exp_ -> (aeName exp_, abiKindByte (aeKind exp_), aeIndex exp_)))

-- | Merge imports from several modules deterministically: sort
-- canonically and collapse exact duplicates; the same
-- @(module, name)@ with differing descriptors refuses fail-closed.
mergeAbiImports :: [AbiImport] -> Either String [AbiImport]
mergeAbiImports = go . sortAbiImports
  where
    go [] = Right []
    go [only] = Right [only]
    go (first : second : rest)
      | first == second = go (first : rest)
      | (aiModule first, aiName first) == (aiModule second, aiName second) =
          abiErr ("duplicate import " ++ aiModule first ++ "." ++ aiName first)
      | otherwise = (first :) <$> go (second : rest)

-- | Deterministic import section: the merged, canonical import list
-- framed exactly like 'encodeImportSection'.
encodeImportSectionDeterministic :: [AbiImport] -> Either String ByteString
encodeImportSectionDeterministic imps = do
  merged <- mergeAbiImports imps
  Right (BS.pack (encodeSection secImportId (map encodeAbiImport merged)))

-- | Deterministic export section: canonical export order framed
-- exactly like 'encodeExportSection'; duplicate export names refuse
-- fail-closed.
encodeExportSectionDeterministic :: [AbiExport] -> Either String ByteString
encodeExportSectionDeterministic exps = do
  checkDup (sortAbiExports exps)
  Right (BS.pack (encodeSection secExportId (map encodeAbiExport (sortAbiExports exps))))
  where
    checkDup (a : b : rest)
      | aeName a == aeName b = abiErr ("duplicate export name " ++ aeName a)
      | otherwise = checkDup (b : rest)
    checkDup _ = Right ()

-- | Validate every import against the ambient signature table
-- (See Note [ABI import signature and reference bounds]): function
-- descriptors must resolve in the table via 'lookupSig', resolved
-- signatures and global descriptors must satisfy
-- 'checkAbiRefBound' lane-wise, table descriptors must satisfy
-- 'mkTableDesc', and one @(module, name)@ pair carrying two
-- incompatible resolved signatures refuses fail-closed.
checkImportSigs :: [FuncType] -> [AbiImport] -> Either String ()
checkImportSigs sigs = go []
  where
    go _ [] = Right ()
    go seen (imp : rest) = do
      sig <- resolve imp
      case lookup (aiModule imp, aiName imp) seen of
        Just prev
          | prev == sig -> go seen rest
          | otherwise ->
              abiErr
                ( "incompatible import signature for duplicate import "
                    ++ aiModule imp ++ "." ++ aiName imp
                )
        Nothing -> go (((aiModule imp, aiName imp), sig) : seen) rest
    resolve imp = case aiDesc imp of
      DescFunc tidx -> do
        sig <- lookupSig sigs tidx
        mapM_ checkValBound (ftParams sig ++ ftResults sig)
        Right (encodeFuncType sig)
      DescTable td -> do
        _ <- mkTableDesc (tdRef td) (tdMin td) (tdMax td)
        Right (encodeAbiDesc (aiDesc imp))
      DescMem _ _ -> Right (encodeAbiDesc (aiDesc imp))
      DescGlobal vt _ -> do
        checkValBound vt
        Right (encodeAbiDesc (aiDesc imp))
    checkValBound (VT_Ref r) = checkAbiRefBound r
    checkValBound _ = Right ()
