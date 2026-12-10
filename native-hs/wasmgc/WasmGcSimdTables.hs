-- SPDX-License-Identifier: Apache-2.0
-- | Batch 31 Slot 5C (Class M): WasmGC module-section and SIMD encoding
-- slice.
--
-- Covers the module sections the core 'WasmModule' (see 'WasmGcAst')
-- carries only as bare shapes, plus the core Wasm @v128@ SIMD prefix
-- immediates the core writer never emits:
--
-- * the typed globals section (id 6): @const@\/@var@ mutability with
--   constant initializer expressions (@i32.const@, @i64.const@,
--   @f64.const@, @ref.null@, @ref.func@, @global.get@ of an earlier
--   immutable global, @struct.new_default@).  Decoders thread the
--   initializer environment so forward references, self references,
--   @global.get@ of a mutable global, and init\/declared type
--   mismatches are refused fail-closed (no mutable-global init
--   cycles);
-- * active\/passive\/declarative element segments (id 9) and
--   active\/passive data segments (id 11) with deterministic binary
--   framing (@id + u32 length + vec payload@) and bounds checking
--   (function\/table\/memory index bounds, @i32@ offset typing, and
--   static active-data @offset + length <= memory size@ overflow
--   refusal);
-- * core Wasm @v128@ SIMD prefix (@0xFD@) encodings for @v128.const@,
--   @i8x16@\/@i64x2@\/@f64x2@ lane extract\/replace, and the three
--   wrapping lane-width @add@s, with fail-closed decoders refusing
--   out-of-range lane indices (@>= 16@ on @i8x16@ lanes, @>= 2@ on
--   @i64x2@\/@f64x2@ lanes), unknown sub-opcodes, and truncated
--   segment headers.
--
-- The binary layouts mirror 'WasmGcBinaryWriter' (sections as @id +
-- u32 length + vec payload@, value\/reference\/heap immediates as
-- single abstract bytes or @s33@ indices) and 'WasmGcAbiImport'
-- (nullable concrete references as @0x63@\/@0x64@ prefixes)
-- byte-for-byte on the shared shapes.  SIMD sub-opcode numbers follow
-- the finished Wasm SIMD proposal and were confirmed against an
-- independent oracle (node @WebAssembly.validate@ \/
-- @instantiate@: @i8x16.add = 110@ wraps 8-bit with no carry out of
-- the lane, @i64x2.add = 206@ carries into byte 4, @f64x2.add = 240@
-- maps @1.5 + 2.25@ to @3.75@, and out-of-range lanes fail
-- validation).  Pure specification\/emitter module only: no live
-- runtimes and no hand-coded benchmark kernels (INV-TEST-004 scope
-- discipline).
module WasmGcSimdTables
  ( GlobalMut (..)
  , GlobalInit (..)
  , GlobalDef (..)
  , GlobalEnv (..)
  , ElemMode (..)
  , ElemSeg (..)
  , DataMode (..)
  , DataSeg (..)
  , SimdLaneOp (..)
  , SimdArithOp (..)
  , SimdInstr (..)
  , globalSectionId
  , elemSectionId
  , dataSectionId
  , memSectionId
  , simdPrefix
  , simdConstOp
  , initType
  , checkGlobalDef
  , checkGlobals
  , encodeGlobalSection
  , decodeGlobalSection
  , checkElemSeg
  , encodeElemSection
  , decodeElemSection
  , checkDataSeg
  , encodeDataSection
  , decodeDataSection
  , checkSimd
  , encodeSimd
  , decodeSimdAt
  , decodeSimdAll
  , isUniformConst
  , isZeroConst
  , canonSimdTable
  , canonGlobalTable
  , remapGlobalInit
  , assembleSimdProbe
  , vecEntries
  , vecEntriesB3
  , encodeElemSectionB3
  ) where

import Data.Int (Int32, Int64)
import Data.Word (Word8, Word32)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL

import WasmGcAbiImport (encodeFuncType)
import WasmGcAst
  ( FuncType
  , HeapType (..)
  , RefType (..)
  , ValType (..)
  , gcStructNewDefault
  )
import qualified WasmGcLeb128 as L

-- ---------------------------------------------------------------------------
-- Error prefix
-- ---------------------------------------------------------------------------

-- | Attach the @simd-tables:@ prefix to any slice refusal.
simdErr :: String -> Either String a
simdErr msg = Left ("simd-tables: " ++ msg)

-- ---------------------------------------------------------------------------
-- Section ids and the SIMD prefix
-- ---------------------------------------------------------------------------

-- | The @global@ section id.
globalSectionId :: Word8
globalSectionId = 6

-- | The @elem@ section id.
elemSectionId :: Word8
elemSectionId = 9

-- | The @data@ section id.
dataSectionId :: Word8
dataSectionId = 11

-- | The @memory@ section id (used by the probe assembler only).
memSectionId :: Word8
memSectionId = 5

-- | The SIMD prefix byte: every @v128@ instruction starts with @0xFD@
-- followed by the sub-opcode as unsigned LEB128.
simdPrefix :: Word8
simdPrefix = 0xFD

-- | The @v128.const@ sub-opcode.
simdConstOp :: Word32
simdConstOp = 12

-- ---------------------------------------------------------------------------
-- Cursor readers
-- ---------------------------------------------------------------------------

-- | Read one byte at an offset, failing closed on truncation.
atOff :: ByteString -> Int -> Either String Word8
atOff bs off
  | off < 0 = simdErr "truncated immediate"
  | off >= BS.length bs = simdErr "truncated immediate"
  | otherwise = Right (BS.index bs off)

-- | Read an unsigned LEB128, relabelling codec failures as slice
-- refusals.
readU32At :: ByteString -> Int -> Either String (Word32, Int)
readU32At bs off = case L.decodeU32 bs off of
  Right pair -> Right pair
  Left err -> simdErr ("bad u32 (" ++ err ++ ")")

-- | Read a signed 32-bit LEB128.
readS32At :: ByteString -> Int -> Either String (Int32, Int)
readS32At bs off = case L.decodeS32 bs off of
  Right pair -> Right pair
  Left err -> simdErr ("bad s32 (" ++ err ++ ")")

-- | Read a signed 64-bit LEB128.
readS64At :: ByteString -> Int -> Either String (Int64, Int)
readS64At bs off = case L.decodeS64 bs off of
  Right pair -> Right pair
  Left err -> simdErr ("bad s64 (" ++ err ++ ")")

-- | Read a signed type index, refusing negative or out-of-range
-- values.
readS33At :: ByteString -> Int -> Either String (Word32, Int)
readS33At bs off = case L.decodeS33 bs off of
  Right (v, next)
    | v >= 0 && v < toInteger (maxBound :: Word32) ->
        Right (fromIntegral v, next)
    | otherwise -> simdErr "type index out of range"
  Left err -> simdErr ("bad s33 (" ++ err ++ ")")

-- | Read an IEEE-754 double (8 little-endian bytes).
readF64At :: ByteString -> Int -> Either String (Double, Int)
readF64At bs off = case L.decodeF64 bs off of
  Right pair -> Right pair
  Left err -> simdErr ("bad f64 (" ++ err ++ ")")

-- ---------------------------------------------------------------------------
-- Heap and value type codecs (mirror of the core writer)
-- ---------------------------------------------------------------------------

-- | The single abstract-heap byte for one core heap type.  Total over
-- all ten constructors, so encoding never fails silently.
absHeapByte :: HeapType -> Word8
absHeapByte HT_Any = 0x6E
absHeapByte HT_Eq = 0x6D
absHeapByte HT_I31 = 0x6C
absHeapByte HT_Struct = 0x6B
absHeapByte HT_Array = 0x6A
absHeapByte HT_Func = 0x70
absHeapByte HT_NoFunc = 0x73
absHeapByte HT_Extern = 0x6F
absHeapByte HT_NoExtern = 0x72
absHeapByte HT_Exn = 0x69
absHeapByte (HT_Var _) = 0x6E

-- | Decode one abstract-heap byte.  The exception-handling shapes
-- (@0x69@, @0x74@) belong to the exception slice, not to constant
-- initializers, and are refused here.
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
heapOfByte byte = simdErr ("bad heap type byte " ++ show byte)

-- | True for the nine abstract heap type bytes above.
isAbsHeapByte :: Word8 -> Bool
isAbsHeapByte byte = case heapOfByte byte of
  Right _ -> True
  Left _ -> False

-- | Encode a heap immediate: an abstract byte, or a concrete index as
-- @s33@.
encodeHeap :: HeapType -> [Word8]
encodeHeap (HT_Var t) = L.encodeS33 (toInteger t)
encodeHeap heap = [absHeapByte heap]

-- | Encode a value type: numeric single bytes, references as below.
encodeValType :: ValType -> [Word8]
encodeValType VT_I32 = [0x7F]
encodeValType VT_I64 = [0x7E]
encodeValType VT_F64 = [0x7C]
encodeValType (VT_Ref ref) = encodeRefType ref

-- | Encode a reference type: nullable concrete @(0x63, s33)@,
-- non-null concrete @(0x64, s33)@, nullable abstract as a single
-- byte, non-null abstract @(0x64, byte)@.  Mirrors the core writer.
encodeRefType :: RefType -> [Word8]
encodeRefType (RefType True (HT_Var t)) = [0x63] ++ L.encodeS33 (toInteger t)
encodeRefType (RefType False (HT_Var t)) = [0x64] ++ L.encodeS33 (toInteger t)
encodeRefType (RefType True heap) = [absHeapByte heap]
encodeRefType (RefType False heap) = [0x64, absHeapByte heap]

-- | Decode the heap tail after a @0x64@ non-null prefix: an abstract
-- heap byte, or a concrete @s33@ type index.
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
decodeValTypeAt :: ByteString -> Int -> Either String (ValType, Int)
decodeValTypeAt bs off = do
  byte <- atOff bs off
  case byte of
    0x7F -> Right (VT_I32, off + 1)
    0x7E -> Right (VT_I64, off + 1)
    0x7C -> Right (VT_F64, off + 1)
    0x63 -> do
      (idx, next) <- readS33At bs (off + 1)
      Right (VT_Ref (RefType True (HT_Var idx)), next)
    0x64 -> do
      (heap, next) <- decodeHeapTailAt bs (off + 1)
      Right (VT_Ref (RefType False heap), next)
    _
      | isAbsHeapByte byte -> do
          heap <- heapOfByte byte
          Right (VT_Ref (RefType True heap), off + 1)
      | otherwise -> simdErr ("bad valtype byte " ++ show byte)

-- ---------------------------------------------------------------------------
-- Typed globals
-- ---------------------------------------------------------------------------

-- | Global mutability: @0x00@ immutable (@const@), @0x01@ mutable
-- (@var@).
data GlobalMut
  = GConst
  | GVar
  deriving (Eq, Show)

-- | A constant initializer expression.  By construction every
-- constructor is a valid constant expression; 'initType' pins the
-- exact result type and 'checkGlobalDef' enforces the scope rules
-- (no forward references, no mutable captures).
data GlobalInit
  = GiI32 Int32
  | GiI64 Int64
  | GiF64 Double
  | GiRefNull HeapType
  | GiRefFunc Word32
  | GiGlobalGet Word32
  | GiStructNewDefault Word32
  deriving (Eq, Show)

-- | A global definition: mutability, declared type, initializer.
data GlobalDef = GlobalDef
  { gdMut :: GlobalMut
  , gdType :: ValType
  , gdInit :: GlobalInit
  } deriving (Eq, Show)

-- | The ambient scope for checking an initializer: the type and
-- function table bounds plus the @(type, mutability)@ of every global
-- visible at that point (imports first, then earlier-defined globals
-- in declaration order).  Because only earlier globals are listed,
-- forward and self references are unrepresentable.
data GlobalEnv = GlobalEnv
  { geTypes :: Word32
  , geFuncs :: Word32
  , geKnown :: [(ValType, GlobalMut)]
  } deriving (Eq, Show)

-- | Look up one known global by absolute index.
knownAt :: [(ValType, GlobalMut)] -> Word32 -> Maybe (ValType, GlobalMut)
knownAt [] _ = Nothing
knownAt (entry : _) 0 = Just entry
knownAt (_ : rest) n = knownAt rest (n - 1)

-- | Encode one constant initializer expression.
encodeInit :: GlobalInit -> [Word8]
encodeInit (GiI32 v) = [0x41] ++ L.encodeS32 v
encodeInit (GiI64 v) = [0x42] ++ L.encodeS64 v
encodeInit (GiF64 d) = [0x44] ++ L.encodeF64 d
encodeInit (GiRefNull heap) = [0xD0] ++ encodeHeap heap
encodeInit (GiRefFunc func) = [0xD2] ++ L.encodeU32 func
encodeInit (GiGlobalGet global) = [0x23] ++ L.encodeU32 global
encodeInit (GiStructNewDefault typeIdx) =
  [0xFB] ++ L.encodeU32 gcStructNewDefault ++ L.encodeU32 typeIdx

-- | Decode one constant initializer expression at an offset (without
-- the trailing @0x0B@ end opcode, which the owning section reads).
decodeInitAt :: ByteString -> Int -> Either String (GlobalInit, Int)
decodeInitAt bs off = do
  byte <- atOff bs off
  case byte of
    0x41 -> do
      (v, next) <- readS32At bs (off + 1)
      Right (GiI32 v, next)
    0x42 -> do
      (v, next) <- readS64At bs (off + 1)
      Right (GiI64 v, next)
    0x44 -> do
      (d, next) <- readF64At bs (off + 1)
      Right (GiF64 d, next)
    0xD0 -> do
      (heap, next) <- decodeInitHeapAt bs (off + 1)
      Right (GiRefNull heap, next)
    0xD2 -> do
      (func, next) <- readU32At bs (off + 1)
      Right (GiRefFunc func, next)
    0x23 -> do
      (global, next) <- readU32At bs (off + 1)
      Right (GiGlobalGet global, next)
    0xFB -> do
      (sub, afterSub) <- readU32At bs (off + 1)
      if sub /= gcStructNewDefault
        then simdErr ("bad struct init sub-opcode " ++ show sub)
        else do
          (typeIdx, next) <- readU32At bs afterSub
          Right (GiStructNewDefault typeIdx, next)
    _ -> simdErr ("bad init opcode " ++ show byte)

-- | Decode the heap operand of @ref.null@: an abstract heap byte or a
-- concrete @s33@ type index.
decodeInitHeapAt :: ByteString -> Int -> Either String (HeapType, Int)
decodeInitHeapAt bs off = do
  byte <- atOff bs off
  if isAbsHeapByte byte
    then do
      heap <- heapOfByte byte
      Right (heap, off + 1)
    else do
      (idx, next) <- readS33At bs off
      Right (HT_Var idx, next)

-- | The exact result type of one initializer in an environment:
-- numerics by opcode, @ref.null@ as the nullable heap shape,
-- @ref.func@ as non-null @funcref@, @global.get@ as the known
-- global's type (refusing indexes past the visible prefix, which
-- covers forward and self references), and @struct.new_default@ as
-- the non-null concrete type (refusing indexes past the type table).
initType :: GlobalEnv -> GlobalInit -> Either String ValType
initType _ (GiI32 _) = Right VT_I32
initType _ (GiI64 _) = Right VT_I64
initType _ (GiF64 _) = Right VT_F64
initType env (GiRefNull heap) = do
  checkHeapBound env heap
  Right (VT_Ref (RefType True heap))
initType env (GiRefFunc func)
  | func < geFuncs env = Right (VT_Ref (RefType False HT_Func))
  | otherwise = simdErr "ref.func index out of range"
initType env (GiGlobalGet global) = case knownAt (geKnown env) global of
  Just (valType, _) -> Right valType
  Nothing -> simdErr "global.get index out of range"
initType env (GiStructNewDefault typeIdx)
  | typeIdx < geTypes env =
      Right (VT_Ref (RefType False (HT_Var typeIdx)))
  | otherwise = simdErr "struct.new_default type index out of range"

-- | Refuse concrete heap references past the type table.  Abstract
-- shapes are always in scope.
checkHeapBound :: GlobalEnv -> HeapType -> Either String ()
checkHeapBound env (HT_Var typeIdx)
  | typeIdx < geTypes env = Right ()
  | otherwise = simdErr "heap type index out of range"
checkHeapBound _ _ = Right ()

-- | Check one global definition: the initializer result type must
-- match the declared type exactly, and a @global.get@ initializer
-- must capture an immutable global (a mutable capture is a
-- mutable-global init cycle and is refused).
checkGlobalDef :: GlobalEnv -> GlobalDef -> Either String ()
checkGlobalDef env def = do
  gotType <- initType env (gdInit def)
  if gotType /= gdType def
    then simdErr "global init type mismatch"
    else case gdInit def of
      GiGlobalGet global -> case knownAt (geKnown env) global of
        Just (_, GConst) -> Right ()
        Just (_, GVar) ->
          simdErr "global.get of mutable global in const init"
        Nothing -> simdErr "global.get index out of range"
      _ -> Right ()

-- | Check a declaration-ordered global list, threading the visible
-- prefix so each initializer sees only earlier globals.
checkGlobals :: GlobalEnv -> [GlobalDef] -> Either String [(ValType, GlobalMut)]
checkGlobals env = go (geKnown env)
  where
    go known [] = Right known
    go known (def : rest) = do
      checkGlobalDef (env { geKnown = known }) def
      go (known ++ [(gdType def, gdMut def)]) rest

-- | Encode one global: valtype, mutability byte, init expression,
-- @0x0B@ end.
encodeGlobalDef :: GlobalDef -> [Word8]
encodeGlobalDef def =
  encodeValType (gdType def)
    ++ [if gdMut def == GVar then 0x01 else 0x00]
    ++ encodeInit (gdInit def)
    ++ [0x0B]

-- | Encode the global section for a declaration-ordered global list.
encodeGlobalSection :: [GlobalDef] -> ByteString
encodeGlobalSection defs = BS.pack section
  where
    payload = L.encodeU32 (fromIntegral (length defs))
      ++ concatMap encodeGlobalDef defs
    section = [globalSectionId]
      ++ L.encodeU32 (fromIntegral (length payload))
      ++ payload

-- | Decode one global at an offset: valtype, mutability byte, init
-- expression, @0x0B@ end.
decodeGlobalDefAt :: ByteString -> Int -> Either String (GlobalDef, Int)
decodeGlobalDefAt bs off = do
  (valType, afterType) <- decodeValTypeAt bs off
  mutByte <- atOff bs afterType
  mut <- case mutByte of
    0x00 -> Right GConst
    0x01 -> Right GVar
    _ -> simdErr ("bad global mutability " ++ show mutByte)
  (init_, afterInit) <- decodeInitAt bs (afterType + 1)
  endByte <- atOff bs afterInit
  if endByte /= 0x0B
    then simdErr "missing end opcode in global init"
    else Right (GlobalDef mut valType init_, afterInit + 1)

-- | Decode a global section, threading the visible prefix and
-- checking every definition (forward references, mutable captures,
-- and type mismatches are refused).
decodeGlobalSection :: GlobalEnv -> ByteString -> Either String [GlobalDef]
decodeGlobalSection env bs = do
  gotId <- atOff bs 0
  if gotId /= globalSectionId
    then simdErr ("want global section id 6, got " ++ show gotId)
    else do
      (payloadLen, afterLen) <- readU32At bs 1
      let end = afterLen + fromIntegral payloadLen
      if end > BS.length bs
        then simdErr "truncated global section"
        else if end < BS.length bs
          then simdErr "trailing bytes after global section"
          else do
            let payload =
                  BS.take (fromIntegral payloadLen) (BS.drop afterLen bs)
            (count, afterCount) <- readU32At payload 0
            (defs, final) <- decodeGlobalsAt env payload afterCount count
            if final == BS.length payload
              then Right defs
              else simdErr "trailing bytes in global section"

-- | Decode @count@ globals, threading the visible prefix through the
-- payload slice and checking each definition as it is decoded.
decodeGlobalsAt
  :: GlobalEnv -> ByteString -> Int -> Word32 -> Either String ([GlobalDef], Int)
decodeGlobalsAt _ _ off 0 = Right ([], off)
decodeGlobalsAt env bs off count = do
  (def, mid) <- decodeGlobalDefAt bs off
  checkGlobalDef env def
  let envNext = env { geKnown = geKnown env ++ [(gdType def, gdMut def)] }
  (defs, final) <- decodeGlobalsAt envNext bs mid (count - 1)
  Right (def : defs, final)

-- ---------------------------------------------------------------------------
-- Element segments
-- ---------------------------------------------------------------------------

-- | An element segment mode: an active segment copies its function
-- vector into a table at the @i32@ offset expression, a passive
-- segment waits for @table.init@, and a declarative segment only
-- declares its functions.
data ElemMode
  = ElemActive Word32 GlobalInit
  | ElemPassive
  | ElemDeclarative
  deriving (Eq, Show)

-- | An element segment over @funcref@ functions.
data ElemSeg = ElemSeg
  { esMode :: ElemMode
  , esFuncs :: [Word32]
  } deriving (Eq, Show)

-- | Encode one @funcref@ vector: element-kind @0x00@ plus the
-- function index vector.
encodeFuncVec :: [Word32] -> [Word8]
encodeFuncVec funcs = [0x00] ++ vecU32 funcs

-- | Encode one @u32@ vector: count plus items.
vecU32 :: [Word32] -> [Word8]
vecU32 items =
  L.encodeU32 (fromIntegral (length items)) ++ concatMap L.encodeU32 items

-- | Decode one @u32@ vector at an offset.
decodeVecU32At :: ByteString -> Int -> Either String ([Word32], Int)
decodeVecU32At bs off = do
  (count, afterCount) <- readU32At bs off
  decodeItemsAt afterCount count
  where
    decodeItemsAt pos 0 = Right ([], pos)
    decodeItemsAt pos remaining = do
      (item, mid) <- readU32At bs pos
      (items, final) <- decodeItemsAt mid (remaining - 1)
      Right (item : items, final)

-- | Decode an offset expression: a constant initializer followed by
-- the @0x0B@ end opcode.
decodeOffsetAt :: ByteString -> Int -> Either String (GlobalInit, Int)
decodeOffsetAt bs off = do
  (init_, afterInit) <- decodeInitAt bs off
  endByte <- atOff bs afterInit
  if endByte /= 0x0B
    then simdErr "missing end opcode in segment offset"
    else Right (init_, afterInit + 1)

-- | Check one element segment: every function index must land inside
-- the function table, the active table index must land inside the
-- table table, and the active offset must be an @i32@ constant
-- expression.
checkElemSeg :: GlobalEnv -> Word32 -> Word32 -> ElemSeg -> Either String ()
checkElemSeg env funcCount tableCount seg = do
  mapM_ checkFunc (esFuncs seg)
  case esMode seg of
    ElemActive table off -> do
      if table < tableCount
        then Right ()
        else simdErr "elem table index out of range"
      offType <- initType env off
      if offType == VT_I32
        then Right ()
        else simdErr "elem offset must be i32"
    ElemPassive -> Right ()
    ElemDeclarative -> Right ()
  where
    checkFunc func
      | func < funcCount = Right ()
      | otherwise = simdErr "elem func index out of range"

-- | Encode one element segment.  The active form for table 0 is the
-- compact flag @0x00@ shape; other tables use flag @0x02@ with an
-- explicit table index; passive and declarative segments use flags
-- @0x01@ and @0x03@ with the @funcref@ element kind.
encodeElemSeg :: ElemSeg -> [Word8]
encodeElemSeg (ElemSeg (ElemActive table off) funcs)
  | table == 0 =
      [0x00] ++ encodeInit off ++ [0x0B] ++ vecU32 funcs
  | otherwise =
      [0x02] ++ L.encodeU32 table ++ encodeInit off ++ [0x0B]
        ++ encodeFuncVec funcs
encodeElemSeg (ElemSeg ElemPassive funcs) = [0x01] ++ encodeFuncVec funcs
encodeElemSeg (ElemSeg ElemDeclarative funcs) =
  [0x03] ++ encodeFuncVec funcs

-- | Encode the element section for a segment list.
encodeElemSection :: [ElemSeg] -> ByteString
encodeElemSection segs = BS.pack section
  where
    payload = L.encodeU32 (fromIntegral (length segs))
      ++ concatMap encodeElemSeg segs
    section = [elemSectionId]
      ++ L.encodeU32 (fromIntegral (length payload))
      ++ payload

-- | Decode one element segment at an offset, then check it against
-- the function and table bounds.
decodeElemSegAt
  :: GlobalEnv -> Word32 -> Word32 -> ByteString -> Int
  -> Either String (ElemSeg, Int)
decodeElemSegAt env funcCount tableCount bs off = do
  flag <- atOff bs off
  (seg, next) <- case flag of
    0x00 -> do
      (init_, afterInit) <- decodeOffsetAt bs (off + 1)
      (funcs, afterFuncs) <- decodeVecU32At bs afterInit
      Right (ElemSeg (ElemActive 0 init_) funcs, afterFuncs)
    0x02 -> do
      (table, afterTable) <- readU32At bs (off + 1)
      (init_, afterInit) <- decodeOffsetAt bs afterTable
      kind <- atOff bs afterInit
      if kind /= 0x00
        then simdErr ("bad elem kind " ++ show kind)
        else do
          (funcs, afterFuncs) <- decodeVecU32At bs (afterInit + 1)
          Right (ElemSeg (ElemActive table init_) funcs, afterFuncs)
    0x01 -> do
      (seg_, afterSeg) <- decodeKindVecAt bs (off + 1) ElemPassive
      Right (seg_, afterSeg)
    0x03 -> do
      (seg_, afterSeg) <- decodeKindVecAt bs (off + 1) ElemDeclarative
      Right (seg_, afterSeg)
    _ -> simdErr ("bad elem segment flag " ++ show flag)
  checkElemSeg env funcCount tableCount seg
  Right (seg, next)

-- | Decode an element-kind-prefixed function vector (@0x00@ funcref
-- plus @vec(funcidx)@) and wrap it in the given mode.
decodeKindVecAt
  :: ByteString -> Int -> ElemMode -> Either String (ElemSeg, Int)
decodeKindVecAt bs off mode = do
  kind <- atOff bs off
  if kind /= 0x00
    then simdErr ("bad elem kind " ++ show kind)
    else do
      (funcs, next) <- decodeVecU32At bs (off + 1)
      Right (ElemSeg mode funcs, next)

-- | Decode an element section, checking every segment against the
-- function and table bounds.
decodeElemSection
  :: GlobalEnv -> Word32 -> Word32 -> ByteString -> Either String [ElemSeg]
decodeElemSection env funcCount tableCount bs = do
  gotId <- atOff bs 0
  if gotId /= elemSectionId
    then simdErr ("want elem section id 9, got " ++ show gotId)
    else do
      (payloadLen, afterLen) <- readU32At bs 1
      let end = afterLen + fromIntegral payloadLen
      if end > BS.length bs
        then simdErr "truncated elem section"
        else if end < BS.length bs
          then simdErr "trailing bytes after elem section"
          else do
            let payload =
                  BS.take (fromIntegral payloadLen) (BS.drop afterLen bs)
            (count, afterCount) <- readU32At payload 0
            (segs, final) <-
              decodeElemsAt env funcCount tableCount payload afterCount count
            if final == BS.length payload
              then Right segs
              else simdErr "trailing bytes in elem section"

-- | Decode @count@ element segments, threading the offset through
-- the payload slice.
decodeElemsAt
  :: GlobalEnv -> Word32 -> Word32 -> ByteString -> Int -> Word32
  -> Either String ([ElemSeg], Int)
decodeElemsAt _ _ _ _ off 0 = Right ([], off)
decodeElemsAt env funcCount tableCount bs off count = do
  (seg, mid) <- decodeElemSegAt env funcCount tableCount bs off
  (segs, final) <- decodeElemsAt env funcCount tableCount bs mid (count - 1)
  Right (seg : segs, final)

-- ---------------------------------------------------------------------------
-- Data segments
-- ---------------------------------------------------------------------------

-- | A data segment mode: an active segment copies its bytes into a
-- memory at the @i32@ offset expression, a passive segment waits for
-- @memory.init@.
data DataMode
  = DataActive Word32 GlobalInit
  | DataPassive
  deriving (Eq, Show)

-- | A data segment: its mode plus the raw bytes.
data DataSeg = DataSeg
  { dsMode :: DataMode
  , dsBytes :: ByteString
  } deriving (Eq, Show)

-- | Encode one byte vector: count plus raw bytes.
encodeByteVec :: ByteString -> [Word8]
encodeByteVec bytes =
  L.encodeU32 (fromIntegral (BS.length bytes)) ++ BS.unpack bytes

-- | Decode one byte vector at an offset, failing closed when the
-- declared length overruns the input.
decodeByteVecAt :: ByteString -> Int -> Either String (ByteString, Int)
decodeByteVecAt bs off = do
  (len, afterLen) <- readU32At bs off
  let end = afterLen + fromIntegral len
  if end > BS.length bs
    then simdErr "truncated data bytes"
    else Right (BS.take (fromIntegral len) (BS.drop afterLen bs), end)

-- | Check one data segment: the active memory index must land inside
-- the memory table, the offset must be an @i32@ constant expression,
-- and a statically known @i32.const@ offset must satisfy @offset +
-- length <= memory size@.
checkDataSeg
  :: GlobalEnv -> Word32 -> Word32 -> DataSeg -> Either String ()
checkDataSeg env memCount memBytes seg = case dsMode seg of
  DataActive mem off -> do
    if mem < memCount
      then Right ()
      else simdErr "data memory index out of range"
    offType <- initType env off
    if offType /= VT_I32
      then simdErr "data offset must be i32"
      else case off of
        GiI32 base
          | base >= 0
          , toInteger base + toInteger (BS.length (dsBytes seg))
              <= toInteger memBytes -> Right ()
          | otherwise -> simdErr "data segment out of bounds"
        _ -> Right ()
  DataPassive -> Right ()

-- | Encode one data segment.  The active form for memory 0 is the
-- compact flag @0x00@ shape; other memories use flag @0x02@ with an
-- explicit memory index; passive segments use flag @0x01@.
encodeDataSeg :: DataSeg -> [Word8]
encodeDataSeg (DataSeg (DataActive mem off) bytes)
  | mem == 0 = [0x00] ++ encodeInit off ++ [0x0B] ++ encodeByteVec bytes
  | otherwise =
      [0x02] ++ L.encodeU32 mem ++ encodeInit off ++ [0x0B]
        ++ encodeByteVec bytes
encodeDataSeg (DataSeg DataPassive bytes) =
  [0x01] ++ encodeByteVec bytes

-- | Encode the data section for a segment list.
encodeDataSection :: [DataSeg] -> ByteString
encodeDataSection segs = BS.pack section
  where
    payload = L.encodeU32 (fromIntegral (length segs))
      ++ concatMap encodeDataSeg segs
    section = [dataSectionId]
      ++ L.encodeU32 (fromIntegral (length payload))
      ++ payload

-- | Decode one data segment at an offset, then check it against the
-- memory bounds.
decodeDataSegAt
  :: GlobalEnv -> Word32 -> Word32 -> ByteString -> Int
  -> Either String (DataSeg, Int)
decodeDataSegAt env memCount memBytes bs off = do
  flag <- atOff bs off
  (seg, next) <- case flag of
    0x00 -> do
      (init_, afterInit) <- decodeOffsetAt bs (off + 1)
      (bytes, afterBytes) <- decodeByteVecAt bs afterInit
      Right (DataSeg (DataActive 0 init_) bytes, afterBytes)
    0x02 -> do
      (mem, afterMem) <- readU32At bs (off + 1)
      (init_, afterInit) <- decodeOffsetAt bs afterMem
      (bytes, afterBytes) <- decodeByteVecAt bs afterInit
      Right (DataSeg (DataActive mem init_) bytes, afterBytes)
    0x01 -> do
      (bytes, afterBytes) <- decodeByteVecAt bs (off + 1)
      Right (DataSeg DataPassive bytes, afterBytes)
    _ -> simdErr ("bad data segment flag " ++ show flag)
  checkDataSeg env memCount memBytes seg
  Right (seg, next)

-- | Decode a data section, checking every segment against the memory
-- bounds.
decodeDataSection
  :: GlobalEnv -> Word32 -> Word32 -> ByteString -> Either String [DataSeg]
decodeDataSection env memCount memBytes bs = do
  gotId <- atOff bs 0
  if gotId /= dataSectionId
    then simdErr ("want data section id 11, got " ++ show gotId)
    else do
      (payloadLen, afterLen) <- readU32At bs 1
      let end = afterLen + fromIntegral payloadLen
      if end > BS.length bs
        then simdErr "truncated data section"
        else if end < BS.length bs
          then simdErr "trailing bytes after data section"
          else do
            let payload =
                  BS.take (fromIntegral payloadLen) (BS.drop afterLen bs)
            (count, afterCount) <- readU32At payload 0
            (segs, final) <-
              decodeDatasAt env memCount memBytes payload afterCount count
            if final == BS.length payload
              then Right segs
              else simdErr "trailing bytes in data section"

-- | Decode @count@ data segments, threading the offset through the
-- payload slice.
decodeDatasAt
  :: GlobalEnv -> Word32 -> Word32 -> ByteString -> Int -> Word32
  -> Either String ([DataSeg], Int)
decodeDatasAt _ _ _ _ off 0 = Right ([], off)
decodeDatasAt env memCount memBytes bs off count = do
  (seg, mid) <- decodeDataSegAt env memCount memBytes bs off
  (segs, final) <- decodeDatasAt env memCount memBytes bs mid (count - 1)
  Right (seg : segs, final)

-- ---------------------------------------------------------------------------
-- Core Wasm v128 SIMD encodings
-- ---------------------------------------------------------------------------

-- | One lane operation: @i8x16@ extract (signed\/unsigned) and
-- replace, @i64x2@ extract and replace, @f64x2@ extract and replace.
-- The sub-opcode determines the shape, so decoding is total over
-- the eight lane sub-opcodes.
data SimdLaneOp
  = I8x16ExtractS Word8
  | I8x16ExtractU Word8
  | I8x16Replace Word8
  | I64x2Extract Word8
  | I64x2Replace Word8
  | F64x2Extract Word8
  | F64x2Replace Word8
  deriving (Eq, Show)

-- | One wrapping lane-width addition: @i8x16.add@ (110), @i64x2.add@
-- (206), @f64x2.add@ (240).
data SimdArithOp
  = I8x16Add
  | I64x2Add
  | F64x2Add
  deriving (Eq, Show)

-- | One SIMD instruction in this slice: a 16-byte @v128.const@, a
-- lane extract\/replace with its lane index, or a lane-width add.
data SimdInstr
  = SimdConst [Word8]
  | SimdLanes SimdLaneOp
  | SimdArith SimdArithOp
  deriving (Eq, Show)

-- | The sub-opcode of one lane operation.
laneSubOp :: SimdLaneOp -> Word32
laneSubOp (I8x16ExtractS _) = 21
laneSubOp (I8x16ExtractU _) = 22
laneSubOp (I8x16Replace _) = 23
laneSubOp (I64x2Extract _) = 29
laneSubOp (I64x2Replace _) = 30
laneSubOp (F64x2Extract _) = 33
laneSubOp (F64x2Replace _) = 34

-- | The sub-opcode of one lane-width addition.
arithSubOp :: SimdArithOp -> Word32
arithSubOp I8x16Add = 110
arithSubOp I64x2Add = 206
arithSubOp F64x2Add = 240

-- | The lane index carried by one lane operation.
laneIndex :: SimdLaneOp -> Word8
laneIndex (I8x16ExtractS lane) = lane
laneIndex (I8x16ExtractU lane) = lane
laneIndex (I8x16Replace lane) = lane
laneIndex (I64x2Extract lane) = lane
laneIndex (I64x2Replace lane) = lane
laneIndex (F64x2Extract lane) = lane
laneIndex (F64x2Replace lane) = lane

-- | The exclusive lane bound of one lane sub-opcode: 16 lanes for
-- the @i8x16@ shape, 2 lanes for @i64x2@\/@f64x2@.
laneBound :: Word32 -> Word8
laneBound sub
  | sub == 21 || sub == 22 || sub == 23 = 16
  | otherwise = 2

-- | Check one SIMD instruction without decoding it: @v128.const@
-- needs exactly 16 bytes and every lane index must land inside its
-- shape's bound.
checkSimd :: SimdInstr -> Either String ()
checkSimd (SimdConst bytes)
  | length bytes == 16 = Right ()
  | otherwise = simdErr "v128.const needs 16 bytes"
checkSimd (SimdLanes op)
  | laneIndex op < laneBound (laneSubOp op) = Right ()
  | otherwise = simdErr "lane index out of range"
checkSimd (SimdArith _) = Right ()

-- | Encode one SIMD instruction: @0xFD@, the sub-opcode as unsigned
-- LEB128, then the immediate (16 bytes, one lane byte, or nothing).
encodeSimd :: SimdInstr -> [Word8]
encodeSimd (SimdConst bytes) =
  [simdPrefix] ++ L.encodeU32 simdConstOp ++ bytes
encodeSimd (SimdLanes op) =
  [simdPrefix] ++ L.encodeU32 (laneSubOp op) ++ [laneIndex op]
encodeSimd (SimdArith op) = [simdPrefix] ++ L.encodeU32 (arithSubOp op)

-- | Decode one lane index, refusing indices at or past the shape's
-- exclusive bound.
decodeLaneAt :: ByteString -> Int -> Word8 -> Either String (Word8, Int)
decodeLaneAt bs off bound = do
  lane <- atOff bs off
  if lane < bound
    then Right (lane, off + 1)
    else simdErr "lane index out of range"

-- | Decode one SIMD instruction at an offset, failing closed on a
-- wrong prefix, an unknown sub-opcode, an out-of-range lane index,
-- or a truncated immediate.
decodeSimdAt :: ByteString -> Int -> Either String (SimdInstr, Int)
decodeSimdAt bs off = do
  prefix <- atOff bs off
  if prefix /= simdPrefix
    then simdErr ("want SIMD prefix 0xFD, got " ++ show prefix)
    else do
      (sub, afterSub) <- readU32At bs (off + 1)
      case sub of
        12 -> do
          let end = afterSub + 16
          if end > BS.length bs
            then simdErr "truncated v128.const"
            else Right
              ( SimdConst [BS.index bs i | i <- [afterSub .. end - 1]]
              , end
              )
        21 -> do
          (lane, next) <- decodeLaneAt bs afterSub 16
          Right (SimdLanes (I8x16ExtractS lane), next)
        22 -> do
          (lane, next) <- decodeLaneAt bs afterSub 16
          Right (SimdLanes (I8x16ExtractU lane), next)
        23 -> do
          (lane, next) <- decodeLaneAt bs afterSub 16
          Right (SimdLanes (I8x16Replace lane), next)
        29 -> do
          (lane, next) <- decodeLaneAt bs afterSub 2
          Right (SimdLanes (I64x2Extract lane), next)
        30 -> do
          (lane, next) <- decodeLaneAt bs afterSub 2
          Right (SimdLanes (I64x2Replace lane), next)
        33 -> do
          (lane, next) <- decodeLaneAt bs afterSub 2
          Right (SimdLanes (F64x2Extract lane), next)
        34 -> do
          (lane, next) <- decodeLaneAt bs afterSub 2
          Right (SimdLanes (F64x2Replace lane), next)
        110 -> Right (SimdArith I8x16Add, afterSub)
        206 -> Right (SimdArith I64x2Add, afterSub)
        240 -> Right (SimdArith F64x2Add, afterSub)
        _ -> simdErr ("unknown SIMD sub-opcode " ++ show sub)

-- | Decode a whole SIMD byte string into instructions, refusing
-- trailing bytes.
decodeSimdAll :: ByteString -> Either String [SimdInstr]
decodeSimdAll bs = go 0
  where
    go pos
      | pos == BS.length bs = Right []
      | pos > BS.length bs = simdErr "trailing bytes in SIMD stream"
      | otherwise = do
          (instr, next) <- decodeSimdAt bs pos
          instrs <- go next
          Right (instr : instrs)

-- Note [B3 SIMD descriptor canonicalization]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Three general, workload-blind canonicalizations over the section
-- and SIMD descriptor tables (the section emission order itself
-- stays byte-identical, See Note [Deterministic section order] in
-- 'WasmGcWitComponent'):
--
-- * 'isUniformConst' recognizes a @v128.const@ whose sixteen bytes
--   all carry the same lane (and 'isZeroConst' its all-zero
--   member): such a constant is one splat descriptor, never sixteen
--   independent lane decisions;
-- * 'canonSimdTable' deduplicates identical 'SimdInstr' descriptors
--   into dense first-occurrence order with a use-site remap (the
--   same pooling shape as the callback signature table), so
--   repeated vector forms share one canonical index;
-- * 'canonGlobalTable' deduplicates exact-duplicate 'GlobalDef'
--   entries into dense first-occurrence order with an old-to-new
--   index remap, and 'remapGlobalInit' rewrites 'GiGlobalGet'
--   uses through that remap (type indices in
--   'GiStructNewDefault' live in type space and pass through
--   unchanged).  Every other initializer passes through
--   untouched.
--
-- All three are total and idempotent, name no workload shape, and
-- only remove descriptors: every survivor re-admits under
-- 'checkSimd' and 'checkGlobalDef'.

-- | The lane byte of a uniform 16-byte constant, if every lane
-- carries the same byte.
-- (See Note [B3 SIMD descriptor canonicalization]).
constLaneOf :: [Word8] -> Maybe Word8
constLaneOf [] = Nothing
constLaneOf (first : rest)
  | length rest /= 15 = Nothing
  | all (== first) rest = Just first
  | otherwise = Nothing

-- | True for a @v128.const@ whose sixteen bytes all carry the same
-- lane: one splat descriptor rather than sixteen lane decisions
-- (See Note [B3 SIMD descriptor canonicalization]).
isUniformConst :: SimdInstr -> Bool
isUniformConst (SimdConst bytes) = case constLaneOf bytes of
  Just _ -> True
  Nothing -> False
isUniformConst (SimdLanes _) = False
isUniformConst (SimdArith _) = False

-- | True for the all-zero @v128.const@: the zero identity of the
-- uniform-constant family.
-- (See Note [B3 SIMD descriptor canonicalization]).
isZeroConst :: SimdInstr -> Bool
isZeroConst (SimdConst bytes) =
  length bytes == 16 && all (== 0) bytes
isZeroConst (SimdLanes _) = False
isZeroConst (SimdArith _) = False

-- | Look one descriptor up in a dense canonical table, returning its
-- first-occurrence index.
indexOfSimd :: SimdInstr -> [SimdInstr] -> Maybe Int
indexOfSimd _ [] = Nothing
indexOfSimd want (instr : rest)
  | want == instr = Just 0
  | otherwise = fmap (1 +) (indexOfSimd want rest)

-- | Deduplicate identical 'SimdInstr' descriptors into dense
-- first-occurrence order with a use-site remap: the returned table
-- holds each distinct descriptor once, and the returned indices map
-- every input position onto its canonical slot.
-- (See Note [B3 SIMD descriptor canonicalization]).
canonSimdTable :: [SimdInstr] -> ([SimdInstr], [Int])
canonSimdTable instrs = go instrs []
  where
    go :: [SimdInstr] -> [SimdInstr] -> ([SimdInstr], [Int])
    go [] uniq = (uniq, [])
    go (instr : rest) uniq = case indexOfSimd instr uniq of
      Just idx ->
        let (uniqNext, remap) = go rest uniq
        in (uniqNext, idx : remap)
      Nothing ->
        let idx = length uniq
            (uniqNext, remap) = go rest (uniq ++ [instr])
        in (uniqNext, idx : remap)

-- | Look one global definition up in a dense canonical table,
-- returning its first-occurrence index.
indexOfGlobal :: GlobalDef -> [GlobalDef] -> Maybe Int
indexOfGlobal _ [] = Nothing
indexOfGlobal want (def : rest)
  | want == def = Just 0
  | otherwise = fmap (1 +) (indexOfGlobal want rest)

-- | Deduplicate exact-duplicate 'GlobalDef' entries into dense
-- first-occurrence order with an old-to-new index remap: the
-- returned table holds each distinct definition once, and the
-- returned indices map every input position onto its canonical
-- slot.  Callers rewrite 'GiGlobalGet' uses through
-- 'remapGlobalInit'.
-- (See Note [B3 SIMD descriptor canonicalization]).
canonGlobalTable :: [GlobalDef] -> ([GlobalDef], [Int])
canonGlobalTable defs = go defs []
  where
    go :: [GlobalDef] -> [GlobalDef] -> ([GlobalDef], [Int])
    go [] uniq = (uniq, [])
    go (def : rest) uniq = case indexOfGlobal def uniq of
      Just idx ->
        let (uniqNext, remap) = go rest uniq
        in (uniqNext, idx : remap)
      Nothing ->
        let idx = length uniq
            (uniqNext, remap) = go rest (uniq ++ [def])
        in (uniqNext, idx : remap)

-- | Look one old global index up in a canonical remap, refusing
-- indices the remap does not cover.
remapIndexAt :: [Int] -> Word32 -> Either String Word32
remapIndexAt [] _ = simdErr "global remap index out of range"
remapIndexAt (slot : _) 0 = Right (fromIntegral slot)
remapIndexAt (_ : rest) idx = remapIndexAt rest (idx - 1)

-- | Rewrite the 'GiGlobalGet' use inside one initializer through a
-- 'canonGlobalTable' remap, failing closed on an uncovered index;
-- every other initializer shape passes through unchanged (type
-- indices live in type space, not global space).
-- (See Note [B3 SIMD descriptor canonicalization]).
remapGlobalInit :: [Int] -> GlobalInit -> Either String GlobalInit
remapGlobalInit remap init_ = case init_ of
  GiGlobalGet global -> fmap GiGlobalGet (remapIndexAt remap global)
  GiI32 _ -> Right init_
  GiI64 _ -> Right init_
  GiF64 _ -> Right init_
  GiRefNull _ -> Right init_
  GiRefFunc _ -> Right init_
  GiStructNewDefault _ -> Right init_

-- ---------------------------------------------------------------------------
-- Probe module assembler (external validators only)
-- ---------------------------------------------------------------------------

-- | Assemble a probe module exercising the slice: the given type
-- signatures, the given globals (checked in an environment with one
-- function and no imported globals), one function running
-- @v128.const@\/@v128.const@\/@i8x16.add@\/@drop@, one memory page, a
-- declarative empty element segment, and one passive data segment.
-- Sections emit in ascending section-id order.
assembleSimdProbe :: [FuncType] -> [GlobalDef] -> Either String ByteString
assembleSimdProbe sigs globals = do
  let env = GlobalEnv (fromIntegral (length sigs)) 1 []
  _ <- checkGlobals env globals
  Right (BS.pack (wasmMagicBytes ++ wasmVersionBytes ++ sections))
  where
    typePayload = vecEntries (map encodeFuncType sigs)
    globalPayload =
      L.encodeU32 (fromIntegral (length globals))
        ++ concatMap encodeGlobalDef globals
    funcPayload = vecU32 [0]
    memPayload = vecEntries [[0x00, 0x01]]
    elemPayload = vecEntries [encodeElemSeg (ElemSeg ElemDeclarative [])]
    codePayload = vecEntries [L.encodeVec ([0x00] ++ simdBody ++ [0x0B])]
    dataPayload = vecEntries
      [encodeDataSeg (DataSeg DataPassive (BS.pack [0x73, 0x69, 0x6D, 0x64]))]
    sections =
      frameSection 1 typePayload
        ++ frameSection 3 funcPayload
        ++ frameSection memSectionId memPayload
        ++ frameSection globalSectionId globalPayload
        ++ frameSection elemSectionId elemPayload
        ++ frameSection 10 codePayload
        ++ frameSection dataSectionId dataPayload
    simdBody =
      encodeSimd (SimdConst (replicate 16 0x00))
        ++ encodeSimd (SimdConst (replicate 16 0x01))
        ++ encodeSimd (SimdArith I8x16Add)
        ++ [0x1A]
    wasmMagicBytes = [0x00, 0x61, 0x73, 0x6D]
    wasmVersionBytes = [0x01, 0x00, 0x00, 0x00]

-- | Frame a section payload as @id + u32 length + payload@.
frameSection :: Word8 -> [Word8] -> [Word8]
frameSection sid payload =
  [sid] ++ L.encodeU32 (fromIntegral (length payload)) ++ payload

-- | Prefix pre-encoded entries with their count.  Each entry is an
-- already-framed byte string (length prefixes included where the
-- format requires them).
vecEntries :: [[Word8]] -> [Word8]
vecEntries entries =
  L.encodeU32 (fromIntegral (length entries)) ++ concat entries

-- Note [B3 WasmGC Host FFI Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The host-FFI slice walks (placeholder collection, snippet
-- validation, import planning, signature interning, table packing,
-- instance-graph checks) threaded growing seen-lists tested with
-- 'elem', deduped with 'nub', or re-scanned per element, and
-- concatenated subtrees with '(++)': quadratic in the site, arm,
-- and import counts.  The B3 entry points keep every order,
-- encoding, and refusal byte-identical while running fused
-- single-pass traversals: strict 'Set'/'Map' membership replaces
-- the seen-list scans, difference-list accumulators replace the
-- '(++)' spines, and 'Builder' framing replaces repeated
-- concatenation, so the whole slice runs in O(N log N)
-- (See Note [B3 WasmGC Host FFI Perf]).

-- | Prefix pre-encoded entries with their count in one fused
-- 'Builder' pass.  Output is identical to 'vecEntries'
-- (See Note [B3 WasmGC Host FFI Perf]).
vecEntriesB3 :: [[Word8]] -> [Word8]
vecEntriesB3 entries =
  BS.unpack (BL.toStrict (BB.toLazyByteString framed))
  where
    framed :: BB.Builder
    framed =
      foldMap BB.word8 (L.encodeU32 (fromIntegral (length entries)))
        <> foldMap (foldMap BB.word8) entries

-- | Encode the element section for a segment list in one fused
-- 'Builder' pass.  Output is identical to 'encodeElemSection'
-- (See Note [B3 WasmGC Host FFI Perf]).
encodeElemSectionB3 :: [ElemSeg] -> ByteString
encodeElemSectionB3 segs = BL.toStrict (BB.toLazyByteString section)
  where
    payloadBs :: ByteString
    payloadBs = BL.toStrict (BB.toLazyByteString payload)
    payload :: BB.Builder
    payload =
      foldMap BB.word8 (L.encodeU32 (fromIntegral (length segs)))
        <> foldMap (foldMap BB.word8 . encodeElemSeg) segs
    section :: BB.Builder
    section =
      BB.word8 elemSectionId
        <> foldMap BB.word8 (L.encodeU32 (fromIntegral (BS.length payloadBs)))
        <> BB.byteString payloadBs
