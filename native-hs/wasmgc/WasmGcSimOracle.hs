-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic WasmGC simulator oracle.
--
-- This module implements an independent oracle for the agreed WasmGC
-- subset ('WasmGcAst'): it decodes raw Wasm bytes with its own section
-- parser (reusing only the 'WasmGcLeb128' decoders) and executes both
-- decoded modules and 'WasmModule' values with one shared interpreter,
-- so @runWasmBytes@ and @runWasmModule@ agree semantically.
--
-- Opcode table assumed for bytes (standard W3C Wasm 3.0 binary
-- encoding, documented here so drift with the writer is detectable):
--
-- * Control: unreachable=0x00, nop=0x01, block=0x02, loop=0x03,
--   if=0x04, else=0x05, end=0x0B, br=0x0C, br_if=0x0D,
--   br_table=0x0E, return=0x0F, call=0x10, call_indirect=0x11
--   (refused), return_call=0x12, call_ref=0x14,
--   return_call_ref=0x15.
-- * Parametric: drop=0x1A, select=0x1B (0x1C with dropped immediates).
-- * Variables: local.get=0x20, local.set=0x21, local.tee=0x22,
--   global.get=0x23, global.set=0x24. Table/memory opcodes refused.
-- * Consts: i32.const=0x41 (s32), i64.const=0x42 (s64),
--   f64.const=0x44 (8 little-endian bytes).
-- * i32 tests: eqz=0x45, eq=0x46, ne=0x47, lt_s=0x48, lt_u=0x49,
--   gt_s=0x4A, gt_u=0x4B, le_s=0x4C, le_u=0x4D, ge_s=0x4E,
--   ge_u=0x4F.
-- * i64 tests: eqz=0x50, eq=0x51, ne=0x52, lt_s=0x53, lt_u=0x54,
--   gt_s=0x55, gt_u=0x56, le_s=0x57, le_u=0x58, ge_s=0x59,
--   ge_u=0x5A.
-- * f64 comparisons: eq=0x61, ne=0x62, lt=0x63, gt=0x64, le=0x65,
--   ge=0x66.
-- * i32 unops: clz=0x67, ctz=0x68, popcnt=0x69. i32 binops:
--   add=0x6A, sub=0x6B, mul=0x6C, div_s=0x6D, div_u=0x6E,
--   rem_s=0x6F, rem_u=0x70, and=0x71, or=0x72, xor=0x73, shl=0x74,
--   shr_s=0x75, shr_u=0x76, rotl=0x77, rotr=0x78. (i64 has no
--   clz\/ctz\/popcnt\/rotl\/rotr in the AST; 0x79-0x7B and 0x89-0x8A
--   are refused.)
-- * i64 binops: add=0x7C, sub=0x7D, mul=0x7E, div_s=0x7F,
--   div_u=0x80, rem_s=0x81, rem_u=0x82, and=0x83, or=0x84, xor=0x85,
--   shl=0x86, shr_s=0x87, shr_u=0x88.
-- * f64 arithmetic: sqrt=0x9F, add=0xA0, sub=0xA1, mul=0xA2,
--   div=0xA3. Conversions: i32.wrap_i64=0xA7,
--   i64.extend_i32_s=0xAC, i64.extend_i32_u=0xAD,
--   i64.trunc_f64_s=0xB0, i64.trunc_f64_u=0xB1,
--   f64.convert_i64_s=0xB9, f64.convert_i64_u=0xBA,
--   i64.reinterpret_f64=0xBD, f64.reinterpret_i64=0xBF
--   (See Note [Double-word bitcasts in WasmGC] in 'MstgToWasmGc').
--   All other numeric (f32, saturating) opcodes are refused.
-- * References: ref.null=0xD0 (heap-type immediate), ref.is_null=0xD1,
--   ref.func=0xD2 (u32), ref.eq\/as_non_null\/br_on_null refused.
-- * GC prefix 0xFB with 'WasmGcAst'-style sub-opcodes:
--   struct.new=0x00, struct.new_default=0x01, struct.get=0x02,
--   struct.get_s=0x03, struct.get_u=0x04, struct.set=0x05,
--   array.new=0x06, array.new_default=0x07, array.new_fixed=0x08
--   (refused: no AST form), array.get=0x0B, array.get_s=0x0C,
--   array.get_u=0x0D, array.set=0x0E, array.len=0x0F (no immediate),
--   ref.test=0x14, ref.test_null=0x15, ref.cast=0x16,
--   ref.cast_null=0x17, br_on_cast=0x18,
--   br_on_cast_fail=0x19 (refused: no AST form), ref.i31=0x1C,
--   i31.get_s=0x1D, i31.get_u=0x1E.
--
-- Semantic choices (deterministic; all failures are @Left String@):
--
-- * Fuel: 100,000,000 executed instructions, then @Left "out of
--   fuel"@.
-- * Locals zero-initialise (i32\/i64\/f64 zero, any reference null,
--   including declared non-nullable locals, so misuse traps
--   naturally on the first reference operation).
-- * Blocks\/loops\/ifs with @BT_Type@ use the referenced function
--   type's results as the label arity (parameters are already on the
--   stack and ignored).
-- * Integer division by zero traps (@Left "integer divide by zero"@);
--   signed @minBound \`quot\` (-1)@ traps (@Left "integer overflow"@);
--   @minBound \`rem\` (-1)@ is 0. Shifts mask (32\/64). f64 uses IEEE
--   'Double' semantics. @i64.trunc_f64_s@ traps on NaN and
--   out-of-range; @f64.convert_i64_s@ saturates with NaN mapping to 0.
-- * @ref.test@ yields 1 iff the operand is non-null and matches, else
--   0 (null yields 0). @ref.cast@ traps on mismatch and on null
--   unless the target is nullable. @br_on_cast@ branches carrying the
--   (non-null, matching) reference, else falls through pushing the
--   original reference (including null).
-- * Packed struct\/array lanes: only 8-bit packing is exercised;
--   16-bit lanes mask\/extend symmetrically. Sets mask, plain gets
--   and @get_u@ zero-extend, @get_s@ sign-extends.
-- * Imports: every import fails with @Left "unsupported import ..."@
--   except @wasi_snapshot_preview1.fd_write@, which loads but traps
--   when called. @return_call@ replaces the frame (depth unchanged).
-- * @thunk$@-prefixed function names (name section for bytes,
--   @wfName@ for the AST) count executed
--   call\/call_ref\/return_call\/return_call_ref instructions.
-- * Statistics cover start plus @main@ execution (global-init
--   decoding steps are excluded from 'statSteps').
module WasmGcSimOracle
  ( SimOutcome (..)
  , SimStats (..)
  , Val (..)
  , RefV (..)
  , Heap (..)
  , emptyHeap
  , Interp (..)
  , FuncDef (..)
  , runWasmBytes
  , runWasmModule
  , lookupT
  , supersClosure
  , heapMatches
  , lookupTB3
  , supersClosureSetB3
  , heapMatchesB3
  , dupSectionsB3
  , concatSegsB3
  ) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Bits ((.&.), (.|.), countLeadingZeros, countTrailingZeros,
                  popCount, rotate, shiftL, shiftR, xor)
import Data.Char (chr)
import Data.Int (Int32, Int64)
import qualified Data.IntMap.Strict as IntMap
import Data.List (isPrefixOf)
import qualified Data.Set as Set
import Data.Word (Word8, Word32, Word64)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)

-- Note [B3 WasmGC Runner Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The legacy oracle helpers re-walk the type table ('length'/'(!!'))
-- and the supertype worklist ('elem' plus 'concatMap' over growing
-- accumulators) on every subtype probe, and 'parseSection' tracks seen
-- section ids in a list scanned with 'elem' while section vectors
-- grow with (@++@). The B3 twins ('lookupTB3',
-- 'supersClosureSetB3', 'heapMatchesB3', 'dupSectionsB3',
-- 'concatSegsB3') carry strict 'Set.Set' visited/seen sets through
-- single worklist passes and cons element segments in one
-- 'foldr'-cons pass. Outcomes and refusal strings are unchanged
-- (See Note [B3 WasmGC Runner Perf]).
import WasmGcAst (BlockType (..), CompositeType (..), FieldType (..),
                  FuncType (..), HeapType (..), Instr (..),
                  RecGroup (..), RefType (..), StorageType (..),
                  SubType (..), ValType (..), WasmExport (..),
                  WasmFunc (..), WasmGlobal (..), WasmImport (..),
                  WasmModule (..), flattenTypes, secCode, secElem,
                  secExport, secFunction, secGlobal, secImport,
                  secStart, secType, wasmMagic, wasmVersion)
import WasmGcLeb128 (decodeF64, decodeS32, decodeS33, decodeS64,
                     decodeU32)

-- | Execution statistics for one run.
data SimStats = SimStats
  { statMaxCallDepth :: Int
  , statThunkForces :: Int
  , statSteps :: Int
  } deriving (Eq, Show)

-- | Outcome of a simulated @main@ execution: i64 results plus stats.
data SimOutcome = SimOutcome
  { outValues :: [Integer]
  , outStats :: SimStats
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Runtime values and state
-- ---------------------------------------------------------------------------

-- | Simulated references. Plain nulls carry no heap type: the test,
-- cast and branch rules only need nullness plus the target type.
data RefV
  = RNull
  | RFunc !Word32
  | RStruct !Int
  | RArray !Int
  | RI31 !Int32
  | RExtern !RefV
  deriving (Eq, Show)

-- | Simulated values with wrap-around integer semantics.
data Val
  = VI32 !Word32
  | VI64 !Int64
  | VF64 !Double
  | VRef !RefV
  deriving (Eq, Show)

-- | Simulated heap: structs keep per-field storage types, arrays keep
-- their defining type index (element layout comes from the type).
data Heap = Heap
  { heapStruct :: !(IntMap.IntMap (Word32, [(StorageType, Val)]))
  , heapArray :: !(IntMap.IntMap (Word32, [Val]))
  } deriving (Eq, Show)

emptyHeap :: Heap
emptyHeap = Heap IntMap.empty IntMap.empty

-- | A resolved function definition.
data FuncDef = FuncDef
  { fdTypeIdx :: !Word32
  , fdSig :: !FuncType
  , fdExtra :: ![ValType]
  , fdBody :: ![Instr]
  , fdName :: !String
  } deriving (Eq, Show)

-- | A loaded module in interpreter-ready form, built either by the
-- byte decoder or from a 'WasmModule'. The heap carries objects
-- created by global initialisers so those references stay live.
data LoadedModule = LoadedModule
  { lmTypes :: ![SubType]
  , lmFuncDefs :: ![(Word32, FuncType, [ValType], [Instr], String)]
  , lmNImports :: !Int
  , lmGlobals :: ![(Bool, ValType, Val)]
  , lmExports :: ![WasmExport]
  , lmStart :: !(Maybe Word32)
  , lmNames :: !(IntMap.IntMap String)
  , lmHeap :: !Heap
  , lmNext :: !Int
  } deriving (Eq, Show)

-- | A live branch label: result arity plus operand-stack base height.
data Label = Label
  { labArity :: !Int
  , labBase :: !Int
  } deriving (Eq, Show)

-- | Interpreter state: current frame plus shared store and counters.
data Interp = Interp
  { iStack :: ![Val]
  , iLocals :: !(IntMap.IntMap Val)
  , iLabels :: ![Label]
  , iGlobals :: !(IntMap.IntMap Val)
  , iGlobMut :: !(IntMap.IntMap Bool)
  , iHeap :: !Heap
  , iNext :: !Int
  , iSteps :: !Int
  , iDepth :: !Int
  , iMaxDepth :: !Int
  , iForces :: !Int
  , iTypes :: ![SubType]
  , iFuncs :: !(IntMap.IntMap FuncDef)
  , iNames :: !(IntMap.IntMap String)
  , iNImports :: !Int
  } deriving (Eq, Show)

-- | Control flow out of an instruction sequence.
data Flow
  = FNext
  | FReturn
  | FBranch !Int
  | FTail !Word32 [Val]
  deriving (Eq, Show)

-- | Instruction budget.
fuelLimit :: Int
fuelLimit = 100000000

-- | Total list indexing replacing partial ('!!').
totalIndexOracle :: [a] -> Int -> Maybe a
totalIndexOracle [] _ = Nothing
totalIndexOracle (x : xs) n
  | n == 0 = Just x
  | n > 0 = totalIndexOracle xs (n - 1)
  | otherwise = Nothing

-- ---------------------------------------------------------------------------
-- Binary cursor helpers (own section parser over raw bytes)
-- ---------------------------------------------------------------------------

-- | Read one byte with bounds checking.
byteAt :: ByteString -> Int -> Either String Word8
byteAt bs o
  | o < 0 || o >= BS.length bs = Left "unexpected end of binary"
  | otherwise = Right (BS.index bs o)

-- | Decode a u32-prefixed vector with a per-element decoder.
decodeVec :: (ByteString -> Int -> Either String (a, Int))
          -> ByteString -> Int -> Either String ([a], Int)
decodeVec elemDec bs o = do
  (n32, o1) <- decodeU32 bs o
  let n = fromIntegral n32 :: Int
  if n < 0 || n > 1000000
    then Left "vector too large"
    else go n o1 []
  where
    go 0 off acc = Right (reverse acc, off)
    go k off acc = do
      (x, off') <- elemDec bs off
      go (k - 1) off' (x : acc)

-- | Decode a length-prefixed UTF-8 (ASCII) name.
decodeName :: ByteString -> Int -> Either String (String, Int)
decodeName bs o = do
  (n32, o1) <- decodeU32 bs o
  let n = fromIntegral n32 :: Int
  if n < 0 || o1 + n > BS.length bs
    then Left "unexpected end of binary"
    else Right (map (chr . fromIntegral) (BS.unpack (BS.take n (BS.drop o1 bs))), o1 + n)

-- | Decode an f64 from 8 little-endian bytes (bounds-checked, then
-- the shared 'decodeF64' decoder).
decodeF64At :: ByteString -> Int -> Either String (Double, Int)
decodeF64At bs o =
  if o < 0 || o + 8 > BS.length bs
    then Left "unexpected end of binary"
    else decodeF64 bs o

-- | Map an s33 heap-type code to 'HeapType'.
heapFromS33 :: Integer -> Either String HeapType
heapFromS33 v
  | v >= 0 =
      if v <= 0xFFFFFFFF
        then Right (HT_Var (fromInteger v))
        else Left "unknown heap type"
  | otherwise = case v of
      -13 -> Right HT_NoFunc
      -16 -> Right HT_Func
      -18 -> Right HT_Any
      -19 -> Right HT_Eq
      -21 -> Right HT_Struct
      -22 -> Right HT_Array
      -20 -> Right HT_I31
      -15 -> Left "standalone none type unsupported"
      -14 -> Right HT_NoExtern
      -17 -> Right HT_Extern
      _ -> Left "unknown heap type"

-- | Decode a heap type: single-byte abstract codes or an s33 index.
decodeHeapType :: ByteString -> Int -> Either String (HeapType, Int)
decodeHeapType bs o = do
  b <- byteAt bs o
  case b of
    0x73 -> Right (HT_NoFunc, o + 1)
    0x70 -> Right (HT_Func, o + 1)
    0x6E -> Right (HT_Any, o + 1)
    0x6D -> Right (HT_Eq, o + 1)
    0x6B -> Right (HT_Struct, o + 1)
    0x6A -> Right (HT_Array, o + 1)
    0x6C -> Right (HT_I31, o + 1)
    0x72 -> Right (HT_NoExtern, o + 1)
    0x6F -> Right (HT_Extern, o + 1)
    0x71 -> Left "standalone none type unsupported"
    _ -> do
      (v, o1) <- decodeS33 bs o
      ht <- heapFromS33 v
      Right (ht, o1)

-- | Decode a value type.
decodeValType :: ByteString -> Int -> Either String (ValType, Int)
decodeValType bs o = do
  b <- byteAt bs o
  case b of
    0x7F -> Right (VT_I32, o + 1)
    0x7E -> Right (VT_I64, o + 1)
    0x7C -> Right (VT_F64, o + 1)
    0x7B -> Left "v128 unsupported"
    0x70 -> Right (VT_Ref (RefType True HT_Func), o + 1)
    0x6E -> Right (VT_Ref (RefType True HT_Any), o + 1)
    0x6D -> Right (VT_Ref (RefType True HT_Eq), o + 1)
    0x6B -> Right (VT_Ref (RefType True HT_Struct), o + 1)
    0x6A -> Right (VT_Ref (RefType True HT_Array), o + 1)
    0x6C -> Right (VT_Ref (RefType True HT_I31), o + 1)
    0x6F -> Right (VT_Ref (RefType True HT_Extern), o + 1)
    0x72 -> Right (VT_Ref (RefType True HT_NoExtern), o + 1)
    0x73 -> Right (VT_Ref (RefType True HT_NoFunc), o + 1)
    0x63 -> do
      (ht, o1) <- decodeHeapType bs (o + 1)
      Right (VT_Ref (RefType True ht), o1)
    0x64 -> do
      (ht, o1) <- decodeHeapType bs (o + 1)
      Right (VT_Ref (RefType False ht), o1)
    0x71 -> Left "standalone none type unsupported"
    _ -> Left "unknown value type"

-- | Decode a reference type (must be a 'VT_Ref').
decodeRefType :: ByteString -> Int -> Either String (RefType, Int)
decodeRefType bs o = do
  (vt, o1) <- decodeValType bs o
  case vt of
    VT_Ref rt -> Right (rt, o1)
    _ -> Left "expected reference type"

-- | Decode a reference type or a bare heap type (for test\/cast\/cast
-- and branch immediates, which the writer may emit either way); a
-- bare heap type takes the opcode-derived default nullability.
decodeRefFlex :: Bool -> ByteString -> Int -> Either String (RefType, Int)
decodeRefFlex defNull bs o = do
  b <- byteAt bs o
  case b of
    0x63 -> do
      (ht, o1) <- decodeHeapType bs (o + 1)
      Right (RefType True ht, o1)
    0x64 -> do
      (ht, o1) <- decodeHeapType bs (o + 1)
      Right (RefType False ht, o1)
    _ -> do
      (ht, o1) <- decodeHeapType bs o
      Right (RefType defNull ht, o1)

-- | Decode a struct\/array field type.
decodeFieldType :: ByteString -> Int -> Either String (FieldType, Int)
decodeFieldType bs o = do
  b <- byteAt bs o
  (st, o1) <- case b of
    0x78 -> Right (ST_Pack8, o + 1)
    0x77 -> Right (ST_Pack16, o + 1)
    _ -> do
      (vt, o1) <- decodeValType bs o
      Right (ST_Val vt, o1)
  m <- byteAt bs o1
  mut <- case m of
    0x00 -> Right False
    0x01 -> Right True
    _ -> Left "bad field mutability"
  Right (FieldType mut st, o1 + 1)

-- | Decode a composite type.
decodeCompType :: ByteString -> Int -> Either String (CompositeType, Int)
decodeCompType bs o = do
  b <- byteAt bs o
  case b of
    0x60 -> do
      (ps, o1) <- decodeVec decodeValType bs (o + 1)
      (rs, o2) <- decodeVec decodeValType bs o1
      Right (CT_Func (FuncType ps rs), o2)
    0x5F -> do
      (fs, o1) <- decodeVec decodeFieldType bs (o + 1)
      Right (CT_Struct fs, o1)
    0x5E -> do
      (f, o1) <- decodeFieldType bs (o + 1)
      Right (CT_Array f, o1)
    _ -> Left "unknown composite type"

-- | Decode one subtype (final\/non-final markers or bare composite).
decodeSubType :: ByteString -> Int -> Either String (SubType, Int)
decodeSubType bs o = do
  b <- byteAt bs o
  case b of
    0x50 -> do
      (sups, o1) <- decodeVec decodeU32 bs (o + 1)
      (c, o2) <- decodeCompType bs o1
      Right (SubType False sups c, o2)
    0x4F -> do
      (sups, o1) <- decodeVec decodeU32 bs (o + 1)
      (c, o2) <- decodeCompType bs o1
      Right (SubType True sups c, o2)
    _ -> do
      (c, o1) <- decodeCompType bs o
      Right (SubType True [] c, o1)

-- | Decode one recursive type group.
decodeRecGroup :: ByteString -> Int -> Either String (RecGroup, Int)
decodeRecGroup bs o = do
  b <- byteAt bs o
  if b == 0x4E
    then do
      (subs, o1) <- decodeVec decodeSubType bs (o + 1)
      Right (RecGroup subs, o1)
    else do
      (s, o1) <- decodeSubType bs o
      Right (RecGroup [s], o1)

-- | Decode a block type: empty, single value type, or type index.
decodeBlockType :: ByteString -> Int -> Either String (BlockType, Int)
decodeBlockType bs o = do
  b <- byteAt bs o
  case b of
    0x40 -> Right (BT_Empty, o + 1)
    0x7F -> Right (BT_Val VT_I32, o + 1)
    0x7E -> Right (BT_Val VT_I64, o + 1)
    0x7C -> Right (BT_Val VT_F64, o + 1)
    0x70 -> Right (BT_Val (VT_Ref (RefType True HT_Func)), o + 1)
    0x6E -> Right (BT_Val (VT_Ref (RefType True HT_Any)), o + 1)
    0x6D -> Right (BT_Val (VT_Ref (RefType True HT_Eq)), o + 1)
    0x6B -> Right (BT_Val (VT_Ref (RefType True HT_Struct)), o + 1)
    0x6A -> Right (BT_Val (VT_Ref (RefType True HT_Array)), o + 1)
    0x6C -> Right (BT_Val (VT_Ref (RefType True HT_I31)), o + 1)
    0x6F -> Right (BT_Val (VT_Ref (RefType True HT_Extern)), o + 1)
    0x72 -> Right (BT_Val (VT_Ref (RefType True HT_NoExtern)), o + 1)
    0x73 -> Right (BT_Val (VT_Ref (RefType True HT_NoFunc)), o + 1)
    0x63 -> do
      (rt, o1) <- decodeRefFlex True bs o
      Right (BT_Val (VT_Ref rt), o1)
    0x64 -> do
      (rt, o1) <- decodeRefFlex True bs o
      Right (BT_Val (VT_Ref rt), o1)
    _ -> do
      (v, o1) <- decodeS33 bs o
      if v < 0 || v > 0xFFFFFFFF
        then Left "invalid block type"
        else Right (BT_Type (fromInteger v), o1)

-- ---------------------------------------------------------------------------
-- Instruction decoding (own opcode table onto 'Instr')
-- ---------------------------------------------------------------------------

-- | How an instruction sequence terminated.
data Term = TEnd | TElse deriving (Eq, Show)

-- | Decode a sequence up to the matching @end@ (consumed) or @else@.
decodeSeq :: ByteString -> Int -> Either String ([Instr], Term, Int)
decodeSeq bs o = loop o []
  where
    loop off acc = do
      op <- byteAt bs off
      let off1 = off + 1
      case op of
        0x0B -> Right (reverse acc, TEnd, off1)
        0x05 -> Right (reverse acc, TElse, off1)
        _ -> do
          (i, off2) <- decodeOne bs op off1
          loop off2 (i : acc)

-- | Decode a full expression (must end with @end@).
decodeExpr :: ByteString -> Int -> Either String ([Instr], Int)
decodeExpr bs o = do
  (is, term, o1) <- decodeSeq bs o
  case term of
    TEnd -> Right (is, o1)
    TElse -> Left "unexpected else"

-- | Decode one non-structural instruction given its opcode.
decodeOne :: ByteString -> Word8 -> Int -> Either String (Instr, Int)
decodeOne bs op o = case op of
  0x00 -> Right (I_Unreachable, o)
  0x01 -> Right (I_Nop, o)
  0x02 -> do
    (bt, o1) <- decodeBlockType bs o
    (body, term, o2) <- decodeSeq bs o1
    case term of
      TEnd -> Right (I_Block bt body, o2)
      TElse -> Left "unexpected else in block"
  0x03 -> do
    (bt, o1) <- decodeBlockType bs o
    (body, term, o2) <- decodeSeq bs o1
    case term of
      TEnd -> Right (I_Loop bt body, o2)
      TElse -> Left "unexpected else in loop"
  0x04 -> do
    (bt, o1) <- decodeBlockType bs o
    (th, term, o2) <- decodeSeq bs o1
    case term of
      TElse -> do
        (el, term2, o3) <- decodeSeq bs o2
        case term2 of
          TEnd -> Right (I_If bt th el, o3)
          TElse -> Left "unexpected else in if"
      TEnd -> Right (I_If bt th [], o2)
  0x0C -> do
    (n, o1) <- decodeU32 bs o
    Right (I_Br n, o1)
  0x0D -> do
    (n, o1) <- decodeU32 bs o
    Right (I_BrIf n, o1)
  0x0E -> do
    (ns, o1) <- decodeVec decodeU32 bs o
    (d, o2) <- decodeU32 bs o1
    Right (I_BrTable ns d, o2)
  0x0F -> Right (I_Return, o)
  0x10 -> do
    (f, o1) <- decodeU32 bs o
    Right (I_Call f, o1)
  0x11 -> Left "unsupported call_indirect"
  0x12 -> do
    (f, o1) <- decodeU32 bs o
    Right (I_ReturnCall f, o1)
  0x14 -> do
    (t, o1) <- decodeU32 bs o
    Right (I_CallRef t, o1)
  0x15 -> do
    (t, o1) <- decodeU32 bs o
    Right (I_ReturnCallRef t, o1)
  0x1A -> Right (I_Drop, o)
  0x1B -> Right (I_Select, o)
  0x1C -> do
    (_, o1) <- decodeVec decodeValType bs o
    Right (I_Select, o1)
  0x20 -> do
    (x, o1) <- decodeU32 bs o
    Right (I_LocalGet x, o1)
  0x21 -> do
    (x, o1) <- decodeU32 bs o
    Right (I_LocalSet x, o1)
  0x22 -> do
    (x, o1) <- decodeU32 bs o
    Right (I_LocalTee x, o1)
  0x23 -> do
    (x, o1) <- decodeU32 bs o
    Right (I_GlobalGet x, o1)
  0x24 -> do
    (x, o1) <- decodeU32 bs o
    Right (I_GlobalSet x, o1)
  0x25 -> Left "unsupported table opcode"
  0x26 -> Left "unsupported table opcode"
  0x41 -> do
    (v, o1) <- decodeS32 bs o
    Right (I_I32Const (toInteger v), o1)
  0x42 -> do
    (v, o1) <- decodeS64 bs o
    Right (I_I64Const (toInteger v), o1)
  0x44 -> do
    (v, o1) <- decodeF64At bs o
    Right (I_F64Const v, o1)
  0x45 -> Right (I_I32Eqz, o)
  0x46 -> Right (I_I32Eq, o)
  0x47 -> Right (I_I32Ne, o)
  0x48 -> Right (I_I32LtS, o)
  0x49 -> Right (I_I32LtU, o)
  0x4A -> Right (I_I32GtS, o)
  0x4B -> Right (I_I32GtU, o)
  0x4C -> Right (I_I32LeS, o)
  0x4D -> Right (I_I32LeU, o)
  0x4E -> Right (I_I32GeS, o)
  0x4F -> Right (I_I32GeU, o)
  0x50 -> Right (I_I64Eqz, o)
  0x51 -> Right (I_I64Eq, o)
  0x52 -> Right (I_I64Ne, o)
  0x53 -> Right (I_I64LtS, o)
  0x54 -> Right (I_I64LtU, o)
  0x55 -> Right (I_I64GtS, o)
  0x56 -> Right (I_I64GtU, o)
  0x57 -> Right (I_I64LeS, o)
  0x58 -> Right (I_I64LeU, o)
  0x59 -> Right (I_I64GeS, o)
  0x5A -> Right (I_I64GeU, o)
  0x61 -> Right (I_F64Eq, o)
  0x62 -> Right (I_F64Ne, o)
  0x63 -> Right (I_F64Lt, o)
  0x64 -> Right (I_F64Gt, o)
  0x65 -> Right (I_F64Le, o)
  0x66 -> Right (I_F64Ge, o)
  0x67 -> Right (I_I32Clz, o)
  0x68 -> Right (I_I32Ctz, o)
  0x69 -> Right (I_I32Popcnt, o)
  0x6A -> Right (I_I32Add, o)
  0x6B -> Right (I_I32Sub, o)
  0x6C -> Right (I_I32Mul, o)
  0x6D -> Right (I_I32DivS, o)
  0x6E -> Right (I_I32DivU, o)
  0x6F -> Right (I_I32RemS, o)
  0x70 -> Right (I_I32RemU, o)
  0x71 -> Right (I_I32And, o)
  0x72 -> Right (I_I32Or, o)
  0x73 -> Right (I_I32Xor, o)
  0x74 -> Right (I_I32Shl, o)
  0x75 -> Right (I_I32ShrS, o)
  0x76 -> Right (I_I32ShrU, o)
  0x77 -> Right (I_I32Rotl, o)
  0x78 -> Right (I_I32Rotr, o)
  0x79 -> Right (I_I64Clz, o)
  0x7A -> Right (I_I64Ctz, o)
  0x7B -> Right (I_I64Popcnt, o)
  0x7C -> Right (I_I64Add, o)
  0x7D -> Right (I_I64Sub, o)
  0x7E -> Right (I_I64Mul, o)
  0x7F -> Right (I_I64DivS, o)
  0x80 -> Right (I_I64DivU, o)
  0x81 -> Right (I_I64RemS, o)
  0x82 -> Right (I_I64RemU, o)
  0x83 -> Right (I_I64And, o)
  0x84 -> Right (I_I64Or, o)
  0x85 -> Right (I_I64Xor, o)
  0x86 -> Right (I_I64Shl, o)
  0x87 -> Right (I_I64ShrS, o)
  0x88 -> Right (I_I64ShrU, o)
  0x9F -> Right (I_F64Sqrt, o)
  0xA0 -> Right (I_F64Add, o)
  0xA1 -> Right (I_F64Sub, o)
  0xA2 -> Right (I_F64Mul, o)
  0xA3 -> Right (I_F64Div, o)
  0xA7 -> Right (I_I32WrapI64, o)
  0xAC -> Right (I_I64ExtendI32S, o)
  0xAD -> Right (I_I64ExtendI32U, o)
  0x9A -> Right (I_F64Neg, o)
  0x99 -> Right (I_F64Abs, o)
  0x9B -> Right (I_F64Ceil, o)
  0x9C -> Right (I_F64Floor, o)
  0x9D -> Right (I_F64Trunc, o)
  0x9E -> Right (I_F64Nearest, o)
  0xB0 -> Right (I_I64TruncSF64, o)
  0xB1 -> Right (I_I64TruncUF64, o)
  0xB9 -> Right (I_F64ConvertSI64, o)
  0xBA -> Right (I_F64ConvertUI64, o)
  0xBD -> Right (I_I64ReinterpretF64, o)
  0xBF -> Right (I_F64ReinterpretI64, o)
  0xD0 -> do
    (ht, o1) <- decodeHeapType bs o
    Right (I_RefNull ht, o1)
  0xD1 -> Right (I_RefIsNull, o)
  0xD2 -> do
    (f, o1) <- decodeU32 bs o
    Right (I_RefFunc f, o1)
  0xFB -> do
    (sub, o1) <- decodeU32 bs o
    decodeGc bs sub o1
  0xFC -> Left "unsupported 0xFC opcode"
  0xFD -> Left "unsupported vector opcode"
  _ | op >= 0x28 && op <= 0x40 -> Left "unsupported memory opcode"
    | otherwise -> Left "unsupported opcode"

-- | Decode a 0xFB-prefixed GC instruction given its sub-opcode.
decodeGc :: ByteString -> Word32 -> Int -> Either String (Instr, Int)
decodeGc bs sub o = case sub of
  0x00 -> do
    (t, o1) <- decodeU32 bs o
    Right (I_StructNew t, o1)
  0x01 -> do
    (t, o1) <- decodeU32 bs o
    Right (I_StructNewDefault t, o1)
  0x02 -> getField I_StructGet
  0x03 -> getField I_StructGetS
  0x04 -> getField I_StructGetU
  0x05 -> getField I_StructSet
  0x06 -> do
    (t, o1) <- decodeU32 bs o
    Right (I_ArrayNew t, o1)
  0x07 -> do
    (t, o1) <- decodeU32 bs o
    Right (I_ArrayNewDefault t, o1)
  0x08 -> Left "unsupported array.new_fixed"
  0x0B -> do
    (t, o1) <- decodeU32 bs o
    Right (I_ArrayGet t, o1)
  0x0C -> do
    (t, o1) <- decodeU32 bs o
    Right (I_ArrayGetS t, o1)
  0x0D -> do
    (t, o1) <- decodeU32 bs o
    Right (I_ArrayGetU t, o1)
  0x0E -> do
    (t, o1) <- decodeU32 bs o
    Right (I_ArraySet t, o1)
  0x0F -> Right (I_ArrayLen, o)
  0x14 -> do
    (rt, o1) <- decodeRefFlex False bs o
    Right (I_RefTest rt, o1)
  0x15 -> do
    (rt, o1) <- decodeRefFlex True bs o
    Right (I_RefTest rt, o1)
  0x16 -> do
    (rt, o1) <- decodeRefFlex False bs o
    Right (I_RefCast rt, o1)
  0x17 -> do
    (rt, o1) <- decodeRefFlex True bs o
    Right (I_RefCast rt, o1)
  0x18 -> do
    flags <- byteAt bs o
    (l, o1) <- decodeU32 bs (o + 1)
    (h1, o2) <- decodeHeapType bs o1
    (h2, o3) <- decodeHeapType bs o2
    let rt1 = RefType (flags .&. 0x01 /= 0) h1
        rt2 = RefType (flags .&. 0x02 /= 0) h2
    Right (I_BrOnCast l rt1 rt2, o3)
  0x19 -> Left "unsupported br_on_cast_fail"
  0x1C -> Right (I_RefI31, o)
  0x1D -> Right (I_I31GetS, o)
  0x1E -> Right (I_I31GetU, o)
  0x1A -> Right (I_AnyConvertExtern, o)
  0x1B -> Right (I_ExternConvertAny, o)
  _ -> Left "unsupported GC opcode"
  where
    getField con = do
      (t, o1) <- decodeU32 bs o
      (f, o2) <- decodeU32 bs o1
      Right (con t f, o2)

-- ---------------------------------------------------------------------------
-- Section parser: bytes to 'LoadedModule'
-- ---------------------------------------------------------------------------

-- | Raw decoded sections before index resolution.
data RawModule = RawModule
  { rmTypes :: [RecGroup]
  , rmImports :: [(String, String, Word32)]
  , rmFuncTypes :: [Word32]
  , rmGlobals :: [(ValType, Bool, [Instr])]
  , rmExports :: [WasmExport]
  , rmStart :: Maybe Word32
  , rmElemFuncs :: [Word32]
  , rmCodes :: [([ValType], [Instr])]
  , rmNames :: [(Word32, String)]
  , rmSeen :: [Word8]
  } deriving (Eq, Show)

emptyRaw :: RawModule
emptyRaw = RawModule [] [] [] [] [] Nothing [] [] [] []

-- | Decode one import entry.
decodeImport :: ByteString -> Int -> Either String ((String, String, Word8, Word32), Int)
decodeImport bs o = do
  (m, o1) <- decodeName bs o
  (f, o2) <- decodeName bs o1
  k <- byteAt bs o2
  (x, o3) <- decodeU32 bs (o2 + 1)
  Right ((m, f, k, x), o3)

-- | Decode one export entry.
decodeExport :: ByteString -> Int -> Either String (WasmExport, Int)
decodeExport bs o = do
  (nm, o1) <- decodeName bs o
  k <- byteAt bs o1
  (x, o2) <- decodeU32 bs (o1 + 1)
  case k of
    0x00 -> Right (ExpFunc nm x, o2)
    0x03 -> Right (ExpGlobal nm x, o2)
    _ -> Left "unsupported export kind"

-- | Decode one global: type, mutability and init expression.
decodeGlobal :: ByteString -> Int -> Either String ((ValType, Bool, [Instr]), Int)
decodeGlobal bs o = do
  (vt, o1) <- decodeValType bs o
  m <- byteAt bs o1
  mut <- case m of
    0x00 -> Right False
    0x01 -> Right True
    _ -> Left "bad global mutability"
  (initIs, o2) <- decodeExpr bs (o1 + 1)
  Right ((vt, mut, initIs), o2)

-- | Decode one element segment, collecting referenced function
-- indices; offset expressions are decoded and discarded.
decodeElemSeg :: ByteString -> Int -> Either String ([Word32], Int)
decodeElemSeg bs o = do
  (flag, o1) <- decodeU32 bs o
  case flag of
    0 -> do
      (_, o2) <- decodeExpr bs o1
      (fs, o3) <- decodeVec decodeU32 bs o2
      Right (fs, o3)
    1 -> do
      e <- byteAt bs o1
      if e /= 0x00
        then Left "unsupported elemkind"
        else do
          (fs, o2) <- decodeVec decodeU32 bs (o1 + 1)
          Right (fs, o2)
    2 -> do
      (_, o2) <- decodeU32 bs o1
      (_, o3) <- decodeExpr bs o2
      e <- byteAt bs o3
      if e /= 0x00
        then Left "unsupported elemkind"
        else do
          (fs, o4) <- decodeVec decodeU32 bs (o3 + 1)
          Right (fs, o4)
    3 -> do
      e <- byteAt bs o1
      if e /= 0x00
        then Left "unsupported elemkind"
        else do
          (fs, o2) <- decodeVec decodeU32 bs (o1 + 1)
          Right (fs, o2)
    4 -> do
      (_, o2) <- decodeExpr bs o1
      (es, o3) <- decodeVec decodeExpr bs o2
      Right (concatMap collectRefFunc es, o3)
    5 -> do
      (_, o2) <- decodeRefType bs o1
      (es, o3) <- decodeVec decodeExpr bs o2
      Right (concatMap collectRefFunc es, o3)
    6 -> do
      (_, o2) <- decodeU32 bs o1
      (_, o3) <- decodeExpr bs o2
      (_, o4) <- decodeRefType bs o3
      (es, o5) <- decodeVec decodeExpr bs o4
      Right (concatMap collectRefFunc es, o5)
    7 -> do
      (_, o2) <- decodeRefType bs o1
      (es, o3) <- decodeVec decodeExpr bs o2
      Right (concatMap collectRefFunc es, o3)
    _ -> Left "unsupported elem segment"

-- | Collect 'I_RefFunc' indices from an expression.
collectRefFunc :: [Instr] -> [Word32]
collectRefFunc = concatMap go
  where
    go (I_RefFunc f) = [f]
    go (I_Block _ b) = concatMap go b
    go (I_Loop _ b) = concatMap go b
    go (I_If _ t e) = concatMap go t ++ concatMap go e
    go _ = []

-- | Decode one code entry: u32 byte-size, locals vector plus body; the entry
-- must consume exactly its declared size.
decodeCode :: ByteString -> Int -> Int -> Either String (([ValType], [Instr]), Int)
decodeCode bs o secEnd = do
  (sz, o0) <- decodeU32 bs o
  let end = o0 + fromIntegral sz
  if end > secEnd
    then Left "code entry exceeds section"
    else do
      (locs, o1) <- decodeVec decodeLocal bs o0
      let total = sum (map fst locs)
      if total > 50000
        then Left "too many locals"
        else do
          let expanded = concatMap (\(n, vt) -> replicate (fromIntegral n) vt) locs
          (body, o2) <- decodeExpr bs o1
          if o2 /= end
            then Left "code size mismatch"
            else Right ((expanded, body), o2)
  where
    decodeLocal _ off = do
      (n, off1) <- decodeU32 bs off
      (vt, off2) <- decodeValType bs off1
      Right ((n, vt), off2)

-- | Parse the function-names subsection of a custom section.
parseFuncNames :: ByteString -> Int -> Int -> Either String [(Word32, String)]
parseFuncNames bs o end
  | o >= end = Right []
  | otherwise = do
      sid <- byteAt bs o
      (sz32, o1) <- decodeU32 bs (o + 1)
      let sz = fromIntegral sz32 :: Int
          subEnd = o1 + sz
      if subEnd > end
        then Left "unexpected end of binary"
        else do
          rest <- parseFuncNames bs subEnd end
          if sid == 1
            then do
              (nms, o2) <- decodeVec decodeOneName bs o1
              if o2 /= subEnd
                then Left "unexpected end of binary"
                else Right (nms ++ rest)
            else Right rest
  where
    decodeOneName _ off = do
      (idx, off1) <- decodeU32 bs off
      (nm, off2) <- decodeName bs off1
      Right ((idx, nm), off2)

-- | Parse one section body.
parseSection :: ByteString -> Word8 -> Int -> Int -> RawModule
             -> Either String RawModule
parseSection bs sid start end rm
  | sid /= 0 && sid `elem` rmSeen rm = Left "duplicate section"
  | otherwise = do
      let rm0 = rm { rmSeen = if sid == 0 then rmSeen rm else sid : rmSeen rm }
      if sid == secType then do
        (gs, o1) <- decodeVec decodeRecGroup bs start
        if o1 /= end then Left "type section size mismatch"
        else Right rm0 { rmTypes = rmTypes rm ++ gs }
      else if sid == secImport then do
        (is, o1) <- decodeVec decodeImport bs start
        if o1 /= end then Left "import section size mismatch"
        else do
          triples <- mapM toTriple is
          Right rm0 { rmImports = rmImports rm ++ triples }
      else if sid == secFunction then do
        (ts, o1) <- decodeVec decodeU32 bs start
        if o1 /= end then Left "function section size mismatch"
        else Right rm0 { rmFuncTypes = rmFuncTypes rm ++ ts }
      else if sid == secGlobal then do
        (gs, o1) <- decodeVec decodeGlobal bs start
        if o1 /= end then Left "global section size mismatch"
        else Right rm0 { rmGlobals = rmGlobals rm ++ gs }
      else if sid == secExport then do
        (es, o1) <- decodeVec decodeExport bs start
        if o1 /= end then Left "export section size mismatch"
        else Right rm0 { rmExports = rmExports rm ++ es }
      else if sid == secStart then do
        (f, o1) <- decodeU32 bs start
        if o1 /= end then Left "start section size mismatch"
        else Right rm0 { rmStart = Just f }
      else if sid == secElem then do
        (segs, o1) <- decodeVec decodeElemSeg bs start
        if o1 /= end then Left "elem section size mismatch"
        else Right rm0 { rmElemFuncs = rmElemFuncs rm ++ concat segs }
      else if sid == secCode then do
        (cs, o1) <- decodeVec (\_ off -> decodeCode bs off end) bs start
        if o1 /= end then Left "code section size mismatch"
        else Right rm0 { rmCodes = rmCodes rm ++ cs }
      else if sid == 4 then Left "unsupported table section"
      else if sid == 5 then Left "unsupported memory section"
      else if sid == 11 then Left "unsupported data section"
      else if sid == 0 then do
        (nm, o1) <- decodeName bs start
        if nm == "name"
          then do
            nms <- parseFuncNames bs o1 end
            Right rm0 { rmNames = rmNames rm ++ nms }
          else Right rm0
      else Right rm0
  where
    toTriple (m, f, k, x) = case k of
      0x00 -> Right (m, f, x)
      _ -> Left "unsupported import kind"

-- | Parse a whole module binary into raw sections.
parseModule :: ByteString -> Either String RawModule
parseModule bs = do
  if BS.length bs < 8
    then Left "unexpected end of binary"
    else do
      let magic = BS.unpack (BS.take 4 bs)
          version = BS.unpack (BS.take 4 (BS.drop 4 bs))
      if magic /= wasmMagic
        then Left "bad magic"
        else if version /= wasmVersion
          then Left "bad version"
          else loop 8 emptyRaw
  where
    loop o rm
      | o == BS.length bs = Right rm
      | o > BS.length bs = Left "section out of bounds"
      | otherwise = do
          sid <- byteAt bs o
          (sz32, o1) <- decodeU32 bs (o + 1)
          let sz = fromIntegral sz32 :: Int
              end = o1 + sz
          if sz < 0 || end > BS.length bs
            then Left "section out of bounds"
            else do
              rm' <- parseSection bs sid o1 end rm
              loop end rm'

-- ---------------------------------------------------------------------------
-- Module assembly: raw sections or AST to 'LoadedModule'
-- ---------------------------------------------------------------------------

-- | Resolve a flattened type index to a function signature.
resolveFuncSig :: [SubType] -> Word32 -> Either String FuncType
resolveFuncSig tys ti = case totalIndexOracle tys (fromIntegral ti) of
  Nothing -> Left ("unknown type " ++ show ti)
  Just sub -> case stComp sub of
    CT_Func ft -> Right ft
    _ -> Left ("not a function type " ++ show ti)

-- | Check an import: only wasi_snapshot_preview1.fd_write is allowed.
checkImport :: [SubType] -> (String, String, Word32) -> Either String ()
checkImport tys (m, f, ti)
  | m == "wasi_snapshot_preview1" && f == "fd_write" = do
      _ <- resolveFuncSig tys ti
      Right ()
  | otherwise = Left ("unsupported import " ++ m ++ "." ++ f)

-- | Build the initial interpreter state for a loaded module.
mkInterp :: LoadedModule -> Interp
mkInterp lm = Interp
  { iStack = []
  , iLocals = IntMap.empty
  , iLabels = []
  , iGlobals = IntMap.fromList (zip [0 ..] (map (\(_, _, v) -> v) (lmGlobals lm)))
  , iGlobMut = IntMap.fromList (zip [0 ..] (map (\(b, _, _) -> b) (lmGlobals lm)))
  , iHeap = lmHeap lm
  , iNext = lmNext lm
  , iSteps = 0
  , iDepth = 0
  , iMaxDepth = 0
  , iForces = 0
  , iTypes = lmTypes lm
  , iFuncs = IntMap.fromList (zip [0 ..] (map toDef (lmFuncDefs lm)))
  , iNames = lmNames lm
  , iNImports = lmNImports lm
  }
  where
    toDef (ti, sig, extra, body, nm) = FuncDef ti sig extra body nm

-- | Evaluate a constant initialiser expression to a single value,
-- threading the heap so allocated objects stay live.
evalConstH :: LoadedModule -> Heap -> Int -> [Instr]
           -> Either String (Val, Heap, Int)
evalConstH lm hp nx initIs = do
  let st = (mkInterp lm) { iHeap = hp, iNext = nx }
  (st1, fl) <- execSeq st initIs
  case (fl, iStack st1) of
    (FNext, [v]) -> Right (v, iHeap st1, iNext st1)
    _ -> Left "bad global init"

-- | Check a value against its declared type.
checkValType :: Interp -> Val -> ValType -> Bool
checkValType _ (VI32 _) VT_I32 = True
checkValType _ (VI64 _) VT_I64 = True
checkValType _ (VF64 _) VT_F64 = True
checkValType _ (VRef RNull) (VT_Ref rt) = rtNullable rt
checkValType st (VRef v) (VT_Ref rt) = heapMatches st v rt
checkValType _ _ _ = False

-- | Assemble raw sections into a loaded module.
assemble :: RawModule -> Either String LoadedModule
assemble rm = do
  if length (rmFuncTypes rm) /= length (rmCodes rm)
    then Left "function/code size mismatch"
    else do
      let tys = concat [subs | RecGroup subs <- rmTypes rm]
      mapM_ (checkImport tys) (rmImports rm)
      sigs <- mapM (resolveFuncSig tys) (rmFuncTypes rm)
      let nameOf i = case lookup (fromIntegral (length (rmImports rm)) + i) rmNamesAssoc of
            Just nm -> nm
            Nothing -> ""
          rmNamesAssoc = rmNames rm
          defs = zipWith (\(ti, sig) (extra, body) ->
                            (ti, sig, extra, body, ""))
                         (zip (rmFuncTypes rm) sigs) (rmCodes rm)
          defsNamed = zipWith (\i (ti, sig, extra, body, _) ->
                                 (ti, sig, extra, body, nameOf i))
                              [0 ..] defs
          lm0 = LoadedModule tys defsNamed (length (rmImports rm)) []
                             (rmExports rm) (rmStart rm)
                             (IntMap.fromList
                                [(fromIntegral i, n) | (i, n) <- rmNamesAssoc])
                             emptyHeap 0
      (gvals, ghp, gnx) <- evalGlobalTriples lm0 (rmGlobals rm)
      let lm1 = lm0 { lmGlobals = gvals, lmHeap = ghp, lmNext = gnx }
      case rmStart rm of
        Just f ->
          if fromIntegral f >= length (rmImports rm) + length defsNamed
            then Left ("unknown start function " ++ show f)
            else Right lm1
        Nothing -> Right lm1

-- | Evaluate global initialisers left to right; each sees earlier
-- globals, and the heap (with init-time allocations) is threaded
-- through to the final state.
evalGlobalTriples :: LoadedModule -> [(ValType, Bool, [Instr])]
                  -> Either String ([(Bool, ValType, Val)], Heap, Int)
evalGlobalTriples lm = go [] (lmHeap lm) (lmNext lm)
  where
    go acc hp nx [] = Right (reverse acc, hp, nx)
    go acc hp nx ((vt, mut, initIs) : rest) = do
      let lmAcc = lm { lmGlobals = reverse acc }
      (v, hp1, nx1) <- evalConstH lmAcc hp nx initIs
      let st = (mkInterp lmAcc) { iHeap = hp1, iNext = nx1 }
      if checkValType st v vt
        then go ((mut, vt, v) : acc) hp1 nx1 rest
        else Left "global init type mismatch"

-- | Convert a 'WasmModule' AST into a loaded module.
fromAST :: WasmModule -> Either String LoadedModule
fromAST m = do
  let tys = flattenTypes (wmTypes m)
      impNames = map (\i -> (wiModule i, wiName i)) (wmImports m)
  mapM_ (\(modName, fldName) ->
           if modName == "wasi_snapshot_preview1" && fldName == "fd_write"
             then Right ()
             else Left ("unsupported import " ++ modName ++ "." ++ fldName))
        impNames
  defs <- mapM (funcDef tys) (wmFuncs m)
  let lm0 = LoadedModule tys defs (length (wmImports m)) []
                         (wmExports m) (wmStart m)
                         (IntMap.fromList
                            (zip [length (wmImports m) ..]
                                 (map wfName (wmFuncs m))))
                         emptyHeap 0
  (gvals, ghp, gnx) <- evalGlobalTriples lm0 (map (\g -> (wgType g, wgMut g, wgInit g)) (wmGlobals m))
  let lm1 = lm0 { lmGlobals = gvals, lmHeap = ghp, lmNext = gnx }
  case wmStart m of
    Just f ->
      if fromIntegral f >= length (wmImports m) + length defs
        then Left ("unknown start function " ++ show f)
        else Right lm1
    Nothing -> Right lm1
  where
    funcDef tys wf = do
      sub <- case lookupSub tys (wfTypeIdx wf) of
        Just s -> Right s
        Nothing -> Left ("unknown type " ++ show (wfTypeIdx wf))
      case stComp sub of
        CT_Func sig -> Right (wfTypeIdx wf, sig, wfLocals wf, wfBody wf, wfName wf)
        _ -> Left ("not a function type " ++ show (wfTypeIdx wf))
    lookupSub tys ti = totalIndexOracle tys (fromIntegral ti)

-- ---------------------------------------------------------------------------
-- Interpreter: stack, heap and subtyping helpers
-- ---------------------------------------------------------------------------

-- | Push a value on the operand stack.
pushV :: Val -> Interp -> Interp
pushV v st = st { iStack = v : iStack st }

-- | Pop one value; traps on underflow.
popV :: Interp -> Either String (Val, Interp)
popV st = case iStack st of
  [] -> Left "stack underflow"
  (v : vs) -> Right (v, st { iStack = vs })

-- | Pop @n@ values, returned in push order (first-pushed first).
popN :: Int -> Interp -> Either String ([Val], Interp)
popN n st = go n (iStack st) []
  where
    go 0 vs acc = Right (acc, st { iStack = vs })
    go _ [] _ = Left "stack underflow"
    go k (v : vs) acc = go (k - 1) vs (v : acc)

-- | Take the top @n@ stack values in push order without popping.
takeTop :: Int -> Interp -> Either String [Val]
takeTop n st =
  let vs = take n (iStack st)
  in if length vs < n then Left "stack underflow" else Right (reverse vs)

-- | Push results (in push order) onto the stack.
pushResults :: [Val] -> Interp -> Interp
pushResults rs st = st { iStack = reverse rs ++ iStack st }

-- | Typed pops.
popI32 :: Interp -> Either String (Word32, Interp)
popI32 st = do
  (v, st1) <- popV st
  case v of
    VI32 w -> Right (w, st1)
    _ -> Left "expected i32"

popI64 :: Interp -> Either String (Int64, Interp)
popI64 st = do
  (v, st1) <- popV st
  case v of
    VI64 i -> Right (i, st1)
    _ -> Left "expected i64"

popF64 :: Interp -> Either String (Double, Interp)
popF64 st = do
  (v, st1) <- popV st
  case v of
    VF64 x -> Right (x, st1)
    _ -> Left "expected f64"

popRef :: Interp -> Either String (RefV, Interp)
popRef st = do
  (v, st1) <- popV st
  case v of
    VRef r -> Right (r, st1)
    _ -> Left "expected reference"

-- | Zero value for a value type (references, including declared
-- non-nullable ones, start null and trap naturally on use).
zeroVal :: ValType -> Val
zeroVal VT_I32 = VI32 0
zeroVal VT_I64 = VI64 0
zeroVal VT_F64 = VF64 0.0
zeroVal (VT_Ref _) = VRef RNull

-- | Default field content: zero or null.
defaultStored :: FieldType -> (StorageType, Val)
defaultStored (FieldType _ s) = case s of
  ST_Val vt -> (s, zeroVal vt)
  _ -> (s, VI32 0)

-- | Mask a stored value to its storage width.
maskStored :: StorageType -> Val -> Val
maskStored (ST_Val _) v = v
maskStored ST_Pack8 (VI32 w) = VI32 (w .&. 0xFF)
maskStored ST_Pack16 (VI32 w) = VI32 (w .&. 0xFFFF)
maskStored _ v = v

-- | Sign-extend an 8- or 16-bit lane to 32 bits.
signExtendLane :: StorageType -> Word32 -> Word32
signExtendLane ST_Pack16 w =
  let x = w .&. 0xFFFF in if x .&. 0x8000 /= 0 then x .|. 0xFFFF0000 else x
signExtendLane _ w =
  let x = w .&. 0xFF in if x .&. 0x80 /= 0 then x .|. 0xFFFFFF00 else x

-- | Read a stored field: plain reads and @get_u@ zero-extend packed
-- lanes, @get_s@ sign-extends them, unpacked lanes pass through.
extendRead :: Bool -> StorageType -> Val -> Val
extendRead _ (ST_Val _) v = v
extendRead True ST_Pack8 (VI32 w) = VI32 (signExtendLane ST_Pack8 w)
extendRead True ST_Pack16 (VI32 w) = VI32 (signExtendLane ST_Pack16 w)
extendRead True _ v = v
extendRead False s v = maskStored s v

-- | Look up a flattened type index.
lookupT :: Interp -> Word32 -> Either String SubType
lookupT st ti = case totalIndexOracle (iTypes st) (fromIntegral ti) of
  Just sub -> Right sub
  Nothing -> Left ("unknown type " ++ show ti)

-- | B3 twin of 'lookupT': identical outcomes and error strings, with a
-- single traversal (See Note [B3 WasmGC Runner Perf]).
lookupTB3 :: Interp -> Word32 -> Either String SubType
lookupTB3 st ti =
  case drop (fromIntegral ti) (iTypes st) of
    (sub : _) -> Right sub
    [] -> Left ("unknown type " ++ show ti)

-- | Transitive supertypes of a concrete type index (cycle-safe).
supersClosure :: [SubType] -> Word32 -> [Word32]
supersClosure tys = go []
  where
    go seen ti
      | ti `elem` seen = []
      | otherwise =
          let sups = case totalIndexOracle tys (fromIntegral ti) of
                Just sub -> stSupers sub
                Nothing -> []
          in sups ++ concatMap (go (ti : seen)) sups

-- | B3 transitive supertypes as a strict set: one worklist pass with
-- O(log N) membership instead of the legacy 'elem'/'concatMap' walk.
-- The worklist starts at the direct supertypes (never pre-seeding the
-- query node), so the member set equals 'supersClosure' as a set
-- exactly, including on cyclic hierarchies where the query node is
-- reachable from itself
-- (See Note [B3 WasmGC Runner Perf]).
supersClosureSetB3 :: [SubType] -> Word32 -> Set.Set Word32
supersClosureSetB3 tys ti = go (supsOf ti) Set.empty
  where
    go :: [Word32] -> Set.Set Word32 -> Set.Set Word32
    go [] acc = acc
    go (x : xs) acc
      | Set.member x acc = go xs acc
      | otherwise = go (supsOf x ++ xs) (Set.insert x acc)
    supsOf :: Word32 -> [Word32]
    supsOf x = case totalIndexOracle tys (fromIntegral x) of
      Just sub -> stSupers sub
      Nothing -> []

-- | Function index to its defining type index, if defined (imports
-- have no observable defined type here).
funcDeftype :: Interp -> Word32 -> Maybe Word32
funcDeftype st f
  | fromIntegral f < iNImports st = Nothing
  | otherwise = fdTypeIdx <$> IntMap.lookup (fromIntegral f - iNImports st) (iFuncs st)

-- | Look up a function definition; import indices trap (fd_write).
lookupFunc :: Interp -> Word32 -> Either String FuncDef
lookupFunc st f
  | fromIntegral f < iNImports st = Left "fd_write trap"
  | otherwise = case IntMap.lookup (fromIntegral f - iNImports st) (iFuncs st) of
      Just fd -> Right fd
      Nothing -> Left ("unknown function " ++ show f)

-- | Heap subtype match for a non-null reference (null is handled by
-- callers). Concrete indices match themselves or declared
-- supertypes; struct\/array\/i31 are below eq below any;
-- function values match func; nofunc has no non-null inhabitants;
-- wrapped externs match only extern (disjoint from any and func).
heapMatches :: Interp -> RefV -> RefType -> Bool
heapMatches st v (RefType _ ht) = case v of
  RNull -> False
  RI31 _ -> case ht of
    HT_Any -> True
    HT_Eq -> True
    HT_I31 -> True
    _ -> False
  RFunc f -> case ht of
    HT_Func -> True
    HT_Var j -> maybe False (\ti -> ti == j || j `elem` supersClosure (iTypes st) ti)
                            (funcDeftype st f)
    _ -> False
  RStruct a -> structOrArray True a ht
  RArray a -> structOrArray False a ht
  RExtern _ -> case ht of
    HT_Extern -> True
    _ -> False
  where
    structOrArray isStruct a htgt = case structTypeOf a of
      Nothing -> False
      Just ti -> case htgt of
        HT_Any -> True
        HT_Eq -> True
        HT_Struct -> isStruct
        HT_Array -> not isStruct
        HT_Var j -> ti == j || j `elem` supersClosure (iTypes st) ti
        _ -> False
    structTypeOf a = case heapStruct (iHeap st) IntMap.!? a of
      Just (ti, _) -> Just ti
      Nothing -> case heapArray (iHeap st) IntMap.!? a of
        Just (ti, _) -> Just ti
        Nothing -> Nothing

-- | B3 twin of 'heapMatches': identical outcomes, but every supertype
-- probe is one O(log N) 'Set.member' query against a single-closure
-- snapshot instead of re-walking the legacy 'elem'/'concatMap'
-- worklist per probe (See Note [B3 WasmGC Runner Perf]).
heapMatchesB3 :: Interp -> RefV -> RefType -> Bool
heapMatchesB3 st v (RefType _ ht) = case v of
  RNull -> False
  RI31 _ -> case ht of
    HT_Any -> True
    HT_Eq -> True
    HT_I31 -> True
    _ -> False
  RFunc f -> case ht of
    HT_Func -> True
    HT_Var j -> maybe False (\ti -> ti == j || Set.member j (supersClosureSetB3 (iTypes st) ti))
                            (funcDeftype st f)
    _ -> False
  RStruct a -> structOrArray True a ht
  RArray a -> structOrArray False a ht
  RExtern _ -> case ht of
    HT_Extern -> True
    _ -> False
  where
    structOrArray isStruct a htgt = case structTypeOf a of
      Nothing -> False
      Just ti -> case htgt of
        HT_Any -> True
        HT_Eq -> True
        HT_Struct -> isStruct
        HT_Array -> not isStruct
        HT_Var j -> ti == j || Set.member j (supersClosureSetB3 (iTypes st) ti)
        _ -> False
    structTypeOf a = case heapStruct (iHeap st) IntMap.!? a of
      Just (ti, _) -> Just ti
      Nothing -> case heapArray (iHeap st) IntMap.!? a of
        Just (ti, _) -> Just ti
        Nothing -> Nothing

-- | B3 duplicate-section check over a 'Set.Set' of seen ids: one
-- O(N log N) pass replacing the legacy 'elem' list scan. Returns the
-- extended set on success, 'Left' with the legacy refusal otherwise
-- (See Note [B3 WasmGC Runner Perf]).
dupSectionsB3 :: Set.Set Word8 -> [Word8] -> Either String (Set.Set Word8)
dupSectionsB3 seen [] = Right seen
dupSectionsB3 seen (sid : rest)
  | sid /= 0 && Set.member sid seen = Left "duplicate section"
  | otherwise = dupSectionsB3 (if sid == 0 then seen else Set.insert sid seen) rest

-- | B3 single-pass concatenation of decoded element segments: each
-- segment's indices are consed onto the difference-list tail in one
-- 'foldr' pass instead of growing the accumulator with (@++@) per
-- section (See Note [B3 WasmGC Runner Perf]).
concatSegsB3 :: [[Word32]] -> [Word32]
concatSegsB3 = foldr (\seg rest -> foldr (:) rest seg) []

-- | Count a call towards 'statThunkForces' when the target name
-- starts with @thunk$@.
countThunk :: Interp -> Word32 -> Interp
countThunk st f =
  case IntMap.lookup (fromIntegral f) (iNames st) of
    Just nm | "thunk$" `isPrefixOf` nm -> st { iForces = iForces st + 1 }
    _ -> st

-- | Label arity of a block type; type indices use result count.
labelArity :: Interp -> BlockType -> Either String Int
labelArity _ BT_Empty = Right 0
labelArity _ (BT_Val _) = Right 1
labelArity st (BT_Type ti) = do
  sub <- lookupT st ti
  case stComp sub of
    CT_Func ft -> Right (length (ftResults ft))
    _ -> Left ("not a function type " ++ show ti)

-- ---------------------------------------------------------------------------
-- Interpreter: instruction execution
-- ---------------------------------------------------------------------------

-- | Execute a sequence; every instruction costs one fuel step.
execSeq :: Interp -> [Instr] -> Either String (Interp, Flow)
execSeq st [] = Right (st, FNext)
execSeq st (i : is) = do
  let n = iSteps st + 1
  if n > fuelLimit
    then Left "out of fuel"
    else do
      (st1, fl) <- execOne (st { iSteps = n }) i
      case fl of
        FNext -> execSeq st1 is
        _ -> Right (st1, fl)

-- | Push a label and run a block body once.
doBlock :: Interp -> BlockType -> [Instr] -> Either String (Interp, Flow)
doBlock st bt body = do
  k <- labelArity st bt
  let base = length (iStack st)
  (st1, fl) <- execSeq (st { iLabels = Label k base : iLabels st }) body
  st2 <- popLabel st1
  case fl of
    FNext -> Right (st2, FNext)
    FBranch 0 -> do
      st3 <- truncateStack st2 k base
      Right (st3, FNext)
    FBranch n -> Right (st2, FBranch (n - 1))
    other -> Right (st2, other)

-- | Run a loop body, re-entering on branch 0.
doLoop :: Interp -> BlockType -> [Instr] -> Either String (Interp, Flow)
doLoop st bt body = do
  k <- labelArity st bt
  let again s = do
        let base = length (iStack s) - k
        (s1, fl) <- execSeq (s { iLabels = Label k base : iLabels s }) body
        s2 <- popLabel s1
        case fl of
          FNext -> Right (s2, FNext)
          FBranch 0 -> do
            s3 <- truncateStack s2 k base
            again s3
          FBranch n -> Right (s2, FBranch (n - 1))
          other -> Right (s2, other)
  again st

-- | Pop the innermost label.
popLabel :: Interp -> Either String Interp
popLabel st = case iLabels st of
  [] -> Left "label underflow"
  (_ : ls) -> Right st { iLabels = ls }

-- | Truncate the stack to a label base keeping the top @k@ values.
truncateStack :: Interp -> Int -> Int -> Either String Interp
truncateStack st k base =
  let s = iStack st
      above = length s - base
  in if above < k
       then Left "stack underflow"
       else Right st { iStack = take k s ++ drop above s }

-- | Execute one instruction.
execOne :: Interp -> Instr -> Either String (Interp, Flow)
execOne st ins = case ins of
  I_Unreachable -> Left "unreachable"
  I_Nop -> Right (st, FNext)
  I_Drop -> do
    (_, st1) <- popV st
    Right (st1, FNext)
  I_Select -> do
    (c, st1) <- popI32 st
    (b, st2) <- popV st1
    (a, st3) <- popV st2
    Right (pushV (if c /= 0 then a else b) st3, FNext)
  I_I32Const x -> Right (pushV (VI32 (fromInteger x)) st, FNext)
  I_I64Const x -> Right (pushV (VI64 (fromInteger x)) st, FNext)
  I_F64Const x -> Right (pushV (VF64 x) st, FNext)
  I_I32Add -> binI32 (+) st
  I_I32Sub -> binI32 (-) st
  I_I32Mul -> binI32 (*) st
  I_I32And -> binI32 (.&.) st
  I_I32Or -> binI32 (.|.) st
  I_I32Xor -> binI32 xor st
  I_I32Shl -> shiftI32 shiftL st
  I_I32ShrS -> shiftSI32 shiftR st
  I_I32ShrU -> shiftI32 shiftR st
  I_I32Rotl -> binI32 rotL32 st
  I_I32Rotr -> binI32 rotR32 st
  I_I32Clz -> unI32 (fromIntegral . countLeadingZeros) st
  I_I32Ctz -> unI32 (fromIntegral . countTrailingZeros) st
  I_I32Popcnt -> unI32 (fromIntegral . popCount) st
  I_I32DivS -> divSI32 st
  I_I32DivU -> divUI32 st
  I_I32RemS -> remSI32 st
  I_I32RemU -> remUI32 st
  I_I32Eqz -> unI32 (\w -> if w == 0 then 1 else 0) st
  I_I32Eq -> cmpI32U (==) st
  I_I32Ne -> cmpI32U (/=) st
  I_I32LtS -> cmpI32S (<) st
  I_I32LtU -> cmpI32U (<) st
  I_I32GtS -> cmpI32S (>) st
  I_I32GtU -> cmpI32U (>) st
  I_I32LeS -> cmpI32S (<=) st
  I_I32LeU -> cmpI32U (<=) st
  I_I32GeS -> cmpI32S (>=) st
  I_I32GeU -> cmpI32U (>=) st
  I_I64Clz -> do
    (a, st1) <- popI64 st
    Right (pushV (VI64 (fromIntegral (countLeadingZeros (fromIntegral a :: Word64)))) st1, FNext)
  I_I64Ctz -> do
    (a, st1) <- popI64 st
    Right (pushV (VI64 (fromIntegral (countTrailingZeros (fromIntegral a :: Word64)))) st1, FNext)
  I_I64Popcnt -> do
    (a, st1) <- popI64 st
    Right (pushV (VI64 (fromIntegral (popCount (fromIntegral a :: Word64)))) st1, FNext)
  I_I64Add -> binI64 (+) st
  I_I64Sub -> binI64 (-) st
  I_I64Mul -> binI64 (*) st
  I_I64And -> binI64 (.&.) st
  I_I64Or -> binI64 (.|.) st
  I_I64Xor -> binI64 xor st
  I_I64Shl -> shiftI64 shiftL st
  I_I64ShrS -> shiftI64 shiftR st
  I_I64ShrU -> shiftU64 shiftR st
  I_I64DivS -> divSI64 st
  I_I64DivU -> divUI64 st
  I_I64RemS -> remSI64 st
  I_I64RemU -> remUI64 st
  I_I64Eqz -> do
    (a, st1) <- popI64 st
    Right (pushV (VI32 (if a == 0 then 1 else 0)) st1, FNext)
  I_I64Eq -> cmpI64U (==) st
  I_I64Ne -> cmpI64U (/=) st
  I_I64LtS -> cmpI64S (<) st
  I_I64LtU -> cmpI64U (<) st
  I_I64GtS -> cmpI64S (>) st
  I_I64GtU -> cmpI64U (>) st
  I_I64LeS -> cmpI64S (<=) st
  I_I64LeU -> cmpI64U (<=) st
  I_I64GeS -> cmpI64S (>=) st
  I_I64GeU -> cmpI64U (>=) st
  I_I64ExtendI32S -> do
    (a, st1) <- popI32 st
    Right (pushV (VI64 (fromIntegral (fromIntegral a :: Int32))) st1, FNext)
  I_I64ExtendI32U -> do
    (a, st1) <- popI32 st
    Right (pushV (VI64 (fromIntegral a)) st1, FNext)
  I_I32WrapI64 -> do
    (a, st1) <- popI64 st
    Right (pushV (VI32 (fromIntegral a)) st1, FNext)
  I_F64Add -> binF64 (+) st
  I_F64Sub -> binF64 (-) st
  I_F64Mul -> binF64 (*) st
  I_F64Div -> binF64 (/) st
  I_F64Sqrt -> do
    (a, st1) <- popF64 st
    Right (pushV (VF64 (sqrt a)) st1, FNext)
  I_F64Eq -> cmpF64 (==) st
  I_F64Ne -> cmpF64 (/=) st
  I_F64Lt -> cmpF64 (<) st
  I_F64Gt -> cmpF64 (>) st
  I_F64Le -> cmpF64 (<=) st
  I_F64Ge -> cmpF64 (>=) st
  I_F64ConvertSI64 -> do
    (a, st1) <- popI64 st
    Right (pushV (VF64 (fromIntegral a)) st1, FNext)
  I_F64ConvertUI64 -> do
    (a, st1) <- popI64 st
    Right (pushV (VF64 (fromIntegral (fromIntegral a :: Word64))) st1, FNext)
  I_F64Neg -> do
    (a, st1) <- popF64 st
    Right (pushV (VF64 (negate a)) st1, FNext)
  I_F64Abs -> do
    (a, st1) <- popF64 st
    Right (pushV (VF64 (abs a)) st1, FNext)
  -- See Note [Float rounding in WasmGC] in 'MstgToWasmGc'.
  I_F64Ceil -> roundF64 ceilF64 st
  I_F64Floor -> roundF64 floorF64 st
  I_F64Trunc -> roundF64 truncF64 st
  I_F64Nearest -> roundF64 nearestF64 st
  I_I64TruncSF64 -> do
    (x, st1) <- popF64 st
    if isNaN x || x < -9223372036854775808.0 || x >= 9223372036854775808.0
      then Left "invalid conversion to integer"
      else Right (pushV (VI64 (truncate x)) st1, FNext)
  -- See Note [Float-word conversions in WasmGC] in 'MstgToWasmGc':
  -- the unsigned lane traps on NaN, negatives, and magnitudes at or
  -- above 2^64; the bit pattern wraps into 'VI64' modulo 2^64.
  I_I64TruncUF64 -> do
    (x, st1) <- popF64 st
    if isNaN x || x < 0.0 || x >= 18446744073709551616.0
      then Left "invalid conversion to integer"
      else Right (pushV (VI64 (fromInteger (truncate x :: Integer))) st1, FNext)
  -- See Note [Double-word bitcasts in WasmGC] in 'MstgToWasmGc':
  -- copy the IEEE-754 bits. 'castDoubleToWord64' /
  -- 'castWord64ToDouble' keep NaN payloads; the signed 'VI64'
  -- channel is the same two's-complement pattern.
  I_I64ReinterpretF64 -> do
    (x, st1) <- popF64 st
    Right (pushV (VI64 (fromIntegral (castDoubleToWord64 x) :: Int64)) st1, FNext)
  I_F64ReinterpretI64 -> do
    (a, st1) <- popI64 st
    Right (pushV (VF64 (castWord64ToDouble (fromIntegral a :: Word64))) st1, FNext)
  I_LocalGet x -> case IntMap.lookup (fromIntegral x) (iLocals st) of
    Just v -> Right (pushV v st, FNext)
    Nothing -> Left "uninitialized local"
  I_LocalSet x -> do
    (v, st1) <- popV st
    if IntMap.member (fromIntegral x) (iLocals st1)
      then Right (st1 { iLocals = IntMap.insert (fromIntegral x) v (iLocals st1) }, FNext)
      else Left "unknown local"
  I_LocalTee x -> do
    (v, st1) <- popV st
    if IntMap.member (fromIntegral x) (iLocals st1)
      then Right (pushV v (st1 { iLocals = IntMap.insert (fromIntegral x) v (iLocals st1) }), FNext)
      else Left "unknown local"
  I_GlobalGet x -> case IntMap.lookup (fromIntegral x) (iGlobals st) of
    Just v -> Right (pushV v st, FNext)
    Nothing -> Left "unknown global"
  I_GlobalSet x -> do
    (v, st1) <- popV st
    case IntMap.lookup (fromIntegral x) (iGlobMut st1) of
      Nothing -> Left "unknown global"
      Just False -> Left "immutable global"
      Just True -> Right (st1 { iGlobals = IntMap.insert (fromIntegral x) v (iGlobals st1) }, FNext)
  I_Block bt body -> doBlock st bt body
  I_Loop bt body -> doLoop st bt body
  I_If bt th el -> do
    (c, st1) <- popI32 st
    if c /= 0 then doBlock st1 bt th else doBlock st1 bt el
  I_Br n -> Right (st, FBranch (fromIntegral n))
  I_BrIf n -> do
    (c, st1) <- popI32 st
    Right (st1, if c /= 0 then FBranch (fromIntegral n) else FNext)
  I_BrTable ns dflt -> do
    (i, st1) <- popI32 st
    let n = fromIntegral i :: Int
        lbl = case totalIndexOracle ns n of
          Just v -> v
          Nothing -> dflt
    Right (st1, FBranch (fromIntegral lbl))
  I_Return -> Right (st, FReturn)
  I_Call f -> doCall st f
  I_CallRef t -> doCallRef st t False
  I_ReturnCall f -> doReturnCall st f
  I_ReturnCallRef t -> doCallRef st t True
  I_RefNull _ -> Right (pushV (VRef RNull) st, FNext)
  I_RefFunc f -> do
    _ <- lookupFunc st f
    Right (pushV (VRef (RFunc f)) st, FNext)
  I_RefIsNull -> do
    (r, st1) <- popRef st
    Right (pushV (VI32 (case r of RNull -> 1; _ -> 0)) st1, FNext)
  I_RefI31 -> do
    (w, st1) <- popI32 st
    Right (pushV (VRef (RI31 (wrapI31 w))) st1, FNext)
  I_I31GetS -> do
    (r, st1) <- popRef st
    case r of
      RI31 v -> Right (pushV (VI32 (fromIntegral v)) st1, FNext)
      RNull -> Left "null i31 reference"
      _ -> Left "expected i31"
  I_I31GetU -> do
    (r, st1) <- popRef st
    case r of
      RI31 v -> Right (pushV (VI32 (fromIntegral v .&. 0x7FFFFFFF)) st1, FNext)
      RNull -> Left "null i31 reference"
      _ -> Left "expected i31"
  I_StructNew ti -> do
    fts <- structFields st ti
    (argv, st1) <- popN (length fts) st
    allocStruct st1 ti (zipWith (\f v -> (ftStorage f, maskStored (ftStorage f) v)) fts argv)
  I_StructNewDefault ti -> do
    fts <- structFields st ti
    allocStruct st ti (map defaultStored fts)
  I_StructGet ti fi -> structGet st ti fi False False
  I_StructGetS ti fi -> structGet st ti fi True False
  I_StructGetU ti fi -> structGet st ti fi False True
  I_StructSet ti fi -> structSet st ti fi
  I_ArrayNew ti -> do
    fld <- arrayField st ti
    (len, st1) <- popI32 st
    (initV, st2) <- popV st1
    checkArrayLen len
    allocArray st2 ti (replicate (fromIntegral len) (maskStored (ftStorage fld) initV))
  I_ArrayNewDefault ti -> do
    fld <- arrayField st ti
    (len, st1) <- popI32 st
    checkArrayLen len
    let (_, defV) = defaultStored fld
    allocArray st1 ti (replicate (fromIntegral len) defV)
  I_ArrayGet ti -> arrayGet st ti False False
  I_ArrayGetS ti -> arrayGet st ti True False
  I_ArrayGetU ti -> arrayGet st ti False True
  I_ArraySet ti -> arraySet st ti
  I_ArrayLen -> do
    (r, st1) <- popRef st
    case r of
      RArray a -> case (heapArray (iHeap st1)) IntMap.!? a of
        Just (_, es) -> Right (pushV (VI32 (fromIntegral (length es))) st1, FNext)
        Nothing -> Left "unknown array reference"
      RNull -> Left "null array reference"
      _ -> Left "expected array"
  I_RefTest rt -> do
    (r, st1) <- popRef st
    let b = case r of
          RNull -> 0
          _ -> if heapMatches st1 r rt then 1 else 0
    Right (pushV (VI32 b) st1, FNext)
  I_RefCast rt -> do
    (r, st1) <- popRef st
    case r of
      RNull ->
        if rtNullable rt
          then Right (pushV (VRef RNull) st1, FNext)
          else Left "null cast"
      _ ->
        if heapMatches st1 r rt
          then Right (pushV (VRef r) st1, FNext)
          else Left "cast failure"
  I_BrOnCast l _ rt2 -> do
    (r, st1) <- popRef st
    case r of
      RNull -> Right (pushV (VRef RNull) st1, FNext)
      _ ->
        if heapMatches st1 r rt2
          then Right (pushV (VRef r) st1, FBranch (fromIntegral l))
          else Right (pushV (VRef r) st1, FNext)
  I_AnyConvertExtern -> do
    (r, st1) <- popRef st
    case r of
      RNull -> Right (pushV (VRef RNull) st1, FNext)
      RExtern inner -> Right (pushV (VRef inner) st1, FNext)
      _ -> Left "any.convert_extern of non-extern"
  I_ExternConvertAny -> do
    (r, st1) <- popRef st
    case r of
      RNull -> Right (pushV (VRef RNull) st1, FNext)
      RExtern _ -> Left "extern.convert_any of extern"
      _ -> Right (pushV (VRef (RExtern r)) st1, FNext)
  -- See Note [WASI linear-memory operators] in 'WasmGcAst': the
  -- oracle models the GC heap only. Linear-memory operators fail
  -- closed here; WASI CLI modules execute under wasmtime.
  I_I32Load _ _ -> Left "oracle: linear memory not modelled"
  I_I64Load _ _ -> Left "oracle: linear memory not modelled"
  I_I32Load8U _ _ -> Left "oracle: linear memory not modelled"
  I_I32Store _ _ -> Left "oracle: linear memory not modelled"
  I_I64Store _ _ -> Left "oracle: linear memory not modelled"
  I_I32Store8 _ _ -> Left "oracle: linear memory not modelled"
  I_MemorySize -> Left "oracle: linear memory not modelled"
  I_MemoryGrow -> Left "oracle: linear memory not modelled"
  -- See Note [WasmGC exceptions and tags] in 'WasmGcAst': the
  -- simulator has no exception-value model, so every exception
  -- operator refuses fail-closed instead of guessing an unwind.
  I_Throw _ -> Left "oracle: throw not modelled"
  I_ThrowRef -> Left "oracle: throw_ref not modelled"
  I_TryTable _ _ _ -> Left "oracle: try_table not modelled"

-- ---------------------------------------------------------------------------
-- Interpreter: integer and float ALU helpers
-- ---------------------------------------------------------------------------

-- | Wrap an i32 into a 31-bit signed i31 payload.
wrapI31 :: Word32 -> Int32
wrapI31 w =
  let x = fromIntegral (w .&. 0x7FFFFFFF) :: Int32
  in if x .&. 0x40000000 /= 0 then x + minBound else x

-- | i32 binary operation with wrap-around.
binI32 :: (Word32 -> Word32 -> Word32) -> Interp -> Either String (Interp, Flow)
binI32 f st = do
  (b, st1) <- popI32 st
  (a, st2) <- popI32 st1
  Right (pushV (VI32 (f a b)) st2, FNext)

-- | i32 unary operation.
unI32 :: (Word32 -> Word32) -> Interp -> Either String (Interp, Flow)
unI32 f st = do
  (a, st1) <- popI32 st
  Right (pushV (VI32 (f a)) st1, FNext)

-- | i32 signed comparison.
cmpI32S :: (Int32 -> Int32 -> Bool) -> Interp -> Either String (Interp, Flow)
cmpI32S f st = do
  (b, st1) <- popI32 st
  (a, st2) <- popI32 st1
  let r = f (fromIntegral a) (fromIntegral b)
  Right (pushV (VI32 (if r then 1 else 0)) st2, FNext)

-- | i32 unsigned comparison.
cmpI32U :: (Word32 -> Word32 -> Bool) -> Interp -> Either String (Interp, Flow)
cmpI32U f st = do
  (b, st1) <- popI32 st
  (a, st2) <- popI32 st1
  Right (pushV (VI32 (if f a b then 1 else 0)) st2, FNext)

-- | i32 shifts with masked amounts.
shiftI32 :: (Word32 -> Int -> Word32) -> Interp -> Either String (Interp, Flow)
shiftI32 f st = do
  (b, st1) <- popI32 st
  (a, st2) <- popI32 st1
  Right (pushV (VI32 (f a (fromIntegral (b .&. 31)))) st2, FNext)

-- | i32 arithmetic shift right.
shiftSI32 :: (Int32 -> Int -> Int32) -> Interp -> Either String (Interp, Flow)
shiftSI32 f st = do
  (b, st1) <- popI32 st
  (a, st2) <- popI32 st1
  Right (pushV (VI32 (fromIntegral (f (fromIntegral a) (fromIntegral (b .&. 31))))) st2, FNext)

-- | i32 rotate left\/right with masked amounts.
rotL32 :: Word32 -> Word32 -> Word32
rotL32 a b = rotate a (fromIntegral (b .&. 31) :: Int)

rotR32 :: Word32 -> Word32 -> Word32
rotR32 a b = rotate a (negate (fromIntegral (b .&. 31) :: Int))

-- | Signed division traps on zero and minBound\/-1.
divSI32 :: Interp -> Either String (Interp, Flow)
divSI32 st = do
  (b, st1) <- popI32 st
  (a, st2) <- popI32 st1
  let x = fromIntegral a :: Int32
      y = fromIntegral b :: Int32
  if y == 0
    then Left "integer divide by zero"
    else if x == minBound && y == -1
      then Left "integer overflow"
      else Right (pushV (VI32 (fromIntegral (x `quot` y))) st2, FNext)

divUI32 :: Interp -> Either String (Interp, Flow)
divUI32 st = do
  (b, st1) <- popI32 st
  (a, st2) <- popI32 st1
  if b == 0
    then Left "integer divide by zero"
    else Right (pushV (VI32 (a `quot` b)) st2, FNext)

remSI32 :: Interp -> Either String (Interp, Flow)
remSI32 st = do
  (b, st1) <- popI32 st
  (a, st2) <- popI32 st1
  let x = fromIntegral a :: Int32
      y = fromIntegral b :: Int32
  if y == 0
    then Left "integer divide by zero"
    else if x == minBound && y == -1
      then Right (pushV (VI32 0) st2, FNext)
      else Right (pushV (VI32 (fromIntegral (x `rem` y))) st2, FNext)

remUI32 :: Interp -> Either String (Interp, Flow)
remUI32 st = do
  (b, st1) <- popI32 st
  (a, st2) <- popI32 st1
  if b == 0
    then Left "integer divide by zero"
    else Right (pushV (VI32 (a `rem` b)) st2, FNext)

-- | i64 binary operation with wrap-around.
binI64 :: (Int64 -> Int64 -> Int64) -> Interp -> Either String (Interp, Flow)
binI64 f st = do
  (b, st1) <- popI64 st
  (a, st2) <- popI64 st1
  Right (pushV (VI64 (f a b)) st2, FNext)

-- | i64 signed comparison.
cmpI64S :: (Int64 -> Int64 -> Bool) -> Interp -> Either String (Interp, Flow)
cmpI64S f st = do
  (b, st1) <- popI64 st
  (a, st2) <- popI64 st1
  Right (pushV (VI32 (if f a b then 1 else 0)) st2, FNext)

-- | i64 unsigned comparison via 'Word64'.
cmpI64U :: (Word64 -> Word64 -> Bool) -> Interp -> Either String (Interp, Flow)
cmpI64U f st = do
  (b, st1) <- popI64 st
  (a, st2) <- popI64 st1
  let r = f (fromIntegral a) (fromIntegral b)
  Right (pushV (VI32 (if r then 1 else 0)) st2, FNext)

-- | i64 shifts with masked amounts.
shiftI64 :: (Int64 -> Int -> Int64) -> Interp -> Either String (Interp, Flow)
shiftI64 f st = do
  (b, st1) <- popI64 st
  (a, st2) <- popI64 st1
  Right (pushV (VI64 (f a (fromIntegral (b .&. 63)))) st2, FNext)

-- | i64 logical shift right through 'Word64'.
shiftU64 :: (Word64 -> Int -> Word64) -> Interp -> Either String (Interp, Flow)
shiftU64 f st = do
  (b, st1) <- popI64 st
  (a, st2) <- popI64 st1
  Right (pushV (VI64 (fromIntegral (f (fromIntegral a) (fromIntegral (b .&. 63))))) st2, FNext)

divSI64 :: Interp -> Either String (Interp, Flow)
divSI64 st = do
  (b, st1) <- popI64 st
  (a, st2) <- popI64 st1
  if b == 0
    then Left "integer divide by zero"
    else if a == minBound && b == -1
      then Left "integer overflow"
      else Right (pushV (VI64 (a `quot` b)) st2, FNext)

divUI64 :: Interp -> Either String (Interp, Flow)
divUI64 st = do
  (b, st1) <- popI64 st
  (a, st2) <- popI64 st1
  let x = fromIntegral a :: Word64
      y = fromIntegral b :: Word64
  if y == 0
    then Left "integer divide by zero"
    else Right (pushV (VI64 (fromIntegral (x `quot` y))) st2, FNext)

remSI64 :: Interp -> Either String (Interp, Flow)
remSI64 st = do
  (b, st1) <- popI64 st
  (a, st2) <- popI64 st1
  if b == 0
    then Left "integer divide by zero"
    else if a == minBound && b == -1
      then Right (pushV (VI64 0) st2, FNext)
      else Right (pushV (VI64 (a `rem` b)) st2, FNext)

remUI64 :: Interp -> Either String (Interp, Flow)
remUI64 st = do
  (b, st1) <- popI64 st
  (a, st2) <- popI64 st1
  let x = fromIntegral a :: Word64
      y = fromIntegral b :: Word64
  if y == 0
    then Left "integer divide by zero"
    else Right (pushV (VI64 (fromIntegral (x `rem` y))) st2, FNext)

-- | f64 binary operation (IEEE semantics via 'Double').
-- | Apply an @f64@ rounding to the stack top (See Note [Float
-- rounding in WasmGC] in 'MstgToWasmGc').
roundF64 :: (Double -> Integer) -> Interp -> Either String (Interp, Flow)
roundF64 rnd st = do
  (a, st1) <- popF64 st
  Right (pushV (VF64 (roundWith rnd a)) st1, FNext)

-- | Total rounding: NaN, infinities and integral magnitudes (at or
-- above @2^52@ every @f64@ is integral) pass through bit-exactly; a
-- zero result keeps the operand's sign, as @f64.ceil@ and friends do
-- (@ceil(-0.5) = -0.0@).
roundWith :: (Double -> Integer) -> Double -> Double
roundWith rnd x
  | isNaN x || isInfinite x || abs x >= 4503599627370496 = x
  | r == 0 && (x < 0 || isNegativeZero x) = -0.0
  | otherwise = fromInteger r
  where r = rnd x

ceilF64, floorF64, truncF64, nearestF64 :: Double -> Integer
ceilF64 = ceiling
floorF64 = floor
truncF64 = truncate
-- 'round' is round-half-to-even, as @f64.nearest@ requires.
nearestF64 = round

binF64 :: (Double -> Double -> Double) -> Interp -> Either String (Interp, Flow)
binF64 f st = do
  (b, st1) <- popF64 st
  (a, st2) <- popF64 st1
  Right (pushV (VF64 (f a b)) st2, FNext)

-- | f64 comparison (NaN behaves per IEEE: only @\/=@ holds).
cmpF64 :: (Double -> Double -> Bool) -> Interp -> Either String (Interp, Flow)
cmpF64 f st = do
  (b, st1) <- popF64 st
  (a, st2) <- popF64 st1
  Right (pushV (VI32 (if f a b then 1 else 0)) st2, FNext)

-- ---------------------------------------------------------------------------
-- Interpreter: GC heap operations
-- ---------------------------------------------------------------------------

-- | Field list of a struct type.
structFields :: Interp -> Word32 -> Either String [FieldType]
structFields st ti = do
  sub <- lookupT st ti
  case stComp sub of
    CT_Struct fts -> Right fts
    _ -> Left ("not a struct type " ++ show ti)

-- | Element field of an array type.
arrayField :: Interp -> Word32 -> Either String FieldType
arrayField st ti = do
  sub <- lookupT st ti
  case stComp sub of
    CT_Array fld -> Right fld
    _ -> Left ("not an array type " ++ show ti)

-- | Array lengths are bounded.
checkArrayLen :: Word32 -> Either String ()
checkArrayLen len =
  if len > 1000000 then Left "array length out of bounds" else Right ()

-- | Allocate a struct, pushing its reference.
allocStruct :: Interp -> Word32 -> [(StorageType, Val)] -> Either String (Interp, Flow)
allocStruct st ti flds =
  let a = iNext st
      hp = iHeap st
      hp' = hp { heapStruct = IntMap.insert a (ti, flds) (heapStruct hp) }
  in Right (pushV (VRef (RStruct a)) st { iHeap = hp', iNext = a + 1 }, FNext)

-- | Allocate an array, pushing its reference.
allocArray :: Interp -> Word32 -> [Val] -> Either String (Interp, Flow)
allocArray st ti es =
  let a = iNext st
      hp = iHeap st
      hp' = hp { heapArray = IntMap.insert a (ti, es) (heapArray hp) }
  in Right (pushV (VRef (RArray a)) st { iHeap = hp', iNext = a + 1 }, FNext)

-- | Fetch a struct object or trap on null\/type mismatch.
fetchStruct :: Interp -> Either String (Int, Word32, [(StorageType, Val)], Interp)
fetchStruct st = do
  (r, st1) <- popRef st
  case r of
    RStruct a -> case (heapStruct (iHeap st1)) IntMap.!? a of
      Just (ti, flds) -> Right (a, ti, flds, st1)
      Nothing -> Left "unknown struct reference"
    RNull -> Left "null struct reference"
    _ -> Left "expected struct"

-- | Struct field read with bounds checking.
structGet :: Interp -> Word32 -> Word32 -> Bool -> Bool -> Either String (Interp, Flow)
structGet st ti fi isS isU = do
  (_, _, flds, st1) <- fetchStruct st
  _ <- lookupT st1 ti
  let n = fromIntegral fi :: Int
  case totalIndexOracle flds n of
    Nothing -> Left "unknown field"
    Just (s, v) ->
      let out = if isS then extendRead True s v
                else if isU then maskStored s v
                else extendRead False s v
      in Right (pushV out st1, FNext)

-- | Struct field write with bounds, null and mutability checks.
structSet :: Interp -> Word32 -> Word32 -> Either String (Interp, Flow)
structSet st ti fi = do
  (v, st1) <- popV st
  (a, _, flds, st2) <- fetchStruct st1
  fts <- structFields st2 ti
  let n = fromIntegral fi :: Int
  case (totalIndexOracle flds n, totalIndexOracle fts n) of
    (Just (s, _), Just ft)
      | not (ftMut ft) -> Left "immutable field"
      | otherwise ->
          let flds' = take n flds ++ [(s, maskStored s v)] ++ drop (n + 1) flds
              hp = iHeap st2
              actualTi = case (heapStruct hp) IntMap.!? a of
                Just (t, _) -> t
                Nothing -> ti
              hp' = hp { heapStruct = IntMap.insert a (actualTi, flds') (heapStruct hp) }
          in Right (st2 { iHeap = hp' }, FNext)
    _ -> Left "unknown field"

-- | Fetch an array object or trap on null\/type mismatch.
fetchArray :: Interp -> Either String (Int, Word32, [Val], Interp)
fetchArray st = do
  (r, st1) <- popRef st
  case r of
    RArray a -> case (heapArray (iHeap st1)) IntMap.!? a of
      Just (ti, es) -> Right (a, ti, es, st1)
      Nothing -> Left "unknown array reference"
    RNull -> Left "null array reference"
    _ -> Left "expected array"

-- | Array element read with bounds checking (index is on top of
-- the reference).
arrayGet :: Interp -> Word32 -> Bool -> Bool -> Either String (Interp, Flow)
arrayGet st ti isS isU = do
  (i, st1) <- popI32 st
  (_, actualTi, es, st2) <- fetchArray st1
  fld <- arrayField st2 actualTi
  _ <- lookupT st2 ti
  let n = fromIntegral i :: Int
      s = ftStorage fld
  case totalIndexOracle es n of
    Nothing -> Left "array index out of bounds"
    Just v ->
      let out = if isS then extendRead True s v
                else if isU then maskStored s v
                else extendRead False s v
      in Right (pushV out st2, FNext)

-- | Array element write with bounds, null and mutability checks.
arraySet :: Interp -> Word32 -> Either String (Interp, Flow)
arraySet st ti = do
  (v, st1) <- popV st
  (i, st2) <- popI32 st1
  (a, actualTi, es, st3) <- fetchArray st2
  fld <- arrayField st3 actualTi
  _ <- lookupT st3 ti
  let n = fromIntegral i :: Int
  if n < 0 || n >= length es
    then Left "array index out of bounds"
    else if not (ftMut fld)
      then Left "immutable field"
      else do
        let s = ftStorage fld
            es' = take n es ++ [maskStored s v] ++ drop (n + 1) es
            hp = iHeap st3
            hp' = hp { heapArray = IntMap.insert a (actualTi, es') (heapArray hp) }
        Right (st3 { iHeap = hp' }, FNext)

-- ---------------------------------------------------------------------------
-- Interpreter: calls with a trampoline for tail calls
-- ---------------------------------------------------------------------------

-- | Direct call: pop operands, run to completion, push results.
doCall :: Interp -> Word32 -> Either String (Interp, Flow)
doCall st f = do
  fd <- lookupFunc st f
  let sig = fdSig fd
      nP = length (ftParams sig)
  (argv, st1) <- popN nP st
  st2 <- callFunc (countThunk st1 f) fd argv
  Right (st2, FNext)

-- | Reference call; @isTail@ selects 'I_ReturnCallRef' behaviour.
doCallRef :: Interp -> Word32 -> Bool -> Either String (Interp, Flow)
doCallRef st t isTail = do
  (r, st1) <- popRef st
  case r of
    RFunc f -> do
      fd <- lookupFunc st1 f
      sub <- lookupT st1 t
      expected <- case stComp sub of
        CT_Func ft -> Right ft
        _ -> Left ("not a function type " ++ show t)
      if fdSig fd /= expected
        then Left "indirect call type mismatch"
        else do
          let nP = length (ftParams (fdSig fd))
          (argv, st2) <- popN nP st1
          let st3 = countThunk st2 f
          if isTail
            then Right (st3, FTail f argv)
            else do
              st4 <- callFunc st3 fd argv
              Right (st4, FNext)
    RNull -> Left "null function reference"
    _ -> Left "call_ref on non-function"

-- | Tail call to a static target: replace the current frame.
doReturnCall :: Interp -> Word32 -> Either String (Interp, Flow)
doReturnCall st f = do
  fd <- lookupFunc st f
  let nP = length (ftParams (fdSig fd))
  (argv, st1) <- popN nP st
  Right (countThunk st1 f, FTail f argv)

-- | Run a function to completion: results are pushed onto the saved
-- caller stack. Tail calls loop here with unchanged depth (O(1)
-- frame space).
callFunc :: Interp -> FuncDef -> [Val] -> Either String Interp
callFunc st fd argv = do
  let savedStack = iStack st
      savedLocals = iLocals st
      savedLabels = iLabels st
      savedDepth = iDepth st
      depth' = savedDepth + 1
      locs = IntMap.fromList (zip [0 ..] (argv ++ map zeroVal (fdExtra fd)))
      frame = st { iStack = []
                 , iLocals = locs
                 , iLabels = []
                 , iDepth = depth'
                 , iMaxDepth = max (iMaxDepth st) depth' }
  (stN, rs) <- runLoop frame fd
  Right (pushResults rs (stN { iStack = savedStack
                            , iLocals = savedLocals
                            , iLabels = savedLabels
                            , iDepth = savedDepth }))

-- | Function body driver; also resolves 'FTail' without growing depth.
runLoop :: Interp -> FuncDef -> Either String (Interp, [Val])
runLoop st fd = do
  (st1, fl) <- execSeq st (fdBody fd)
  let nR = length (ftResults (fdSig fd))
  case fl of
    FNext -> finish st1 nR
    FReturn -> finish st1 nR
    FBranch 0 -> finish st1 nR
    FBranch _ -> Left "branch out of function"
    FTail f argv -> do
      fd2 <- lookupFunc st1 f
      let nP = length (ftParams (fdSig fd2))
      if length argv /= nP
        then Left "arity mismatch"
        else do
          let locs = IntMap.fromList (zip [0 ..] (argv ++ map zeroVal (fdExtra fd2)))
              frame = st1 { iStack = [], iLocals = locs, iLabels = [] }
          runLoop frame fd2
  where
    finish stN nR = do
      rs <- takeTop nR stN
      Right (stN, rs)

-- ---------------------------------------------------------------------------
-- Entry points
-- ---------------------------------------------------------------------------

-- | Run the start function (if any) then @main@ on a loaded module.
runLoaded :: LoadedModule -> [Integer] -> Either String SimOutcome
runLoaded lm argv = do
  let st0 = mkInterp lm
  st1 <- case lmStart lm of
    Nothing -> Right st0
    Just f -> do
      fd <- lookupFunc st0 f
      if not (null (ftParams (fdSig fd))) || not (null (ftResults (fdSig fd)))
        then Left "bad start type"
        else callFunc st0 fd []
  mainF <- case [f | ExpFunc nm f <- lmExports lm, nm == "main"] of
    [f] -> Right f
    _ -> case [() | ExpGlobal nm _ <- lmExports lm, nm == "main"] of
      [_] -> Left "main must be a function"
      _ -> Left "missing main export"
  fd <- lookupFunc st1 mainF
  let sig = fdSig fd
      ps = ftParams sig
      rs = ftResults sig
  if any (/= VT_I64) ps
    then Left "main params must be i64"
    else if any (/= VT_I64) rs
      then Left "main must return i64"
      else if length argv /= length ps
        then Left "main arity mismatch"
        else do
          st2 <- callFunc st1 fd (map (VI64 . fromInteger) argv)
          outs <- takeTop (length rs) st2
          ints <- mapM asI64Result outs
          Right (SimOutcome ints (SimStats (iMaxDepth st2) (iForces st2) (iSteps st2)))
  where
    asI64Result (VI64 i) = Right (toInteger i)
    asI64Result _ = Left "main must return i64"

-- | Decode Wasm bytes, then run export @main@ with the given i64
-- arguments, returning i64 results as 'Integer's.
runWasmBytes :: ByteString -> [Integer] -> Either String SimOutcome
runWasmBytes bs argv = do
  rm <- parseModule bs
  lm <- assemble rm
  runLoaded lm argv

-- | Run a 'WasmModule' AST directly with the given i64 arguments.
runWasmModule :: WasmModule -> [Integer] -> Either String SimOutcome
runWasmModule m argv = do
  lm <- fromAST m
  runLoaded lm argv
