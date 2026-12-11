-- SPDX-License-Identifier: Apache-2.0
-- | Typed AST for W3C WebAssembly 3.0 binary modules with the GC and
-- Tail-Call proposals. Covers exactly the subset the pure-Haskell
-- emitter ('WasmGcBinaryWriter'), structural verifier
-- ('WasmGcVerifier'), compiler ('MstgToWasmGc') and simulator
-- ('WasmGcSimOracle') agree on. Canonical opcode and section-id
-- constants live here so writer, verifier and oracle cannot drift.
module WasmGcAst
  ( ValType (..)
  , HeapType (..)
  , RefType (..)
  , StorageType (..)
  , FieldType (..)
  , FuncType (..)
  , CompositeType (..)
  , SubType (..)
  , RecGroup (..)
  , BlockType (..)
  , CatchClause (..)
  , Instr (..)
  , WasmTag (..)
  , WasmFunc (..)
  , WasmGlobal (..)
  , WasmExport (..)
  , WasmImport (..)
  , WasmElem (..)
  , WasmMem (..)
  , WasmModule (..)
  , WasmModuleSummary (..)
  , concreteRefType
  , maxStructFields
  , checkStructFields
  , checkSubTypeLayout
  , hostCImportModule
  , validHostCLabel
  , flattenTypes
  , flattenTypesB3
  , indexList
  , indexSubTypesB3
  , lookupSubType
  , lookupSubTypeB3
  , funcTypeOf
  , f32BitsOfF64
  , f64OfF32Bits
  , wasmMagic
  , wasmVersion
  , secType, secImport, secFunction, secGlobal, secExport
  , secStart, secElem, secCode, secMemory, secTag, secRank
  , gcStructNew, gcStructNewDefault, gcStructGet, gcStructGetS
  , gcStructGetU, gcStructSet, gcArrayNew, gcArrayNewDefault
  , gcArrayGet, gcArrayGetS, gcArrayGetU, gcArraySet, gcArrayLen
  , gcArrayNewFixed, gcRefTest, gcRefTestNull, gcRefCast
  , gcRefCastNull, gcBrOnCast, gcBrOnCastFail, gcRefI31
  , gcI31GetS, gcI31GetU
  , gcAnyConvertExtern, gcExternConvertAny, gcRefEq
  , HsXFrameKind (..)
  , hsXFrameKindCode, hsXFieldKind, hsXFieldSavedMask, hsXFieldNext
  , hsXFieldPayload, hsXFrameFields, hsXFrameSubtype
  , hsStableFieldId, hsStableFieldPayload, hsStableFieldLive
  , hsStableFieldNext, hsStablePtrFields, hsStablePtrSubtype
  , hsWeakFieldKey, hsWeakFieldVal, hsWeakFieldFin, hsWeakFieldLive
  , hsWeakFieldNext, hsWeakFields, hsWeakSubtype
  , hsAddrFieldArr, hsAddrFieldBase, hsAddrFields, hsAddrSubtype
  ) where

import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word32)

-- | WebAssembly value types: numeric plus GC reference types.
data ValType
  = VT_I32
  | VT_I64
  | VT_F64
  | VT_Ref RefType
  deriving (Eq, Show)

-- | Heap types: abstract plus concrete type indices ('s33').
data HeapType
  = HT_Any
  | HT_Eq
  | HT_I31
  | HT_Struct
  | HT_Array
  | HT_Func
  | HT_NoFunc
  | HT_Extern
  | HT_NoExtern
  | HT_Exn
  | HT_Var Word32
  deriving (Eq, Show)

-- | Reference type: nullability plus heap type.
data RefType = RefType
  { rtNullable :: Bool
  , rtHeap :: HeapType
  } deriving (Eq, Show)

-- | The non-null reference type of a concrete heap index: the
-- operand type of a @ref.test@ dispatch probe (See Note [ADT
-- br_on_cast/br_table dispatch in WasmGC] in 'MstgToWasmGc'), where
-- a null scrutinee must answer false rather than match.
concreteRefType :: Word32 -> RefType
concreteRefType idx = RefType False (HT_Var idx)

-- Note [W288 canonical GC struct field layout]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The AST admits any field list a caller constructs, so a struct
-- with an absurd field count, a subtype naming itself as its own
-- supertype, or multiple supertypes (the verifier allows at most
-- one) could be built and only fail far downstream. This subset's
-- canonical bound is 'maxStructFields'; 'checkStructFields' pins
-- one struct's field list inside it and 'checkSubTypeLayout' pins
-- a subtype at its flattened index: at most one supertype, never
-- itself, and struct fields inside the bound. Every violation
-- fails closed with the @refuse-wasmgc:@ prefix. Heap-type field
-- references are deliberately not re-checked here: 'WasmGcVerifier'
-- owns index resolution against the whole module.

-- | Canonical bound on one struct's field count in this subset
-- (See Note [W288 canonical GC struct field layout]).
maxStructFields :: Int
maxStructFields = 1000000

-- | Pin one struct field list inside 'maxStructFields' (See Note
-- [W288 canonical GC struct field layout]).
checkStructFields :: [FieldType] -> Either String ()
checkStructFields fields
  | length fields > maxStructFields =
      Left "refuse-wasmgc: struct field count out of range"
  | otherwise = Right ()

-- | Pin one subtype at flattened index @self@: at most one
-- supertype, never itself, struct fields in bound (See Note
-- [W288 canonical GC struct field layout]).
checkSubTypeLayout :: Word32 -> SubType -> Either String ()
checkSubTypeLayout self sub
  | length (stSupers sub) > 1 =
      Left "refuse-wasmgc: subtype names multiple supertypes"
  | self `elem` stSupers sub =
      Left "refuse-wasmgc: subtype is its own supertype"
  | otherwise = case stComp sub of
      CT_Struct fields -> checkStructFields fields
      CT_Array _ -> Right ()
      CT_Func _ -> Right ()

-- | Storage types: value types plus packed 8\/16-bit lanes.
data StorageType
  = ST_Val ValType
  | ST_Pack8
  | ST_Pack16
  deriving (Eq, Show)

-- | A struct\/array field: mutability plus storage type.
data FieldType = FieldType
  { ftMut :: Bool
  , ftStorage :: StorageType
  } deriving (Eq, Show)

-- | Function signatures: parameters and (multi-value) results.
data FuncType = FuncType
  { ftParams :: [ValType]
  , ftResults :: [ValType]
  } deriving (Eq, Show)

-- | Composite types: structs, arrays and plain function types.
data CompositeType
  = CT_Struct [FieldType]
  | CT_Array FieldType
  | CT_Func FuncType
  deriving (Eq, Show)

-- | A subtype definition: final flag, explicit supertypes, payload.
data SubType = SubType
  { stFinal :: Bool
  , stSupers :: [Word32]
  , stComp :: CompositeType
  } deriving (Eq, Show)

-- | A recursive type group: one or more mutually recursive subtypes.
newtype RecGroup = RecGroup [SubType]
  deriving (Eq, Show)

-- | Block\/loop\/if result annotation.
data BlockType
  = BT_Empty
  | BT_Val ValType
  | BT_Type Word32
  deriving (Eq, Show)

-- | One @try_table@ catch clause (exception-handling proposal):
-- @0x00@ catch (tag, label), @0x01@ catch_ref (tag, label), @0x02@
-- catch_all (label), @0x03@ catch_all_ref (label). Labels exclude
-- the @try_table@ itself: they index only enclosing labels.
-- See Note [WasmGC exceptions and tags].
data CatchClause
  = CatchTag Word32 Word32
  | CatchAll Word32
  | CatchTagRef Word32 Word32
  | CatchAllRef Word32
  deriving (Eq, Show)

-- | Instructions in the agreed subset. GC instructions carry their
-- type\/field immediates; tail calls carry the callee function or
-- signature index.
data Instr
  = I_Unreachable
  | I_Nop
  | I_Drop
  | I_Select
  | I_I32Const Integer
  | I_I64Const Integer
  | I_F64Const Double
  | I_I32Add | I_I32Sub | I_I32Mul | I_I32DivS | I_I32RemS
  | I_I32DivU | I_I32RemU | I_I32And | I_I32Or | I_I32Xor
  | I_I32Shl | I_I32ShrS | I_I32ShrU | I_I32Rotl | I_I32Rotr
  | I_I32Clz | I_I32Ctz | I_I32Popcnt
  | I_I32Eqz | I_I32Eq | I_I32Ne
  | I_I32LtS | I_I32LtU | I_I32GtS | I_I32GtU
  | I_I32LeS | I_I32LeU | I_I32GeS | I_I32GeU
  | I_I64Add | I_I64Sub | I_I64Mul | I_I64DivS | I_I64RemS
  | I_I64DivU | I_I64RemU | I_I64And | I_I64Or | I_I64Xor
  | I_I64Shl | I_I64ShrS | I_I64ShrU
  | I_I64Clz | I_I64Ctz | I_I64Popcnt
  | I_I64Eqz | I_I64Eq | I_I64Ne
  | I_I64LtS | I_I64LtU | I_I64GtS | I_I64GtU
  | I_I64LeS | I_I64LeU | I_I64GeS | I_I64GeU
  | I_I64ExtendI32S | I_I64ExtendI32U
  | I_I32WrapI64
  | I_F64Add | I_F64Sub | I_F64Mul | I_F64Div | I_F64Sqrt | I_F64Neg | I_F64Abs
  | I_F64Ceil | I_F64Floor | I_F64Trunc | I_F64Nearest
  | I_F64Eq | I_F64Ne | I_F64Lt | I_F64Gt | I_F64Le | I_F64Ge
  | I_F64ConvertSI64 | I_F64ConvertUI64 | I_I64TruncSF64 | I_I64TruncUF64
  | I_I64ReinterpretF64 | I_F64ReinterpretI64
  | I_LocalGet Word32 | I_LocalSet Word32 | I_LocalTee Word32
  | I_GlobalGet Word32 | I_GlobalSet Word32
  | I_Block BlockType [Instr]
  | I_Loop BlockType [Instr]
  | I_If BlockType [Instr] [Instr]
  | I_Br Word32 | I_BrIf Word32 | I_BrTable [Word32] Word32
  | I_Return
  | I_Call Word32
  | I_CallRef Word32
  | I_ReturnCall Word32
  | I_ReturnCallRef Word32
  | I_RefNull HeapType
  | I_RefFunc Word32
  | I_RefIsNull
  | I_RefI31
  | I_I31GetS | I_I31GetU
  | I_StructNew Word32
  | I_StructNewDefault Word32
  | I_StructGet Word32 Word32
  | I_StructGetS Word32 Word32
  | I_StructGetU Word32 Word32
  | I_StructSet Word32 Word32
  | I_ArrayNew Word32
  | I_ArrayNewDefault Word32
  | I_ArrayGet Word32 | I_ArrayGetS Word32 | I_ArrayGetU Word32
  | I_ArraySet Word32
  | I_ArrayLen
  | I_RefTest RefType
  | I_RefCast RefType
  | I_BrOnCast Word32 RefType RefType
  | I_AnyConvertExtern
  | I_ExternConvertAny
  -- Linear-memory operators (MVP single-memory encoding: each
  -- load/store carries @align@ then @offset@ as u32 LEB immediates;
  -- See Note [WASI linear-memory operators]).
  | I_I32Load Word32 Word32
  | I_I64Load Word32 Word32
  | I_I32Load8U Word32 Word32
  | I_I32Store Word32 Word32
  | I_I64Store Word32 Word32
  | I_I32Store8 Word32 Word32
  | I_MemorySize
  | I_MemoryGrow
  -- Exception-handling operators (See Note [WasmGC exceptions and
  -- tags]): @throw@=0x08 (tag index), @throw_ref@=0x0A,
  -- @try_table@=0x1F (block type, catch clauses, body).
  | I_Throw Word32
  | I_ThrowRef
  | I_TryTable BlockType [CatchClause] [Instr]
  deriving (Eq, Show)

-- | A defined function: signature index, extra locals, body, name.
data WasmFunc = WasmFunc
  { wfTypeIdx :: Word32
  , wfLocals :: [ValType]
  , wfBody :: [Instr]
  , wfName :: String
  } deriving (Eq, Show)

-- | A global: mutability, type and constant init expression.
data WasmGlobal = WasmGlobal
  { wgMut :: Bool
  , wgType :: ValType
  , wgInit :: [Instr]
  } deriving (Eq, Show)

-- | Exports: functions, globals, and linear memories by name
-- (See Note [WASI linear-memory operators]).
data WasmExport
  = ExpFunc String Word32
  | ExpGlobal String Word32
  | ExpMem String Word32
  deriving (Eq, Show)

-- | Imports: module name, field name, expected signature.
data WasmImport = WasmImport
  { wiModule :: String
  , wiName :: String
  , wiType :: FuncType
  } deriving (Eq, Show)

-- Note [Static C host imports in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A static @ccall@ (see 'MstgToWasmGc') lowers to one function
-- import in the conventional C host module 'hostCImportModule'
-- (@env@), named by the C symbol itself. Only a plain symbol
-- ('validHostCLabel': a letter or underscore followed by letters,
-- digits, underscores or @$@) may cross: dynamic targets, varargs
-- spellings and every other shape have no static field name and
-- fail closed in the compiler before any import is planned.

-- | Host module wiring static C (@ccall@) imports.
hostCImportModule :: String
hostCImportModule = "env"

-- | True for a plain C symbol usable as a static import field name.
validHostCLabel :: String -> Bool
validHostCLabel [] = False
validHostCLabel (c : cs) = isStart c && all isRest cs
  where
    isStart ch = ch == '_' || ('A' <= ch && ch <= 'Z') || ('a' <= ch && ch <= 'z')
    isRest ch = isStart ch || ('0' <= ch && ch <= '9') || ch == '$'

-- | A declarative element segment listing functions whose 'ref.func'
-- appears in code (verifier requires coverage for every 'ref.func').
data WasmElem = WasmElem
  { weFuncIdxs :: [Word32]
  } deriving (Eq, Show)

-- Note [WASI linear-memory operators]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The WASI paired-CLI driver ('WasmGcWasiDriver') needs a small
-- linear-memory surface on top of the GC heap: argument bytes,
-- decimal render buffers and WASI iovs live in ordinary MVP linear
-- memory while Haskell closures stay in GC objects. The AST models
-- exactly one optional memory ('wmMems' holds at most one entry;
-- the verifier enforces the bound): the eight operators above plus
-- the section-5 encoding in 'WasmGcBinaryWriter'. Kernel code stays
-- GC-pure except for the print builtins (See Note [Standard output in
-- WasmGC] in 'MstgToWasmGc'): 'hPutStr2' renders its '[Char]' spine
-- into the module memory and issues one 'fd_write', and modules using
-- it gain the two-page memory. Only the print lowering and the
-- driver synthesis introduce these operators, and every other consumer
-- treats them fail-closed ('WasmGcSimOracle' has no linear-memory
-- model).
data WasmMem = WasmMem
  { memMinPages :: Word32
  , memMaxPages :: Word32
  } deriving (Eq, Show)

-- | An exception tag definition: kind @0x00@ (exception) plus the
-- function-type index whose parameters are the thrown payload and
-- whose results must be empty (enforced by the verifier).
-- See Note [WasmGC exceptions and tags].
data WasmTag = WasmTag
  { wtTypeIdx :: Word32
  } deriving (Eq, Show)

-- Note [WasmGC exceptions and tags]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The module carries its exception tags in 'wmTags' (empty in every
-- pre-existing module). The writer emits them as the tag section
-- (id 13, kind byte @0x00@ + type index per tag) in canonical
-- position after the memory section and before globals (see
-- 'secRank'), encodes @throw@\/@throw_ref@\/@try_table@ with the
-- catch-clause immediates above, and the verifier parses and
-- type-checks all three: 'throw' pops the tag's parameter types and
-- diverges, 'try_table' checks its body like a block and requires
-- each catch label's target types to match the thrown payload
-- (plus an @exnref@ for the @*_ref@ clauses). Catch kind bytes are
-- @catch@ 0x00, @catch_ref@ 0x01, @catch_all@ 0x02,
-- @catch_all_ref@ 0x03 (matching 'WasmGcExnDispatch'), and catch
-- labels exclude the @try_table@ itself (matching wasmtime).
-- Engines without the
-- exceptions proposal refuse such modules at load, which stays the
-- honest behaviour: no tag, no throw.

-- | A module: recursive type groups, imports, functions (each naming
-- a flattened type index), globals, exports, optional start, element
-- segments, an optional single linear memory (See Note [WASI
-- linear-memory operators]) and function names for the name section.
data WasmModule = WasmModule
  { wmTypes :: [RecGroup]
  , wmImports :: [WasmImport]
  , wmFuncs :: [WasmFunc]
  , wmGlobals :: [WasmGlobal]
  , wmExports :: [WasmExport]
  , wmStart :: Maybe Word32
  , wmElems :: [WasmElem]
  , wmMems :: [WasmMem]
  , wmTags :: [WasmTag]
  } deriving (Eq, Show)

-- | Structural summary produced by the verifier.
data WasmModuleSummary = WasmModuleSummary
  { sumTypeCount :: Int
  , sumFuncCount :: Int
  , sumExports :: [(String, ([ValType], [ValType]))]
  , sumElemFuncs :: [Word32]
  } deriving (Eq, Show)

-- | Flatten recursive groups to the indexed subtype list.
flattenTypes :: [RecGroup] -> [SubType]
flattenTypes groups = concat [subs | RecGroup subs <- groups]

-- Note [B3 WasmGC Emit Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'flattenTypes' rebuilds the indexed subtype list on every call
-- and 'lookupSubType'\/'funcTypeOf' then re-walk it with a linear
-- total 'indexList' probe per index: resolving @N@ indices re-scans the table
-- @N@ times. The B3 twins thread one difference list through the
-- groups ('flattenTypesB3', identical output in one fused pass)
-- and index it once into a strict 'Map' ('indexSubTypesB3') so
-- 'lookupSubTypeB3' resolves every index with one map probe.
-- Failure behavior (out-of-range indices give 'Nothing') is
-- unchanged.

-- | Flatten recursive groups to the indexed subtype list through
-- one difference list: identical output to 'flattenTypes'
-- (See Note [B3 WasmGC Emit Perf]).
flattenTypesB3 :: [RecGroup] -> [SubType]
flattenTypesB3 groups = go groups []
  where
    go [] acc = acc
    go (RecGroup subs : rest) acc = subs ++ go rest acc

-- | Index one flattened subtype list by dense position for
-- single-probe lookups (See Note [B3 WasmGC Emit Perf]).
indexSubTypesB3 :: [SubType] -> Map.Map Word32 SubType
indexSubTypesB3 flat = Map.fromList (zip [0 ..] flat)

-- | Look up a flattened type index with one map probe: 'Just' on
-- in-range indices, 'Nothing' otherwise, exactly like
-- 'lookupSubType' (See Note [B3 WasmGC Emit Perf]).
lookupSubTypeB3 :: Map.Map Word32 SubType -> Word32 -> Maybe SubType
lookupSubTypeB3 table idx = Map.lookup idx table

-- | Total positional probe: the element at a non-negative index, or
-- 'Nothing' past the end. Replaces the partial '(!!)' landmine
-- (INV-QUAL-004): every caller below stays fail-closed on
-- out-of-range indices with identical results.
indexList :: [a] -> Int -> Maybe a
indexList xs i
  | i < 0 = Nothing
  | otherwise =
      case drop i xs of
        (got : _) -> Just got
        [] -> Nothing

-- | Look up a flattened type index.
lookupSubType :: WasmModule -> Word32 -> Maybe SubType
lookupSubType mod_ idx = indexList (flattenTypes (wmTypes mod_)) (fromIntegral idx)

-- | Resolve a function index (past imports) to its signature.
funcTypeOf :: WasmModule -> Word32 -> Maybe FuncType
funcTypeOf mod_ fidx = do
  let nImp = length (wmImports mod_)
      i = fromIntegral fidx - nImp
  guard (i >= 0 && i < length (wmFuncs mod_))
  func <- indexList (wmFuncs mod_) i
  sub <- lookupSubType mod_ (wfTypeIdx func)
  case stComp sub of
    CT_Func sig -> Just sig
    _ -> Nothing
  where
    guard True = Just ()
    guard False = Nothing

-- Magic, version and section IDs (W3C binary format).

wasmMagic :: [Word8]
wasmMagic = [0x00, 0x61, 0x73, 0x6D]

wasmVersion :: [Word8]
wasmVersion = [0x01, 0x00, 0x00, 0x00]

secType, secImport, secFunction, secGlobal, secExport :: Word8
secType = 1
secImport = 2
secFunction = 3
secGlobal = 6
secExport = 7

secStart, secElem, secCode, secMemory, secTag :: Word8
secStart = 8
secElem = 9
secCode = 10
secMemory = 5
secTag = 13

-- | Canonical section rank scaled by ten: numeric section IDs keep
-- their order except the tag section (13), which sorts between the
-- memory (5) and global (6) sections in the binary format's section
-- sequence (See Note [WasmGC exceptions and tags]).
secRank :: Word8 -> Int
secRank sid
  | sid == secTag = 55
  | otherwise = fromIntegral sid * 10

-- GC (0xFB prefix) sub-opcodes.

gcStructNew, gcStructNewDefault, gcStructGet, gcStructGetS :: Word32
gcStructNew = 0x00
gcStructNewDefault = 0x01
gcStructGet = 0x02
gcStructGetS = 0x03

gcStructGetU, gcStructSet, gcArrayNew, gcArrayNewDefault :: Word32
gcStructGetU = 0x04
gcStructSet = 0x05
gcArrayNew = 0x06
gcArrayNewDefault = 0x07

gcArrayGet, gcArrayGetS, gcArrayGetU, gcArraySet :: Word32
gcArrayGet = 0x0B
gcArrayGetS = 0x0C
gcArrayGetU = 0x0D
gcArraySet = 0x0E

gcArrayLen, gcArrayNewFixed, gcRefTest, gcRefTestNull :: Word32
gcArrayLen = 0x0F
gcArrayNewFixed = 0x08
gcRefTest = 0x14
gcRefTestNull = 0x15

gcRefCast, gcRefCastNull, gcBrOnCast, gcBrOnCastFail :: Word32
gcRefCast = 0x16
gcRefCastNull = 0x17
gcBrOnCast = 0x18
gcBrOnCastFail = 0x19

gcRefI31, gcI31GetS, gcI31GetU :: Word32
gcRefI31 = 0x1C
gcI31GetS = 0x1D
gcI31GetU = 0x1E

gcAnyConvertExtern, gcExternConvertAny :: Word32
gcAnyConvertExtern = 0x1A
gcExternConvertAny = 0x1B

-- Note [Reference equality in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The WasmGC @ref.eq@ operator (single-byte opcode @0xD3@, recorded
-- here as 'gcRefEq') compares two @(ref null eq)@ operands by
-- allocation identity and yields an @i32@ flag. It is deliberately
-- NOT part of the agreed 'Instr' subset: the binary writer, the
-- structural verifier and the simulator oracle have no @ref.eq@
-- lane, so modules in this subset cannot emit it. The compiler
-- ('MstgToWasmGc', See Note [Atomic MutVar compare-and-swap in
-- WasmGC]) therefore lowers @casMutVar#@\/@sameMutVar#@\/
-- @sameMVar#@ identity tests onto an explicit allocation-id field
-- carried by @$Closure@ (field 1, present exactly in modules using
-- those primops): every in-module allocation stamps a fresh dense
-- id from one module counter, and identity is dense-id equality
-- with id 0 (foreign or default-constructed values) never matching.
gcRefEq :: Word32
gcRefEq = 0xD3

-- Note [Explicit Haskell stack frames in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Haskell exception and masking state lives on an explicit RTS
-- stack (INV-STACK-001\/002), never in Wasm exception-handling
-- operators as load-bearing semantics and never only in host
-- locals: each @catch#@ installs a catch frame, each
-- @maskAsyncExceptions#@\/@unmaskAsyncExceptions#@\/
-- @maskUninterruptible#@ installs a mask frame, and @raise#@
-- boxes its payload into the current frame before unwinding.
-- A frame is one @$HsXStack@ struct: field 0 is the frame kind
-- ('HsXFrameKind' code), field 1 the saved 'MaskingState' lane
-- restored when the frame is popped or unwound past, field 2 the
-- next (older) frame or null, and field 3 the latest raised
-- payload boxed onto the frame. Frames form a singly linked
-- chain headed by one module global, appended to the leading
-- recursive type group exactly when a module uses the exception
-- primops ('MstgToWasmGc' gates emission, so other modules keep
-- their type layout). The Wasm @try_table@ the catch lowering
-- emits is transport only: it carries the boxed payload to the
-- loop-label handler, which then unwinds the explicit chain --
-- popping mask frames (restoring each saved mask lane) up to and
-- including its catch frame -- before calling the handler, so
-- no Haskell state survives only in a Wasm frame.
data HsXFrameKind
  = HsXCatchFrame
  | HsXMaskFrame
  | HsXUnmaskFrame
  | HsXMaskUninterruptibleFrame
  deriving (Eq, Show)

-- | Stored kind codes in frame field 0, matching the delivery
-- table's mask-state order (0 unmasked catch, 1 masked, 2
-- unmasked-under-mask, 3 masked-uninterruptible).
hsXFrameKindCode :: HsXFrameKind -> Integer
hsXFrameKindCode HsXCatchFrame = 0
hsXFrameKindCode HsXMaskFrame = 1
hsXFrameKindCode HsXUnmaskFrame = 2
hsXFrameKindCode HsXMaskUninterruptibleFrame = 3

-- | Frame field indices: kind, saved mask, next frame, payload.
hsXFieldKind, hsXFieldSavedMask, hsXFieldNext, hsXFieldPayload :: Word32
hsXFieldKind = 0
hsXFieldSavedMask = 1
hsXFieldNext = 2
hsXFieldPayload = 3

-- | The @$HsXStack@ struct fields at frame type index @self@.
hsXFrameFields :: Word32 -> [FieldType]
hsXFrameFields self =
  [ FieldType False (ST_Val VT_I32)
  , FieldType False (ST_Val VT_I64)
  , FieldType False (ST_Val (VT_Ref (RefType True (HT_Var self))))
  , FieldType True (ST_Val (VT_Ref (RefType True (HT_Var 0))))
  ]

-- | The final @$HsXStack@ subtype of @$Closure@ (index 0, so
-- frame references subtype the heap root like the cell lane).
hsXFrameSubtype :: Word32 -> SubType
hsXFrameSubtype self = SubType True [0] (CT_Struct (hsXFrameFields self))

-- Note [Explicit StablePtr/Weak tables in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @StablePtr#@ and @Weak#@ carriers are explicit RTS table entries,
-- never raw addresses and never host-only references
-- (INV-HEAP-002\/005, INV-RTS-003): one @$StablePtr@ struct per
-- registration holds field 0 tag, field 1 a dense mutable @i64@ id
-- allocated from a module-global counter (0 is reserved invalid),
-- field 2 the mutable lifted payload, field 3 a mutable live flag
-- (1 live, 0 freed), and field 4 the next older entry or null;
-- entries chain from one module-global head. One @$Weak@ struct per
-- registration holds tag, key, value, finalizer (each a mutable
-- lifted slot, null when absent), a mutable live flag, and the
-- next older entry, chained from its own head global. Both subtypes
-- of @$Closure@ (index 0) trail the recursive group exactly when a
-- module uses the lane ('MstgToWasmGc' gates emission, so other
-- modules keep their type layout bit-for-bit). Freeing marks the
-- entry dead in place (the chain keeps the tombstone, so stale
-- carriers stay distinguishable); dereferencing a dead entry traps
-- fail-closed instead of resurrecting a payload. No ephemeron or
-- finalizer-scheduling claim is made from this table alone
-- (INV-HEAP-003): reachability of the key stays the host GC's
-- business, and @finalizeWeak#@ only flips the explicit live flag
-- and hands the stored finalizer lane back to the caller.

-- | @$StablePtr@ field indices: tag, id, payload, live, next.
hsStableFieldId, hsStableFieldPayload, hsStableFieldLive, hsStableFieldNext :: Word32
hsStableFieldId = 1
hsStableFieldPayload = 2
hsStableFieldLive = 3
hsStableFieldNext = 4

-- | The @$StablePtr@ struct fields at carrier type index @self@.
hsStablePtrFields :: Word32 -> [FieldType]
hsStablePtrFields self =
  [ FieldType False (ST_Val VT_I32)
  , FieldType True (ST_Val VT_I64)
  , FieldType True (ST_Val (VT_Ref (RefType True (HT_Var 0))))
  , FieldType True (ST_Val VT_I64)
  , FieldType True (ST_Val (VT_Ref (RefType True (HT_Var self))))
  ]

-- | The final @$StablePtr@ subtype of @$Closure@ at index @self@.
hsStablePtrSubtype :: Word32 -> SubType
hsStablePtrSubtype self = SubType True [0] (CT_Struct (hsStablePtrFields self))

-- | @$Weak@ field indices: tag, key, value, finalizer, live, next.
hsWeakFieldKey, hsWeakFieldVal, hsWeakFieldFin, hsWeakFieldLive, hsWeakFieldNext :: Word32
hsWeakFieldKey = 1
hsWeakFieldVal = 2
hsWeakFieldFin = 3
hsWeakFieldLive = 4
hsWeakFieldNext = 5

-- | The @$Weak@ struct fields at carrier type index @self@.
hsWeakFields :: Word32 -> [FieldType]
hsWeakFields self =
  [ FieldType False (ST_Val VT_I32)
  , FieldType True (ST_Val (VT_Ref (RefType True (HT_Var 0))))
  , FieldType True (ST_Val (VT_Ref (RefType True (HT_Var 0))))
  , FieldType True (ST_Val (VT_Ref (RefType True (HT_Var 0))))
  , FieldType True (ST_Val VT_I64)
  , FieldType True (ST_Val (VT_Ref (RefType True (HT_Var self))))
  ]

-- | The final @$Weak@ subtype of @$Closure@ at index @self@.
hsWeakSubtype :: Word32 -> SubType
hsWeakSubtype self = SubType True [0] (CT_Struct (hsWeakFields self))

-- Note [Addr# segments in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A genuine @Addr#@ has no host address on this lane, so the
-- compiler ('MstgToWasmGc') represents one as a @$Addr@ wrapper:
-- field 0 is the backing @$ByteArr@ (a static @CString#@ segment
-- materialised byte-for-byte, or a mutable byte array reached
-- through the offset primops) and field 1 is the @i64@ base
-- offset (@plusAddr#@ mints a fresh wrapper with an adjusted base;
-- the backing array is never moved). The subtype trails the
-- recursive group exactly when a module uses the @Addr#@ primop
-- lane, so other modules keep their type layout bit-for-bit.
-- @indexCharOffAddr#@\/@indexWord8OffAddr#@\/@readWord8OffAddr#@
-- read @$ByteArr@ element @(base + off)@; @writeWord8OffAddr#@
-- (the UTF-8 write primitive) stores there; out-of-range offsets
-- trap in the packed access (fail closed). A computed address
-- that is not a wrapper (a genuine externref) refuses at every
-- gate, exactly like the @$ByteArr@ lane.

-- | @$Addr@ field indices: backing byte array, base offset.
hsAddrFieldArr, hsAddrFieldBase :: Word32
hsAddrFieldArr = 0
hsAddrFieldBase = 1

-- | The @$Addr@ struct fields over the @$ByteArr@ at @byteArr@.
hsAddrFields :: Word32 -> [FieldType]
hsAddrFields byteArr =
  [ FieldType False (ST_Val (VT_Ref (RefType True (HT_Var byteArr))))
  , FieldType False (ST_Val VT_I64)
  ]

-- | The final @$Addr@ subtype (no @$Closure@ supertype: an
-- address is not a lifted Haskell value).
hsAddrSubtype :: Word32 -> SubType
hsAddrSubtype byteArr = SubType True [] (CT_Struct (hsAddrFields byteArr))

-- Note [Binary32 bitcast fragments in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This subset has no @f32@ lane: @Float#@ rides the widened @f64@
-- lane (See Note [Float widening] in 'MstgToWasmGc'), so the
-- binary32 bitcasts (@castFloatToWord32#@ \/ @castWord32ToFloat#@)
-- compose from the @i64@ lane instead of a reinterpret opcode.
-- Each builder takes an effect-free operand fragment (the usual
-- re-emission discipline, See Note [Quotient guards] in
-- 'MstgToWasmGc') and emits straight-line @select@\/shift\/mask
-- code over the existing instruction set, so the writer,
-- verifiers and sim oracle need no new opcode.
--
-- 'f32BitsOfF64' narrows a widened @Float#@ to its binary32 bit
-- pattern with round-to-nearest-even on the dropped mantissa bits
-- (normal, subnormal\/zero and overflow-to-inf\/NaN arms; a NaN
-- whose payload would vanish keeps its quiet bit). Exact widened
-- inputs narrow exactly. 'f64OfF32Bits' widens a 32-bit pattern
-- (normal, subnormal normalised through 'I_I64Clz', inf\/NaN) to
-- the @f64@ lane bits and reinterprets. Both are total: no input
-- traps, matching the bitcast primops (unlike the truncating
-- numeric conversions, which trap out of range).

-- | @select@ over @i64@ arms: true arm first (the
-- 'WasmGcSimOracle'\/engine convention).
selI32 :: [Instr] -> [Instr] -> [Instr] -> [Instr]
selI32 t f c = t ++ f ++ c ++ [I_Select]

i64c :: Integer -> [Instr]
i64c n = [I_I64Const n]

shiftRightU :: Integer -> [Instr] -> [Instr]
shiftRightU n code = code ++ [I_I64Const n, I_I64ShrU]

shiftLeft :: Integer -> [Instr] -> [Instr]
shiftLeft n code = code ++ [I_I64Const n, I_I64Shl]

maskWith :: Integer -> [Instr] -> [Instr]
maskWith n code = code ++ [I_I64Const n, I_I64And]

addI :: [Instr] -> [Instr] -> [Instr]
addI x y = x ++ y ++ [I_I64Add]

-- | Round-to-nearest-even increment for dropping @shift@ low bits
-- of the significand fragment @sig@: the dropped round bit,
-- sticky bits below it, and the kept least-significant bit decide.
rneInc :: [Instr] -> [Instr] -> [Instr]
rneInc sig shift =
  let shiftM1 = shift ++ [I_I64Const 1, I_I64Sub]
      roundBit = maskWith 1 (sig ++ shiftM1 ++ [I_I64ShrU]) ++ [I_I32WrapI64]
      mask = [I_I64Const 1] ++ shiftM1 ++ [I_I64Shl, I_I64Const 1, I_I64Sub]
      stickyNz = (sig ++ mask ++ [I_I64And]) ++ [I_I64Eqz, I_I32Eqz]
      keptOdd = maskWith 1 (sig ++ shift ++ [I_I64ShrU]) ++ [I_I32WrapI64]
  in roundBit ++ stickyNz ++ keptOdd ++ [I_I32Or, I_I32And, I_I64ExtendI32U]

-- | Binary32 bit pattern (zero-extended @i64@) of the @f64@ value
-- produced by the operand fragment: round-to-nearest-even
-- narrowing with subnormal and overflow arms (See Note [Binary32
-- bitcast fragments in WasmGC]).
f32BitsOfF64 :: [Instr] -> [Instr]
f32BitsOfF64 a =
  let b = a ++ [I_I64ReinterpretF64]
      sign = shiftLeft 31 (shiftRightU 63 b)
      exp64 = maskWith 2047 (shiftRightU 52 b)
      mant = maskWith 4503599627370495 b
      exp32 = exp64 ++ [I_I64Const 896, I_I64Sub]
      keptN = mant ++ i64c 29 ++ [I_I64ShrU]
      normBits = addI (addI sign (shiftLeft 23 exp32))
                      (addI keptN (rneInc mant (i64c 29)))
      sig = mant ++ [I_I64Const 4503599627370496, I_I64Or]
      sRaw = i64c 30 ++ exp32 ++ [I_I64Sub]
      sSh = selI32 sRaw (i64c 63) (sRaw ++ [I_I64Const 63, I_I64LeS])
      keptS = sig ++ sSh ++ [I_I64ShrU]
      subBits = addI sign (addI keptS (rneInc sig sSh))
      mantN = mant ++ i64c 29 ++ [I_I64ShrU]
      nanCond = (mantN ++ [I_I64Const 0, I_I64Eq])
                ++ (mant ++ [I_I64Eqz, I_I32Eqz]) ++ [I_I32And]
      ovfBits = addI (addI sign (i64c 2139095040))
                     (selI32 (i64c 4194304) mantN nanCond)
  in selI32 sign
       (selI32 ovfBits
          (selI32 subBits normBits (exp32 ++ [I_I64Const 1, I_I64LtS]))
          (exp32 ++ [I_I64Const 255, I_I64GeS]))
       (exp64 ++ [I_I64Const 0, I_I64Eq])

-- | Widened @f64@ value (as an @f64@ fragment ending in
-- @f64.reinterpret_i64@) of the binary32 pattern in the low 32
-- bits of the operand fragment (See Note [Binary32 bitcast
-- fragments in WasmGC]).
f64OfF32Bits :: [Instr] -> [Instr]
f64OfF32Bits w0 =
  let w = maskWith 4294967295 w0
      sign = shiftLeft 63 (shiftRightU 31 w)
      expF32 = maskWith 255 (shiftRightU 23 w)
      mant = maskWith 8388607 w
      normBits = addI (addI sign (shiftLeft 52 (expF32 ++ [I_I64Const 896, I_I64Add])))
                      (shiftLeft 29 mant)
      clz = mant ++ [I_I64Clz]
      sigSh = mant ++ (clz ++ [I_I64Const 11, I_I64Sub]) ++ [I_I64Shl]
      expSub = i64c 937 ++ clz ++ [I_I64Sub]
      subBits = addI (addI sign (shiftLeft 52 expSub))
                     (maskWith 4503599627370495 sigSh)
      subRes = selI32 sign subBits (mant ++ [I_I64Const 0, I_I64Eq])
  in selI32 subRes normBits (expF32 ++ [I_I64Const 0, I_I64Eq])
     ++ [I_F64ReinterpretI64]
