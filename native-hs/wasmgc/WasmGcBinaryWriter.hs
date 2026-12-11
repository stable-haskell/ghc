-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic pure-Haskell WebAssembly 3.0 (GC + Tail-Call proposal)
-- binary emitter for 'WasmGcAst' modules.
--
-- Canonical opcode table used by this emitter (mirrored exactly by
-- 'WasmGcVerifier'; the GC prefixed opcodes come from 'WasmGcAst'):
--
-- * control: unreachable=0x00 nop=0x01 block=0x02 loop=0x03 if=0x04
--   else=0x05 end=0x0B br=0x0C br_if=0x0D br_table=0x0E return=0x0F
--   call=0x10 return_call=0x12 call_ref=0x14 return_call_ref=0x15
-- * parametric: drop=0x1A select=0x1B (untyped only)
-- * variables: local.get=0x20 local.set=0x21 local.tee=0x22
--   global.get=0x23 global.set=0x24
-- * consts: i32.const=0x41 (s32) i64.const=0x42 (s64)
--   f64.const=0x44 (8 little-endian bytes)
-- * i32 test/relop: eqz=0x45 eq=0x46 ne=0x47 lt_s=0x48 lt_u=0x49
--   gt_s=0x4A gt_u=0x4B le_s=0x4C le_u=0x4D ge_s=0x4E ge_u=0x4F
-- * i64 test/relop: eqz=0x50 eq=0x51 ne=0x52 lt_s=0x53 lt_u=0x54
--   gt_s=0x55 gt_u=0x56 le_s=0x57 le_u=0x58 ge_s=0x59 ge_u=0x5A
-- * i32 unop/binop: clz=0x67 ctz=0x68 popcnt=0x69 add=0x6A sub=0x6B
--   mul=0x6C div_s=0x6D div_u=0x6E rem_s=0x6F rem_u=0x70 and=0x71
--   or=0x72 xor=0x73 shl=0x74 shr_s=0x75 shr_u=0x76 rotl=0x77 rotr=0x78
-- * i64 unop/binop: clz=0x79 ctz=0x7A popcnt=0x7B add=0x7C sub=0x7D
--   mul=0x7E div_s=0x7F div_u=0x80 rem_s=0x81 rem_u=0x82 and=0x83
--   or=0x84 xor=0x85 shl=0x86 shr_s=0x87 shr_u=0x88 rotl=0x89 rotr=0x8A
--   (the AST has no i64 rotl\/rotr)
-- * conversions: i32.wrap_i64=0xA7 i64.extend_i32_s=0xAC
--   i64.extend_i32_u=0xAD f64.convert_i64_s=0xB9 i64.trunc_f64_s=0xB0
--   i64.reinterpret_f64=0xBD f64.reinterpret_i64=0xBF
--   (See Note [Double-word bitcasts in WasmGC] in 'MstgToWasmGc')
-- * f64: add=0xA0 sub=0xA1 mul=0xA2 div=0xA3 sqrt=0x9F eq=0x61
--   ne=0x62 lt=0x63 gt=0x64 le=0x65 ge=0x66
-- * references: ref.null=0xD0 ref.is_null=0xD1 ref.func=0xD2
-- * GC prefix 0xFB with the @gc*@ sub-opcodes from 'WasmGcAst';
--   br_on_cast carries a flags byte (bit0 = nullability of the first
--   heap type, bit1 = nullability of the second), then label, heap1,
--   heap2.
--
-- Notes on canonical choices made here:
--
-- * Sections are emitted in strictly ascending section-ID order
--   (1,2,3,5,6,7,8,9,10) followed by a single custom section (id 0);
--   empty sections are omitted. The memory section (5) carries the
--   single linear memory (See Note [WASI linear-memory operators] in
--   'WasmGcAst') (closed limits); at most one memory is modeled.
-- * Linear memory: i32.load=0x28 i64.load=0x29 i32.load8_u=0x2D
--   i32.store=0x36 i64.store=0x37 i32.store8=0x3A (each with an MVP
--   @memarg@ of align+offset u32 LEB), memory.size=0x3F 0x00,
--   memory.grow=0x40 0x00.
-- * Each import names a full 'FuncType', but the binary format wants a
--   type index, so import signatures that do not already occur in the
--   flattened type list are appended as extra final function types at
--   the end of the type section (deduplicated, first occurrence wins).
-- * @if@ always carries an explicit @else@ marker, even when the else
--   branch is empty.
-- * Locals compress consecutive equal value types into
--   @(count, valtype)@ runs.
-- * 'I_I32Const'\/'I_I64Const' wrap modulo 2^32\/2^64 via 'fromInteger'.
-- * This module assumes @encodeVec bs = u32 byte-length ++ bs@ and
--   @encodeName s = vec (utf8 s)@ from 'WasmGcLeb128'.
module WasmGcBinaryWriter
  ( writeWasm
  , writeWasmEither
  , checkConstBounds
  , checkDispatchBounds
  , checkWasiImports
  , wasiSignatureFor
  , assignImportTypes
  , planSections
  , isCanonicalOrder
  , dedupeFuncTypes
  , remapFuncTypeIdx
  , dedupeFuncTypesB11
  , remapFuncTypeIdxB11
  , assignImportTypesB11
  , encodeBodyAppend
  , encodeBodyAppendB9
  , encInstrAppendB9
  , writeWasmCompact
  , writeWasmCompactB9
  , canonicalImportOrder
  , canonicalExportOrder
  , sortNameEntries
  , sortCustomSections
  , canonicalizeModule
  , writeWasmDeterministic
  , putVecOfB3
  , putInstrB3
  , putBodyB3
  , putCodeB3
  , writeWasmBuilderB3
  , sectionSpansB278
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.List (minimumBy, nub, sortBy)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import Data.Word (Word8, Word32)

import WasmGcAst
import qualified WasmGcLeb128 as L
import WasmGcVerifier (verifyWasmModule)

-- Note [Const varint bounds in the WasmGC writer]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'I_I32Const'/'I_I64Const' carry unbounded 'Integer' literals, but the
-- binary format only offers signed-LEB128 @s32@/@s64@ immediates. The
-- historic 'writeWasm' path wraps an out-of-range literal modulo
-- 2^32\/2^64 via 'fromInteger' (see the wrapping note on 'encInstr');
-- that silently changes program meaning when a producer emits a bad
-- literal. The checked entry points below ('checkConstBounds' and
-- 'writeWasmEither') refuse such literals fail-closed with the
-- @writer:@ prefix instead. 'writeWasm' itself keeps the historic
-- wrapping behaviour for byte-compatibility; every slice emitter
-- ('WasmGcClosureLayout.emitAndVerify' and
-- 'WasmGcHeapLowering.emitProbeBytes') goes through the checked path
-- (See Note [Const varint bounds in the WasmGC writer]).
--
-- | Refuse an out-of-range integer literal fail-closed: @s32@ spans
-- @[-2^31, 2^31 - 1]@ and @s64@ spans @[-2^63, 2^63 - 1]@. Anything
-- outside wraps under 'fromInteger', so it is a miscompilation to
-- emit it.
checkConstBounds :: WasmModule -> Either String ()
checkConstBounds mod_ =
  mapM_ (checkBody . wfBody) (wmFuncs mod_)
    >> mapM_ (checkBody . wgInit) (wmGlobals mod_)
  where
    checkBody :: [Instr] -> Either String ()
    checkBody instrs = mapM_ checkOne instrs
    checkOne :: Instr -> Either String ()
    checkOne instr = case instr of
      I_I32Const v
        | v < i32ConstMin || v > i32ConstMax ->
            Left ("writer: i32.const out of range: " ++ show v)
        | otherwise -> Right ()
      I_I64Const v
        | v < i64ConstMin || v > i64ConstMax ->
            Left ("writer: i64.const out of range: " ++ show v)
        | otherwise -> Right ()
      I_Block _ xs -> checkBody xs
      I_Loop _ xs -> checkBody xs
      I_If _ xs ys -> checkBody xs >> checkBody ys
      I_Unreachable -> Right ()
      I_Nop -> Right ()
      I_Drop -> Right ()
      I_Select -> Right ()
      I_F64Const _ -> Right ()
      I_I32Add -> Right ()
      I_I32Sub -> Right ()
      I_I32Mul -> Right ()
      I_I32DivS -> Right ()
      I_I32RemS -> Right ()
      I_I32DivU -> Right ()
      I_I32RemU -> Right ()
      I_I32And -> Right ()
      I_I32Or -> Right ()
      I_I32Xor -> Right ()
      I_I32Shl -> Right ()
      I_I32ShrS -> Right ()
      I_I32ShrU -> Right ()
      I_I32Rotl -> Right ()
      I_I32Rotr -> Right ()
      I_I32Clz -> Right ()
      I_I32Ctz -> Right ()
      I_I32Popcnt -> Right ()
      I_I32Eqz -> Right ()
      I_I32Eq -> Right ()
      I_I32Ne -> Right ()
      I_I32LtS -> Right ()
      I_I32LtU -> Right ()
      I_I32GtS -> Right ()
      I_I32GtU -> Right ()
      I_I32LeS -> Right ()
      I_I32LeU -> Right ()
      I_I32GeS -> Right ()
      I_I32GeU -> Right ()
      I_I64Add -> Right ()
      I_I64Sub -> Right ()
      I_I64Mul -> Right ()
      I_I64DivS -> Right ()
      I_I64RemS -> Right ()
      I_I64DivU -> Right ()
      I_I64RemU -> Right ()
      I_I64And -> Right ()
      I_I64Or -> Right ()
      I_I64Xor -> Right ()
      I_I64Shl -> Right ()
      I_I64ShrS -> Right ()
      I_I64ShrU -> Right ()
      I_I64Clz -> Right ()
      I_I64Ctz -> Right ()
      I_I64Popcnt -> Right ()
      I_I64Eqz -> Right ()
      I_I64Eq -> Right ()
      I_I64Ne -> Right ()
      I_I64LtS -> Right ()
      I_I64LtU -> Right ()
      I_I64GtS -> Right ()
      I_I64GtU -> Right ()
      I_I64LeS -> Right ()
      I_I64LeU -> Right ()
      I_I64GeS -> Right ()
      I_I64GeU -> Right ()
      I_I64ExtendI32S -> Right ()
      I_I64ExtendI32U -> Right ()
      I_I32WrapI64 -> Right ()
      I_F64Add -> Right ()
      I_F64Sub -> Right ()
      I_F64Mul -> Right ()
      I_F64Div -> Right ()
      I_F64Sqrt -> Right ()
      I_F64Neg -> Right ()
      I_F64Abs -> Right ()
      I_F64Ceil -> Right ()
      I_F64Floor -> Right ()
      I_F64Trunc -> Right ()
      I_F64Nearest -> Right ()
      I_F64Eq -> Right ()
      I_F64Ne -> Right ()
      I_F64Lt -> Right ()
      I_F64Gt -> Right ()
      I_F64Le -> Right ()
      I_F64Ge -> Right ()
      I_F64ConvertSI64 -> Right ()
      I_F64ConvertUI64 -> Right ()
      I_I64TruncSF64 -> Right ()
      I_I64TruncUF64 -> Right ()
      I_I64ReinterpretF64 -> Right ()
      I_F64ReinterpretI64 -> Right ()
      I_LocalGet _ -> Right ()
      I_LocalSet _ -> Right ()
      I_LocalTee _ -> Right ()
      I_GlobalGet _ -> Right ()
      I_GlobalSet _ -> Right ()
      I_Br _ -> Right ()
      I_BrIf _ -> Right ()
      I_BrTable _ _ -> Right ()
      I_Return -> Right ()
      I_Call _ -> Right ()
      I_CallRef _ -> Right ()
      I_ReturnCall _ -> Right ()
      I_ReturnCallRef _ -> Right ()
      I_RefNull _ -> Right ()
      I_RefFunc _ -> Right ()
      I_RefIsNull -> Right ()
      I_RefI31 -> Right ()
      I_I31GetS -> Right ()
      I_I31GetU -> Right ()
      I_StructNew _ -> Right ()
      I_StructNewDefault _ -> Right ()
      I_StructGet _ _ -> Right ()
      I_StructGetS _ _ -> Right ()
      I_StructGetU _ _ -> Right ()
      I_StructSet _ _ -> Right ()
      I_ArrayNew _ -> Right ()
      I_ArrayNewDefault _ -> Right ()
      I_ArrayGet _ -> Right ()
      I_ArrayGetS _ -> Right ()
      I_ArrayGetU _ -> Right ()
      I_ArraySet _ -> Right ()
      I_ArrayLen -> Right ()
      I_RefTest _ -> Right ()
      I_RefCast _ -> Right ()
      I_BrOnCast _ _ _ -> Right ()
      I_AnyConvertExtern -> Right ()
      I_ExternConvertAny -> Right ()
      I_I32Load _ _ -> Right ()
      I_I64Load _ _ -> Right ()
      I_I32Load8U _ _ -> Right ()
      I_I32Store _ _ -> Right ()
      I_I64Store _ _ -> Right ()
      I_I32Store8 _ _ -> Right ()
      I_MemorySize -> Right ()
      I_MemoryGrow -> Right ()
      I_Throw _ -> Right ()
      I_ThrowRef -> Right ()
      I_TryTable _ _ xs -> checkBody xs

-- Note [W262 dispatch immediate bounds in the WasmGC writer]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'checkConstBounds' pins integer literals, but the ADT dispatch
-- immediates are just as easy to mis-emit past the end of their
-- tables: a @br_on_cast@ naming a missing type index, a
-- @br_table@/@br_on_cast@ label deeper than the enclosing blocks,
-- a @struct.get@ field past the struct's field count, or a
-- @ref.func@ with no declarative element-segment (call-table)
-- cover. All of them LEB128-encode fine yet every external engine
-- rejects the module. 'checkDispatchBounds' walks every body (and
-- global initializer) with its label depth and refuses each shape
-- fail closed with the @writer:@ prefix, before the structural
-- verifier runs (whose type rules stay authoritative for operand
-- typing). Effective struct field counts follow the supertype
-- chain so inherited fields (the tag word at field 0) are in
-- bounds for constructor subtypes. See Note [W262 dispatch
-- immediate bounds in the WasmGC writer].
--
-- Note [W275 array and struct immediate kinds in the WasmGC writer]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @array.new@\/@get@\/@set@ and @struct.new@ immediates were
-- bounds-checked only against the type table length, so an
-- @array.get_u@ naming a struct type (or a @struct.new@ naming
-- @$ByteArr@) encoded fine and failed only in an external
-- engine. 'checkArrayType'\/'checkStructType' now also pin the
-- composite kind, refusing fail closed with the @writer:@
-- prefix before the structural verifier runs (whose operand
-- typing stays authoritative, See Note [W262 dispatch
-- immediate bounds in the WasmGC writer]).
--
-- | Refuse out-of-range dispatch immediates fail closed: type
-- indices in @br_on_cast@\/@ref.cast@\/@struct.*@\/@array.*@\/
-- @call_ref@, label depths in @br@\/@br_if@\/@br_table@\/
-- @br_on_cast@, struct field indices, and @ref.func@ indices
-- without call-table cover (See Note [W262 dispatch immediate
-- bounds in the WasmGC writer]).
checkDispatchBounds :: WasmModule -> Either String ()
checkDispatchBounds mod_ =
  mapM_ checkTagType (wmTags mod_)
    >> mapM_ (checkBody 0) (map wfBody (wmFuncs mod_))
    >> mapM_ (checkBody 0) (map wgInit (wmGlobals mod_))
  where
    -- Note [W286 tag types and br_on_cast narrowing in the writer]:
    -- the tag section and the @br_on_cast@ narrowing rule were only
    -- verifier-checked, so this standalone gate emitted a tag whose
    -- type index names a struct (or a function with results) and a
    -- cast whose target is not a subtype of its source bound, both
    -- of which encode fine as LEB128 yet every engine refuses. The
    -- writer now pins both fail-closed with the @writer:@ prefix
    -- (declared-supertype closure over the flattened type table,
    -- mirroring the verifier's 'heapSub' lattice) before the
    -- structural verifier runs. See Note [W286 tag types and
    -- br_on_cast narrowing in the writer].
    checkTagType tg = case indexList flat (fromIntegral (wtTypeIdx tg)) of
      Just sub -> case stComp sub of
        CT_Func (FuncType _ rs)
          | null rs -> Right ()
          | otherwise -> Left "writer: tag type must have no results"
        _ -> Left "writer: tag type is not a function type"
      Nothing -> Left ("writer: tag type index out of range: " ++ show (wtTypeIdx tg))
    supersOfW286 t = go [t] []
      where
        go [] _ = []
        go (x : xs) seen
          | x `elem` seen = go xs seen
          | otherwise = case indexList flat (fromIntegral x) of
              Nothing -> go xs (x : seen)
              Just s -> stSupers s ++ go (xs ++ stSupers s) (x : seen)
    heapSubW286 a b | a == b = True
    heapSubW286 (HT_Var t) (HT_Var s) = s `elem` supersOfW286 t
    heapSubW286 (HT_Var t) b = case indexList flat (fromIntegral t) of
      Just sub -> case stComp sub of
        CT_Struct _ -> b == HT_Struct || b == HT_Eq || b == HT_Any
        CT_Array _ -> b == HT_Array || b == HT_Eq || b == HT_Any
        CT_Func _ -> b == HT_Func
      Nothing -> False
    heapSubW286 HT_Struct HT_Eq = True
    heapSubW286 HT_Struct HT_Any = True
    heapSubW286 HT_Array HT_Eq = True
    heapSubW286 HT_Array HT_Any = True
    heapSubW286 HT_I31 HT_Eq = True
    heapSubW286 HT_I31 HT_Any = True
    heapSubW286 HT_Eq HT_Any = True
    heapSubW286 HT_NoFunc HT_Func = True
    heapSubW286 HT_NoExtern HT_Extern = True
    heapSubW286 _ _ = False
    refSubW286 r1 r2 =
      (not (rtNullable r1) || rtNullable r2) && heapSubW286 (rtHeap r1) (rtHeap r2)
    checkNarrow rt1 rt2
      | refSubW286 rt2 rt1 = Right ()
      | otherwise = Left "writer: br_on_cast target is not a subtype of source"
    flat = flattenTypes (wmTypes mod_)
    nTypes = fromIntegral (length flat) :: Word32
    nFuncs = fromIntegral (length (wmImports mod_) + length (wmFuncs mod_)) :: Word32
    nTags = fromIntegral (length (wmTags mod_)) :: Word32
    checkTag what t
      | t < nTags = Right ()
      | otherwise = Left ("writer: " ++ what ++ " tag index out of range: " ++ show t)
    elemIdxs = concatMap weFuncIdxs (wmElems mod_)
    checkHeap rt = case rtHeap rt of
      HT_Var idx
        | idx < nTypes -> Right ()
        | otherwise -> Left ("writer: heap type index out of range: " ++ show idx)
      _ -> Right ()
    -- See Note [W289 writer ref-cast and memarg bounds]: a non-null
    -- ref.cast/ref.test/br_on_cast target naming an empty heap type
    -- (@nofunc@/@noextern@) can never be inhabited, exactly the
    -- verifier's 'checkRefValid' rule; the standalone dispatch gate
    -- previously bounded only the concrete index.
    checkRefBounds rt
      | not (rtNullable rt) = case rtHeap rt of
          HT_NoFunc -> Left "writer: non-null reference to empty heap type"
          HT_NoExtern -> Left "writer: non-null reference to empty heap type"
          _ -> checkHeap rt
      | otherwise = checkHeap rt
    -- Memarg alignment is a log2 byte alignment and must not exceed
    -- the access width (See Note [W289 memarg alignment bounds] in
    -- 'WasmGcVerifier'); oversized aligns encode fine as LEB128.
    checkAlign what maxAlign align
      | align <= maxAlign = Right ()
      | otherwise =
          Left ("writer: " ++ what ++ " memarg alignment out of range: " ++ show align)
    checkTypeIdx what idx
      | idx < nTypes = Right ()
      | otherwise = Left ("writer: " ++ what ++ " type index out of range: " ++ show idx)
    -- Direct-call immediates are dispatch bounds too: a @call@ or
    -- @return_call@ naming a missing function encodes fine as LEB128
    -- (See Note [W281 tail-call result subtyping] for the verifier's
    -- signature half of the tail-call gate).
    checkFuncIdx what idx
      | idx < nFuncs = Right ()
      | otherwise =
          Left ("writer: " ++ what ++ " function index out of range: " ++ show idx)
    -- Bounds-refusal for heap-op immediates (See Note [W275 array
    -- and struct immediate kinds in the WasmGC writer]): an
    -- @array.*@ op must name an array composite type and a
    -- @struct.new*@ op a struct composite type; naming the
    -- wrong kind encodes fine but every engine rejects it.
    checkArrayType what idx = do
      _ <- checkTypeIdx what idx
      case stComp <$> indexList flat (fromIntegral idx) of
        Just (CT_Array _) -> Right ()
        _ -> Left ("writer: " ++ what ++ " on non-array type: " ++ show idx)
    checkStructType what idx = do
      _ <- checkTypeIdx what idx
      case stComp <$> indexList flat (fromIntegral idx) of
        Just (CT_Struct _) -> Right ()
        _ -> Left ("writer: " ++ what ++ " on non-struct type: " ++ show idx)
    checkLabel depth what lab
      | lab < fromIntegral depth = Right ()
      | otherwise =
          Left ("writer: " ++ what ++ " label out of range: " ++ show lab)
    -- Field bound for one struct type: exactly its own field list
    -- (See Note [W282 rec-group prefix subtyping and import
    -- uniqueness] in 'WasmGcVerifier': subtypes repeat inherited
    -- fields as a prefix, so inherited fields are already inside
    -- the own list); the supertype chain is still walked so a
    -- cycle or a non-struct supertype refuses instead of looping.
    fieldBound seen idx
      | idx `elem` seen = Left ("writer: cyclic supertype chain at type: " ++ show idx)
      | otherwise = case indexList flat (fromIntegral idx) of
          Nothing -> Left ("writer: struct type index out of range: " ++ show idx)
          Just sub -> case stComp sub of
            CT_Struct own -> do
              _ <- mapM (fieldBound (idx : seen)) (stSupers sub)
              Right (length own)
            _ -> Left ("writer: field access on non-struct type: " ++ show idx)
    checkField idx fld = do
      bound <- fieldBound [] idx
      case fromIntegral fld < bound of
        True -> Right ()
        False -> Left ("writer: struct field index out of range: " ++ show fld
          ++ " on type " ++ show idx)
    checkBody :: Int -> [Instr] -> Either String ()
    checkBody depth instrs = mapM_ (checkOne depth) instrs
    checkOne depth instr = case instr of
      I_Block _ xs -> checkBody (depth + 1) xs
      I_Loop _ xs -> checkBody (depth + 1) xs
      I_If _ xs ys -> checkBody (depth + 1) xs >> checkBody (depth + 1) ys
      I_Br lab -> checkLabel depth "br" lab
      I_BrIf lab -> checkLabel depth "br_if" lab
      I_BrTable labs def -> checkLabel depth "br_table" def >> mapM_ (checkLabel depth "br_table") labs
      I_BrOnCast lab rt1 rt2 ->
        checkLabel depth "br_on_cast" lab >> checkRefBounds rt1 >> checkRefBounds rt2
          >> checkNarrow rt1 rt2
      I_Throw t -> checkTag "throw" t
      I_ThrowRef -> Right ()
      -- See Note [WasmGC exceptions and tags]: catch labels exclude
      -- the try_table itself, so their depth bound is depth.
      I_TryTable _ clauses xs ->
        mapM_ checkClause clauses >> checkBody (depth + 1) xs
        where
          checkClause c = case c of
            CatchTag t lab -> checkTag "catch" t >> checkLabel depth "catch" lab
            CatchAll lab -> checkLabel depth "catch_all" lab
            CatchTagRef t lab -> checkTag "catch_ref" t >> checkLabel depth "catch_ref" lab
            CatchAllRef lab -> checkLabel depth "catch_all_ref" lab
      I_StructGet t f -> checkField t f
      I_StructGetS t f -> checkField t f
      I_StructGetU t f -> checkField t f
      I_StructSet t f -> checkField t f
      I_StructNew t -> checkStructType "struct.new" t
      I_StructNewDefault t -> checkStructType "struct.new_default" t
      I_ArrayNew t -> checkArrayType "array.new" t
      I_ArrayNewDefault t -> checkArrayType "array.new_default" t
      I_ArrayGet t -> checkArrayType "array.get" t
      I_ArrayGetS t -> checkArrayType "array.get_s" t
      I_ArrayGetU t -> checkArrayType "array.get_u" t
      I_ArraySet t -> checkArrayType "array.set" t
      I_RefTest rt -> checkRefBounds rt
      I_RefCast rt -> checkRefBounds rt
      I_RefNull h -> checkHeap (RefType True h)
      I_I32Load a _ -> checkAlign "i32.load" 2 a
      I_I64Load a _ -> checkAlign "i64.load" 3 a
      I_I32Load8U a _ -> checkAlign "i32.load8_u" 0 a
      I_I32Store a _ -> checkAlign "i32.store" 2 a
      I_I64Store a _ -> checkAlign "i64.store" 3 a
      I_I32Store8 a _ -> checkAlign "i32.store8" 0 a
      I_Call f -> checkFuncIdx "call" f
      I_ReturnCall f -> checkFuncIdx "return_call" f
      I_CallRef t -> checkTypeIdx "call_ref" t
      I_ReturnCallRef t -> checkTypeIdx "return_call_ref" t
      I_RefFunc f
        | f >= nFuncs ->
            Left ("writer: ref.func index out of range: " ++ show f)
        | f `elem` elemIdxs -> Right ()
        | otherwise ->
            Left ("writer: ref.func without declarative element cover: " ++ show f)
      _ -> Right ()

-- | Inclusive @s32@ literal bounds (@-2^31@ to @2^31 - 1@).
i32ConstMin, i32ConstMax :: Integer
i32ConstMin = -(2 ^ (31 :: Int))
i32ConstMax = 2 ^ (31 :: Int) - 1

-- | Inclusive @s64@ literal bounds (@-2^63@ to @2^63 - 1@).
i64ConstMin, i64ConstMax :: Integer
i64ConstMin = -(2 ^ (63 :: Int))
i64ConstMax = 2 ^ (63 :: Int) - 1

-- Note [W194-07 checked emission verifies first]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'checkConstBounds' alone cannot see the shape defects that make an
-- engine reject a module: a dangling type, function, global, local,
-- or label index, an ill-formed memory bound, a duplicate export
-- name, or a 'ref.func' without declarative element cover all encode
-- fine as LEB128 yet are refused by 'verifyWasmModule' (and by
-- 'wasmtime compile').  The checked entry points below therefore run
-- 'checkConstBounds' first -- keeping the historic 'writer:' const
-- diagnostics byte-identical -- and then the verifier, re-prefixed
-- to the 'writer:' family so the existing refusal needles keep
-- matching.  Anything the verifier refuses is refused here before a
-- single section is framed; 'writeWasm' keeps the historic total
-- behaviour (wrapping consts, emitting anything) for
-- byte-compatibility.

-- Note [W277 WASI host-boundary signatures in the WasmGC writer]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A @wasi_snapshot_preview1@ import with a wrong signature (or an
-- unknown name) encodes fine as LEB128 and only fails when a host
-- engine links it -- or worse, silently disagrees with the host
-- ABI. 'wasiSignatureFor' pins the deterministic host boundary the
-- drivers rely on: the @args_*@\/@environ_*@ pairs (@(i32,i32) ->
-- i32@), @clock_time_get@ (@(i32,i64,i32) -> i32@), plus the stdio
-- and exit shapes already admitted by 'WasmGcAbiImport'. The
-- checked emission gate refuses any other preview1 name or shape
-- fail closed with the @writer:@ prefix before the verifier runs
-- (whose structural rules stay authoritative). Imports from every
-- other module are untouched. See Note [W277 WASI host-boundary
-- signatures in the WasmGC writer].
--
-- | The exact Preview 1 signature for a host-boundary import name,
-- or 'Nothing' when the name is outside the admitted boundary.
wasiSignatureFor :: String -> Maybe FuncType
wasiSignatureFor name = lookup name wasiPreview1Signatures
  where
    pairSig = FuncType [VT_I32, VT_I32] [VT_I32]
    ioSig = FuncType [VT_I32, VT_I32, VT_I32, VT_I32] [VT_I32]
    wasiPreview1Signatures :: [(String, FuncType)]
    wasiPreview1Signatures =
      [ ("args_sizes_get", pairSig)
      , ("args_get", pairSig)
      , ("environ_sizes_get", pairSig)
      , ("environ_get", pairSig)
      , ("clock_res_get", pairSig)
      , ("fd_write", ioSig)
      , ("fd_read", ioSig)
      , ("clock_time_get", FuncType [VT_I32, VT_I64, VT_I32] [VT_I32])
      , ("proc_exit", FuncType [VT_I32] [])
      ]

-- | Refuse a @wasi_snapshot_preview1@ import outside the pinned
-- host boundary, or carrying a signature other than the exact
-- Preview 1 shape (See Note [W277 WASI host-boundary signatures
-- in the WasmGC writer]).
checkWasiImports :: WasmModule -> Either String ()
checkWasiImports mod_ = mapM_ checkOne (wmImports mod_)
  where
    checkOne imp
      | wiModule imp /= "wasi_snapshot_preview1" = Right ()
      | otherwise = case wasiSignatureFor (wiName imp) of
          Nothing ->
            Left ("writer: wasi import outside host boundary: " ++ wiName imp)
          Just want
            | wiType imp == want -> Right ()
            | otherwise ->
                Left ("writer: wasi import signature mismatch: " ++ wiName imp)

-- | Checked-emission gate: out-of-range integer literals first, then
-- every structural refusal the verifier reports
-- (See Note [W194-07 checked emission verifies first]).
checkEmitBounds :: WasmModule -> Either String ()
checkEmitBounds mod_ = case checkConstBounds mod_ of
  Left err -> Left err
  Right () -> case checkDispatchBounds mod_ of
    Left err -> Left err
    Right () -> case checkWasiImports mod_ of
      Left err -> Left err
      Right () -> case verifyWasmModule mod_ of
        Left verr -> Left ("writer: " ++ verr)
        Right _ -> Right ()

-- | Checked emission: refuse out-of-range integer literals before
-- serialising (See Note [Const varint bounds in the WasmGC writer]).
-- Valid modules encode byte-identically to 'writeWasm'.
writeWasmEither :: WasmModule -> Either String ByteString
writeWasmEither mod_ = case checkEmitBounds mod_ of
  Left err -> Left err
  Right () -> Right (writeWasm mod_)

-- Note [W276 deterministic multi-module linking]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A linked module assembled from several sources arrives with its
-- imports and exports in whatever order the linker collected them,
-- so declaration-order emission is not a function of the linked
-- program: two linkers (or two runs over permuted inputs) emit
-- different bytes for the same program.  'canonicalizeModule' makes
-- emission a pure function of that program: imports sort by
-- @(module, name, encoded signature)@, exports by
-- @(name, kind byte, index)@, element-segment indices ascend, and
-- the function-name map sorts by index (the order the name-section
-- format requires).  Sorting imports re-indexes the import range,
-- so every function reference -- @call@\/@return_call@\/@ref.func@
-- immediates in bodies and global initialisers, the @start@
-- function, and function exports -- is remapped through the same
-- permutation; defined-function indices are untouched because the
-- import count is unchanged.  Duplicate import @(module, name)@
-- pairs, duplicate export names, and out-of-range function
-- references refuse fail-closed with the @writer:@ prefix instead
-- of silently deduplicating a conflicting link.  Custom sections
-- sort by payload in 'planSections', so permuted custom fragments
-- (including the trailing @name@ section) frame byte-identically.
-- 'writeWasm' keeps its historic declaration-order bytes; the
-- deterministic entry point is 'writeWasmDeterministic' (See Note
-- [W276 deterministic multi-module linking]).

-- | Canonical import order: @(module, name, encoded signature)@.
canonicalImportOrder :: [WasmImport] -> [WasmImport]
canonicalImportOrder =
  sortBy (comparing (\w -> (wiModule w, wiName w, encFuncType (wiType w))))

-- | Canonical export order: @(name, kind byte, index)@.
canonicalExportOrder :: [WasmExport] -> [WasmExport]
canonicalExportOrder = sortBy (comparing exportKey)
  where
    exportKey (ExpFunc n i) = (n, 0x00 :: Word8, i)
    exportKey (ExpMem n i) = (n, 0x02 :: Word8, i)
    exportKey (ExpGlobal n i) = (n, 0x03 :: Word8, i)

-- | Sort name-map entries by @(index, name)@, keeping the first
-- (smallest) name per index: a total, deterministic canonicalisation
-- of an already-index-unique map (See Note [W276 deterministic
-- multi-module linking]).
sortNameEntries :: [(Word32, String)] -> [(Word32, String)]
sortNameEntries = dedupeIdx . sortBy (comparing id)
  where
    dedupeIdx [] = []
    dedupeIdx (entry@(idx, _) : rest) =
      entry : dedupeIdx (dropWhile (\(i, _) -> i == idx) rest)

-- | Sort custom/any section frames by @(section id, payload)@: any
-- permutation of the same fragments frames byte-identically (See
-- Note [W276 deterministic multi-module linking]).
sortCustomSections :: [(Word8, [Word8])] -> [(Word8, [Word8])]
sortCustomSections = sortBy (comparing id)

-- | Rewrite every function-index immediate through the given map;
-- all other immediates are preserved constructor-for-constructor.
remapFuncInstr :: (Word32 -> Word32) -> Instr -> Instr
remapFuncInstr fan instr = case instr of
  I_Block bt xs -> I_Block bt (map (remapFuncInstr fan) xs)
  I_Loop bt xs -> I_Loop bt (map (remapFuncInstr fan) xs)
  I_If bt xs ys -> I_If bt (map (remapFuncInstr fan) xs) (map (remapFuncInstr fan) ys)
  I_TryTable bt clauses xs -> I_TryTable bt clauses (map (remapFuncInstr fan) xs)
  I_Call f -> I_Call (fan f)
  I_ReturnCall f -> I_ReturnCall (fan f)
  I_RefFunc f -> I_RefFunc (fan f)
  I_Unreachable -> I_Unreachable
  I_Nop -> I_Nop
  I_Drop -> I_Drop
  I_Select -> I_Select
  I_I32Const v -> I_I32Const v
  I_I64Const v -> I_I64Const v
  I_F64Const d -> I_F64Const d
  I_I32Add -> I_I32Add
  I_I32Sub -> I_I32Sub
  I_I32Mul -> I_I32Mul
  I_I32DivS -> I_I32DivS
  I_I32RemS -> I_I32RemS
  I_I32DivU -> I_I32DivU
  I_I32RemU -> I_I32RemU
  I_I32And -> I_I32And
  I_I32Or -> I_I32Or
  I_I32Xor -> I_I32Xor
  I_I32Shl -> I_I32Shl
  I_I32ShrS -> I_I32ShrS
  I_I32ShrU -> I_I32ShrU
  I_I32Rotl -> I_I32Rotl
  I_I32Rotr -> I_I32Rotr
  I_I32Clz -> I_I32Clz
  I_I32Ctz -> I_I32Ctz
  I_I32Popcnt -> I_I32Popcnt
  I_I32Eqz -> I_I32Eqz
  I_I32Eq -> I_I32Eq
  I_I32Ne -> I_I32Ne
  I_I32LtS -> I_I32LtS
  I_I32LtU -> I_I32LtU
  I_I32GtS -> I_I32GtS
  I_I32GtU -> I_I32GtU
  I_I32LeS -> I_I32LeS
  I_I32LeU -> I_I32LeU
  I_I32GeS -> I_I32GeS
  I_I32GeU -> I_I32GeU
  I_I64Add -> I_I64Add
  I_I64Sub -> I_I64Sub
  I_I64Mul -> I_I64Mul
  I_I64DivS -> I_I64DivS
  I_I64RemS -> I_I64RemS
  I_I64DivU -> I_I64DivU
  I_I64RemU -> I_I64RemU
  I_I64And -> I_I64And
  I_I64Or -> I_I64Or
  I_I64Xor -> I_I64Xor
  I_I64Shl -> I_I64Shl
  I_I64ShrS -> I_I64ShrS
  I_I64ShrU -> I_I64ShrU
  I_I64Clz -> I_I64Clz
  I_I64Ctz -> I_I64Ctz
  I_I64Popcnt -> I_I64Popcnt
  I_I64Eqz -> I_I64Eqz
  I_I64Eq -> I_I64Eq
  I_I64Ne -> I_I64Ne
  I_I64LtS -> I_I64LtS
  I_I64LtU -> I_I64LtU
  I_I64GtS -> I_I64GtS
  I_I64GtU -> I_I64GtU
  I_I64LeS -> I_I64LeS
  I_I64LeU -> I_I64LeU
  I_I64GeS -> I_I64GeS
  I_I64GeU -> I_I64GeU
  I_I64ExtendI32S -> I_I64ExtendI32S
  I_I64ExtendI32U -> I_I64ExtendI32U
  I_I32WrapI64 -> I_I32WrapI64
  I_F64Add -> I_F64Add
  I_F64Sub -> I_F64Sub
  I_F64Mul -> I_F64Mul
  I_F64Div -> I_F64Div
  I_F64Sqrt -> I_F64Sqrt
  I_F64Neg -> I_F64Neg
  I_F64Abs -> I_F64Abs
  I_F64Ceil -> I_F64Ceil
  I_F64Floor -> I_F64Floor
  I_F64Trunc -> I_F64Trunc
  I_F64Nearest -> I_F64Nearest
  I_F64Eq -> I_F64Eq
  I_F64Ne -> I_F64Ne
  I_F64Lt -> I_F64Lt
  I_F64Gt -> I_F64Gt
  I_F64Le -> I_F64Le
  I_F64Ge -> I_F64Ge
  I_F64ConvertSI64 -> I_F64ConvertSI64
  I_F64ConvertUI64 -> I_F64ConvertUI64
  I_I64TruncSF64 -> I_I64TruncSF64
  I_I64TruncUF64 -> I_I64TruncUF64
  I_I64ReinterpretF64 -> I_I64ReinterpretF64
  I_F64ReinterpretI64 -> I_F64ReinterpretI64
  I_LocalGet i -> I_LocalGet i
  I_LocalSet i -> I_LocalSet i
  I_LocalTee i -> I_LocalTee i
  I_GlobalGet i -> I_GlobalGet i
  I_GlobalSet i -> I_GlobalSet i
  I_Br i -> I_Br i
  I_BrIf i -> I_BrIf i
  I_BrTable ls d -> I_BrTable ls d
  I_Return -> I_Return
  I_CallRef t -> I_CallRef t
  I_ReturnCallRef t -> I_ReturnCallRef t
  I_RefNull h -> I_RefNull h
  I_RefIsNull -> I_RefIsNull
  I_RefI31 -> I_RefI31
  I_I31GetS -> I_I31GetS
  I_I31GetU -> I_I31GetU
  I_StructNew t -> I_StructNew t
  I_StructNewDefault t -> I_StructNewDefault t
  I_StructGet t f -> I_StructGet t f
  I_StructGetS t f -> I_StructGetS t f
  I_StructGetU t f -> I_StructGetU t f
  I_StructSet t f -> I_StructSet t f
  I_ArrayNew t -> I_ArrayNew t
  I_ArrayNewDefault t -> I_ArrayNewDefault t
  I_ArrayGet t -> I_ArrayGet t
  I_ArrayGetS t -> I_ArrayGetS t
  I_ArrayGetU t -> I_ArrayGetU t
  I_ArraySet t -> I_ArraySet t
  I_ArrayLen -> I_ArrayLen
  I_RefTest rt -> I_RefTest rt
  I_RefCast rt -> I_RefCast rt
  I_BrOnCast l a b -> I_BrOnCast l a b
  I_AnyConvertExtern -> I_AnyConvertExtern
  I_ExternConvertAny -> I_ExternConvertAny
  I_I32Load a o -> I_I32Load a o
  I_I64Load a o -> I_I64Load a o
  I_I32Load8U a o -> I_I32Load8U a o
  I_I32Store a o -> I_I32Store a o
  I_I64Store a o -> I_I64Store a o
  I_I32Store8 a o -> I_I32Store8 a o
  I_MemorySize -> I_MemorySize
  I_MemoryGrow -> I_MemoryGrow
  I_Throw t -> I_Throw t
  I_ThrowRef -> I_ThrowRef

-- | Every function index referenced by a body.
funcRefs :: [Instr] -> [Word32]
funcRefs = concatMap go
  where
    go instr = case instr of
      I_Block _ xs -> funcRefs xs
      I_Loop _ xs -> funcRefs xs
      I_If _ xs ys -> funcRefs xs ++ funcRefs ys
      I_TryTable _ _ xs -> funcRefs xs
      I_Call f -> [f]
      I_ReturnCall f -> [f]
      I_RefFunc f -> [f]
      _ -> []

-- Note [W279 canonical type and function tables]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The W276 stage canonicalised imports, exports and elements but
-- left the type and defined-function tables in declaration order,
-- so the same linked program assembled with its type groups or
-- functions collected in another order emitted different bytes.
-- 'canonicalTypeOrder' now orders whole @rec@ groups (members keep
-- their relative order, so mutual recursion inside a group is
-- preserved) by a dependency-aware topological pass: a group
-- becomes ready once every group its supertypes and heap
-- references name is placed, and among ready groups the smallest
-- index-erased encoding wins, so the order is a function of the
-- group contents, not of collection order.  Defined functions
-- then sort by @(name, canonical type index, index-erased body,
-- locals)@, and every type immediate (@HT_Var@, function/tag type
-- indices, block types, heap immediates) and every function
-- immediate in bodies, global initialisers, element segments,
-- exports and @start@ is remapped through the same permutations.
-- Group order respects the verifier's rec-group scoping
-- (See Note [W279 rec-group forward-reference refusal] in
-- 'WasmGcVerifier'), and the checked entry point still verifies
-- the canonical module before framing a single section.
-- See Note [W279 canonical type and function tables].
--
-- | Rewrite every concrete type index through the given map.
tmapHeap :: (Word32 -> Word32) -> HeapType -> HeapType
tmapHeap f (HT_Var i) = HT_Var (f i)
tmapHeap _ h = h

tmapRefType :: (Word32 -> Word32) -> RefType -> RefType
tmapRefType f (RefType n h) = RefType n (tmapHeap f h)

tmapValType :: (Word32 -> Word32) -> ValType -> ValType
tmapValType f (VT_Ref r) = VT_Ref (tmapRefType f r)
tmapValType _ v = v

tmapStorage :: (Word32 -> Word32) -> StorageType -> StorageType
tmapStorage f (ST_Val v) = ST_Val (tmapValType f v)
tmapStorage _ s = s

tmapFieldType :: (Word32 -> Word32) -> FieldType -> FieldType
tmapFieldType f fld = fld {ftStorage = tmapStorage f (ftStorage fld)}

tmapFuncType :: (Word32 -> Word32) -> FuncType -> FuncType
tmapFuncType f (FuncType ps rs) =
  FuncType (map (tmapValType f) ps) (map (tmapValType f) rs)

tmapComposite :: (Word32 -> Word32) -> CompositeType -> CompositeType
tmapComposite f (CT_Struct fs) = CT_Struct (map (tmapFieldType f) fs)
tmapComposite f (CT_Array fld) = CT_Array (tmapFieldType f fld)
tmapComposite f (CT_Func ft) = CT_Func (tmapFuncType f ft)

tmapSubType :: (Word32 -> Word32) -> SubType -> SubType
tmapSubType f s =
  s {stSupers = map f (stSupers s), stComp = tmapComposite f (stComp s)}

tmapBlockType :: (Word32 -> Word32) -> BlockType -> BlockType
tmapBlockType f (BT_Type i) = BT_Type (f i)
tmapBlockType f (BT_Val v) = BT_Val (tmapValType f v)
tmapBlockType _ BT_Empty = BT_Empty

-- | Rewrite every type-index immediate in one instruction; all
-- other immediates are preserved constructor-for-constructor.
remapTypeInstr :: (Word32 -> Word32) -> Instr -> Instr
remapTypeInstr tf instr = case instr of
  I_Block bt xs -> I_Block (tmapBlockType tf bt) (map (remapTypeInstr tf) xs)
  I_Loop bt xs -> I_Loop (tmapBlockType tf bt) (map (remapTypeInstr tf) xs)
  I_If bt xs ys ->
    I_If (tmapBlockType tf bt) (map (remapTypeInstr tf) xs) (map (remapTypeInstr tf) ys)
  I_TryTable bt cs xs ->
    I_TryTable (tmapBlockType tf bt) cs (map (remapTypeInstr tf) xs)
  I_CallRef t -> I_CallRef (tf t)
  I_ReturnCallRef t -> I_ReturnCallRef (tf t)
  I_StructNew t -> I_StructNew (tf t)
  I_StructNewDefault t -> I_StructNewDefault (tf t)
  I_StructGet t fld -> I_StructGet (tf t) fld
  I_StructGetS t fld -> I_StructGetS (tf t) fld
  I_StructGetU t fld -> I_StructGetU (tf t) fld
  I_StructSet t fld -> I_StructSet (tf t) fld
  I_ArrayNew t -> I_ArrayNew (tf t)
  I_ArrayNewDefault t -> I_ArrayNewDefault (tf t)
  I_ArrayGet t -> I_ArrayGet (tf t)
  I_ArrayGetS t -> I_ArrayGetS (tf t)
  I_ArrayGetU t -> I_ArrayGetU (tf t)
  I_ArraySet t -> I_ArraySet (tf t)
  I_RefTest rt -> I_RefTest (tmapRefType tf rt)
  I_RefCast rt -> I_RefCast (tmapRefType tf rt)
  I_BrOnCast lab a b -> I_BrOnCast lab (tmapRefType tf a) (tmapRefType tf b)
  I_RefNull h -> I_RefNull (tmapHeap tf h)
  other -> other

heapRefsVal :: ValType -> [Word32]
heapRefsVal (VT_Ref (RefType _ (HT_Var i))) = [i]
heapRefsVal _ = []

heapRefsStorage :: StorageType -> [Word32]
heapRefsStorage (ST_Val v) = heapRefsVal v
heapRefsStorage _ = []

heapRefsComposite :: CompositeType -> [Word32]
heapRefsComposite (CT_Struct fs) = concatMap (heapRefsStorage . ftStorage) fs
heapRefsComposite (CT_Array fld) = heapRefsStorage (ftStorage fld)
heapRefsComposite (CT_Func (FuncType ps rs)) = concatMap heapRefsVal (ps ++ rs)

heapRefsSub :: SubType -> [Word32]
heapRefsSub s = stSupers s ++ heapRefsComposite (stComp s)

-- | Canonical type-group order and the old-to-new index map
-- (See Note [W279 canonical type and function tables]).
canonicalTypeOrder :: [RecGroup] -> ([RecGroup], Word32 -> Word32)
canonicalTypeOrder groups0 = (canonGroups, tf)
  where
    subsOf gi = case indexList groups0 gi of
      Just (RecGroup ss) -> ss
      Nothing -> []
    starts = scanl (+) 0 [length ss | RecGroup ss <- groups0]
    startOf = Map.fromList (zip [0 :: Int ..] starts)
    groupOfOld = Map.fromList
      [ (fromIntegral (start + k), gi)
      | (gi, start, RecGroup ss) <- zip3 [0 :: Int ..] starts groups0
      , k <- [0 .. length ss - 1]
      ]
    depsOf gi =
      sortBy (comparing id)
        (nub [ gj | s <- subsOf gi, t <- heapRefsSub s
                   , Just gj <- [Map.lookup t groupOfOld], gj /= gi ])
    eraseSub s = s {stSupers = [], stComp = tmapComposite (const 0) (stComp s)}
    erasedKey gi = encGroup (RecGroup (map eraseSub (subsOf gi)))
    keyOf gi = (erasedKey gi, map erasedKey (depsOf gi), length (subsOf gi))
    order = go [] [0 .. length groups0 - 1]
    go acc [] = acc
    go acc remaining =
      let ready = [gi | gi <- remaining, all (`elem` acc) (depsOf gi)]
          pool = if null ready then remaining else ready
          pick = minimumBy (comparing keyOf) pool
       in go (acc ++ [pick]) (filter (/= pick) remaining)
    newStarts = scanl (+) 0 [length (subsOf gi) | gi <- order]
    oldToNew = Map.fromList
      [ (fromIntegral (oldStart + k), fromIntegral (newStart + k))
      | (gi, newStart) <- zip order newStarts
      , let oldStart = Map.findWithDefault 0 gi startOf
      , k <- [0 .. length (subsOf gi) - 1]
      ]
    tf old = Map.findWithDefault old old oldToNew
    canonGroups =
      [RecGroup (map (tmapSubType tf) (subsOf gi)) | gi <- order]

-- | Canonicalise a linked module for deterministic emission (See
-- Note [W276 deterministic multi-module linking]): canonically
-- ordered type groups and defined functions (See Note [W279
-- canonical type and function tables]), sorted imports and
-- exports, ascending element indices, and every function
-- reference remapped through the import and function permutations.
-- Duplicate import names, duplicate export names, and
-- out-of-range function references refuse fail-closed with the
-- @writer:@ prefix.
canonicalizeModule :: WasmModule -> Either String WasmModule
canonicalizeModule mod_ = do
  checkDupImports sortedImports
  checkDupExports sortedExports
  mapM_ checkRef allRefs
  checkCanonTypeRefs canonGroups
  Right modT
    { wmTypes = canonGroups
    , wmImports = sortedImports
    , wmExports = map remapExport sortedExports
    , wmFuncs = sortedFuncs
    , wmGlobals = map remapGlobal (wmGlobals modT)
    , wmElems = map remapElem (wmElems modT)
    , wmStart = fmap fan (wmStart modT)
    }
  where
    (canonGroups, tf) = canonicalTypeOrder (wmTypes mod_)
    modT = mod_
      { wmTypes = canonGroups
      , wmImports =
          map (\w -> w {wiType = tmapFuncType tf (wiType w)}) (wmImports mod_)
      , wmFuncs =
          map
            ( \fnc ->
                fnc
                  { wfTypeIdx = tf (wfTypeIdx fnc)
                  , wfLocals = map (tmapValType tf) (wfLocals fnc)
                  , wfBody = map (remapTypeInstr tf) (wfBody fnc)
                  }
            )
            (wmFuncs mod_)
      , wmGlobals =
          map
            ( \g ->
                g
                  { wgType = tmapValType tf (wgType g)
                  , wgInit = map (remapTypeInstr tf) (wgInit g)
                  }
            )
            (wmGlobals mod_)
      , wmTags = map (\t -> t {wtTypeIdx = tf (wtTypeIdx t)}) (wmTags mod_)
      }
    indexed = zip [0 ..] (wmImports modT) :: [(Word32, WasmImport)]
    sortedIndexed =
      sortBy (comparing (withOld . snd)) indexed
    withOld w = (wiModule w, wiName w, encFuncType (wiType w))
    sortedImports = map snd sortedIndexed
    sortedExports = canonicalExportOrder (wmExports modT)
    permOf =
      Map.fromList
        [ (old, new)
        | (new, (old, _)) <- zip [(0 :: Word32) ..] sortedIndexed
        ]
    indexedFuncs = zip [0 ..] (wmFuncs modT) :: [(Word32, WasmFunc)]
    sortedIndexedFuncs =
      sortBy (comparing (withOldFunc . snd)) indexedFuncs
    withOldFunc fnc =
      ( wfName fnc
      , wfTypeIdx fnc
      , show (map (remapFuncInstr (const 0)) (wfBody fnc))
      , show (wfLocals fnc)
      )
    definedPermOf =
      Map.fromList
        [ (old, new)
        | (new, (old, _)) <- zip [(0 :: Word32) ..] sortedIndexedFuncs
        ]
    nImp = fromIntegral (length (wmImports modT)) :: Word32
    totalFuncs = nImp + fromIntegral (length (wmFuncs modT))
    fan f
      | f < nImp = case Map.lookup f permOf of
        Just newIdx -> newIdx
        Nothing -> f
      | otherwise = case Map.lookup (f - nImp) definedPermOf of
        Just newDef -> nImp + newDef
        Nothing -> f
    remapFunc fnc = fnc {wfBody = map (remapFuncInstr fan) (wfBody fnc)}
    sortedFuncs = map (remapFunc . snd) sortedIndexedFuncs
    remapGlobal glb = glb {wgInit = map (remapFuncInstr fan) (wgInit glb)}
    remapElem seg = seg {weFuncIdxs = sortBy (comparing id) (map fan (weFuncIdxs seg))}
    remapExport (ExpFunc n i) = ExpFunc n (fan i)
    remapExport other = other
    allRefs =
      concatMap (funcRefs . wfBody) (wmFuncs modT)
        ++ concatMap (funcRefs . wgInit) (wmGlobals modT)
        ++ concatMap weFuncIdxs (wmElems modT)
        ++ maybe [] (: []) (wmStart modT)
        ++ [i | ExpFunc _ i <- wmExports modT]
    checkRef f
      | f < totalFuncs = Right ()
      | otherwise =
          Left ("writer: function index out of range: " ++ show f)
    checkDupImports (a : b : rest)
      | (wiModule a, wiName a) == (wiModule b, wiName b) =
          Left ("writer: duplicate import " ++ wiModule a ++ "." ++ wiName a)
      | otherwise = checkDupImports (b : rest)
    checkDupImports _ = Right ()
    exportName (ExpFunc n _) = n
    exportName (ExpGlobal n _) = n
    exportName (ExpMem n _) = n
    checkDupExports (a : b : rest)
      | exportName a == exportName b =
          Left ("writer: duplicate export name " ++ exportName a)
      | otherwise = checkDupExports (b : rest)
    checkDupExports _ = Right ()

-- Note [W283 canonical type-table refs fail closed]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'canonicalTypeOrder' is total: on a cyclic inter-group
-- dependency (two singleton groups naming each other) its ready
-- pool empties and it falls back to declaration order, and its
-- index map passes dangling heap indices through unchanged, so
-- 'canonicalizeModule' used to return @Right@ a module the
-- verifier (and every engine) refuses -- multi-module links
-- assembling type tables from several sources hit exactly this.
-- The canonical result is now re-scoped fail-closed: every heap
-- reference must land inside its own rec group, every supertype
-- must strictly precede its subtype, and the historic
-- @writer:@ prefix names the refusal (See Note [W283 canonical
-- type-table refs fail closed]).
checkCanonTypeRefs :: [RecGroup] -> Either String ()
checkCanonTypeRefs groups = mapM_ checkEntry entries
  where
    total = sum [length ss | RecGroup ss <- groups]
    starts = scanl (+) 0 [length ss | RecGroup ss <- groups]
    entries =
      [ (start + k, start + length ss, s)
      | (start, RecGroup ss) <- zip starts groups
      , (k, s) <- zip [0 :: Int ..] ss
      ]
    checkEntry (i, groupEnd, s) =
      mapM_ checkHeap (heapRefsComposite (stComp s))
        >> mapM_ checkSuper (stSupers s)
      where
        checkHeap t
          | fromIntegral t < groupEnd = Right ()
          | fromIntegral t < total =
              Left "writer: type reference to later rec group"
          | otherwise = Left "writer: type index out of range"
        checkSuper sup
          | fromIntegral sup < i = Right ()
          | otherwise = Left "writer: supertype index must precede subtype"

-- | Checked deterministic emission: canonicalise first (See Note
-- [W276 deterministic multi-module linking]), then refuse exactly
-- like 'writeWasmEither', then encode the canonical module.
writeWasmDeterministic :: WasmModule -> Either String ByteString
writeWasmDeterministic mod_ = case canonicalizeModule mod_ of
  Left err -> Left err
  Right canon -> case checkEmitBounds canon of
    Left err -> Left err
    Right () -> Right (writeWasm canon)

-- | Emit a deterministic @.wasm@ byte string for a module: magic,
-- version, then sections in strictly ascending section-ID order,
-- each @id + u32 byte-length + payload@, omitting empty sections,
-- with one trailing custom @name@ section when any defined function
-- carries a non-empty 'wfName'.
writeWasm :: WasmModule -> ByteString
writeWasm mod_ =
  B.pack
    (wasmMagic ++ wasmVersion
      ++ concatMap (uncurry encSection) (planSections rawSecs))
  where
    flat = flattenTypes (wmTypes mod_)
    (extraTypes, importIdxs) = assignImportTypes flat (wmImports mod_)
    groups = wmTypes mod_ ++ map (RecGroup . (: [])) extraTypes
    nImp = length (wmImports mod_)
    rawSecs =
      [ (secType, encVecOf groups encGroup)
      | not (null groups)
      ]
      ++ [ ( secImport
           , encVecOf (zip (wmImports mod_) importIdxs) (uncurry encImport))
         | not (null (wmImports mod_))
         ]
      ++ [ (secFunction, encVecOf (wmFuncs mod_) (L.encodeU32 . wfTypeIdx))
         | not (null (wmFuncs mod_))
         ]
      -- See Note [WASI linear-memory operators] in 'WasmGcAst':
      -- the single memory sorts between function (3) and global (6).
      ++ [ (secMemory, encVecOf (wmMems mod_) encMem)
         | not (null (wmMems mod_))
         ]
      -- See Note [WasmGC exceptions and tags]: the tag section
      -- (id 13) sorts between memory and globals via 'secRank'.
      ++ [ (secTag, encVecOf (wmTags mod_) encTag)
         | not (null (wmTags mod_))
         ]
      ++ [ (secGlobal, encVecOf (wmGlobals mod_) encGlobal)
         | not (null (wmGlobals mod_))
         ]
      ++ [ (secExport, encVecOf (wmExports mod_) encExport)
         | not (null (wmExports mod_))
         ]
      ++ [ (secStart, L.encodeU32 idx)
         | Just idx <- [wmStart mod_]
         ]
      ++ [ (secElem, encVecOf (wmElems mod_) encElem)
         | not (null (wmElems mod_))
         ]
      ++ [ (secCode, encVecOf (wmFuncs mod_) encCode)
         | not (null (wmFuncs mod_))
         ]
      ++ [ (0x00, payload)
         | Just payload <- [encNameSection mod_ nImp]
         ]

-- Note [B3 canonical section framing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'writeWasm' routes its section payloads through 'planSections', which
-- drops empty payloads and stable-sorts the survivors into canonical
-- order: numbered sections ascending, the single custom section (id 0,
-- the trailing @name@ section) last.  The current emission already
-- builds sections in that order with no empties, so routing through
-- 'planSections' is byte-identical today (pinned by the probe byte
-- goldens) while guaranteeing the canonical order as new sections are
-- added later: a misordered or empty input can no longer reach the
-- framing step.  'isCanonicalOrder' recognises already-canonical
-- frames (See Note [Const varint bounds in the WasmGC writer] for the
-- checked entry points that sit above this framing).
--
-- | Canonicalise one section frame list: drop empty payloads, then
-- stable-sort numbered sections ascending with the custom section
-- (id 0) trailing last.  Total: never fails, and idempotent.
planSections :: [(Word8, [Word8])] -> [(Word8, [Word8])]
planSections secs =
  sortBy (comparing sectionKey) [ s | s@(_, payload) <- secs, not (null payload) ]
  where
    -- See Note [WasmGC exceptions and tags]: 'secRank' places the
    -- tag section (13) between memory (5) and globals (6) instead
    -- of after the code section its numeric ID would suggest.
    -- Payload is the tiebreak (See Note [W276 deterministic
    -- multi-module linking]) so permuted custom sections (id 0,
    -- the only section that may repeat) frame deterministically;
    -- numbered ids are unique, so the tiebreak is inert for them.
    sectionKey :: (Word8, [Word8]) -> (Bool, Int, [Word8])
    sectionKey (sid, payload) = (sid == 0, secRank sid, payload)

-- | True when a section frame list is already canonical: no empty
-- payload and numbered sections ascending with the custom section
-- trailing last (See Note [B3 canonical section framing]).
isCanonicalOrder :: [(Word8, [Word8])] -> Bool
isCanonicalOrder secs = planSections secs == secs

-- Note [W278 canonical section spans at large scale]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'planSections' canonicalises frames before emission, but a byte
-- consumer (the '.bmstg' door, a pipe peer) needs the inverse check
-- on bytes it did not emit: 'sectionSpansB278' walks the emitted
-- framing -- magic/version, then @id + u32 length + payload@ per
-- section -- returning @(section id, payload offset, payload
-- length)@ triples, and refuses fail closed with the @writer:@
-- prefix on bad magic, a non-canonical (overlong) length LEB128, a
-- length running past the end of input, a duplicate or
-- out-of-order numbered section, or a numbered section after a
-- custom section (id 0).  At >300 functions the vec counts and
-- section sizes cross the 2- and 3-byte LEB128 boundaries, so the
-- walk is over byte offsets, never a per-element recount.
--
-- Note [W289 canonical section ids and lengths]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The span walk accepted any section id whose rank happened to
-- ascend (secret table/datacount sections ranked between the real
-- ones) and any zero-length payload, neither of which the canonical
-- writer ever emits. Ids are now pinned to the emitted subset
-- (@0,1,2,3,5,6,7,8,9,10,13@) and zero-length sections refuse
-- fail-closed, mirroring the verifier's canonical-empty rule (See
-- Note [W289 canonical empty sections] in 'WasmGcVerifier'). See
-- Note [W289 canonical section ids and lengths].
--
-- | Canonical section spans of an emitted module: @(id, payload
-- offset, payload length)@ per section, in file order (See Note
-- [W278 canonical section spans at large scale]).
sectionSpansB278 :: ByteString -> Either String [(Word8, Int, Int)]
sectionSpansB278 bs
  | B.length bs < 8 =
      Left "writer: section spans: bad magic/version"
  | B.take 8 bs /= B.pack (wasmMagic ++ wasmVersion) =
      Left "writer: section spans: bad magic/version"
  | otherwise = go 8 [] (-1) False
  where
    total = B.length bs
    refuse why = Left ("writer: section spans: " ++ why)
    go off acc prevRank seenCustom
      | off == total = Right (reverse acc)
      | off > total = refuse "truncated section header"
      | otherwise = case L.decodeU32Canonical bs (off + 1) of
          Left err -> Left ("writer: section spans: " ++ err)
          Right (lenW, payloadOff)
            | endOff > total -> refuse "section length past end of input"
            | lenW == 0 -> refuse "zero-length section"
            | not (canonicalSidW289 sid) -> refuse "unknown section id"
            | not (orderOk sid) -> refuse "section out of canonical order"
            | otherwise ->
                go endOff ((sid, payloadOff, fromIntegral lenW) : acc)
                  nextRank nextCustom
            where
              sid = B.index bs off
              endOff = payloadOff + fromIntegral lenW
              nextCustom = seenCustom || sid == 0
              nextRank
                | sid == 0 = prevRank
                | otherwise = secRank sid
              orderOk s
                | s == 0 = True
                | seenCustom = False
                | otherwise = secRank s > prevRank
              -- Emitted-subset section ids (See Note [W289 canonical
              -- section ids and lengths]).
              canonicalSidW289 s = s `elem` [0, 1, 2, 3, 5, 6, 7, 8, 9, 10, 13]

-- Note [B3 buffered section emission and duplicate compaction]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Straight-line WasmGC bodies lower to thousands of instructions, and
-- the reference 'encInstr' concatenates one fresh list per
-- instruction: left-nested @(++)@ over a long body is quadratic in the
-- body length. 'encodeBodyAppend' is the same opcode table in
-- difference-list form -- each instruction's bytes are prepended onto
-- an explicit tail -- so 'encCode' emits a whole body in one linear
-- pass with a single 'B.pack' at the frame boundary.
-- 'writeWasmCompact' is the checked entry point over that buffered
-- driver: it refuses out-of-range consts exactly like
-- 'writeWasmEither' and encodes byte-identically on every valid
-- module (pinned by the Tier-8 B3 goldens), while 'dedupeFuncTypes'
-- compacts duplicate function-type descriptors (first occurrence
-- wins, with 'remapFuncTypeIdx' rewriting old indices fail-closed)
-- so repeated signatures share one canonical descriptor.
--
-- | Compact duplicate function-type descriptors, keeping the first
-- occurrence of each signature: returns the dense descriptor list
-- plus, per input position, the dense index it maps to
-- (See Note [B3 buffered section emission and duplicate compaction]).
dedupeFuncTypes :: [FuncType] -> ([FuncType], [Word32])
dedupeFuncTypes sigs = go sigs [] []
  where
    go :: [FuncType] -> [FuncType] -> [Word32] -> ([FuncType], [Word32])
    go [] uniq remap = (uniq, reverse remap)
    go (sig : rest) uniq remap =
      case indexOf sig uniq 0 of
        Just idx -> go rest uniq (idx : remap)
        Nothing ->
          let idx = fromIntegral (length uniq) :: Word32
          in go rest (uniq ++ [sig]) (idx : remap)
    indexOf :: FuncType -> [FuncType] -> Word32 -> Maybe Word32
    indexOf _ [] _ = Nothing
    indexOf want (cand : cands) idx =
      case want == cand of
        True -> Just idx
        False -> indexOf want cands (idx + 1)
--
-- | Rewrite one function-type index through a 'dedupeFuncTypes'
-- remap table, failing closed on out-of-range indices
-- (See Note [B3 buffered section emission and duplicate compaction]).
remapFuncTypeIdx :: [Word32] -> Word32 -> Either String Word32
remapFuncTypeIdx remap idx =
  case drop (fromIntegral idx) remap of
    (dense : _) -> Right dense
    [] -> Left ("b3-writer: dedup remap index out of range: " ++ show idx)

-- Note [B11 linear type compaction and import resolution]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'dedupeFuncTypes' keeps its @uniq@ table as a plain list and
-- re-scans it with 'indexOf' for every signature while growing it
-- with @(++ [sig])@: quadratic in the signature count.
-- 'assignImportTypes' re-scans @flat ++ acc@ with 'findFuncType'
-- for every import while growing @acc@ the same way, and walks a
-- second @go@ pass per import through the recursive result
-- assembly.  The B11 twins keep every output (dense tables,
-- per-position remaps, extra types, import indices) and every
-- refusal byte-identical while running in one linear pass each:
-- 'dedupeFuncTypesB11' threads a 'Map' from canonical encoding
-- to dense index beside a reversed @uniq@ accumulator (reversed
-- once at the end), and 'assignImportTypesB11' seeds the same
-- kind of map from the flattened table and threads a count plus
-- a reversed @extra@ accumulator.  The encoding key is
-- 'encFuncType', whose length-prefixed canonical form is
-- injective, so key equality coincides with signature equality.
-- 'remapFuncTypeIdxB11' pins the remap lookup with the same
-- fail-closed contract as 'remapFuncTypeIdx'
-- (See Note [B11 linear type compaction and import resolution]).

-- | Compact duplicate function-type descriptors in one linear pass:
-- the first occurrence of each signature wins, and the returned
-- remap sends every input position to its dense index.  Output is
-- identical to 'dedupeFuncTypes'
-- (See Note [B11 linear type compaction and import resolution]).
dedupeFuncTypesB11 :: [FuncType] -> ([FuncType], [Word32])
dedupeFuncTypesB11 sigs = (reverse uniqRev, reverse remapRev)
  where
    (_, _, uniqRev, remapRev) = go (Map.empty, 0, [], []) sigs
    -- | Total strict linear compaction replacing the former
    -- 'Data.List.foldl'' site; byte-identical on every input.
    go
      :: (Map.Map [Word8] Word32, Word32, [FuncType], [Word32])
      -> [FuncType]
      -> (Map.Map [Word8] Word32, Word32, [FuncType], [Word32])
    go acc [] = acc
    go (indexAcc, nextAcc, uniqAcc, remapAcc) (sig : rest) =
      case Map.lookup (encFuncType sig) indexAcc of
        Just dense ->
          let acc' = (indexAcc, nextAcc, uniqAcc, dense : remapAcc)
          in acc' `seq` go acc' rest
        Nothing ->
          let acc' =
                ( Map.insert (encFuncType sig) nextAcc indexAcc
                , nextAcc + 1
                , sig : uniqAcc
                , nextAcc : remapAcc
                )
          in acc' `seq` go acc' rest

-- | Rewrite one function-type index through a 'dedupeFuncTypesB11'
-- remap table, failing closed on out-of-range indices exactly like
-- 'remapFuncTypeIdx'
-- (See Note [B11 linear type compaction and import resolution]).
remapFuncTypeIdxB11 :: [Word32] -> Word32 -> Either String Word32
remapFuncTypeIdxB11 remap idx =
  case drop (fromIntegral idx) remap of
    (dense : _) -> Right dense
    [] -> Left ("b3-writer: dedup remap index out of range: " ++ show idx)

-- | Resolve every import to a type index in one linear pass,
-- appending signatures missing from the flattened type list as
-- extra final function types.  Output is identical to
-- 'assignImportTypes'
-- (See Note [B11 linear type compaction and import resolution]).
assignImportTypesB11 :: [SubType] -> [WasmImport] -> ([SubType], [Word32])
assignImportTypesB11 flat imps = (reverse extraRev, reverse idxRev)
  where
    flatLen :: Int
    flatLen = length flat
    seed :: Map.Map [Word8] Word32
    seed = Map.fromListWith
      (\_ old -> old)
      [ (encFuncType sig, fromIntegral idx)
      | (sub, idx) <- zip flat [(0 :: Int) ..]
      , sig <- funcSigs (stComp sub)
      ]
    funcSigs :: CompositeType -> [FuncType]
    funcSigs comp = case comp of
      CT_Func sig -> [sig]
      CT_Struct _ -> []
      CT_Array _ -> []
    (_, _, extraRev, idxRev) =
      go (seed, flatLen, [], []) (map wiType imps)
    -- | Total strict import resolution replacing the former
    -- 'Data.List.foldl'' site; byte-identical on every input.
    go
      :: (Map.Map [Word8] Word32, Int, [SubType], [Word32])
      -> [FuncType]
      -> (Map.Map [Word8] Word32, Int, [SubType], [Word32])
    go acc [] = acc
    go (indexAcc, nextAcc, extraAcc, idxAcc) (sig : rest) =
      case Map.lookup (encFuncType sig) indexAcc of
        Just dense ->
          let acc' = (indexAcc, nextAcc, extraAcc, dense : idxAcc)
          in acc' `seq` go acc' rest
        Nothing ->
          let dense = fromIntegral nextAcc :: Word32
              sub = SubType True [] (CT_Func sig)
              acc' = ( Map.insert (encFuncType sig) dense indexAcc
                     , nextAcc + 1
                     , sub : extraAcc
                     , dense : idxAcc
                     )
          in acc' `seq` go acc' rest
--
-- | Difference-list instruction encoder: the bytes of one instruction
-- followed by the given tail, using the same canonical opcode table
-- as 'encInstr' (See Note [B3 buffered section emission and
-- duplicate compaction]). Implemented through the fused B9 core, so no
-- per-instruction intermediate list is allocated
-- (See Note [B9 fused difference-list emission in the WasmGC writer]).
encInstrAppend :: Instr -> [Word8] -> [Word8]
encInstrAppend = encInstrAppendB9
--
-- | Difference-list body encoder: every instruction's bytes in order,
-- then the given tail
-- (See Note [B3 buffered section emission and duplicate compaction]).
-- Implemented through the fused B9 body driver, byte-identically
-- (See Note [B9 fused difference-list emission in the WasmGC writer]).
encodeBodyAppend :: [Instr] -> [Word8] -> [Word8]
encodeBodyAppend = encodeBodyAppendB9
--
-- | Checked buffered emission: refuses out-of-range integer literals
-- exactly like 'writeWasmEither', then encodes byte-identically to
-- 'writeWasm' through the linear buffered driver
-- (See Note [B3 buffered section emission and duplicate compaction]).
-- Valid modules encode byte-identically to 'writeWasm'.
writeWasmCompact :: WasmModule -> Either String ByteString
writeWasmCompact mod_ = case checkEmitBounds mod_ of
  Left err -> Left err
  Right () -> Right (writeWasm mod_)

-- Note [B9 fused difference-list emission in the WasmGC writer]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Straight-line WasmGC bodies spend their encoding time building one
-- fresh intermediate list per instruction ('encInstr x') only to
-- append it onto a tail. 'encInstrAppendB9' is the same canonical
-- opcode table in fully fused form: every constructor conses its bytes
-- directly onto the given tail, so no per-instruction intermediate
-- list is ever allocated. 'encodeBodyAppendB9' threads one tail
-- through the whole body in a single linear pass, and the hot body
-- emission sites -- the stock 'writeWasm' path via 'encCode' plus the
-- B3 'encInstrAppend'\/'encodeBodyAppend' drivers -- ride the fused
-- core with zero byte drift ('encGlobal' inits stay on the reference
-- 'encInstr' table; both spellings are pinned byte-identical by the
-- Tier-9 B3 goldens and the full writer suite). 'writeWasmCompactB9'
-- is the checked entry point over the fused driver: it refuses
-- out-of-range consts exactly like 'writeWasmEither' and encodes
-- byte-identically to 'writeWasm' on every valid module (pinned by the
-- Tier-9 B3 goldens and the full writer suite).
--
-- | Fused difference-list instruction encoder: the bytes of one
-- instruction consed directly onto the given tail, using the same
-- canonical opcode table as 'encInstr'
-- (See Note [B9 fused difference-list emission in the WasmGC writer]).
encInstrAppendB9 :: Instr -> [Word8] -> [Word8]
encInstrAppendB9 I_Unreachable tail_ = 0x00 : tail_
encInstrAppendB9 I_Nop tail_ = 0x01 : tail_
encInstrAppendB9 I_Drop tail_ = 0x1A : tail_
encInstrAppendB9 I_Select tail_ = 0x1B : tail_
encInstrAppendB9 (I_I32Const v) tail_ = 0x41 : (L.encodeS32 (fromInteger v) ++ tail_)
encInstrAppendB9 (I_I64Const v) tail_ = 0x42 : (L.encodeS64 (fromInteger v) ++ tail_)
encInstrAppendB9 (I_F64Const d) tail_ = 0x44 : (L.encodeF64 d ++ tail_)
encInstrAppendB9 (I_LocalGet i) tail_ = 0x20 : (L.encodeU32 i ++ tail_)
encInstrAppendB9 (I_LocalSet i) tail_ = 0x21 : (L.encodeU32 i ++ tail_)
encInstrAppendB9 (I_LocalTee i) tail_ = 0x22 : (L.encodeU32 i ++ tail_)
encInstrAppendB9 (I_GlobalGet i) tail_ = 0x23 : (L.encodeU32 i ++ tail_)
encInstrAppendB9 (I_GlobalSet i) tail_ = 0x24 : (L.encodeU32 i ++ tail_)
encInstrAppendB9 (I_Block bt body) tail_ =
  0x02 : (encBlockType bt ++ encodeBodyAppendB9 body (0x0B : tail_))
encInstrAppendB9 (I_Loop bt body) tail_ =
  0x03 : (encBlockType bt ++ encodeBodyAppendB9 body (0x0B : tail_))
encInstrAppendB9 (I_If bt th el) tail_ =
  0x04 : (encBlockType bt ++ encodeBodyAppendB9 th (0x05 : encodeBodyAppendB9 el (0x0B : tail_)))
encInstrAppendB9 (I_Br d) tail_ = 0x0C : (L.encodeU32 d ++ tail_)
encInstrAppendB9 (I_BrIf d) tail_ = 0x0D : (L.encodeU32 d ++ tail_)
encInstrAppendB9 (I_BrTable ls def) tail_ =
  0x0E : (encVecOf ls L.encodeU32 ++ L.encodeU32 def ++ tail_)
encInstrAppendB9 I_Return tail_ = 0x0F : tail_
encInstrAppendB9 (I_Call f) tail_ = 0x10 : (L.encodeU32 f ++ tail_)
encInstrAppendB9 (I_CallRef t) tail_ = 0x14 : (L.encodeU32 t ++ tail_)
encInstrAppendB9 (I_ReturnCall f) tail_ = 0x12 : (L.encodeU32 f ++ tail_)
encInstrAppendB9 (I_ReturnCallRef t) tail_ = 0x15 : (L.encodeU32 t ++ tail_)
encInstrAppendB9 I_I32Clz tail_ = 0x67 : tail_
encInstrAppendB9 I_I32Ctz tail_ = 0x68 : tail_
encInstrAppendB9 I_I32Popcnt tail_ = 0x69 : tail_
encInstrAppendB9 I_I32Add tail_ = 0x6A : tail_
encInstrAppendB9 I_I32Sub tail_ = 0x6B : tail_
encInstrAppendB9 I_I32Mul tail_ = 0x6C : tail_
encInstrAppendB9 I_I32DivS tail_ = 0x6D : tail_
encInstrAppendB9 I_I32DivU tail_ = 0x6E : tail_
encInstrAppendB9 I_I32RemS tail_ = 0x6F : tail_
encInstrAppendB9 I_I32RemU tail_ = 0x70 : tail_
encInstrAppendB9 I_I32And tail_ = 0x71 : tail_
encInstrAppendB9 I_I32Or tail_ = 0x72 : tail_
encInstrAppendB9 I_I32Xor tail_ = 0x73 : tail_
encInstrAppendB9 I_I32Shl tail_ = 0x74 : tail_
encInstrAppendB9 I_I32ShrS tail_ = 0x75 : tail_
encInstrAppendB9 I_I32ShrU tail_ = 0x76 : tail_
encInstrAppendB9 I_I32Rotl tail_ = 0x77 : tail_
encInstrAppendB9 I_I32Rotr tail_ = 0x78 : tail_
encInstrAppendB9 I_I32Eqz tail_ = 0x45 : tail_
encInstrAppendB9 I_I32Eq tail_ = 0x46 : tail_
encInstrAppendB9 I_I32Ne tail_ = 0x47 : tail_
encInstrAppendB9 I_I32LtS tail_ = 0x48 : tail_
encInstrAppendB9 I_I32LtU tail_ = 0x49 : tail_
encInstrAppendB9 I_I32GtS tail_ = 0x4A : tail_
encInstrAppendB9 I_I32GtU tail_ = 0x4B : tail_
encInstrAppendB9 I_I32LeS tail_ = 0x4C : tail_
encInstrAppendB9 I_I32LeU tail_ = 0x4D : tail_
encInstrAppendB9 I_I32GeS tail_ = 0x4E : tail_
encInstrAppendB9 I_I32GeU tail_ = 0x4F : tail_
encInstrAppendB9 I_I64Clz tail_ = 0x79 : tail_
encInstrAppendB9 I_I64Ctz tail_ = 0x7A : tail_
encInstrAppendB9 I_I64Popcnt tail_ = 0x7B : tail_
encInstrAppendB9 I_I64Add tail_ = 0x7C : tail_
encInstrAppendB9 I_I64Sub tail_ = 0x7D : tail_
encInstrAppendB9 I_I64Mul tail_ = 0x7E : tail_
encInstrAppendB9 I_I64DivS tail_ = 0x7F : tail_
encInstrAppendB9 I_I64DivU tail_ = 0x80 : tail_
encInstrAppendB9 I_I64RemS tail_ = 0x81 : tail_
encInstrAppendB9 I_I64RemU tail_ = 0x82 : tail_
encInstrAppendB9 I_I64And tail_ = 0x83 : tail_
encInstrAppendB9 I_I64Or tail_ = 0x84 : tail_
encInstrAppendB9 I_I64Xor tail_ = 0x85 : tail_
encInstrAppendB9 I_I64Shl tail_ = 0x86 : tail_
encInstrAppendB9 I_I64ShrS tail_ = 0x87 : tail_
encInstrAppendB9 I_I64ShrU tail_ = 0x88 : tail_
encInstrAppendB9 I_I64Eqz tail_ = 0x50 : tail_
encInstrAppendB9 I_I64Eq tail_ = 0x51 : tail_
encInstrAppendB9 I_I64Ne tail_ = 0x52 : tail_
encInstrAppendB9 I_I64LtS tail_ = 0x53 : tail_
encInstrAppendB9 I_I64LtU tail_ = 0x54 : tail_
encInstrAppendB9 I_I64GtS tail_ = 0x55 : tail_
encInstrAppendB9 I_I64GtU tail_ = 0x56 : tail_
encInstrAppendB9 I_I64LeS tail_ = 0x57 : tail_
encInstrAppendB9 I_I64LeU tail_ = 0x58 : tail_
encInstrAppendB9 I_I64GeS tail_ = 0x59 : tail_
encInstrAppendB9 I_I64GeU tail_ = 0x5A : tail_
encInstrAppendB9 I_I64ExtendI32S tail_ = 0xAC : tail_
encInstrAppendB9 I_I64ExtendI32U tail_ = 0xAD : tail_
encInstrAppendB9 I_I32WrapI64 tail_ = 0xA7 : tail_
encInstrAppendB9 I_F64Add tail_ = 0xA0 : tail_
encInstrAppendB9 I_F64Sub tail_ = 0xA1 : tail_
encInstrAppendB9 I_F64Mul tail_ = 0xA2 : tail_
encInstrAppendB9 I_F64Div tail_ = 0xA3 : tail_
encInstrAppendB9 I_F64Sqrt tail_ = 0x9F : tail_
encInstrAppendB9 I_F64Eq tail_ = 0x61 : tail_
encInstrAppendB9 I_F64Ne tail_ = 0x62 : tail_
encInstrAppendB9 I_F64Lt tail_ = 0x63 : tail_
encInstrAppendB9 I_F64Gt tail_ = 0x64 : tail_
encInstrAppendB9 I_F64Le tail_ = 0x65 : tail_
encInstrAppendB9 I_F64Ge tail_ = 0x66 : tail_
encInstrAppendB9 I_F64ConvertSI64 tail_ = 0xB9 : tail_
encInstrAppendB9 I_F64ConvertUI64 tail_ = 0xBA : tail_
encInstrAppendB9 I_F64Neg tail_ = 0x9A : tail_
encInstrAppendB9 I_F64Abs tail_ = 0x99 : tail_
encInstrAppendB9 I_F64Ceil tail_ = 0x9B : tail_
encInstrAppendB9 I_F64Floor tail_ = 0x9C : tail_
encInstrAppendB9 I_F64Trunc tail_ = 0x9D : tail_
encInstrAppendB9 I_F64Nearest tail_ = 0x9E : tail_
encInstrAppendB9 I_I64TruncSF64 tail_ = 0xB0 : tail_
encInstrAppendB9 I_I64TruncUF64 tail_ = 0xB1 : tail_
encInstrAppendB9 I_I64ReinterpretF64 tail_ = 0xBD : tail_
encInstrAppendB9 I_F64ReinterpretI64 tail_ = 0xBF : tail_
encInstrAppendB9 (I_RefNull h) tail_ = 0xD0 : (encHeapType h ++ tail_)
encInstrAppendB9 (I_RefFunc f) tail_ = 0xD2 : (L.encodeU32 f ++ tail_)
encInstrAppendB9 I_RefIsNull tail_ = 0xD1 : tail_
encInstrAppendB9 I_RefI31 tail_ = 0xFB : (L.encodeU32 gcRefI31 ++ tail_)
encInstrAppendB9 I_I31GetS tail_ = 0xFB : (L.encodeU32 gcI31GetS ++ tail_)
encInstrAppendB9 I_I31GetU tail_ = 0xFB : (L.encodeU32 gcI31GetU ++ tail_)
encInstrAppendB9 (I_StructNew t) tail_ =
  0xFB : (L.encodeU32 gcStructNew ++ L.encodeU32 t ++ tail_)
encInstrAppendB9 (I_StructNewDefault t) tail_ =
  0xFB : (L.encodeU32 gcStructNewDefault ++ L.encodeU32 t ++ tail_)
encInstrAppendB9 (I_StructGet t f) tail_ =
  0xFB : (L.encodeU32 gcStructGet ++ L.encodeU32 t ++ L.encodeU32 f ++ tail_)
encInstrAppendB9 (I_StructGetS t f) tail_ =
  0xFB : (L.encodeU32 gcStructGetS ++ L.encodeU32 t ++ L.encodeU32 f ++ tail_)
encInstrAppendB9 (I_StructGetU t f) tail_ =
  0xFB : (L.encodeU32 gcStructGetU ++ L.encodeU32 t ++ L.encodeU32 f ++ tail_)
encInstrAppendB9 (I_StructSet t f) tail_ =
  0xFB : (L.encodeU32 gcStructSet ++ L.encodeU32 t ++ L.encodeU32 f ++ tail_)
encInstrAppendB9 (I_ArrayNew t) tail_ =
  0xFB : (L.encodeU32 gcArrayNew ++ L.encodeU32 t ++ tail_)
encInstrAppendB9 (I_ArrayNewDefault t) tail_ =
  0xFB : (L.encodeU32 gcArrayNewDefault ++ L.encodeU32 t ++ tail_)
encInstrAppendB9 (I_ArrayGet t) tail_ =
  0xFB : (L.encodeU32 gcArrayGet ++ L.encodeU32 t ++ tail_)
encInstrAppendB9 (I_ArrayGetS t) tail_ =
  0xFB : (L.encodeU32 gcArrayGetS ++ L.encodeU32 t ++ tail_)
encInstrAppendB9 (I_ArrayGetU t) tail_ =
  0xFB : (L.encodeU32 gcArrayGetU ++ L.encodeU32 t ++ tail_)
encInstrAppendB9 (I_ArraySet t) tail_ =
  0xFB : (L.encodeU32 gcArraySet ++ L.encodeU32 t ++ tail_)
encInstrAppendB9 I_ArrayLen tail_ = 0xFB : (L.encodeU32 gcArrayLen ++ tail_)
encInstrAppendB9 I_AnyConvertExtern tail_ =
  (0xFB : (L.encodeU32 gcAnyConvertExtern ++ tail_))
encInstrAppendB9 I_ExternConvertAny tail_ =
  (0xFB : (L.encodeU32 gcExternConvertAny ++ tail_))
encInstrAppendB9 (I_RefTest rt) tail_ =
  0xFB
    : ( L.encodeU32 (if rtNullable rt then gcRefTestNull else gcRefTest)
          ++ encHeapType (rtHeap rt)
          ++ tail_
      )
encInstrAppendB9 (I_RefCast rt) tail_ =
  0xFB
    : ( L.encodeU32 (if rtNullable rt then gcRefCastNull else gcRefCast)
          ++ encHeapType (rtHeap rt)
          ++ tail_
      )
encInstrAppendB9 (I_BrOnCast l rt1 rt2) tail_ =
  0xFB
    : ( L.encodeU32 gcBrOnCast
          ++ [flags]
          ++ L.encodeU32 l
          ++ encHeapType (rtHeap rt1)
          ++ encHeapType (rtHeap rt2)
          ++ tail_
      )
  where
    flags =
      (if rtNullable rt1 then 0x01 else 0x00)
        + (if rtNullable rt2 then 0x02 else 0x00)
encInstrAppendB9 (I_I32Load align off) tail_ =
  0x28 : (encMemArg align off ++ tail_)
encInstrAppendB9 (I_I64Load align off) tail_ =
  0x29 : (encMemArg align off ++ tail_)
encInstrAppendB9 (I_I32Load8U align off) tail_ =
  0x2D : (encMemArg align off ++ tail_)
encInstrAppendB9 (I_I32Store align off) tail_ =
  0x36 : (encMemArg align off ++ tail_)
encInstrAppendB9 (I_I64Store align off) tail_ =
  0x37 : (encMemArg align off ++ tail_)
encInstrAppendB9 (I_I32Store8 align off) tail_ =
  0x3A : (encMemArg align off ++ tail_)
encInstrAppendB9 I_MemorySize tail_ = 0x3F : (0x00 : tail_)
encInstrAppendB9 I_MemoryGrow tail_ = 0x40 : (0x00 : tail_)
encInstrAppendB9 (I_Throw t) tail_ = 0x08 : (L.encodeU32 t ++ tail_)
encInstrAppendB9 I_ThrowRef tail_ = 0x0A : tail_
encInstrAppendB9 (I_TryTable bt clauses body) tail_ =
  0x1F : (encBlockType bt ++ encVecOf clauses encCatch ++ encodeBodyAppendB9 body (0x0B : tail_))
--
-- | Fused difference-list body encoder: every instruction's bytes in
-- order, then the given tail, allocating no per-instruction
-- intermediate list
-- (See Note [B9 fused difference-list emission in the WasmGC writer]).
encodeBodyAppendB9 :: [Instr] -> [Word8] -> [Word8]
encodeBodyAppendB9 [] tail_ = tail_
encodeBodyAppendB9 (instr : rest) tail_ =
  encInstrAppend instr (encodeBodyAppendB9 rest tail_)
--
-- | Checked buffered emission over the fused B9 driver: refuses
-- out-of-range integer literals exactly like 'writeWasmEither', then
-- encodes byte-identically to 'writeWasm'
-- (See Note [B9 fused difference-list emission in the WasmGC writer]).
-- Valid modules encode byte-identically to 'writeWasm'.
writeWasmCompactB9 :: WasmModule -> Either String ByteString
writeWasmCompactB9 mod_ = case checkEmitBounds mod_ of
  Left err -> Left err
  Right () -> Right (writeWasm mod_)

-- | A section is @id + u32 byte-length + payload@.
encSection :: Word8 -> [Word8] -> [Word8]
encSection sid payload = [sid] ++ L.encodeVec payload

-- | Element-count-prefixed vector: @u32 count ++ elements@.
encVecOf :: [a] -> (a -> [Word8]) -> [Word8]
encVecOf xs enc = L.encodeU32 (fromIntegral (length xs)) ++ concatMap enc xs

-- | Resolve every import to a type index, appending signatures missing
-- from the flattened type list as extra final function types.
assignImportTypes :: [SubType] -> [WasmImport] -> ([SubType], [Word32])
assignImportTypes flat imps = go [] imps
  where
    go acc [] = (acc, [])
    go acc (w : ws) =
      case findFuncType (wiType w) (flat ++ acc) (0 :: Int) of
        Just i ->
          let (acc', is) = go acc ws in (acc', fromIntegral i : is)
        Nothing ->
          let s = SubType True [] (CT_Func (wiType w))
              (acc', is) = go (acc ++ [s]) ws
           in (acc', fromIntegral (length flat + length acc) : is)
    findFuncType _ [] _ = Nothing
    findFuncType sig (s : ss) i = case stComp s of
      CT_Func sig'
        | sig' == sig -> Just i
        | otherwise -> findFuncType sig ss (i + 1)
      _ -> findFuncType sig ss (i + 1)

-- ---------------------------------------------------------------------------
-- Types
-- ---------------------------------------------------------------------------

-- | Encode one recursive group: a lone final subtype without supers is
-- emitted as the bare composite, otherwise @rec 0x4E + vec(subtype)@.
encGroup :: RecGroup -> [Word8]
encGroup (RecGroup [s])
  | stFinal s, null (stSupers s) = encComposite (stComp s)
encGroup (RecGroup ss) = [0x4E] ++ encVecOf ss encSubType

-- | Encode one subtype: bare composite when final with no supers,
-- otherwise @sub [final] + vec(u32 super) + composite@.
encSubType :: SubType -> [Word8]
encSubType s
  | stFinal s, null (stSupers s) = encComposite (stComp s)
  | otherwise =
      [if stFinal s then 0x4F else 0x50]
        ++ encVecOf (stSupers s) L.encodeU32
        ++ encComposite (stComp s)

-- | struct=0x5F + vec(field); array=0x5E + field; func=0x60 + vec +
-- vec.  A field is storage bytes followed by the mutability byte.
encComposite :: CompositeType -> [Word8]
encComposite (CT_Struct fs) = [0x5F] ++ encVecOf fs encField
encComposite (CT_Array f) = [0x5E] ++ encField f
encComposite (CT_Func ft) = encFuncType ft

-- | Function type: @0x60 + vec(params) + vec(results)@.
encFuncType :: FuncType -> [Word8]
encFuncType (FuncType ps rs) =
  [0x60] ++ encVecOf ps encValType ++ encVecOf rs encValType

-- | A field is storage bytes followed by @0x00@ (immutable) or @0x01@.
encField :: FieldType -> [Word8]
encField f = encStorage (ftStorage f) ++ [if ftMut f then 0x01 else 0x00]

-- | Storage: i32=0x7F i64=0x7E f64=0x7C packed-i8=0x78 packed-i16=0x77,
-- references as below.
encStorage :: StorageType -> [Word8]
encStorage (ST_Val v) = encValType v
encStorage ST_Pack8 = [0x78]
encStorage ST_Pack16 = [0x77]

-- ---------------------------------------------------------------------------
-- Values, heap types, block types
-- ---------------------------------------------------------------------------

-- | Value type: numeric single bytes, references as below.
encValType :: ValType -> [Word8]
encValType VT_I32 = [0x7F]
encValType VT_I64 = [0x7E]
encValType VT_F64 = [0x7C]
encValType (VT_Ref r) = encRefType r

-- | Reference type: nullable concrete @(0x63, s33)@, non-null concrete
-- @(0x64, s33)@, nullable abstract as a single byte, non-null abstract
-- @(0x64, byte)@.
encRefType :: RefType -> [Word8]
encRefType (RefType True (HT_Var t)) = [0x63] ++ L.encodeS33 (fromIntegral t)
encRefType (RefType False (HT_Var t)) = [0x64] ++ L.encodeS33 (fromIntegral t)
encRefType (RefType True h) = [absByte h]
encRefType (RefType False h) = [0x64, absByte h]

-- | Heap type immediate: concrete as s33, abstract as a single byte.
encHeapType :: HeapType -> [Word8]
encHeapType (HT_Var t) = L.encodeS33 (fromIntegral t)
encHeapType h = [absByte h]

-- | Abstract heap type single byte.
absByte :: HeapType -> Word8
absByte HT_Any = 0x6E
absByte HT_Eq = 0x6D
absByte HT_I31 = 0x6C
absByte HT_Struct = 0x6B
absByte HT_Array = 0x6A
absByte HT_Func = 0x70
absByte HT_NoFunc = 0x73
absByte HT_Extern = 0x6F
absByte HT_NoExtern = 0x72
absByte HT_Exn = 0x69
absByte (HT_Var _) = 0x6E -- unreachable: concrete handled by callers

-- | Block type: empty=0x40, value type as-is, type index as s33.
encBlockType :: BlockType -> [Word8]
encBlockType BT_Empty = [0x40]
encBlockType (BT_Val v) = encValType v
encBlockType (BT_Type i) = L.encodeS33 (fromIntegral i)

-- ---------------------------------------------------------------------------
-- Module sections
-- ---------------------------------------------------------------------------

-- | Function import: module name, field name, @0x00@, type index.
encImport :: WasmImport -> Word32 -> [Word8]
encImport w t =
  L.encodeName (wiModule w)
    ++ L.encodeName (wiName w)
    ++ [0x00]
    ++ L.encodeU32 t

-- | Global: valtype, mutability, init expression, @0x0B@.
encGlobal :: WasmGlobal -> [Word8]
encGlobal g =
  encValType (wgType g)
    ++ [if wgMut g then 0x01 else 0x00]
    ++ concatMap encInstr (wgInit g)
    ++ [0x0B]

-- | Export: name, kind (func=0x00, global=0x03), index.
encExport :: WasmExport -> [Word8]
encExport (ExpFunc n i) = L.encodeName n ++ [0x00] ++ L.encodeU32 i
encExport (ExpGlobal n i) = L.encodeName n ++ [0x03] ++ L.encodeU32 i
-- See Note [WASI linear-memory operators] in 'WasmGcAst': memory
-- exports (kind @0x02@) carry a memory index. WASI Preview 1 hosts
-- require the guest memory exported as @"memory"@.
encExport (ExpMem n i) = L.encodeName n ++ [0x02] ++ L.encodeU32 i

-- | One declarative segment per element: flags u32=3, elemkind 0x00,
-- vec of function indices.
encElem :: WasmElem -> [Word8]
encElem e = L.encodeU32 3 ++ [0x00] ++ encVecOf (weFuncIdxs e) L.encodeU32

-- | One memory definition: closed @0x01 initial maximum@ limits
-- (See Note [WASI linear-memory operators] in 'WasmGcAst').
encMem :: WasmMem -> [Word8]
encMem m = [0x01] ++ L.encodeU32 (memMinPages m) ++ L.encodeU32 (memMaxPages m)

-- | Code entry: @u32 size + locals vec(count, valtype) + body + 0x0B@.
-- The body goes through the linear buffered driver
-- (See Note [B3 buffered section emission and duplicate compaction]):
-- @encodeBodyAppend body [0x0B]@ is exactly @concatMap encInstr body
-- ++ [0x0B]@ by induction, so emission is byte-identical.
encCode :: WasmFunc -> [Word8]
encCode f =
  L.encodeVec
    ( encVecOf (compressLocals (wfLocals f)) encLocal
        ++ encodeBodyAppend (wfBody f) [0x0B]
    )
  where
    encLocal (n, t) = L.encodeU32 n ++ encValType t

-- | Compress consecutive equal locals into @(count, valtype)@ runs.
compressLocals :: [ValType] -> [(Word32, ValType)]
compressLocals [] = []
compressLocals (v : vs) = go v 1 vs
  where
    go cur n [] = [(n, cur)]
    go cur n (x : xs)
      | x == cur = go cur (n + 1) xs
      | otherwise = (n, cur) : go x 1 xs

-- | Custom @name@ section with the function-names subsection (id 1),
-- or 'Nothing' when no defined function carries a name.  Indices are
-- absolute function indices (imports first).
encNameSection :: WasmModule -> Int -> Maybe [Word8]
encNameSection mod_ nImp
  | null entries = Nothing
  | otherwise =
      Just
        ( L.encodeName "name"
            ++ [0x01]
            ++ L.encodeVec (encVecOf entries encEntry)
        )
  where
    entries =
      sortNameEntries
        [ (fromIntegral (nImp + i), nm)
        | (i, f) <- zip [0 ..] (wmFuncs mod_),
          let nm = wfName f,
          not (null nm)
        ]
    encEntry (idx, nm) = L.encodeU32 idx ++ L.encodeName nm

-- ---------------------------------------------------------------------------
-- Instructions
-- ---------------------------------------------------------------------------

-- | Encode one instruction using the canonical opcode table from the
-- module header.  Every 'Instr' constructor is covered, so this is a
-- total function.
encInstr :: Instr -> [Word8]
encInstr I_Unreachable = [0x00]
encInstr I_Nop = [0x01]
encInstr I_Drop = [0x1A]
encInstr I_Select = [0x1B]
encInstr (I_I32Const v) = [0x41] ++ L.encodeS32 (fromInteger v)
encInstr (I_I64Const v) = [0x42] ++ L.encodeS64 (fromInteger v)
encInstr (I_F64Const d) = [0x44] ++ L.encodeF64 d
encInstr (I_LocalGet i) = [0x20] ++ L.encodeU32 i
encInstr (I_LocalSet i) = [0x21] ++ L.encodeU32 i
encInstr (I_LocalTee i) = [0x22] ++ L.encodeU32 i
encInstr (I_GlobalGet i) = [0x23] ++ L.encodeU32 i
encInstr (I_GlobalSet i) = [0x24] ++ L.encodeU32 i
encInstr (I_Block bt body) =
  [0x02] ++ encBlockType bt ++ concatMap encInstr body ++ [0x0B]
encInstr (I_Loop bt body) =
  [0x03] ++ encBlockType bt ++ concatMap encInstr body ++ [0x0B]
encInstr (I_If bt th el) =
  [0x04]
    ++ encBlockType bt
    ++ concatMap encInstr th
    ++ [0x05]
    ++ concatMap encInstr el
    ++ [0x0B]
encInstr (I_Br d) = [0x0C] ++ L.encodeU32 d
encInstr (I_BrIf d) = [0x0D] ++ L.encodeU32 d
encInstr (I_BrTable ls def) =
  [0x0E] ++ encVecOf ls L.encodeU32 ++ L.encodeU32 def
encInstr I_Return = [0x0F]
encInstr (I_Call f) = [0x10] ++ L.encodeU32 f
encInstr (I_CallRef t) = [0x14] ++ L.encodeU32 t
encInstr (I_ReturnCall f) = [0x12] ++ L.encodeU32 f
encInstr (I_ReturnCallRef t) = [0x15] ++ L.encodeU32 t
encInstr I_I32Clz = [0x67]
encInstr I_I32Ctz = [0x68]
encInstr I_I32Popcnt = [0x69]
encInstr I_I32Add = [0x6A]
encInstr I_I32Sub = [0x6B]
encInstr I_I32Mul = [0x6C]
encInstr I_I32DivS = [0x6D]
encInstr I_I32DivU = [0x6E]
encInstr I_I32RemS = [0x6F]
encInstr I_I32RemU = [0x70]
encInstr I_I32And = [0x71]
encInstr I_I32Or = [0x72]
encInstr I_I32Xor = [0x73]
encInstr I_I32Shl = [0x74]
encInstr I_I32ShrS = [0x75]
encInstr I_I32ShrU = [0x76]
encInstr I_I32Rotl = [0x77]
encInstr I_I32Rotr = [0x78]
encInstr I_I32Eqz = [0x45]
encInstr I_I32Eq = [0x46]
encInstr I_I32Ne = [0x47]
encInstr I_I32LtS = [0x48]
encInstr I_I32LtU = [0x49]
encInstr I_I32GtS = [0x4A]
encInstr I_I32GtU = [0x4B]
encInstr I_I32LeS = [0x4C]
encInstr I_I32LeU = [0x4D]
encInstr I_I32GeS = [0x4E]
encInstr I_I32GeU = [0x4F]
encInstr I_I64Clz = [0x79]
encInstr I_I64Ctz = [0x7A]
encInstr I_I64Popcnt = [0x7B]
encInstr I_I64Add = [0x7C]
encInstr I_I64Sub = [0x7D]
encInstr I_I64Mul = [0x7E]
encInstr I_I64DivS = [0x7F]
encInstr I_I64DivU = [0x80]
encInstr I_I64RemS = [0x81]
encInstr I_I64RemU = [0x82]
encInstr I_I64And = [0x83]
encInstr I_I64Or = [0x84]
encInstr I_I64Xor = [0x85]
encInstr I_I64Shl = [0x86]
encInstr I_I64ShrS = [0x87]
encInstr I_I64ShrU = [0x88]
encInstr I_I64Eqz = [0x50]
encInstr I_I64Eq = [0x51]
encInstr I_I64Ne = [0x52]
encInstr I_I64LtS = [0x53]
encInstr I_I64LtU = [0x54]
encInstr I_I64GtS = [0x55]
encInstr I_I64GtU = [0x56]
encInstr I_I64LeS = [0x57]
encInstr I_I64LeU = [0x58]
encInstr I_I64GeS = [0x59]
encInstr I_I64GeU = [0x5A]
encInstr I_I64ExtendI32S = [0xAC]
encInstr I_I64ExtendI32U = [0xAD]
encInstr I_I32WrapI64 = [0xA7]
encInstr I_F64Add = [0xA0]
encInstr I_F64Sub = [0xA1]
encInstr I_F64Mul = [0xA2]
encInstr I_F64Div = [0xA3]
encInstr I_F64Sqrt = [0x9F]
encInstr I_F64Eq = [0x61]
encInstr I_F64Ne = [0x62]
encInstr I_F64Lt = [0x63]
encInstr I_F64Gt = [0x64]
encInstr I_F64Le = [0x65]
encInstr I_F64Ge = [0x66]
encInstr I_F64ConvertSI64 = [0xB9]
encInstr I_F64ConvertUI64 = [0xBA]
encInstr I_F64Neg = [0x9A]
encInstr I_F64Abs = [0x99]
encInstr I_F64Ceil = [0x9B]
encInstr I_F64Floor = [0x9C]
encInstr I_F64Trunc = [0x9D]
encInstr I_F64Nearest = [0x9E]
encInstr I_I64TruncSF64 = [0xB0]
encInstr I_I64TruncUF64 = [0xB1]
encInstr I_I64ReinterpretF64 = [0xBD]
encInstr I_F64ReinterpretI64 = [0xBF]
encInstr (I_RefNull h) = [0xD0] ++ encHeapType h
encInstr (I_RefFunc f) = [0xD2] ++ L.encodeU32 f
encInstr I_RefIsNull = [0xD1]
encInstr I_RefI31 = [0xFB] ++ L.encodeU32 gcRefI31
encInstr I_I31GetS = [0xFB] ++ L.encodeU32 gcI31GetS
encInstr I_I31GetU = [0xFB] ++ L.encodeU32 gcI31GetU
encInstr (I_StructNew t) = [0xFB] ++ L.encodeU32 gcStructNew ++ L.encodeU32 t
encInstr (I_StructNewDefault t) =
  [0xFB] ++ L.encodeU32 gcStructNewDefault ++ L.encodeU32 t
encInstr (I_StructGet t f) =
  [0xFB] ++ L.encodeU32 gcStructGet ++ L.encodeU32 t ++ L.encodeU32 f
encInstr (I_StructGetS t f) =
  [0xFB] ++ L.encodeU32 gcStructGetS ++ L.encodeU32 t ++ L.encodeU32 f
encInstr (I_StructGetU t f) =
  [0xFB] ++ L.encodeU32 gcStructGetU ++ L.encodeU32 t ++ L.encodeU32 f
encInstr (I_StructSet t f) =
  [0xFB] ++ L.encodeU32 gcStructSet ++ L.encodeU32 t ++ L.encodeU32 f
encInstr (I_ArrayNew t) = [0xFB] ++ L.encodeU32 gcArrayNew ++ L.encodeU32 t
encInstr (I_ArrayNewDefault t) =
  [0xFB] ++ L.encodeU32 gcArrayNewDefault ++ L.encodeU32 t
encInstr (I_ArrayGet t) = [0xFB] ++ L.encodeU32 gcArrayGet ++ L.encodeU32 t
encInstr (I_ArrayGetS t) = [0xFB] ++ L.encodeU32 gcArrayGetS ++ L.encodeU32 t
encInstr (I_ArrayGetU t) = [0xFB] ++ L.encodeU32 gcArrayGetU ++ L.encodeU32 t
encInstr (I_ArraySet t) = [0xFB] ++ L.encodeU32 gcArraySet ++ L.encodeU32 t
encInstr I_ArrayLen = [0xFB] ++ L.encodeU32 gcArrayLen
encInstr I_AnyConvertExtern = [0xFB] ++ L.encodeU32 gcAnyConvertExtern
encInstr I_ExternConvertAny = [0xFB] ++ L.encodeU32 gcExternConvertAny
encInstr (I_RefTest rt) =
  [0xFB]
    ++ L.encodeU32 (if rtNullable rt then gcRefTestNull else gcRefTest)
    ++ encHeapType (rtHeap rt)
encInstr (I_RefCast rt) =
  [0xFB]
    ++ L.encodeU32 (if rtNullable rt then gcRefCastNull else gcRefCast)
    ++ encHeapType (rtHeap rt)
encInstr (I_BrOnCast l rt1 rt2) =
  [0xFB]
    ++ L.encodeU32 gcBrOnCast
    ++ [flags]
    ++ L.encodeU32 l
    ++ encHeapType (rtHeap rt1)
    ++ encHeapType (rtHeap rt2)
  where
    flags =
      (if rtNullable rt1 then 0x01 else 0x00)
        + (if rtNullable rt2 then 0x02 else 0x00)
-- See Note [WASI linear-memory operators] in 'WasmGcAst': MVP
-- single-memory load/store plus size/grow. Each memory access
-- carries @align@ then @offset@ as u32 LEB immediates.
encInstr (I_I32Load align off) = [0x28] ++ encMemArg align off
encInstr (I_I64Load align off) = [0x29] ++ encMemArg align off
encInstr (I_I32Load8U align off) = [0x2D] ++ encMemArg align off
encInstr (I_I32Store align off) = [0x36] ++ encMemArg align off
encInstr (I_I64Store align off) = [0x37] ++ encMemArg align off
encInstr (I_I32Store8 align off) = [0x3A] ++ encMemArg align off
encInstr I_MemorySize = [0x3F, 0x00]
encInstr I_MemoryGrow = [0x40, 0x00]
encInstr (I_Throw t) = [0x08] ++ L.encodeU32 t
encInstr I_ThrowRef = [0x0A]
encInstr (I_TryTable bt clauses body) =
  [0x1F] ++ encBlockType bt ++ encVecOf clauses encCatch ++ concatMap encInstr body ++ [0x0B]

-- | One @try_table@ catch clause (See Note [WasmGC exceptions and
-- tags]): opcode byte plus tag\/label immediates as u32 LEB.
encCatch :: CatchClause -> [Word8]
encCatch (CatchTag t lab) = [0x00] ++ L.encodeU32 t ++ L.encodeU32 lab
encCatch (CatchAll lab) = [0x02] ++ L.encodeU32 lab
encCatch (CatchTagRef t lab) = [0x01] ++ L.encodeU32 t ++ L.encodeU32 lab
encCatch (CatchAllRef lab) = [0x03] ++ L.encodeU32 lab

-- | One exception tag: kind @0x00@ plus type index
-- (See Note [WasmGC exceptions and tags]).
encTag :: WasmTag -> [Word8]
encTag tg = [0x00] ++ L.encodeU32 (wtTypeIdx tg)

-- | One MVP @memarg@: @align@ then @offset@, both u32 LEB.
encMemArg :: Word32 -> Word32 -> [Word8]
encMemArg align off = L.encodeU32 align ++ L.encodeU32 off

-- Note [B3 WasmGC Emit Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The reference section framers above splice one fresh list per
-- element with '(++)' ('encVecOf' is @u32 count ++ concatMap@,
-- 'encSection' prefixes @[sid]@, and 'writeWasm' concatenates every
-- section payload left-nestedly): framing @N@ immediates re-walks
-- the accumulated prefix @N@ times. The B3 'put*B3' builders below
-- render the same canonical opcode table directly into a
-- 'BB.Builder' in one fused linear pass -- each immediate, body,
-- and section is emitted once with no intermediate list and no
-- re-walk. Every builder is byte-identical to its reference
-- encoder ('writeWasmBuilderB3' agrees with 'writeWasm' on all
-- valid modules and refuses out-of-range consts exactly like
-- 'writeWasmEither'): immediates reuse the B3 LEB128 builders
-- (See Note [B3 WasmGC Emit Perf] in 'WasmGcLeb128'), section
-- order reuses 'planSections', and failure prefixes are untouched.

-- | Element-count-prefixed vector into a builder: @u32 count@
-- then each element, in one fused pass, byte-identical to
-- 'encVecOf' (See Note [B3 WasmGC Emit Perf]).
putVecOfB3 :: (a -> BB.Builder) -> [a] -> BB.Builder
putVecOfB3 enc xs = L.putU32B3 (fromIntegral (length xs)) <> foldMap enc xs

-- | Value type into a builder, byte-identical to 'encValType'
-- (See Note [B3 WasmGC Emit Perf]).
putValTypeB3 :: ValType -> BB.Builder
putValTypeB3 VT_I32 = BB.word8 0x7F
putValTypeB3 VT_I64 = BB.word8 0x7E
putValTypeB3 VT_F64 = BB.word8 0x7C
putValTypeB3 (VT_Ref r) = putRefTypeB3 r

-- | Heap type immediate into a builder, byte-identical to
-- 'encHeapType' (See Note [B3 WasmGC Emit Perf]).
putHeapTypeB3 :: HeapType -> BB.Builder
putHeapTypeB3 (HT_Var t) = L.putS33B3 (fromIntegral t)
putHeapTypeB3 h = BB.word8 (absByte h)

-- | Reference type into a builder, byte-identical to 'encRefType'
-- (See Note [B3 WasmGC Emit Perf]).
putRefTypeB3 :: RefType -> BB.Builder
putRefTypeB3 (RefType True (HT_Var t)) =
  BB.word8 0x63 <> L.putS33B3 (fromIntegral t)
putRefTypeB3 (RefType False (HT_Var t)) =
  BB.word8 0x64 <> L.putS33B3 (fromIntegral t)
putRefTypeB3 (RefType True h) = BB.word8 (absByte h)
putRefTypeB3 (RefType False h) = BB.word8 0x64 <> BB.word8 (absByte h)

-- | Block type into a builder, byte-identical to 'encBlockType'
-- (See Note [B3 WasmGC Emit Perf]).
putBlockTypeB3 :: BlockType -> BB.Builder
putBlockTypeB3 BT_Empty = BB.word8 0x40
putBlockTypeB3 (BT_Val v) = putValTypeB3 v
putBlockTypeB3 (BT_Type i) = L.putS33B3 (fromIntegral i)

-- | Function type into a builder, byte-identical to 'encFuncType'
-- (See Note [B3 WasmGC Emit Perf]).
putFuncTypeB3 :: FuncType -> BB.Builder
putFuncTypeB3 (FuncType ps rs) =
  BB.word8 0x60 <> putVecOfB3 putValTypeB3 ps <> putVecOfB3 putValTypeB3 rs

-- | Field into a builder, byte-identical to 'encField'
-- (See Note [B3 WasmGC Emit Perf]).
putFieldB3 :: FieldType -> BB.Builder
putFieldB3 f = putStorageB3 (ftStorage f) <> BB.word8 (if ftMut f then 0x01 else 0x00)

-- | Storage type into a builder, byte-identical to 'encStorage'
-- (See Note [B3 WasmGC Emit Perf]).
putStorageB3 :: StorageType -> BB.Builder
putStorageB3 (ST_Val v) = putValTypeB3 v
putStorageB3 ST_Pack8 = BB.word8 0x78
putStorageB3 ST_Pack16 = BB.word8 0x77

-- | Composite type into a builder, byte-identical to
-- 'encComposite' (See Note [B3 WasmGC Emit Perf]).
putCompositeB3 :: CompositeType -> BB.Builder
putCompositeB3 (CT_Struct fs) = BB.word8 0x5F <> putVecOfB3 putFieldB3 fs
putCompositeB3 (CT_Array f) = BB.word8 0x5E <> putFieldB3 f
putCompositeB3 (CT_Func ft) = putFuncTypeB3 ft

-- | Subtype into a builder, byte-identical to 'encSubType'
-- (See Note [B3 WasmGC Emit Perf]).
putSubTypeB3 :: SubType -> BB.Builder
putSubTypeB3 s
  | stFinal s, null (stSupers s) = putCompositeB3 (stComp s)
  | otherwise =
      BB.word8 (if stFinal s then 0x4F else 0x50)
        <> putVecOfB3 L.putU32B3 (stSupers s)
        <> putCompositeB3 (stComp s)

-- | Recursive group into a builder, byte-identical to 'encGroup'
-- (See Note [B3 WasmGC Emit Perf]).
putGroupB3 :: RecGroup -> BB.Builder
putGroupB3 (RecGroup [s])
  | stFinal s, null (stSupers s) = putCompositeB3 (stComp s)
putGroupB3 (RecGroup ss) = BB.word8 0x4E <> putVecOfB3 putSubTypeB3 ss

-- | One MVP @memarg@ into a builder, byte-identical to
-- 'encMemArg' (See Note [B3 WasmGC Emit Perf]).
putMemArgB3 :: Word32 -> Word32 -> BB.Builder
putMemArgB3 align off = L.putU32B3 align <> L.putU32B3 off

-- | One instruction into a builder using the same canonical opcode
-- table as 'encInstr', in one fused pass with no intermediate
-- list (See Note [B3 WasmGC Emit Perf]).
putInstrB3 :: Instr -> BB.Builder
putInstrB3 I_Unreachable = BB.word8 0x00
putInstrB3 I_Nop = BB.word8 0x01
putInstrB3 I_Drop = BB.word8 0x1A
putInstrB3 I_Select = BB.word8 0x1B
putInstrB3 (I_I32Const v) = BB.word8 0x41 <> L.putS32B3 (fromInteger v)
putInstrB3 (I_I64Const v) = BB.word8 0x42 <> L.putS64B3 (fromInteger v)
putInstrB3 (I_F64Const d) =
  BB.word8 0x44 <> BB.byteString (B.pack (L.encodeF64 d))
putInstrB3 (I_LocalGet i) = BB.word8 0x20 <> L.putU32B3 i
putInstrB3 (I_LocalSet i) = BB.word8 0x21 <> L.putU32B3 i
putInstrB3 (I_LocalTee i) = BB.word8 0x22 <> L.putU32B3 i
putInstrB3 (I_GlobalGet i) = BB.word8 0x23 <> L.putU32B3 i
putInstrB3 (I_GlobalSet i) = BB.word8 0x24 <> L.putU32B3 i
putInstrB3 (I_Block bt body) =
  BB.word8 0x02 <> putBlockTypeB3 bt <> putBodyB3 body <> BB.word8 0x0B
putInstrB3 (I_Loop bt body) =
  BB.word8 0x03 <> putBlockTypeB3 bt <> putBodyB3 body <> BB.word8 0x0B
putInstrB3 (I_If bt th el) =
  BB.word8 0x04 <> putBlockTypeB3 bt <> putBodyB3 th
    <> BB.word8 0x05 <> putBodyB3 el <> BB.word8 0x0B
putInstrB3 (I_Br d) = BB.word8 0x0C <> L.putU32B3 d
putInstrB3 (I_BrIf d) = BB.word8 0x0D <> L.putU32B3 d
putInstrB3 (I_BrTable ls def) =
  BB.word8 0x0E <> putVecOfB3 L.putU32B3 ls <> L.putU32B3 def
putInstrB3 I_Return = BB.word8 0x0F
putInstrB3 (I_Call f) = BB.word8 0x10 <> L.putU32B3 f
putInstrB3 (I_CallRef t) = BB.word8 0x14 <> L.putU32B3 t
putInstrB3 (I_ReturnCall f) = BB.word8 0x12 <> L.putU32B3 f
putInstrB3 (I_ReturnCallRef t) = BB.word8 0x15 <> L.putU32B3 t
putInstrB3 I_I32Clz = BB.word8 0x67
putInstrB3 I_I32Ctz = BB.word8 0x68
putInstrB3 I_I32Popcnt = BB.word8 0x69
putInstrB3 I_I32Add = BB.word8 0x6A
putInstrB3 I_I32Sub = BB.word8 0x6B
putInstrB3 I_I32Mul = BB.word8 0x6C
putInstrB3 I_I32DivS = BB.word8 0x6D
putInstrB3 I_I32DivU = BB.word8 0x6E
putInstrB3 I_I32RemS = BB.word8 0x6F
putInstrB3 I_I32RemU = BB.word8 0x70
putInstrB3 I_I32And = BB.word8 0x71
putInstrB3 I_I32Or = BB.word8 0x72
putInstrB3 I_I32Xor = BB.word8 0x73
putInstrB3 I_I32Shl = BB.word8 0x74
putInstrB3 I_I32ShrS = BB.word8 0x75
putInstrB3 I_I32ShrU = BB.word8 0x76
putInstrB3 I_I32Rotl = BB.word8 0x77
putInstrB3 I_I32Rotr = BB.word8 0x78
putInstrB3 I_I32Eqz = BB.word8 0x45
putInstrB3 I_I32Eq = BB.word8 0x46
putInstrB3 I_I32Ne = BB.word8 0x47
putInstrB3 I_I32LtS = BB.word8 0x48
putInstrB3 I_I32LtU = BB.word8 0x49
putInstrB3 I_I32GtS = BB.word8 0x4A
putInstrB3 I_I32GtU = BB.word8 0x4B
putInstrB3 I_I32LeS = BB.word8 0x4C
putInstrB3 I_I32LeU = BB.word8 0x4D
putInstrB3 I_I32GeS = BB.word8 0x4E
putInstrB3 I_I32GeU = BB.word8 0x4F
putInstrB3 I_I64Clz = BB.word8 0x79
putInstrB3 I_I64Ctz = BB.word8 0x7A
putInstrB3 I_I64Popcnt = BB.word8 0x7B
putInstrB3 I_I64Add = BB.word8 0x7C
putInstrB3 I_I64Sub = BB.word8 0x7D
putInstrB3 I_I64Mul = BB.word8 0x7E
putInstrB3 I_I64DivS = BB.word8 0x7F
putInstrB3 I_I64DivU = BB.word8 0x80
putInstrB3 I_I64RemS = BB.word8 0x81
putInstrB3 I_I64RemU = BB.word8 0x82
putInstrB3 I_I64And = BB.word8 0x83
putInstrB3 I_I64Or = BB.word8 0x84
putInstrB3 I_I64Xor = BB.word8 0x85
putInstrB3 I_I64Shl = BB.word8 0x86
putInstrB3 I_I64ShrS = BB.word8 0x87
putInstrB3 I_I64ShrU = BB.word8 0x88
putInstrB3 I_I64Eqz = BB.word8 0x50
putInstrB3 I_I64Eq = BB.word8 0x51
putInstrB3 I_I64Ne = BB.word8 0x52
putInstrB3 I_I64LtS = BB.word8 0x53
putInstrB3 I_I64LtU = BB.word8 0x54
putInstrB3 I_I64GtS = BB.word8 0x55
putInstrB3 I_I64GtU = BB.word8 0x56
putInstrB3 I_I64LeS = BB.word8 0x57
putInstrB3 I_I64LeU = BB.word8 0x58
putInstrB3 I_I64GeS = BB.word8 0x59
putInstrB3 I_I64GeU = BB.word8 0x5A
putInstrB3 I_I64ExtendI32S = BB.word8 0xAC
putInstrB3 I_I64ExtendI32U = BB.word8 0xAD
putInstrB3 I_I32WrapI64 = BB.word8 0xA7
putInstrB3 I_F64Add = BB.word8 0xA0
putInstrB3 I_F64Sub = BB.word8 0xA1
putInstrB3 I_F64Mul = BB.word8 0xA2
putInstrB3 I_F64Div = BB.word8 0xA3
putInstrB3 I_F64Sqrt = BB.word8 0x9F
putInstrB3 I_F64Eq = BB.word8 0x61
putInstrB3 I_F64Ne = BB.word8 0x62
putInstrB3 I_F64Lt = BB.word8 0x63
putInstrB3 I_F64Gt = BB.word8 0x64
putInstrB3 I_F64Le = BB.word8 0x65
putInstrB3 I_F64Ge = BB.word8 0x66
putInstrB3 I_F64ConvertSI64 = BB.word8 0xB9
putInstrB3 I_F64ConvertUI64 = BB.word8 0xBA
putInstrB3 I_F64Neg = BB.word8 0x9A
putInstrB3 I_F64Abs = BB.word8 0x99
putInstrB3 I_F64Ceil = BB.word8 0x9B
putInstrB3 I_F64Floor = BB.word8 0x9C
putInstrB3 I_F64Trunc = BB.word8 0x9D
putInstrB3 I_F64Nearest = BB.word8 0x9E
putInstrB3 I_I64TruncSF64 = BB.word8 0xB0
putInstrB3 I_I64TruncUF64 = BB.word8 0xB1
putInstrB3 I_I64ReinterpretF64 = BB.word8 0xBD
putInstrB3 I_F64ReinterpretI64 = BB.word8 0xBF
putInstrB3 (I_RefNull h) = BB.word8 0xD0 <> putHeapTypeB3 h
putInstrB3 (I_RefFunc f) = BB.word8 0xD2 <> L.putU32B3 f
putInstrB3 I_RefIsNull = BB.word8 0xD1
putInstrB3 I_RefI31 = BB.word8 0xFB <> L.putU32B3 gcRefI31
putInstrB3 I_I31GetS = BB.word8 0xFB <> L.putU32B3 gcI31GetS
putInstrB3 I_I31GetU = BB.word8 0xFB <> L.putU32B3 gcI31GetU
putInstrB3 (I_StructNew t) =
  BB.word8 0xFB <> L.putU32B3 gcStructNew <> L.putU32B3 t
putInstrB3 (I_StructNewDefault t) =
  BB.word8 0xFB <> L.putU32B3 gcStructNewDefault <> L.putU32B3 t
putInstrB3 (I_StructGet t f) =
  BB.word8 0xFB <> L.putU32B3 gcStructGet <> L.putU32B3 t <> L.putU32B3 f
putInstrB3 (I_StructGetS t f) =
  BB.word8 0xFB <> L.putU32B3 gcStructGetS <> L.putU32B3 t <> L.putU32B3 f
putInstrB3 (I_StructGetU t f) =
  BB.word8 0xFB <> L.putU32B3 gcStructGetU <> L.putU32B3 t <> L.putU32B3 f
putInstrB3 (I_StructSet t f) =
  BB.word8 0xFB <> L.putU32B3 gcStructSet <> L.putU32B3 t <> L.putU32B3 f
putInstrB3 (I_ArrayNew t) =
  BB.word8 0xFB <> L.putU32B3 gcArrayNew <> L.putU32B3 t
putInstrB3 (I_ArrayNewDefault t) =
  BB.word8 0xFB <> L.putU32B3 gcArrayNewDefault <> L.putU32B3 t
putInstrB3 (I_ArrayGet t) =
  BB.word8 0xFB <> L.putU32B3 gcArrayGet <> L.putU32B3 t
putInstrB3 (I_ArrayGetS t) =
  BB.word8 0xFB <> L.putU32B3 gcArrayGetS <> L.putU32B3 t
putInstrB3 (I_ArrayGetU t) =
  BB.word8 0xFB <> L.putU32B3 gcArrayGetU <> L.putU32B3 t
putInstrB3 (I_ArraySet t) =
  BB.word8 0xFB <> L.putU32B3 gcArraySet <> L.putU32B3 t
putInstrB3 I_ArrayLen = BB.word8 0xFB <> L.putU32B3 gcArrayLen
putInstrB3 I_AnyConvertExtern =
  BB.word8 0xFB <> L.putU32B3 gcAnyConvertExtern
putInstrB3 I_ExternConvertAny =
  BB.word8 0xFB <> L.putU32B3 gcExternConvertAny
putInstrB3 (I_RefTest rt) =
  BB.word8 0xFB
    <> L.putU32B3 (if rtNullable rt then gcRefTestNull else gcRefTest)
    <> putHeapTypeB3 (rtHeap rt)
putInstrB3 (I_RefCast rt) =
  BB.word8 0xFB
    <> L.putU32B3 (if rtNullable rt then gcRefCastNull else gcRefCast)
    <> putHeapTypeB3 (rtHeap rt)
putInstrB3 (I_BrOnCast l rt1 rt2) =
  BB.word8 0xFB
    <> L.putU32B3 gcBrOnCast
    <> BB.word8 flags
    <> L.putU32B3 l
    <> putHeapTypeB3 (rtHeap rt1)
    <> putHeapTypeB3 (rtHeap rt2)
  where
    flags =
      (if rtNullable rt1 then 0x01 else 0x00)
        + (if rtNullable rt2 then 0x02 else 0x00)
putInstrB3 (I_I32Load align off) = BB.word8 0x28 <> putMemArgB3 align off
putInstrB3 (I_I64Load align off) = BB.word8 0x29 <> putMemArgB3 align off
putInstrB3 (I_I32Load8U align off) = BB.word8 0x2D <> putMemArgB3 align off
putInstrB3 (I_I32Store align off) = BB.word8 0x36 <> putMemArgB3 align off
putInstrB3 (I_I64Store align off) = BB.word8 0x37 <> putMemArgB3 align off
putInstrB3 (I_I32Store8 align off) = BB.word8 0x3A <> putMemArgB3 align off
putInstrB3 I_MemorySize = BB.word8 0x3F <> BB.word8 0x00
putInstrB3 I_MemoryGrow = BB.word8 0x40 <> BB.word8 0x00
putInstrB3 (I_Throw t) = BB.word8 0x08 <> L.putU32B3 t
putInstrB3 I_ThrowRef = BB.word8 0x0A
putInstrB3 (I_TryTable bt clauses body) =
  BB.word8 0x1F <> putBlockTypeB3 bt <> putVecOfB3 putCatchB3 clauses
    <> putBodyB3 body <> BB.word8 0x0B

-- | One @try_table@ catch clause into a builder, byte-identical to
-- 'encCatch' (See Note [WasmGC exceptions and tags]).
putCatchB3 :: CatchClause -> BB.Builder
putCatchB3 (CatchTag t lab) = BB.word8 0x00 <> L.putU32B3 t <> L.putU32B3 lab
putCatchB3 (CatchAll lab) = BB.word8 0x02 <> L.putU32B3 lab
putCatchB3 (CatchTagRef t lab) = BB.word8 0x01 <> L.putU32B3 t <> L.putU32B3 lab
putCatchB3 (CatchAllRef lab) = BB.word8 0x03 <> L.putU32B3 lab

-- | One instruction forest into a builder, in one fused linear pass
-- (See Note [B3 WasmGC Emit Perf]).
putBodyB3 :: [Instr] -> BB.Builder
putBodyB3 = foldMap putInstrB3

-- | Code entry into a builder: @u32 size + locals vec + body +
-- @end@, byte-identical to 'encCode'
-- (See Note [B3 WasmGC Emit Perf]).
putCodeB3 :: WasmFunc -> BB.Builder
putCodeB3 f = L.putVecB3 (BL.unpack bodyBytes) where
  bodyBytes = BB.toLazyByteString bodyBuilder
  bodyBuilder =
    putVecOfB3 putLocalB3 (compressLocals (wfLocals f))
      <> putBodyB3 (wfBody f)
      <> BB.word8 0x0B
  putLocalB3 (n, t) = L.putU32B3 n <> putValTypeB3 t

-- | Checked Builder emission: refuses out-of-range integer literals
-- exactly like 'writeWasmEither', then encodes byte-identically to
-- 'writeWasm' through the fused Builder driver
-- (See Note [B3 WasmGC Emit Perf]).
writeWasmBuilderB3 :: WasmModule -> Either String ByteString
writeWasmBuilderB3 mod_ = case checkEmitBounds mod_ of
  Left err -> Left err
  Right () -> Right (B.concat (BL.toChunks (BB.toLazyByteString out)))
  where
    flat = flattenTypes (wmTypes mod_)
    (extraTypes, importIdxs) = assignImportTypes flat (wmImports mod_)
    groups = wmTypes mod_ ++ map (RecGroup . (: [])) extraTypes
    nImp = length (wmImports mod_)
    rawSecs :: [(Word8, BB.Builder, Bool)]
    rawSecs =
      [ (secType, putVecOfB3 putGroupB3 groups, not (null groups))
      , ( secImport
        , putVecOfB3 (\(w, t) -> putImportB3 w t)
            (zip (wmImports mod_) importIdxs)
        , not (null (wmImports mod_))
        )
      , ( secFunction
        , putVecOfB3 L.putU32B3 (map wfTypeIdx (wmFuncs mod_))
        , not (null (wmFuncs mod_))
        )
      , ( secMemory
        , putVecOfB3 putMemB3 (wmMems mod_)
        , not (null (wmMems mod_))
        )
      , ( secTag
        , putVecOfB3 putTagB3 (wmTags mod_)
        , not (null (wmTags mod_))
        )
      , ( secGlobal
        , putVecOfB3 putGlobalB3 (wmGlobals mod_)
        , not (null (wmGlobals mod_))
        )
      , ( secExport
        , putVecOfB3 putExportB3 (wmExports mod_)
        , not (null (wmExports mod_))
        )
      , ( secStart
        , maybe mempty L.putU32B3 (wmStart mod_)
        , case wmStart mod_ of
            Just _ -> True
            Nothing -> False
        )
      , ( secElem
        , putVecOfB3 putElemB3 (wmElems mod_)
        , not (null (wmElems mod_))
        )
      , ( secCode
        , putVecOfB3 putCodeB3 (wmFuncs mod_)
        , not (null (wmFuncs mod_))
        )
      ]
    -- See Note [B3 canonical section framing]: drop empties, then
    -- stable-sort numbered sections ascending with the custom
    -- section trailing last, exactly like 'planSections'.
    canonSecs =
      sortBy
        (comparing (\(sid, _) -> (sid == 0, secRank sid)))
        [(sid, pay) | (sid, pay, keep) <- rawSecs, keep]
    nameSec = case encNameSection mod_ nImp of
      Nothing -> []
      Just payload -> [(0x00, BB.byteString (B.pack payload))]
    out =
      BB.byteString (B.pack wasmMagic)
        <> BB.byteString (B.pack wasmVersion)
        <> foldMap putSection (canonSecs ++ nameSec)
    putSection (sid, pay) =
      let bs = B.concat (BL.toChunks (BB.toLazyByteString pay))
      in BB.word8 sid <> L.putVecB3 (B.unpack bs)

-- | Function import into a builder, byte-identical to 'encImport'
-- (See Note [B3 WasmGC Emit Perf]).
putImportB3 :: WasmImport -> Word32 -> BB.Builder
putImportB3 w t =
  L.putNameB3 (wiModule w)
    <> L.putNameB3 (wiName w)
    <> BB.word8 0x00
    <> L.putU32B3 t

-- | Global into a builder, byte-identical to 'encGlobal'
-- (See Note [B3 WasmGC Emit Perf]).
putGlobalB3 :: WasmGlobal -> BB.Builder
putGlobalB3 g =
  putValTypeB3 (wgType g)
    <> BB.word8 (if wgMut g then 0x01 else 0x00)
    <> putBodyB3 (wgInit g)
    <> BB.word8 0x0B

-- | Export into a builder, byte-identical to 'encExport'
-- (See Note [B3 WasmGC Emit Perf]).
putExportB3 :: WasmExport -> BB.Builder
putExportB3 (ExpFunc n i) = L.putNameB3 n <> BB.word8 0x00 <> L.putU32B3 i
putExportB3 (ExpGlobal n i) = L.putNameB3 n <> BB.word8 0x03 <> L.putU32B3 i
putExportB3 (ExpMem n i) = L.putNameB3 n <> BB.word8 0x02 <> L.putU32B3 i

-- | Element segment into a builder, byte-identical to 'encElem'
-- (See Note [B3 WasmGC Emit Perf]).
putElemB3 :: WasmElem -> BB.Builder
putElemB3 e =
  L.putU32B3 3 <> BB.word8 0x00 <> putVecOfB3 L.putU32B3 (weFuncIdxs e)

-- | Memory definition into a builder, byte-identical to 'encMem'
-- (See Note [B3 WasmGC Emit Perf]).
putMemB3 :: WasmMem -> BB.Builder
putMemB3 m =
  BB.word8 0x01 <> L.putU32B3 (memMinPages m) <> L.putU32B3 (memMaxPages m)

-- | Exception tag into a builder, byte-identical to 'encTag'
-- (See Note [WasmGC exceptions and tags]).
putTagB3 :: WasmTag -> BB.Builder
putTagB3 tg = BB.word8 0x00 <> L.putU32B3 (wtTypeIdx tg)
