{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Independent structural verifier for the 'WasmGcBinaryWriter' subset.
--
-- 'verifyWasmGcBytes' parses raw bytes with its own cursor (reusing only
-- the 'WasmGcLeb128' decoders and the 'WasmGcAst' datatypes), rebuilds a
-- 'WasmModule', and runs the same checks as 'verifyWasmModule', which
-- validates a module directly without touching bytes.
--
-- Parse-level rules: magic + version, then sections whose declared u32
-- length is consumed exactly; every LEB128 immediate (section
-- lengths, counts, indices, const payloads) must use minimal-width
-- canonical encoding, otherwise it is refused as @non-canonical@
-- (See Note [Canonical LEB128 in the WasmGC verifier] in
-- 'WasmGcLeb128'; the spec @binary-leb128@ suite and @wasmtime
-- compile@ enforce the same rule); numeric section IDs strictly
-- increasing, custom sections (id 0) allowed only after all numeric
-- sections; unknown numeric sections are rejected.  The type section
-- is decoded into singleton 'RecGroup's (a @rec@ group becomes one
-- 'RecGroup' with several subtypes, preserving flattened indices).
--
-- Checking rules ('checkModule', shared by both entry points):
--
-- * every supertype index precedes its subtype and the composite kinds
--   match (struct extends struct, array extends array, func extends
--   func); a subtype declares at most one supertype, that supertype
--   is non-final, and every @rec@ group is non-empty
--   (See Note [W276 supertype and rec-group fuzz hardening]);
-- * function, global, export, start and element indices are in range;
--   the start function (when present) has type @[] -> []@; export
--   names are unique;
-- * global initialisers are constant expressions checked against the
--   declared global type (@global.get@ may only name earlier globals);
-- * every function body is validated with an operand stack plus a
--   label stack, using GC subtyping: concrete @t@ is a subtype of
--   @s@ when equal or when @s@ is in the transitive declared
--   supertypes; struct\/array\/i31 are below eq below any; nofunc is
--   below func; noextern is below extern; concrete struct\/array
--   types sit below their abstract heads; func and extern are
--   disjoint hierarchies (neither below any); a non-null
--   reference is below its nullable counterpart;
-- * @struct.set@\/@array.set@ require a mutable field (and fail
--   otherwise); @struct.get_s@\/@get_u@\/@array.get_s@\/@get_u@
--   require packed fields while plain @get@ requires an unpacked
--   field; @return_call@\/@return_call_ref@ require each callee
--   result type to be a subtype of the corresponding current
--   function result type (See Note [W281 tail-call result subtyping]);
-- * @br_on_cast@ requires its label to have result arity 1 whose
--   single type is a supertype of the cast target (@rt2@); both heap
--   immediates must be in scope, the target must narrow the source
--   (@rt2 <: rt1@, mirroring 'checkBrOnCastEdge'), and the popped
--   operand must fit the source bound; the branch delivers @rt2@
--   and the fallthrough pushes the source bound @rt1@ unchanged
--   (See Note [Br_on_cast narrows its source bound] and Note [W286
--   br_on_cast label and fallthrough types]); catch clauses deliver
--   their payloads by subtyping to the label target types, not by
--   equality (See Note [W286 try_table catch subtype delivery]);
-- * every function index appearing in any 'I_RefFunc' (in code or in
--   global initialisers) must be listed in some 'WasmElem' segment;
-- * code in statically unreachable positions is still arity-checked,
--   but missing stack values are treated as unknown rather than as
--   underflow.
--
-- All failures are returned as @Left@ with a @verify-wasmgc: @ prefix.
module WasmGcVerifier
  ( verifyWasmGcBytes
  , verifyWasmModule
  , declaredSupersB11
  , checkCoverageB11
  , importTypeIdxs
  , importTypeIdxsB11
  , declaredSupersB3
  , importTypeIdxsB3
  , checkExportDupesB3
  , maxBlockDepthB275
  ) where

import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Char (chr)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8, Word32)

import WasmGcAst
import qualified WasmGcLeb128 as L

-- ---------------------------------------------------------------------------
-- Entry points
-- ---------------------------------------------------------------------------

-- | Parse and verify raw @.wasm@ bytes, returning a structural summary.
verifyWasmGcBytes :: ByteString -> Either String WasmModuleSummary
verifyWasmGcBytes bs = wrap $ do
  checkPrefix bs
  partial <- parseSections bs 8 Nothing False emptyPartial
  mod_ <- assemble partial
  checkModule mod_

-- | Run the same checks directly on an AST module (no bytes involved).
verifyWasmModule :: WasmModule -> Either String WasmModuleSummary
verifyWasmModule mod_ = wrap (checkModule mod_)

-- | Attach the @verify-wasmgc: @ prefix to any failure.
wrap :: Either String a -> Either String a
wrap (Left e) = Left ("verify-wasmgc: " ++ e)
wrap (Right x) = Right x

-- | Total list indexing replacing partial ('!!').
totalIndexVer :: [a] -> Int -> Maybe a
totalIndexVer [] _ = Nothing
totalIndexVer (x : xs) n
  | n == 0 = Just x
  | n > 0 = totalIndexVer xs (n - 1)
  | otherwise = Nothing

-- ---------------------------------------------------------------------------
-- Cursor helpers (offsets into a ByteString slice)
-- ---------------------------------------------------------------------------

type Off = Int

-- | Fail unless the input starts with the magic and version bytes.
checkPrefix :: ByteString -> Either String ()
checkPrefix bs
  | B.length bs < 8 = Left "input shorter than header"
  | B.unpack (B.take 4 bs) /= wasmMagic = Left "bad magic"
  | B.unpack (B.take 4 (B.drop 4 bs)) /= wasmVersion = Left "bad version"
  | otherwise = Right ()

-- | Read one byte.
getByte :: ByteString -> Off -> Either String (Word8, Off)
getByte bs o
  | o < B.length bs = Right (B.index bs o, o + 1)
  | otherwise = Left "unexpected end of input"

-- | Read @n@ raw bytes.
getBytes :: ByteString -> Off -> Int -> Either String ([Word8], Off)
getBytes bs o n
  | n >= 0, o + n <= B.length bs =
      Right (B.unpack (B.take n (B.drop o bs)), o + n)
  | otherwise = Left "unexpected end of input"

-- | Parse @u32 count@ repetitions.
-- Note [W275 run-count bound in the byte verifier]: a @vec@ count is
-- a run-length claim about bytes not yet read; every element occupies
-- at least one byte, so a count larger than the remaining input can
-- never parse and is refused before any recursion (a run-count bomb).
-- The loop is a strict tail fold (the old form recursed once per
-- element on the return stack), so a count at the bound costs
-- O(count) evaluated heap, never O(count) stack. Corrupt counts in
-- type/function/code/br_table vectors hit this same gate; companion
-- non-canonical-varint refusals live in 'WasmGcLeb128'.

-- | Parse @u32 count@ repetitions, refusing counts that exceed the
-- remaining input (See Note [W275 run-count bound in the byte
-- verifier]).
pVec :: (ByteString -> Off -> Either String (a, Off))
     -> ByteString -> Off -> Either String ([a], Off)
pVec p bs o = do
  (n, o1) <- L.decodeU32Canonical bs o
  let cnt = fromIntegral n :: Int
  if cnt < 0 || cnt > B.length bs - o1
    then Left ("run-count exceeds remaining input: " ++ show n)
    else go cnt o1 []
  where
    go 0 o' !acc = Right (reverse acc, o')
    go k o' !acc = do
      (x, o'') <- p bs o'
      go (k - 1) o'' (x : acc)

-- | Parse a length-prefixed name into a String (UTF-8).
pName :: ByteString -> Off -> Either String (String, Off)
pName bs o = do
  (n, o1) <- L.decodeU32Canonical bs o
  (ws, o2) <- getBytes bs o1 (fromIntegral n)
  s <- utf8Decode ws
  Right (s, o2)

-- | Minimal UTF-8 decoder (rejects overlongs, surrogates, > U+10FFFF).
utf8Decode :: [Word8] -> Either String String
utf8Decode [] = Right []
utf8Decode (b : bs)
  | b < 0x80 = (chr (fromIntegral b) :) <$> utf8Decode bs
  | b < 0xC2 = Left "invalid UTF-8 lead byte"
  | b < 0xE0 = two b bs
  | b < 0xF0 = three b bs
  | b < 0xF5 = four b bs
  | otherwise = Left "invalid UTF-8 lead byte"
  where
    cont [] = Left "truncated UTF-8 sequence"
    cont (c : cs)
      | c .&. 0xC0 == 0x80 = Right (c, cs)
      | otherwise = Left "invalid UTF-8 continuation byte"
    two b0 cs = do
      (c1, cs1) <- cont cs
      let v = (fromIntegral b0 .&. 0x1F) * 64 + (fromIntegral c1 .&. 0x3F)
      (chr v :) <$> utf8Decode cs1
    three b0 cs = do
      (c1, cs1) <- cont cs
      (c2, cs2) <- cont cs1
      let v = (fromIntegral b0 .&. 0x0F) * 4096
              + (fromIntegral c1 .&. 0x3F) * 64
              + (fromIntegral c2 .&. 0x3F)
      if v < 0x800 || v >= 0xD800 && v <= 0xDFFF
        then Left "invalid UTF-8 scalar value"
        else (chr v :) <$> utf8Decode cs2
    four b0 cs = do
      (c1, cs1) <- cont cs
      (c2, cs2) <- cont cs1
      (c3, cs3) <- cont cs2
      let v = (fromIntegral b0 .&. 0x07) * 262144
              + (fromIntegral c1 .&. 0x3F) * 4096
              + (fromIntegral c2 .&. 0x3F) * 64
              + (fromIntegral c3 .&. 0x3F)
      if v < 0x10000 || v > 0x10FFFF
        then Left "invalid UTF-8 scalar value"
        else (chr v :) <$> utf8Decode cs3

-- ---------------------------------------------------------------------------
-- Type, heap, block and storage parsing
-- ---------------------------------------------------------------------------

-- | Map a decoded s33 heap value to an abstract heap type.
absHeap :: Integer -> Either String HeapType
absHeap (-18) = Right HT_Any
absHeap (-19) = Right HT_Eq
absHeap (-20) = Right HT_I31
absHeap (-21) = Right HT_Struct
absHeap (-22) = Right HT_Array
absHeap (-16) = Right HT_Func
absHeap (-13) = Right HT_NoFunc
absHeap (-17) = Right HT_Extern
absHeap (-14) = Right HT_NoExtern
absHeap (-23) = Right HT_Exn
absHeap v = Left ("unknown abstract heap type: " ++ show v)

-- | Parse a value type.
pValType :: ByteString -> Off -> Either String (ValType, Off)
pValType bs o = do
  (b, o1) <- getByte bs o
  case b of
    0x7F -> Right (VT_I32, o1)
    0x7E -> Right (VT_I64, o1)
    0x7C -> Right (VT_F64, o1)
    0x63 -> do
      (v, o2) <- L.decodeS33Canonical bs o1
      if v < 0
        then Left "negative concrete heap index"
        else Right (VT_Ref (RefType True (HT_Var (fromIntegral v))), o2)
    0x64 -> do
      (v, o2) <- L.decodeS33Canonical bs o1
      if v >= 0
        then Right (VT_Ref (RefType False (HT_Var (fromIntegral v))), o2)
        else do
          h <- absHeap v
          Right (VT_Ref (RefType False h), o2)
    _ -> do
      (v, o2) <- L.decodeS33Canonical bs o
      if v >= 0 || o2 /= o1
        then Left ("invalid value type byte: " ++ show b)
        else do
          h <- absHeap v
          Right (VT_Ref (RefType True h), o2)

-- | Parse a heap type immediate (s33: non-negative is concrete,
-- negative is abstract).
pHeapType :: ByteString -> Off -> Either String (HeapType, Off)
pHeapType bs o = do
  (v, o1) <- L.decodeS33Canonical bs o
  if v >= 0
    then Right (HT_Var (fromIntegral v), o1)
    else do
      h <- absHeap v
      Right (h, o1)

-- | Parse a block type: 0x40 empty, value type as-is, otherwise an s33
-- type index.
pBlockType :: ByteString -> Off -> Either String (BlockType, Off)
pBlockType bs o = do
  (b, o1) <- getByte bs o
  case b of
    0x40 -> Right (BT_Empty, o1)
    0x7F -> Right (BT_Val VT_I32, o1)
    0x7E -> Right (BT_Val VT_I64, o1)
    0x7C -> Right (BT_Val VT_F64, o1)
    0x63 -> do
      (v, o2) <- pValAfter bs o1 True
      Right (BT_Val v, o2)
    0x64 -> do
      (v, o2) <- pValAfter bs o1 False
      Right (BT_Val v, o2)
    _ -> do
      (v, o2) <- L.decodeS33Canonical bs o
      if v >= 0
        then Right (BT_Type (fromIntegral v), o2)
        else do
          h <- absHeap v
          Right (BT_Val (VT_Ref (RefType True h)), o2)
  where
    pValAfter bs' o' nullable = do
      (v, o'') <- L.decodeS33Canonical bs' o'
      if v >= 0
        then Right (VT_Ref (RefType nullable (HT_Var (fromIntegral v))), o'')
        else do
          h <- absHeap v
          Right (VT_Ref (RefType nullable h), o'')

-- | Parse a storage type.
pStorage :: ByteString -> Off -> Either String (StorageType, Off)
pStorage bs o = do
  (b, o1) <- getByte bs o
  case b of
    0x78 -> Right (ST_Pack8, o1)
    0x77 -> Right (ST_Pack16, o1)
    _ -> do
      (v, o2) <- pValType bs o
      Right (ST_Val v, o2)

-- | Parse a field: storage then a 0x00\/0x01 mutability byte.
pField :: ByteString -> Off -> Either String (FieldType, Off)
pField bs o = do
  (st, o1) <- pStorage bs o
  (m, o2) <- getByte bs o1
  case m of
    0x00 -> Right (FieldType False st, o2)
    0x01 -> Right (FieldType True st, o2)
    _ -> Left ("invalid mutability byte: " ++ show m)

-- | Parse a composite type.
pComposite :: ByteString -> Off -> Either String (CompositeType, Off)
pComposite bs o = do
  (b, o1) <- getByte bs o
  case b of
    0x5F -> do
      (fs, o2) <- pVec pField bs o1
      Right (CT_Struct fs, o2)
    0x5E -> do
      (f, o2) <- pField bs o1
      Right (CT_Array f, o2)
    0x60 -> do
      (ps, o2) <- pVec pValType bs o1
      (rs, o3) <- pVec pValType bs o2
      Right (CT_Func (FuncType ps rs), o3)
    _ -> Left ("invalid composite tag: " ++ show b)

-- | Parse one subtype: bare composite (final, no supers) or
-- @sub[sub final] vec(u32) composite@.
pSub :: ByteString -> Off -> Either String (SubType, Off)
pSub bs o = do
  (b, _) <- getByte bs o
  case b of
    0x50 -> pSubFinal False (o + 1)
    0x4F -> pSubFinal True (o + 1)
    _ -> do
      (c, o1) <- pComposite bs o
      Right (SubType True [] c, o1)
  where
    pSubFinal fin o' = do
      (ss, o'') <- pVec L.decodeU32Canonical bs o'
      (c, o''') <- pComposite bs o''
      Right (SubType fin ss c, o''')

-- | Parse one type-section entry into a recursive group: @rec@
-- (0x4E) groups stay grouped, a lone composite becomes a singleton.
pTypeEntry :: ByteString -> Off -> Either String (RecGroup, Off)
pTypeEntry bs o = do
  (b, _) <- getByte bs o
  if b == 0x4E
    then do
      (ss, o1) <- pVec pSub bs (o + 1)
      -- See Note [W276 supertype and rec-group fuzz hardening].
      if null ss
        then Left "empty rec group"
        else Right (RecGroup ss, o1)
    else do
      (s, o1) <- pSub bs o
      Right (RecGroup [s], o1)

-- ---------------------------------------------------------------------------
-- Instruction parsing
-- ---------------------------------------------------------------------------

-- Note [W275 bounded block nesting in the byte verifier]: block,
-- loop, if and try_table nesting recurses in 'pInstrs', so a short
-- crafted body of repeated 0x02 bytes would otherwise grow the parse
-- stack without bound. Nesting past 'maxBlockDepthB275' (far above
-- any producer-emitted depth) refuses fail-closed; sequential
-- instructions do not consume depth.

-- | Maximum block nesting accepted by the byte parser.
maxBlockDepthB275 :: Int
maxBlockDepthB275 = 4096

-- | Parse an instruction sequence up to 0x0B (end) or 0x05 (else),
-- returning the terminator that was consumed.
pInstrs :: Int -> ByteString -> Off -> Either String ([Instr], Word8, Off)
pInstrs depth bs o
  | depth > maxBlockDepthB275 = Left "block nesting too deep"
  | otherwise = do
      (b, _) <- getByte bs o
      if b == 0x0B || b == 0x05
        then Right ([], b, o + 1)
        else do
          (i, o1) <- pInstr depth bs o
          (is, t, o2) <- pInstrs depth bs o1
          Right (i : is, t, o2)

-- | Parse a single instruction.
pInstr :: Int -> ByteString -> Off -> Either String (Instr, Off)
pInstr depth bs o = do
  (b, o1) <- getByte bs o
  case b of
    0x00 -> Right (I_Unreachable, o1)
    0x01 -> Right (I_Nop, o1)
    0x02 -> do
      (bt, o2) <- pBlockType bs o1
      (body, t, o3) <- pInstrs (depth + 1) bs o2
      if t /= 0x0B
        then Left "unterminated block"
        else Right (I_Block bt body, o3)
    0x03 -> do
      (bt, o2) <- pBlockType bs o1
      (body, t, o3) <- pInstrs (depth + 1) bs o2
      if t /= 0x0B
        then Left "unterminated loop"
        else Right (I_Loop bt body, o3)
    0x04 -> do
      (bt, o2) <- pBlockType bs o1
      (th, t, o3) <- pInstrs (depth + 1) bs o2
      case t of
        0x05 -> do
          (el, t', o4) <- pInstrs (depth + 1) bs o3
          if t' /= 0x0B
            then Left "unterminated if"
            else Right (I_If bt th el, o4)
        0x0B -> Right (I_If bt th [], o3)
        _ -> Left "unterminated if"
    0x0C -> pU I_Br o1
    0x0D -> pU I_BrIf o1
    0x0E -> do
      (ls, o2) <- pVec L.decodeU32Canonical bs o1
      (d, o3) <- L.decodeU32Canonical bs o2
      Right (I_BrTable ls d, o3)
    0x08 -> pU I_Throw o1
    0x0A -> Right (I_ThrowRef, o1)
    -- See Note [WasmGC exceptions and tags] in 'WasmGcAst'.
    0x1F -> do
      (bt, o2) <- pBlockType bs o1
      (clauses, o3) <- pVec pCatch bs o2
      (body, t, o4) <- pInstrs (depth + 1) bs o3
      if t /= 0x0B
        then Left "unterminated try_table"
        else Right (I_TryTable bt clauses body, o4)
    0x0F -> Right (I_Return, o1)
    0x10 -> pU I_Call o1
    0x12 -> pU I_ReturnCall o1
    0x14 -> pU I_CallRef o1
    0x15 -> pU I_ReturnCallRef o1
    0x1A -> Right (I_Drop, o1)
    0x1B -> Right (I_Select, o1)
    -- See Note [WASI linear-memory operators] in 'WasmGcAst'.
    0x28 -> pMemArg I_I32Load o1
    0x29 -> pMemArg I_I64Load o1
    0x2D -> pMemArg I_I32Load8U o1
    0x36 -> pMemArg I_I32Store o1
    0x37 -> pMemArg I_I64Store o1
    0x3A -> pMemArg I_I32Store8 o1
    0x3F -> pReserved I_MemorySize o1
    0x40 -> pReserved I_MemoryGrow o1
    0x20 -> pU I_LocalGet o1
    0x21 -> pU I_LocalSet o1
    0x22 -> pU I_LocalTee o1
    0x23 -> pU I_GlobalGet o1
    0x24 -> pU I_GlobalSet o1
    0x41 -> do
      (v, o2) <- L.decodeS32Canonical bs o1
      Right (I_I32Const (toInteger v), o2)
    0x42 -> do
      (v, o2) <- L.decodeS64Canonical bs o1
      Right (I_I64Const (toInteger v), o2)
    0x44 -> do
      (v, o2) <- L.decodeF64 bs o1
      Right (I_F64Const v, o2)
    0xD0 -> do
      (h, o2) <- pHeapType bs o1
      Right (I_RefNull h, o2)
    0xD1 -> Right (I_RefIsNull, o1)
    0xD2 -> pU I_RefFunc o1
    0xFB -> pGc bs o1
    0x45 -> Right (I_I32Eqz, o1)
    0x46 -> Right (I_I32Eq, o1)
    0x47 -> Right (I_I32Ne, o1)
    0x48 -> Right (I_I32LtS, o1)
    0x49 -> Right (I_I32LtU, o1)
    0x4A -> Right (I_I32GtS, o1)
    0x4B -> Right (I_I32GtU, o1)
    0x4C -> Right (I_I32LeS, o1)
    0x4D -> Right (I_I32LeU, o1)
    0x4E -> Right (I_I32GeS, o1)
    0x4F -> Right (I_I32GeU, o1)
    0x50 -> Right (I_I64Eqz, o1)
    0x51 -> Right (I_I64Eq, o1)
    0x52 -> Right (I_I64Ne, o1)
    0x53 -> Right (I_I64LtS, o1)
    0x54 -> Right (I_I64LtU, o1)
    0x55 -> Right (I_I64GtS, o1)
    0x56 -> Right (I_I64GtU, o1)
    0x57 -> Right (I_I64LeS, o1)
    0x58 -> Right (I_I64LeU, o1)
    0x59 -> Right (I_I64GeS, o1)
    0x5A -> Right (I_I64GeU, o1)
    0x61 -> Right (I_F64Eq, o1)
    0x62 -> Right (I_F64Ne, o1)
    0x63 -> Right (I_F64Lt, o1)
    0x64 -> Right (I_F64Gt, o1)
    0x65 -> Right (I_F64Le, o1)
    0x66 -> Right (I_F64Ge, o1)
    0x67 -> Right (I_I32Clz, o1)
    0x68 -> Right (I_I32Ctz, o1)
    0x69 -> Right (I_I32Popcnt, o1)
    0x6A -> Right (I_I32Add, o1)
    0x6B -> Right (I_I32Sub, o1)
    0x6C -> Right (I_I32Mul, o1)
    0x6D -> Right (I_I32DivS, o1)
    0x6E -> Right (I_I32DivU, o1)
    0x6F -> Right (I_I32RemS, o1)
    0x70 -> Right (I_I32RemU, o1)
    0x71 -> Right (I_I32And, o1)
    0x72 -> Right (I_I32Or, o1)
    0x73 -> Right (I_I32Xor, o1)
    0x74 -> Right (I_I32Shl, o1)
    0x75 -> Right (I_I32ShrS, o1)
    0x76 -> Right (I_I32ShrU, o1)
    0x77 -> Right (I_I32Rotl, o1)
    0x78 -> Right (I_I32Rotr, o1)
    0x79 -> Right (I_I64Clz, o1)
    0x7A -> Right (I_I64Ctz, o1)
    0x7B -> Right (I_I64Popcnt, o1)
    0x7C -> Right (I_I64Add, o1)
    0x7D -> Right (I_I64Sub, o1)
    0x7E -> Right (I_I64Mul, o1)
    0x7F -> Right (I_I64DivS, o1)
    0x80 -> Right (I_I64DivU, o1)
    0x81 -> Right (I_I64RemS, o1)
    0x82 -> Right (I_I64RemU, o1)
    0x83 -> Right (I_I64And, o1)
    0x84 -> Right (I_I64Or, o1)
    0x85 -> Right (I_I64Xor, o1)
    0x86 -> Right (I_I64Shl, o1)
    0x87 -> Right (I_I64ShrS, o1)
    0x88 -> Right (I_I64ShrU, o1)
    0x9F -> Right (I_F64Sqrt, o1)
    0x9A -> Right (I_F64Neg, o1)
    0x99 -> Right (I_F64Abs, o1)
    0x9B -> Right (I_F64Ceil, o1)
    0x9C -> Right (I_F64Floor, o1)
    0x9D -> Right (I_F64Trunc, o1)
    0x9E -> Right (I_F64Nearest, o1)
    0xA0 -> Right (I_F64Add, o1)
    0xA1 -> Right (I_F64Sub, o1)
    0xA2 -> Right (I_F64Mul, o1)
    0xA3 -> Right (I_F64Div, o1)
    0xA7 -> Right (I_I32WrapI64, o1)
    0xAC -> Right (I_I64ExtendI32S, o1)
    0xAD -> Right (I_I64ExtendI32U, o1)
    0xB0 -> Right (I_I64TruncSF64, o1)
    0xB1 -> Right (I_I64TruncUF64, o1)
    0xB9 -> Right (I_F64ConvertSI64, o1)
    0xBA -> Right (I_F64ConvertUI64, o1)
    0xBD -> Right (I_I64ReinterpretF64, o1)
    0xBF -> Right (I_F64ReinterpretI64, o1)
    _ -> Left ("unsupported opcode: " ++ show b)
  where
    pU con o' = do
      (v, o'') <- L.decodeU32Canonical bs o'
      Right (con (fromIntegral v), o'')
    -- See Note [WASI linear-memory operators] in 'WasmGcAst': one
    -- MVP @memarg@ (@align@ then @offset@, both u32 LEB).
    pMemArg con o' = do
      (align, o'') <- L.decodeU32Canonical bs o'
      (off, o''') <- L.decodeU32Canonical bs o''
      Right (con align off, o''')
    -- One @try_table@ catch clause: opcode byte @0x00@-@0x03@ with
    -- tag\/label immediates (See Note [WasmGC exceptions and tags]).
    pCatch bs' o' = do
      (k, o'') <- getByte bs' o'
      case k of
        0x00 -> do
          (t, o''') <- L.decodeU32Canonical bs' o''
          (lab, o4) <- L.decodeU32Canonical bs' o'''
          Right (CatchTag (fromIntegral t) (fromIntegral lab), o4)
        0x01 -> do
          (t, o''') <- L.decodeU32Canonical bs' o''
          (lab, o4) <- L.decodeU32Canonical bs' o'''
          Right (CatchTagRef (fromIntegral t) (fromIntegral lab), o4)
        0x02 -> do
          (lab, o''') <- L.decodeU32Canonical bs' o''
          Right (CatchAll (fromIntegral lab), o''')
        0x03 -> do
          (lab, o''') <- L.decodeU32Canonical bs' o''
          Right (CatchAllRef (fromIntegral lab), o''')
        _ -> Left ("invalid catch clause opcode: " ++ show k)
    -- @memory.size@\/@memory.grow@ carry a reserved @0x00@ byte.
    pReserved con o' = do
      (r, o'') <- getByte bs o'
      if r /= 0x00
        then Left "memory reserved byte must be 0x00"
        else Right (con, o'')

-- | Parse a 0xFB-prefixed GC instruction.
pGc :: ByteString -> Off -> Either String (Instr, Off)
pGc bs o = do
  (sub, o1) <- L.decodeU32Canonical bs o
  pSubOp sub o1
  where
    pT con o' = do
      (t, o'') <- L.decodeU32Canonical bs o'
      Right (con (fromIntegral t), o'')
    pTF con o' = do
      (t, o'') <- L.decodeU32Canonical bs o'
      (f, o''') <- L.decodeU32Canonical bs o''
      Right (con (fromIntegral t) (fromIntegral f), o''')
    pH con o' = do
      (h, o'') <- pHeapType bs o'
      Right (con h, o'')
    pSubOp sub o'
      | sub == gcStructNew = pT I_StructNew o'
      | sub == gcStructNewDefault = pT I_StructNewDefault o'
      | sub == gcStructGet = pTF I_StructGet o'
      | sub == gcStructGetS = pTF I_StructGetS o'
      | sub == gcStructGetU = pTF I_StructGetU o'
      | sub == gcStructSet = pTF I_StructSet o'
      | sub == gcArrayNew = pT I_ArrayNew o'
      | sub == gcArrayNewDefault = pT I_ArrayNewDefault o'
      | sub == gcArrayGet = pT I_ArrayGet o'
      | sub == gcArrayGetS = pT I_ArrayGetS o'
      | sub == gcArrayGetU = pT I_ArrayGetU o'
      | sub == gcArraySet = pT I_ArraySet o'
      | sub == gcArrayLen = Right (I_ArrayLen, o')
      | sub == gcArrayNewFixed = Left "array.new_fixed not supported"
      | sub == gcRefTest = pH (I_RefTest . RefType False) o'
      | sub == gcRefTestNull = pH (I_RefTest . RefType True) o'
      | sub == gcRefCast = pH (I_RefCast . RefType False) o'
      | sub == gcRefCastNull = pH (I_RefCast . RefType True) o'
      | sub == gcBrOnCast = do
          (flags, o'') <- getByte bs o'
          (l, o''') <- L.decodeU32Canonical bs o''
          (h1, o4) <- pHeapType bs o'''
          (h2, o5) <- pHeapType bs o4
          if flags > 0x03
            then Left "invalid br_on_cast flags"
            else
              let rt1 = RefType (flags .&. 0x01 /= 0) h1
                  rt2 = RefType (flags .&. 0x02 /= 0) h2
               in Right
                    ( I_BrOnCast l rt1 rt2,
                      o5
                    )
      | sub == gcBrOnCastFail = Left "br_on_cast_fail not supported"
      | sub == gcRefI31 = Right (I_RefI31, o')
      | sub == gcI31GetS = Right (I_I31GetS, o')
      | sub == gcI31GetU = Right (I_I31GetU, o')
      | sub == gcAnyConvertExtern = Right (I_AnyConvertExtern, o')
      | sub == gcExternConvertAny = Right (I_ExternConvertAny, o')
      | otherwise = Left ("unsupported GC sub-opcode: " ++ show sub)

-- ---------------------------------------------------------------------------
-- Section parsing and module assembly
-- ---------------------------------------------------------------------------

-- | Partially parsed module; sections arrive in ascending ID order.
data Partial = Partial
  { partTypes :: [RecGroup],
    partImports :: [WasmImport],
    partFuncIdxs :: Maybe [Word32],
    partGlobals :: [WasmGlobal],
    partExports :: [WasmExport],
    partStart :: Maybe Word32,
    partElems :: [WasmElem],
    partBodies :: Maybe [([ValType], [Instr])],
    partMems :: [WasmMem],
    partTags :: [WasmTag],
    partNames :: [(Word32, String)]
  }

-- | Empty parse accumulator (no section seen yet).
emptyPartial :: Partial
emptyPartial =
  Partial [] [] Nothing [] [] Nothing [] Nothing [] [] []

-- | Parse all sections starting at the given offset.  The second
-- argument tracks the last numeric section ID seen; custom sections
-- are allowed only after all numeric ones.
parseSections ::
  ByteString -> Off -> Maybe Word8 -> Bool -> Partial -> Either String Partial
parseSections bs o lastNum seenCustom partial
  | o == B.length bs = Right partial
  | o > B.length bs = Left "section offset past end of input"
  | otherwise = do
      (sid, o1) <- getByte bs o
      (slen, o2) <- L.decodeU32Canonical bs o1
      let end = o2 + fromIntegral slen
      if end > B.length bs
        then Left "section length exceeds input"
        -- See Note [W289 canonical empty sections]: the canonical
        -- writer omits empty sections, so a zero-length numeric
        -- section is non-canonical framing, not a valid empty vec.
        else if sid /= 0 && slen == 0
          then Left ("empty numeric section in canonical module: " ++ show sid)
          else do
          let slice = B.take (fromIntegral slen) (B.drop o2 bs)
          (lastNum', seenCustom') <- checkOrder sid
          partial' <- parseSection slice sid 0 (B.length slice) partial
          parseSections bs end lastNum' seenCustom' partial'
  where
    checkOrder s
      | s == 0 = Right (lastNum, True)
      | seenCustom = Left "numeric section after custom section"
      -- See Note [WasmGC exceptions and tags]: 'secRank' places the
      -- tag section (13) between memory (5) and globals (6), so the
      -- ascending check compares ranks, not raw section IDs.
      | maybe True ((secRank s >) . secRank) lastNum = Right (Just s, seenCustom)
      | otherwise = Left "sections not in strictly ascending ID order"

-- | Parse one section slice; the slice bounds force exact consumption.
parseSection ::
  ByteString -> Word8 -> Off -> Int -> Partial -> Either String Partial
parseSection slice sid o end partial = dispatch sid
  where
    -- See Note [W289 canonical empty sections]: a vec section with
    -- count zero is omitted by the canonical writer, so it refuses
    -- here instead of assembling a silently empty table.
    nonEmpty what xs
      | null xs = Left ("empty " ++ what ++ " section in canonical module")
      | otherwise = Right ()
    dispatch s
      | s == secType = do
          (gs, o') <- pVec pTypeEntry slice o
          exact o' >> nonEmpty "type" gs
          Right partial {partTypes = partTypes partial ++ gs}
      | s == secImport = do
          (is, o') <- pVec (pImport (flattenTypes (partTypes partial))) slice o
          exact o' >> nonEmpty "import" is
          Right partial {partImports = partImports partial ++ is}
      | s == secFunction = do
          (ts, o') <- pVec L.decodeU32Canonical slice o
          exact o' >> nonEmpty "function" ts
          case partFuncIdxs partial of
            Nothing ->
              Right partial {partFuncIdxs = Just ts}
            Just _ -> Left "duplicate function section"
      | s == secMemory = do
          (ms, o') <- pVec pMem slice o
          exact o' >> nonEmpty "memory" ms
          Right partial {partMems = partMems partial ++ ms}
      | s == secTag = do
          (ts, o') <- pVec pTag slice o
          exact o' >> nonEmpty "tag" ts
          Right partial {partTags = partTags partial ++ ts}
      | s == secGlobal = do
          (gs, o') <- pVec pGlobal slice o
          exact o' >> nonEmpty "global" gs
          Right partial {partGlobals = partGlobals partial ++ gs}
      | s == secExport = do
          (es, o') <- pVec pExport slice o
          exact o' >> nonEmpty "export" es
          Right partial {partExports = partExports partial ++ es}
      | s == secStart = do
          (i, o') <- L.decodeU32Canonical slice o
          exact o'
          case partStart partial of
            Nothing -> Right partial {partStart = Just i}
            Just _ -> Left "duplicate start section"
      | s == secElem = do
          (es, o') <- pVec pElem slice o
          exact o' >> nonEmpty "element" es
          Right partial {partElems = partElems partial ++ es}
      | s == secCode = do
          (n, o') <- L.decodeU32Canonical slice o
          if n == 0
            then Left "empty code section in canonical module"
            else do
              (bodies, o'') <- pBodies slice o' (fromIntegral n)
              exact o''
              case partBodies partial of
                Nothing -> Right partial {partBodies = Just bodies}
                Just _ -> Left "duplicate code section"
      | s == 0 = do
          (names, o') <- pCustom slice o
          exact o'
          Right partial {partNames = partNames partial ++ names}
      | otherwise = Left ("unsupported section ID: " ++ show s)
    exact o'
      | o' == end = Right ()
      | otherwise = Left "section length not exactly consumed"

-- | Parse a function import (kind must be 0x00); the signature is
-- resolved from the already-parsed type section (sections arrive in
-- ascending order, so types are complete when imports are parsed).
pImport :: [SubType] -> ByteString -> Off -> Either String (WasmImport, Off)
pImport flat bs o = do
  (m, o1) <- pName bs o
  (f, o2) <- pName bs o1
  (k, o3) <- getByte bs o2
  if k /= 0x00
    then Left "only function imports are supported"
    else do
      (t, o4) <- L.decodeU32Canonical bs o3
      sig <- importSig flat (fromIntegral t)
      Right (WasmImport m f sig, o4)

-- | Resolve an import type index to a function signature.
importSig :: [SubType] -> Int -> Either String FuncType
importSig flat t = case totalIndexVer flat t of
  Just sub -> case stComp sub of
    CT_Func sig -> Right sig
    _ -> Left "import type is not a function type"
  Nothing -> Left "import type index out of range"

-- | Parse one exception tag: kind @0x00@ plus type index
-- (See Note [WasmGC exceptions and tags] in 'WasmGcAst').
pTag :: ByteString -> Off -> Either String (WasmTag, Off)
pTag bs o = do
  (kind, o1) <- getByte bs o
  if kind /= 0x00
    then Left "only exception tags are supported"
    else do
      (t, o2) <- L.decodeU32Canonical bs o1
      Right (WasmTag (fromIntegral t), o2)

-- | Parse a global: valtype, mutability, init expression, 0x0B.
pGlobal :: ByteString -> Off -> Either String (WasmGlobal, Off)
pGlobal bs o = do
  (t, o1) <- pValType bs o
  (m, o2) <- getByte bs o1
  mut <- case m of
    0x00 -> Right False
    0x01 -> Right True
    _ -> Left ("invalid global mutability byte: " ++ show m)
  (body, term, o3) <- pInstrs 0 bs o2
  if term /= 0x0B
    then Left "unterminated global init"
    else Right (WasmGlobal mut t body, o3)

-- | Parse one memory definition: closed @0x01 initial maximum@
-- limits (See Note [WASI linear-memory operators] in 'WasmGcAst').
pMem :: ByteString -> Off -> Either String (WasmMem, Off)
pMem bs o = do
  (flags, o1) <- getByte bs o
  if flags /= 0x01
    then Left "only closed memory limits are supported"
    else do
      (mn, o2) <- L.decodeU32Canonical bs o1
      (mx, o3) <- L.decodeU32Canonical bs o2
      Right (WasmMem mn mx, o3)

-- | Parse an export: name, kind (func=@0x00@, memory=@0x02@,
-- global=@0x03@), index. See Note [WASI linear-memory operators]
-- in 'WasmGcAst'.
pExport :: ByteString -> Off -> Either String (WasmExport, Off)
pExport bs o = do
  (n, o1) <- pName bs o
  (k, o2) <- getByte bs o1
  (i, o3) <- L.decodeU32Canonical bs o2
  case k of
    0x00 -> Right (ExpFunc n i, o3)
    0x02 -> Right (ExpMem n i, o3)
    0x03 -> Right (ExpGlobal n i, o3)
    _ -> Left ("unsupported export kind: " ++ show k)

-- | Parse one declarative element segment: flags u32=3, elemkind
-- 0x00, vec of function indices.
pElem :: ByteString -> Off -> Either String (WasmElem, Off)
pElem bs o = do
  (flags, o1) <- L.decodeU32Canonical bs o
  (kind, o2) <- getByte bs o1
  if flags /= 3
    then Left "only declarative element segments are supported"
    else
      if kind /= 0x00
        then Left "invalid element kind byte"
        else do
          (fs, o3) <- pVec L.decodeU32Canonical bs o2
          Right (WasmElem fs, o3)

-- Note [Bounded locals expansion in the byte verifier]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A locals run count is a u32 LEB128 immediate, so a few input bytes
-- can name up to 2^32-1 locals ('expandLocal' would materialise that
-- many cells the first time the checker walks the list for a
-- @local.get@ -- a 35-byte crafted module forced a ~10 GB allocation
-- in the w274 fuzz probe). Every other verifier count is bounded by
-- input bytes actually consumed (one element per byte at least), but
-- the run-length expansion is an unbounded multiplier, so the total
-- expanded locals per body is capped before expansion: bodies past
-- 'maxLocalsPerBody' refuse fail-closed instead of allocating.
-- Legitimate emitted bodies carry at most a few hundred locals, so
-- the cap changes nothing on valid modules.
--
-- | Maximum total expanded locals in one function body
-- (See Note [Bounded locals expansion in the byte verifier]).
maxLocalsPerBody :: Word32
maxLocalsPerBody = 100000

-- | Parse @n@ code bodies: @size + locals vec + instrs + 0x0B@, each
-- consumed exactly.
pBodies ::
  ByteString -> Off -> Int -> Either String ([([ValType], [Instr])], Off)
pBodies _ o 0 = Right ([], o)
pBodies bs o n = do
  (size, o1) <- L.decodeU32Canonical bs o
  let end = o1 + fromIntegral size
  if end > B.length bs
    then Left "code entry exceeds section"
    else do
      (locals, o2) <- pVec pLocal bs o1
      -- See Note [Bounded locals expansion in the byte verifier]:
      -- refuse before 'expandLocal' can materialise the runs.
      if sum (map (toInteger . fst) locals) > toInteger maxLocalsPerBody
        then Left "too many locals in function body"
        else do
          (body, term, o3) <- pInstrs 0 bs o2
          if term /= 0x0B
            then Left "unterminated function body"
            else
              if o3 /= end
                then Left "code entry size mismatch"
                else do
                  (rest, o4) <- pBodies bs end (n - 1)
                  Right ((concatMap expandLocal locals, body) : rest, o4)
  where
    pLocal bs' o' = do
      (c, o'') <- L.decodeU32Canonical bs' o'
      (t, o''') <- pValType bs' o''
      Right ((fromIntegral c, t), o''')
    expandLocal (c, t) = replicate c t

-- Note [Bounded name-subsection parsing in the byte verifier]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The function-names subsection of a @name@ custom section is parsed
-- from a slice bounded by its declared subsection length, so a name
-- entry cannot read into following subsections and then pass an
-- exact-consumption check by coincidence. A second function-names
-- subsection, and duplicate or out-of-order function indices within
-- one (the name map is a strictly increasing index map, as the
-- writer's sorted emission produces), refuse fail-closed: corrupt
-- custom sections must not silently alias two names onto one
-- function (See Note [Bounded name-subsection parsing in the byte
-- verifier]).

-- | Parse a custom section, returning function-name entries when the
-- section is called @"name"@ (other custom sections are skipped).
pCustom :: ByteString -> Off -> Either String ([(Word32, String)], Off)
pCustom bs o = do
  (n, o1) <- pName bs o
  if n == "name"
    then go False bs o1 (B.length bs)
    else Right ([], B.length bs)
  where
    go seen bs' o' end
      | o' == end = Right ([], end)
      | o' > end = Left "custom subsection exceeds section"
      | otherwise = do
          (sid, o'') <- getByte bs' o'
          (slen, o''') <- L.decodeU32Canonical bs' o''
          let send = o''' + fromIntegral slen
          if send > end
            then Left "custom subsection exceeds section"
            else do
              (entries, seen') <-
                if sid == 1
                  then
                    if seen
                      then Left "duplicate function names subsection in custom section"
                      else do
                        let sub = B.take (send - o''') (B.drop o''' bs')
                        (es, o4) <- pVec pNameEntry sub 0
                        if o4 /= B.length sub
                          then Left "function names subsection not consumed"
                          else do
                            checkIncreasing es
                            Right (es, True)
                  else Right ([], seen)
              (rest, o5) <- go seen' bs' send end
              Right (entries ++ rest, o5)
    checkIncreasing es
      | and (zipWith (\a b -> fst a < fst b) es (drop 1 es)) = Right ()
      | otherwise = Left "function name indices not strictly increasing in custom section"
    pNameEntry bs' o' = do
      (i, o'') <- L.decodeU32Canonical bs' o'
      (s, o''') <- pName bs' o''
      Right ((fromIntegral i, s), o''')

-- ---------------------------------------------------------------------------
-- Module assembly
-- ---------------------------------------------------------------------------

-- | Assemble a 'WasmModule' from the parsed sections, checking that the
-- function and code sections agree and that name indices are in range.
assemble :: Partial -> Either String WasmModule
assemble partial = do
  pairs <- funcPairs
  let nImp = length (partImports partial)
      nDef = length pairs
      named fi = case lookup fi (partNames partial) of
        Just s -> s
        Nothing -> ""
      funcs =
        [ WasmFunc t locals body (named (fromIntegral (nImp + k)))
        | (k, (t, (locals, body))) <- zip [0 ..] pairs
        ]
  mapM_ (checkNameRange (nImp + nDef)) (map fst (partNames partial))
  Right
    WasmModule
      { wmTypes = partTypes partial,
        wmImports = partImports partial,
        wmFuncs = funcs,
        wmGlobals = partGlobals partial,
        wmExports = partExports partial,
        wmStart = partStart partial,
        wmElems = partElems partial,
        wmMems = partMems partial
        , wmTags = partTags partial
      }
  where
    funcPairs = case (partFuncIdxs partial, partBodies partial) of
      (Nothing, Nothing) -> Right []
      (Nothing, Just _) -> Left "code section without function section"
      (Just _, Nothing) -> Left "function section without code section"
      (Just ts, Just bodies)
        | length ts == length bodies -> Right (zip ts bodies)
        | otherwise -> Left "function and code section count mismatch"
    checkNameRange total fi
      | fromIntegral fi < total = Right ()
      | otherwise = Left "function name index out of range"

-- ---------------------------------------------------------------------------
-- Subtyping
-- ---------------------------------------------------------------------------

-- | Composite kinds for supertype compatibility.
data Kind = StructK | ArrayK | FuncK deriving (Eq)

-- | Validation context: flattened types, one signature and one type
-- index per function index (imports first), visible globals, and the
-- declared linear-memory count (See Note [WASI linear-memory
-- operators] in 'WasmGcAst').
data Ctx = Ctx
  { cxTypes :: [SubType],
    cxSigs :: [FuncType],
    cxTypeIdx :: [Word32],
    cxGlobals :: [(Bool, ValType)],
    cxMems :: Int,
    cxTags :: [FuncType]
  }

-- | Per-expression configuration: locals (parameters first), the
-- current function parameters (for @return_call@), expected results,
-- and whether only constant expressions are allowed.
data Cfg = Cfg
  { cfgLocals :: [ValType],
    cfgResults :: [ValType],
    cfgConst :: Bool
  }

-- | A control frame: branch target types are the parameters for loops
-- and the results otherwise.
data Frame = Frame
  { frParams :: [ValType],
    frResults :: [ValType],
    frLoop :: Bool
  }

-- | Checker state: operand stack (top first, 'Nothing' stands for an
-- unknown value in dead code), liveness, and the label stack.
data St = St
  { stStack :: [Maybe ValType],
    stLive :: Bool,
    stLabels :: [Frame]
  }

-- | Look up a flattened type.
lookupSub :: Ctx -> Word32 -> Maybe SubType
lookupSub cx t = totalIndexVer (cxTypes cx) (fromIntegral t)

-- | The composite kind of a type, if in range.
compKind :: Ctx -> Word32 -> Maybe Kind
compKind cx t = case lookupSub cx t of
  Just s -> case stComp s of
    CT_Struct _ -> Just StructK
    CT_Array _ -> Just ArrayK
    CT_Func _ -> Just FuncK
  Nothing -> Nothing

-- | Transitive declared supertypes (excluding the type itself).
declaredSupers :: Ctx -> Word32 -> [Word32]
declaredSupers cx t = filter (/= t) (nub (go [t] []))
  where
    go [] _ = []
    go (x : xs) seen
      | x `elem` seen = go xs seen
      | otherwise = case lookupSub cx x of
          Nothing -> go xs (x : seen)
          Just s -> stSupers s ++ go (xs ++ stSupers s) (x : seen)

-- | Value subtyping ('Nothing' matches anything).
valSub :: Ctx -> ValType -> ValType -> Bool
valSub _ a b | a == b = True
valSub cx (VT_Ref r1) (VT_Ref r2) = refSub cx r1 r2
valSub _ _ _ = False

-- | Reference subtyping: heap must be a subtype and nullability must
-- not be lost (non-null <: nullable).
refSub :: Ctx -> RefType -> RefType -> Bool
refSub cx r1 r2 =
  (not (rtNullable r1) || rtNullable r2)
    && heapSub cx (rtHeap r1) (rtHeap r2)

-- | Heap subtyping over the rec-group-aware declared-supertype closure
-- plus the abstract lattice (struct\/array\/i31 below eq below any;
-- nofunc below func; noextern below extern; concrete struct\/array
-- types below their abstract heads; func and extern are disjoint
-- hierarchies, neither below any).
heapSub :: Ctx -> HeapType -> HeapType -> Bool
heapSub _ a b | a == b = True
heapSub cx (HT_Var t) (HT_Var s) = s `elem` declaredSupers cx t
heapSub cx (HT_Var t) b = case compKind cx t of
  Just StructK -> b == HT_Struct || b == HT_Eq || b == HT_Any
  Just ArrayK -> b == HT_Array || b == HT_Eq || b == HT_Any
  Just FuncK -> b == HT_Func
  Nothing -> False
heapSub _ _ (HT_Var _) = False
heapSub _ HT_Struct HT_Eq = True
heapSub _ HT_Struct HT_Any = True
heapSub _ HT_Array HT_Eq = True
heapSub _ HT_Array HT_Any = True
heapSub _ HT_I31 HT_Eq = True
heapSub _ HT_I31 HT_Any = True
heapSub _ HT_Eq HT_Any = True
heapSub _ HT_NoFunc HT_Func = True
heapSub _ HT_NoExtern HT_Extern = True
heapSub _ _ _ = False

-- Note [W289 ref.cast hierarchy comparability]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @ref.test@\/@ref.cast@ were checked with a constant-true operand
-- predicate, so casting an @externref@ (or @funcref@\/@exnref@) to a
-- struct type verified here while every engine refuses it
-- ("expected anyref, found externref"). The operand heap type must
-- sit in the same hierarchy as the cast target: the @any@ hierarchy
-- (@any@\/@eq@\/@i31@\/@struct@\/@array@ and concrete struct\/array
-- types, so sibling structs and @i31@ casts stay valid), the @func@
-- hierarchy, the @extern@ hierarchy, or @exn@ alone. Cross-hierarchy
-- casts between disjoint hierarchies refuse fail-closed; unknown
-- (dead-code) operands keep the existing leniency. See Note [W289
-- ref.cast hierarchy comparability].

-- | Top of the heap hierarchy one heap type belongs to.
data HierW289 = HierAny | HierFunc | HierExtern | HierExn deriving (Eq)

heapHierW289 :: Ctx -> HeapType -> Maybe HierW289
heapHierW289 _ HT_Any = Just HierAny
heapHierW289 _ HT_Eq = Just HierAny
heapHierW289 _ HT_I31 = Just HierAny
heapHierW289 _ HT_Struct = Just HierAny
heapHierW289 _ HT_Array = Just HierAny
heapHierW289 _ HT_Func = Just HierFunc
heapHierW289 _ HT_NoFunc = Just HierFunc
heapHierW289 _ HT_Extern = Just HierExtern
heapHierW289 _ HT_NoExtern = Just HierExtern
heapHierW289 _ HT_Exn = Just HierExn
heapHierW289 cx (HT_Var t) = case compKind cx t of
  Just StructK -> Just HierAny
  Just ArrayK -> Just HierAny
  Just FuncK -> Just HierFunc
  Nothing -> Nothing

-- | True when a cast operand and target share one heap hierarchy
-- (See Note [W289 ref.cast hierarchy comparability]).
castCompatible :: Ctx -> HeapType -> HeapType -> Bool
castCompatible cx src dst = case (heapHierW289 cx src, heapHierW289 cx dst) of
  (Just a, Just b) -> a == b
  _ -> False

-- Note [W289 memarg alignment bounds]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Load\/store @memarg@ alignment immediates were ignored entirely, so
-- @i32.load@ with align 3 (8-byte) or @i32.load8_u@ with align 1
-- verified here while every engine refuses ("alignment must not be
-- larger than natural"). The align immediate is a log2 byte
-- alignment and must not exceed the access width: 2 for 4-byte
-- accesses, 3 for 8-byte, 0 for 1-byte. See Note [W289 memarg
-- alignment bounds].

-- | Refuse a memarg alignment past the natural access width.
checkMemArgW289 :: String -> Word32 -> Word32 -> Either String ()
checkMemArgW289 what align maxAlign
  | align <= maxAlign = Right ()
  | otherwise = Left (what ++ ": memarg alignment exceeds natural alignment")

-- | 'Nothing' (unknown, from dead code) matches any expected type.
matchOp :: Ctx -> Maybe ValType -> ValType -> Bool
matchOp _ Nothing _ = True
matchOp cx (Just a) b = valSub cx a b

-- ---------------------------------------------------------------------------
-- Stack machine
-- ---------------------------------------------------------------------------

-- | Pop one value, checking it against the expected type.  An empty
-- stack is an error in live code and yields 'Nothing' in dead code.
sPopMatch :: Ctx -> ValType -> St -> Either String St
sPopMatch cx e st = case stStack st of
  (v : vs)
    | matchOp cx v e -> Right st {stStack = vs}
    | otherwise ->
        Left ("operand type mismatch: expected " ++ show e ++ ", found " ++ show v)
  []
    | stLive st -> Left "operand stack underflow"
    | otherwise -> Right st

-- | Pop values for a parameter list (last parameter on top).
popsMatch :: Ctx -> [ValType] -> St -> Either String St
popsMatch _ [] st = Right st
popsMatch cx (e : es) st = do
  st1 <- popsMatch cx es st
  sPopMatch cx e st1

-- | Callee results delivered by a tail call must each be a subtype
-- of the corresponding current-function result (same arity)
-- (See Note [W281 tail-call result subtyping]).
tailResultsSub :: Ctx -> FuncType -> Cfg -> Bool
tailResultsSub cx sig cfg =
  length (ftResults sig) == length (cfgResults cfg)
    && and (zipWith (valSub cx) (ftResults sig) (cfgResults cfg))

-- | Peek-check the branch target types without popping.
peekMatch :: Ctx -> [ValType] -> St -> Either String ()
peekMatch cx es st
  | not (stLive st) = Right ()
  | length (stStack st) < length es = Left "operand stack underflow"
  | otherwise = check (zip (reverse es) (stStack st))
  where
    check [] = Right ()
    check ((e, v) : rest)
      | matchOp cx v e = check rest
      | otherwise =
          Left ("branch type mismatch: expected " ++ show e ++ ", found " ++ show v)

-- | Push one value.
sPush :: ValType -> St -> St
sPush v st = st {stStack = Just v : stStack st}

-- | Require a declared linear memory for a memory access
-- (See Note [WASI linear-memory operators] in 'WasmGcAst').
requireMem :: Ctx -> String -> Either String ()
requireMem cx what
  | cxMems cx >= 1 = Right ()
  | otherwise = Left (what ++ " without a declared linear memory")

-- | Push a result list (first result deepest).
sPushVs :: [ValType] -> St -> St
sPushVs rs st = st {stStack = reverse (map Just rs) ++ stStack st}

-- | Pop one value without checking (for @drop@).
sPopAny :: St -> Either String St
sPopAny st = case stStack st of
  (_ : vs) -> Right st {stStack = vs}
  []
    | stLive st -> Left "operand stack underflow"
    | otherwise -> Right st

-- | Pop one value, returning it unchecked (for @select@/@tee@).
sPopVal :: St -> Either String (Maybe ValType, St)
sPopVal st = case stStack st of
  (v : vs) -> Right (v, st {stStack = vs})
  []
    | stLive st -> Left "operand stack underflow"
    | otherwise -> Right (Nothing, st)

-- | Pop a reference operand, checking it with the given predicate.
popRefOp ::
  Ctx -> String -> (RefType -> Bool) -> St -> Either String (Maybe RefType, St)
popRefOp _cx what ok st = case stStack st of
  (v : vs) -> case v of
    Nothing -> Right (Nothing, st {stStack = vs})
    Just (VT_Ref r)
      | ok r -> Right (Just r, st {stStack = vs})
      | otherwise -> Left (what ++ ": reference type mismatch")
    Just t -> Left (what ++ ": expected reference, found " ++ show t)
  []
    | stLive st -> Left (what ++ ": operand stack underflow")
    | otherwise -> Right (Nothing, st)

-- | Look up the label at the given depth.
labelAt :: St -> Word32 -> Either String Frame
labelAt st d = case totalIndexVer (stLabels st) (fromIntegral d) of
  Just fr -> Right fr
  Nothing -> Left ("unknown label " ++ show d)

-- | Branch target types of a frame (parameters for loops, results
-- otherwise).
targetTypes :: Frame -> [ValType]
targetTypes fr = if frLoop fr then frParams fr else frResults fr

-- | The @exnref@ operand type of @throw_ref@\/@catch_*_ref@
-- (See Note [WasmGC exceptions and tags] in 'WasmGcAst']).
exnRefType :: ValType
exnRefType = VT_Ref (RefType True HT_Exn)

-- | Look up an exception-tag payload signature.
tagAt :: Ctx -> Word32 -> Either String FuncType
tagAt cx t = case totalIndexVer (cxTags cx) (fromIntegral t) of
  Just sig -> Right sig
  Nothing -> Left "tag index out of range"

-- | Look up a function signature.
sigAt :: Ctx -> Word32 -> Either String FuncType
sigAt cx f = case totalIndexVer (cxSigs cx) (fromIntegral f) of
  Just sig -> Right sig
  Nothing -> Left "function index out of range"

-- | Resolve a block type to @(parameters, results)@.  A 'BT_Val'
-- annotation carries its heap references inline, so they are
-- scope-checked here exactly like declared types
-- (See Note [W194-07 declaration-site heap scopes]).
resolveBT :: Ctx -> BlockType -> Either String ([ValType], [ValType])
resolveBT _ BT_Empty = Right ([], [])
resolveBT cx (BT_Val v) = do
  case v of
    VT_Ref r -> checkRefValid cx r
    _ -> Right ()
  Right ([], [v])
resolveBT cx (BT_Type i) = case lookupSub cx i of
  Just s -> case stComp s of
    CT_Func (FuncType ps rs) -> Right (ps, rs)
    _ -> Left "block type index is not a function type"
  Nothing -> Left "block type index out of range"

-- | Require a heap type immediate to be well-scoped.
checkHeapValid :: Ctx -> HeapType -> Either String ()
checkHeapValid cx (HT_Var t)
  | fromIntegral t < length (cxTypes cx) = Right ()
  | otherwise = Left "heap type index out of range"
checkHeapValid _ _ = Right ()

-- Note [Non-null empty-heap references in the byte verifier]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A non-null reference to an empty heap type (@nofunc@\/
-- @noextern@) can never be inhabited: no value validates at
-- @(ref nofunc)@ or @(ref noextern)@ outside unreachable code, and
-- a declared parameter\/local\/result of that type makes the whole
-- signature uncallable. Declared positions (composites, import
-- signatures, locals, block types) and reference immediates
-- (@ref.test@\/@ref.cast@\/@br_on_cast@) refuse it fail-closed, in
-- addition to the concrete-index bound in 'checkHeapValid'
-- (See Note [Non-null empty-heap references in the byte verifier]).

-- | Require a reference type to be in scope and inhabitable where
-- non-null: concrete heap indices must be in range and a non-null
-- reference must not name an empty heap type.
checkRefValid :: Ctx -> RefType -> Either String ()
checkRefValid cx r
  | not (rtNullable r) = case rtHeap r of
      HT_NoFunc -> Left "non-null reference to empty heap type"
      HT_NoExtern -> Left "non-null reference to empty heap type"
      _ -> checkHeapValid cx (rtHeap r)
  | otherwise = checkHeapValid cx (rtHeap r)

-- | Unpack a storage type to the value type it carries on the stack.
unpackStorage :: StorageType -> ValType
unpackStorage (ST_Val v) = v
unpackStorage _ = VT_I32

-- | Look up a struct field.
structField :: Ctx -> String -> Word32 -> Word32 -> Either String FieldType
structField cx what t f = do
  s <- maybe (Left (what ++ ": type index out of range")) Right (lookupSub cx t)
  fs <- case stComp s of
    CT_Struct fs' -> Right fs'
    _ -> Left (what ++ ": type is not a struct type")
  case totalIndexVer fs (fromIntegral f) of
    Just fld -> Right fld
    Nothing -> Left (what ++ ": field index out of range")

-- | Look up an array element field.
arrayField :: Ctx -> String -> Word32 -> Either String FieldType
arrayField cx what t = do
  s <- maybe (Left (what ++ ": type index out of range")) Right (lookupSub cx t)
  case stComp s of
    CT_Array f -> Right f
    _ -> Left (what ++ ": type is not an array type")

-- | A reference (nullable or non-null) whose heap is below the given concrete type.
nonNullSub :: Ctx -> Word32 -> RefType -> Bool
nonNullSub cx t r =
  heapSub cx (rtHeap r) (HT_Var t)

-- | Only constant instructions may appear in global initialisers.
constInstr :: Instr -> Bool
constInstr (I_I32Const _) = True
constInstr (I_I64Const _) = True
constInstr (I_F64Const _) = True
constInstr (I_GlobalGet _) = True
constInstr (I_RefNull _) = True
constInstr (I_RefFunc _) = True
constInstr _ = False

-- | A field is defaultable when it is numeric, packed, or a nullable
-- reference.
defaultable :: FieldType -> Bool
defaultable f = case ftStorage f of
  ST_Val VT_I32 -> True
  ST_Val VT_I64 -> True
  ST_Val VT_F64 -> True
  ST_Val (VT_Ref r) -> rtNullable r
  _ -> True

-- | Check a sequence of instructions.
checkSeq :: Ctx -> Cfg -> St -> [Instr] -> Either String St
checkSeq _ _ st [] = Right st
checkSeq cx cfg st (i : is) = do
  st1 <-
    if cfgConst cfg && not (constInstr i)
      then Left "global init must be a constant expression"
      else checkInstr cx cfg st i
  checkSeq cx cfg st1 is

-- | Enter a block\/loop, check its body, and ascribe the result types.
doBlock ::
  Ctx -> Cfg -> Bool -> [ValType] -> [ValType] -> St -> [Instr] -> Either String St
doBlock cx cfg isLoop ps rs st body = do
  st1 <- popsMatch cx ps st
  let entry = length (stStack st1)
      outer = stLabels st1
      st2 = st1 {stLabels = Frame ps rs isLoop : outer}
  st3 <- checkSeq cx cfg st2 body
  finishBlock cx outer entry rs st3

-- | Close a block: check the result types when live, then restore the
-- outer labels and push the results.  Code after a block is always
-- reachable.
finishBlock :: Ctx -> [Frame] -> Int -> [ValType] -> St -> Either String St
finishBlock cx outer entry rs st3
  | length s < entry = Left "operand stack underflow at end of block"
  | stLive st3 =
      let have = take (length s - entry) s
       in if length have == length rs
              && and (zipWith (\v e -> matchOp cx v e) have (reverse rs))
            then Right (St (reverse (map Just rs) ++ below) True outer)
            else
              if length have /= length rs
                then
                  Left
                    ( "block result arity mismatch: have "
                        ++ show (length have)
                        ++ " want "
                        ++ show (length rs)
                    )
                else Left "block result type mismatch"
  | otherwise = Right (St (reverse (map Just rs) ++ below) True outer)
  where
    s = stStack st3
    below = drop (length s - entry) s

-- | Check one instruction.
checkInstr :: Ctx -> Cfg -> St -> Instr -> Either String St
checkInstr _ _ st I_Unreachable = Right st {stLive = False}
checkInstr _ _ st I_Nop = Right st
checkInstr _ _ st I_Drop = sPopAny st
checkInstr cx _ st I_Select = do
  (c, st1) <- sPopVal st
  case c of
    Just VT_I32 -> Right ()
    Just t -> Left ("select condition must be i32, found " ++ show t)
    Nothing -> Right ()
  (b, st2) <- sPopVal st1
  (a, st3) <- sPopVal st2
  if compat a b
    then Right (st3 {stStack = a : stStack st3})
    else Left "select operand type mismatch"
  where
    compat Nothing _ = True
    compat _ Nothing = True
    compat (Just x) (Just y) = valSub cx x y || valSub cx y x
checkInstr _ _ st (I_I32Const _) = Right (sPush VT_I32 st)
checkInstr _ _ st (I_I64Const _) = Right (sPush VT_I64 st)
checkInstr _ _ st (I_F64Const _) = Right (sPush VT_F64 st)
checkInstr _cx cfg st (I_LocalGet i) = do
  t <- localAt cfg i
  Right (sPush t st)
checkInstr cx cfg st (I_LocalSet i) = do
  t <- localAt cfg i
  sPopMatch cx t st
checkInstr cx cfg st (I_LocalTee i) = do
  t <- localAt cfg i
  case stStack st of
    (v : vs) | matchOp cx v t -> Right (st {stStack = Just t : vs})
    (v : _) ->
      Left ("local.tee type mismatch: expected " ++ show t ++ ", found " ++ show v)
    []
      | stLive st -> Left "operand stack underflow"
      | otherwise -> Right (sPush t st)
checkInstr cx _cfg st (I_GlobalGet i) = do
  (_, t) <- globalAt cx i
  Right (sPush t st)
checkInstr cx _cfg st (I_GlobalSet i) = do
  (mut, t) <- globalAt cx i
  if mut
    then sPopMatch cx t st
    else Left "global.set of immutable global"
checkInstr cx cfg st (I_Block bt body) = do
  (ps, rs) <- resolveBT cx bt
  doBlock cx cfg False ps rs st body
checkInstr cx cfg st (I_Loop bt body) = do
  (ps, rs) <- resolveBT cx bt
  doBlock cx cfg True ps rs st body
-- See Note [WasmGC exceptions and tags] in 'WasmGcAst': 'throw' pops
-- the tag payload and diverges; 'try_table' is a block whose catch
-- clauses deliver the payload (plus @exnref@ for @*_ref@) to a
-- label by subtyping (each payload type must be a subtype of the
-- corresponding label target type, exactly as a branch delivers its
-- operands). Catch labels exclude the try_table itself: they index
-- only enclosing labels.
-- Note [W286 try_table catch subtype delivery]: the historic
-- equality gate refused a valid catch whose tag payload is a
-- declared subtype of the handler label's type (a @(ref null $sub)@
-- payload thrown to a @(ref null $super)@ handler, which wasmtime
-- accepts). Delivery now checks pairwise 'valSub' payload-to-target
-- with equal arity; the converse, an arity change, or an unrelated
-- payload still refuses fail-closed.
-- See Note [W286 try_table catch subtype delivery].
checkInstr cx _ st (I_Throw t) = do
  sig <- tagAt cx t
  st1 <- popsMatch cx (ftParams sig) st
  Right (st1 {stLive = False})
checkInstr cx _ st I_ThrowRef = do
  st1 <- sPopMatch cx exnRefType st
  Right (st1 {stLive = False})
checkInstr cx cfg st (I_TryTable bt clauses body) = do
  (ps, rs) <- resolveBT cx bt
  mapM_ (checkCatch st) clauses
  doBlock cx cfg False ps rs st body
  where
    checkCatch st0 c = case c of
      CatchTag t lab -> expect st0 lab (tagParams t)
      CatchAll lab -> expect st0 lab (Right [])
      CatchTagRef t lab -> expect st0 lab ((++ [exnRefType]) <$> tagParams t)
      CatchAllRef lab -> expect st0 lab (Right [exnRefType])
    tagParams t = ftParams <$> tagAt cx t
    expect st0 lab wantE = do
      want <- wantE
      fr <- labelAt st0 lab
      -- Payload-to-target subtype delivery (See Note [W286
      -- try_table catch subtype delivery]).
      if length (targetTypes fr) == length want
          && and (zipWith (valSub cx) want (targetTypes fr))
        then Right ()
        else Left "catch label type mismatch"
checkInstr cx cfg st (I_If bt th el) = do
  (ps, rs) <- resolveBT cx bt
  st1 <- sPopMatch cx VT_I32 st
  st2 <- popsMatch cx ps st1
  let entry = length (stStack st2)
      outer = stLabels st2
      arm s0 body = checkSeq cx cfg (s0 {stLabels = Frame ps rs False : outer}) body
  endT <- arm st2 th
  endE <- arm st2 el
  stT <- finishBlock cx outer entry rs endT
  _ <- finishBlock cx outer entry rs endE
  Right (St (stStack stT) (stLive endT || stLive endE) outer)
checkInstr cx _ st (I_Br d) = do
  fr <- labelAt st d
  st1 <- popsMatch cx (targetTypes fr) st
  Right (st1 {stLive = False})
checkInstr cx _ st (I_BrIf d) = do
  fr <- labelAt st d
  st1 <- sPopMatch cx VT_I32 st
  peekMatch cx (targetTypes fr) st1
  Right st1
checkInstr cx _ st (I_BrTable ls def) = do
  st1 <- sPopMatch cx VT_I32 st
  frs <- mapM (labelAt st1) (ls ++ [def])
  let arity fr = length (targetTypes fr)
  case frs of
    [] -> Left "br_table needs at least its default label"
    (fr0 : _) ->
      if all (== arity fr0) (map arity frs)
        then Right ()
        else Left "br_table label arity mismatch"
  mapM_ (\fr -> peekMatch cx (targetTypes fr) st1) frs
  Right (st1 {stLive = False})
checkInstr cx cfg st I_Return = do
  st1 <- popsMatch cx (cfgResults cfg) st
  Right (st1 {stLive = False})
checkInstr cx _ st (I_Call f) = do
  sig <- sigAt cx f
  st1 <- popsMatch cx (ftParams sig) st
  Right (sPushVs (ftResults sig) st1)
-- Note [W281 tail-call result subtyping]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A tail call replaces the current frame, so its results are
-- delivered where the current function's results are expected.
-- The spec validates that delivery by subtyping -- exactly like
-- 'I_Return' popping against 'cfgResults' -- not by equality:
-- a callee returning @(ref $sub)@ (a declared-subtype, non-null
-- reference) satisfies a caller declared to return
-- @(ref null $super)@, while the converse, an arity change, or an
-- unrelated type refuses.  The historic @==@ check refused the
-- valid subtype shape; 'tailResultsSub' is the shared predicate.
checkInstr cx cfg st (I_ReturnCall f) = do
  sig <- sigAt cx f
  st1 <- popsMatch cx (ftParams sig) st
  if tailResultsSub cx sig cfg
    then Right (st1 {stLive = False})
    else Left "return_call signature mismatch"
checkInstr cx _ st (I_CallRef t) = do
  sig <- funcSigAt cx "call_ref" t
  (_, st1) <- popRefOp cx "call_ref" (\r -> heapSub cx (rtHeap r) (HT_Var t)) st
  st2 <- popsMatch cx (ftParams sig) st1
  Right (sPushVs (ftResults sig) st2)
checkInstr cx cfg st (I_ReturnCallRef t) = do
  sig <- funcSigAt cx "return_call_ref" t
  (_, st1) <- popRefOp cx "return_call_ref" (\r -> heapSub cx (rtHeap r) (HT_Var t)) st
  st2 <- popsMatch cx (ftParams sig) st1
  if tailResultsSub cx sig cfg
    then Right (st2 {stLive = False})
    else Left "return_call_ref signature mismatch"
checkInstr cx _ st (I_RefNull h) = do
  checkHeapValid cx h
  Right (sPush (VT_Ref (RefType True h)) st)
checkInstr cx _ st (I_RefFunc f) = case totalIndexVer (cxTypeIdx cx) (fromIntegral f) of
  Just ti -> Right (sPush (VT_Ref (RefType False (HT_Var ti))) st)
  Nothing -> Left "ref.func index out of range"
checkInstr cx _ st I_RefIsNull = do
  (_, st1) <- popRefOp cx "ref.is_null" (const True) st
  Right (sPush VT_I32 st1)
checkInstr cx _ st I_RefI31 = do
  st1 <- sPopMatch cx VT_I32 st
  Right (sPush (VT_Ref (RefType False HT_I31)) st1)
checkInstr cx _ st I_I31GetS = do
  (_, st1) <- popRefOp cx "i31.get_s" (\r -> heapSub cx (rtHeap r) HT_I31) st
  Right (sPush VT_I32 st1)
checkInstr cx _ st I_I31GetU = do
  (_, st1) <- popRefOp cx "i31.get_u" (\r -> heapSub cx (rtHeap r) HT_I31) st
  Right (sPush VT_I32 st1)
checkInstr cx _ st I_AnyConvertExtern = do
  (mr, st1) <- popRefOp cx "any.convert_extern" (\r -> heapSub cx (rtHeap r) HT_Extern) st
  case mr of
    Nothing -> Right (sPush (VT_Ref (RefType True HT_Any)) st1)
    Just r -> Right (sPush (VT_Ref (RefType (rtNullable r) HT_Any)) st1)
checkInstr cx _ st I_ExternConvertAny = do
  (mr, st1) <- popRefOp cx "extern.convert_any" (\r -> heapSub cx (rtHeap r) HT_Any) st
  case mr of
    Nothing -> Right (sPush (VT_Ref (RefType True HT_Extern)) st1)
    Just r -> Right (sPush (VT_Ref (RefType (rtNullable r) HT_Extern)) st1)
-- See Note [WASI linear-memory operators] in 'WasmGcAst': every
-- memory access requires a declared linear memory.
checkInstr cx _ st (I_I32Load align _) = do
  requireMem cx "i32.load"
  checkMemArgW289 "i32.load" align 2
  st1 <- sPopMatch cx VT_I32 st
  Right (sPush VT_I32 st1)
checkInstr cx _ st (I_I64Load align _) = do
  requireMem cx "i64.load"
  checkMemArgW289 "i64.load" align 3
  st1 <- sPopMatch cx VT_I32 st
  Right (sPush VT_I64 st1)
checkInstr cx _ st (I_I32Load8U align _) = do
  requireMem cx "i32.load8_u"
  checkMemArgW289 "i32.load8_u" align 0
  st1 <- sPopMatch cx VT_I32 st
  Right (sPush VT_I32 st1)
checkInstr cx _ st (I_I32Store align _) = do
  requireMem cx "i32.store"
  checkMemArgW289 "i32.store" align 2
  st1 <- sPopMatch cx VT_I32 st
  sPopMatch cx VT_I32 st1
checkInstr cx _ st (I_I64Store align _) = do
  requireMem cx "i64.store"
  checkMemArgW289 "i64.store" align 3
  st1 <- sPopMatch cx VT_I64 st
  sPopMatch cx VT_I32 st1
checkInstr cx _ st (I_I32Store8 align _) = do
  requireMem cx "i32.store8"
  checkMemArgW289 "i32.store8" align 0
  st1 <- sPopMatch cx VT_I32 st
  sPopMatch cx VT_I32 st1
checkInstr cx _ st I_MemorySize = do
  requireMem cx "memory.size"
  Right (sPush VT_I32 st)
checkInstr cx _ st I_MemoryGrow = do
  requireMem cx "memory.grow"
  st1 <- sPopMatch cx VT_I32 st
  Right (sPush VT_I32 st1)
checkInstr cx _ st (I_StructNew t) = do
  fs <- structFields cx "struct.new" t
  st1 <- popsMatch cx (map (unpackStorage . ftStorage) fs) st
  Right (sPush (VT_Ref (RefType False (HT_Var t))) st1)
checkInstr cx _ st (I_StructNewDefault t) = do
  fs <- structFields cx "struct.new_default" t
  if all defaultable fs
    then Right (sPush (VT_Ref (RefType False (HT_Var t))) st)
    else Left "struct.new_default of non-defaultable field"
checkInstr cx _ st (I_StructGet t f) = do
  fld <- structField cx "struct.get" t f
  v <- case ftStorage fld of
    ST_Val x -> Right x
    _ -> Left "struct.get of packed field (use get_s/get_u)"
  (_, st1) <- popRefOp cx "struct.get" (nonNullSub cx t) st
  Right (sPush v st1)
checkInstr cx _ st (I_StructGetS t f) = do
  fld <- structField cx "struct.get_s" t f
  packedOnly "struct.get_s" fld
  (_, st1) <- popRefOp cx "struct.get_s" (nonNullSub cx t) st
  Right (sPush VT_I32 st1)
checkInstr cx _ st (I_StructGetU t f) = do
  fld <- structField cx "struct.get_u" t f
  packedOnly "struct.get_u" fld
  (_, st1) <- popRefOp cx "struct.get_u" (nonNullSub cx t) st
  Right (sPush VT_I32 st1)
checkInstr cx _ st (I_StructSet t f) = do
  fld <- structField cx "struct.set" t f
  if ftMut fld
    then do
      st1 <- sPopMatch cx (unpackStorage (ftStorage fld)) st
      (_, st2) <- popRefOp cx "struct.set" (nonNullSub cx t) st1
      Right st2
    else Left "struct.set of immutable field"
checkInstr cx _ st (I_ArrayNew t) = do
  fld <- arrayField cx "array.new" t
  st1 <- popsMatch cx [unpackStorage (ftStorage fld), VT_I32] st
  Right (sPush (VT_Ref (RefType False (HT_Var t))) st1)
checkInstr cx _ st (I_ArrayNewDefault t) = do
  fld <- arrayField cx "array.new_default" t
  if defaultable fld
    then do
      st1 <- sPopMatch cx VT_I32 st
      Right (sPush (VT_Ref (RefType False (HT_Var t))) st1)
    else Left "array.new_default of non-defaultable element"
checkInstr cx _ st (I_ArrayGet t) = do
  fld <- arrayField cx "array.get" t
  v <- case ftStorage fld of
    ST_Val x -> Right x
    _ -> Left "array.get of packed field (use get_s/get_u)"
  st1 <- sPopMatch cx VT_I32 st
  (_, st2) <- popRefOp cx "array.get" (nonNullSub cx t) st1
  Right (sPush v st2)
checkInstr cx _ st (I_ArrayGetS t) = do
  fld <- arrayField cx "array.get_s" t
  packedOnly "array.get_s" fld
  st1 <- sPopMatch cx VT_I32 st
  (_, st2) <- popRefOp cx "array.get_s" (nonNullSub cx t) st1
  Right (sPush VT_I32 st2)
checkInstr cx _ st (I_ArrayGetU t) = do
  fld <- arrayField cx "array.get_u" t
  packedOnly "array.get_u" fld
  st1 <- sPopMatch cx VT_I32 st
  (_, st2) <- popRefOp cx "array.get_u" (nonNullSub cx t) st1
  Right (sPush VT_I32 st2)
checkInstr cx _ st (I_ArraySet t) = do
  fld <- arrayField cx "array.set" t
  if ftMut fld
    then do
      -- Operands are @[array, i32 index, value]@, value on top;
      -- 'popsMatch' takes the last entry as the top of the stack.
      st1 <- popsMatch cx [VT_I32, unpackStorage (ftStorage fld)] st
      (_, st2) <- popRefOp cx "array.set" (nonNullSub cx t) st1
      Right st2
    else Left "array.set of immutable field"
checkInstr cx _ st I_ArrayLen = do
  (_, st1) <- popRefOp cx "array.len" (arrayRef cx) st
  Right (sPush VT_I32 st1)
checkInstr cx _ st (I_RefTest rt) = do
  checkRefValid cx rt
  (_, st1) <- popRefOp cx "ref.test" (\r -> castCompatible cx (rtHeap r) (rtHeap rt)) st
  Right (sPush VT_I32 st1)
checkInstr cx _ st (I_RefCast rt) = do
  checkRefValid cx rt
  (_, st1) <- popRefOp cx "ref.cast" (\r -> castCompatible cx (rtHeap r) (rtHeap rt)) st
  Right (sPush (VT_Ref rt) st1)
-- Note [Br_on_cast narrows its source bound]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'I_BrOnCast' carries @(label, source rt1, target rt2)@ following
-- the tag-dispatch convention of 'probeHeapModule' (@stgDispatch@
-- narrows @any@ to @$ConStruct@): the operand is tested against the
-- narrow target while typed at the wide source bound. The checker
-- enforces three static rules beyond the label arity and heap-scope
-- checks. First, the target must narrow the source
-- (@refSub cx rt2 rt1@, the reference-type analogue of
-- 'checkBrOnCastEdge' admitting an edge only when the target equals
-- the source or lists it among its transitive supertypes): a test
-- for an unrelated or wider type can never succeed and is ill-typed.
-- Second, the popped operand must fit the source bound
-- (@refSub cx r rt1@, exactly like every other instruction's operand
-- check): an operand outside the bound -- an extern reference, an
-- @i31@, or a heap value from a disjoint hierarchy -- is ill-typed.
-- The label itself keeps the documented arity-1 contract (of any
-- single type) and the fallthrough pushes @(ref null rt2-heap)@.
--
-- Note [W286 br_on_cast label and fallthrough types]: two halves of
-- that contract were unsound. First, the label type was never
-- compared with the cast target, so a branch delivering @(ref null
-- $sub)@ into an @i32@ label verified here while every engine
-- refuses it; the label's single target type must now be a
-- supertype of @rt2@ (the branched value), exactly the delivery
-- rule 'peekMatch' applies to a plain branch. Second, the
-- fallthrough pushed the narrowed target type, so code after a
-- failed cast could read fields only the subtype declares; the
-- fallthrough value is the original operand, typed at the source
-- bound @rt1@, and that is what now pushes. The dispatch shapes in
-- 'MstgToWasmGc' drop the fallthrough immediately, so they are
-- unaffected. See Note [W286 br_on_cast label and fallthrough
-- types].
checkInstr cx _ st (I_BrOnCast l rt1 rt2) = do
  fr <- labelAt st l
  case targetTypes fr of
    [t]
      | valSub cx (VT_Ref rt2) t -> Right ()
      | otherwise -> Left "br_on_cast label type mismatch"
    _ -> Left "br_on_cast label must have arity 1"
  checkRefValid cx rt1
  checkRefValid cx rt2
  if refSub cx rt2 rt1
    then Right ()
    else Left "br_on_cast target is not a subtype of source"
  (_, st1) <- popRefOp cx "br_on_cast" (\r -> refSub cx r rt1) st
  Right (sPush (VT_Ref rt1) st1)
checkInstr cx _ st I_I32Add = alu2 cx st VT_I32
checkInstr cx _ st I_I32Sub = alu2 cx st VT_I32
checkInstr cx _ st I_I32Mul = alu2 cx st VT_I32
checkInstr cx _ st I_I32DivS = alu2 cx st VT_I32
checkInstr cx _ st I_I32DivU = alu2 cx st VT_I32
checkInstr cx _ st I_I32RemS = alu2 cx st VT_I32
checkInstr cx _ st I_I32RemU = alu2 cx st VT_I32
checkInstr cx _ st I_I32And = alu2 cx st VT_I32
checkInstr cx _ st I_I32Or = alu2 cx st VT_I32
checkInstr cx _ st I_I32Xor = alu2 cx st VT_I32
checkInstr cx _ st I_I32Shl = alu2 cx st VT_I32
checkInstr cx _ st I_I32ShrS = alu2 cx st VT_I32
checkInstr cx _ st I_I32ShrU = alu2 cx st VT_I32
checkInstr cx _ st I_I32Rotl = alu2 cx st VT_I32
checkInstr cx _ st I_I32Rotr = alu2 cx st VT_I32
checkInstr cx _ st I_I32Clz = alu1 cx st VT_I32
checkInstr cx _ st I_I32Ctz = alu1 cx st VT_I32
checkInstr cx _ st I_I32Popcnt = alu1 cx st VT_I32
checkInstr cx _ st I_I32Eqz = alu10 cx st VT_I32
checkInstr cx _ st I_I32Eq = cmp2 cx st VT_I32
checkInstr cx _ st I_I32Ne = cmp2 cx st VT_I32
checkInstr cx _ st I_I32LtS = cmp2 cx st VT_I32
checkInstr cx _ st I_I32LtU = cmp2 cx st VT_I32
checkInstr cx _ st I_I32GtS = cmp2 cx st VT_I32
checkInstr cx _ st I_I32GtU = cmp2 cx st VT_I32
checkInstr cx _ st I_I32LeS = cmp2 cx st VT_I32
checkInstr cx _ st I_I32LeU = cmp2 cx st VT_I32
checkInstr cx _ st I_I32GeS = cmp2 cx st VT_I32
checkInstr cx _ st I_I32GeU = cmp2 cx st VT_I32
checkInstr cx _ st I_I64Add = alu2 cx st VT_I64
checkInstr cx _ st I_I64Sub = alu2 cx st VT_I64
checkInstr cx _ st I_I64Mul = alu2 cx st VT_I64
checkInstr cx _ st I_I64DivS = alu2 cx st VT_I64
checkInstr cx _ st I_I64DivU = alu2 cx st VT_I64
checkInstr cx _ st I_I64RemS = alu2 cx st VT_I64
checkInstr cx _ st I_I64RemU = alu2 cx st VT_I64
checkInstr cx _ st I_I64And = alu2 cx st VT_I64
checkInstr cx _ st I_I64Or = alu2 cx st VT_I64
checkInstr cx _ st I_I64Xor = alu2 cx st VT_I64
checkInstr cx _ st I_I64Shl = alu2 cx st VT_I64
checkInstr cx _ st I_I64ShrS = alu2 cx st VT_I64
checkInstr cx _ st I_I64ShrU = alu2 cx st VT_I64
checkInstr cx _ st I_I64Clz = alu1 cx st VT_I64
checkInstr cx _ st I_I64Ctz = alu1 cx st VT_I64
checkInstr cx _ st I_I64Popcnt = alu1 cx st VT_I64
checkInstr cx _ st I_I64Eqz = alu10 cx st VT_I64
checkInstr cx _ st I_I64Eq = cmp2 cx st VT_I64
checkInstr cx _ st I_I64Ne = cmp2 cx st VT_I64
checkInstr cx _ st I_I64LtS = cmp2 cx st VT_I64
checkInstr cx _ st I_I64LtU = cmp2 cx st VT_I64
checkInstr cx _ st I_I64GtS = cmp2 cx st VT_I64
checkInstr cx _ st I_I64GtU = cmp2 cx st VT_I64
checkInstr cx _ st I_I64LeS = cmp2 cx st VT_I64
checkInstr cx _ st I_I64LeU = cmp2 cx st VT_I64
checkInstr cx _ st I_I64GeS = cmp2 cx st VT_I64
checkInstr cx _ st I_I64GeU = cmp2 cx st VT_I64
checkInstr cx _ st I_I64ExtendI32S = alu10r cx st VT_I32 VT_I64
checkInstr cx _ st I_I64ExtendI32U = alu10r cx st VT_I32 VT_I64
checkInstr cx _ st I_I32WrapI64 = alu10 cx st VT_I64
checkInstr cx _ st I_F64Add = alu2 cx st VT_F64
checkInstr cx _ st I_F64Sub = alu2 cx st VT_F64
checkInstr cx _ st I_F64Mul = alu2 cx st VT_F64
checkInstr cx _ st I_F64Div = alu2 cx st VT_F64
checkInstr cx _ st I_F64Sqrt = alu1 cx st VT_F64
checkInstr cx _ st I_F64Neg = alu1 cx st VT_F64
checkInstr cx _ st I_F64Abs = alu1 cx st VT_F64
checkInstr cx _ st I_F64Ceil = alu1 cx st VT_F64
checkInstr cx _ st I_F64Floor = alu1 cx st VT_F64
checkInstr cx _ st I_F64Trunc = alu1 cx st VT_F64
checkInstr cx _ st I_F64Nearest = alu1 cx st VT_F64
checkInstr cx _ st I_F64Eq = cmp2 cx st VT_F64
checkInstr cx _ st I_F64Ne = cmp2 cx st VT_F64
checkInstr cx _ st I_F64Lt = cmp2 cx st VT_F64
checkInstr cx _ st I_F64Gt = cmp2 cx st VT_F64
checkInstr cx _ st I_F64Le = cmp2 cx st VT_F64
checkInstr cx _ st I_F64Ge = cmp2 cx st VT_F64
checkInstr cx _ st I_F64ConvertSI64 = alu10r cx st VT_I64 VT_F64
checkInstr cx _ st I_F64ConvertUI64 = alu10r cx st VT_I64 VT_F64
checkInstr cx _ st I_I64TruncSF64 = alu10r cx st VT_F64 VT_I64
checkInstr cx _ st I_I64TruncUF64 = alu10r cx st VT_F64 VT_I64
checkInstr cx _ st I_I64ReinterpretF64 = alu10r cx st VT_F64 VT_I64
checkInstr cx _ st I_F64ReinterpretI64 = alu10r cx st VT_I64 VT_F64

-- | @[t] -> [t]@.
alu1 :: Ctx -> St -> ValType -> Either String St
alu1 cx st t = do
  st1 <- sPopMatch cx t st
  Right (sPush t st1)

-- | @[t t] -> [t]@.
alu2 :: Ctx -> St -> ValType -> Either String St
alu2 cx st t = do
  st1 <- popsMatch cx [t, t] st
  Right (sPush t st1)

-- | @[t t] -> [i32]@ comparisons.
cmp2 :: Ctx -> St -> ValType -> Either String St
cmp2 cx st t = do
  st1 <- popsMatch cx [t, t] st
  Right (sPush VT_I32 st1)

-- | @[t] -> [i32]@ tests (eqz).
alu10 :: Ctx -> St -> ValType -> Either String St
alu10 cx st t = do
  st1 <- sPopMatch cx t st
  Right (sPush VT_I32 st1)

-- | @[a] -> [b]@ conversions.
alu10r :: Ctx -> St -> ValType -> ValType -> Either String St
alu10r cx st a b = do
  st1 <- sPopMatch cx a st
  Right (sPush b st1)

-- | Look up a local variable type.
localAt :: Cfg -> Word32 -> Either String ValType
localAt cfg i = case totalIndexVer (cfgLocals cfg) (fromIntegral i) of
  Just v -> Right v
  Nothing -> Left "local index out of range"

-- | Look up a global's mutability and type.
globalAt :: Ctx -> Word32 -> Either String (Bool, ValType)
globalAt cx i = case totalIndexVer (cxGlobals cx) (fromIntegral i) of
  Just v -> Right v
  Nothing -> Left "global index out of range"

-- | Look up a function type by type index.
funcSigAt :: Ctx -> String -> Word32 -> Either String FuncType
funcSigAt cx what t = case lookupSub cx t of
  Just s -> case stComp s of
    CT_Func sig -> Right sig
    _ -> Left (what ++ ": type is not a function type")
  Nothing -> Left (what ++ ": type index out of range")

-- | All struct fields of a struct type.
structFields :: Ctx -> String -> Word32 -> Either String [FieldType]
structFields cx what t = do
  s <- maybe (Left (what ++ ": type index out of range")) Right (lookupSub cx t)
  case stComp s of
    CT_Struct fs -> Right fs
    _ -> Left (what ++ ": type is not a struct type")

-- | Require a field to be packed.
packedOnly :: String -> FieldType -> Either String ()
packedOnly what f = case ftStorage f of
  ST_Val _ -> Left (what ++ " of unpacked field (use plain get)")
  _ -> Right ()

-- | A reference to an array (abstract or concrete).
arrayRef :: Ctx -> RefType -> Bool
arrayRef cx r = case rtHeap r of
  HT_Array -> True
  HT_Eq -> False
  HT_Any -> False
  HT_Var t -> compKind cx t == Just ArrayK
  _ -> False

-- ---------------------------------------------------------------------------
-- Module checking (shared by both entry points)
-- ---------------------------------------------------------------------------

-- Note [W194-07 declaration-site heap scopes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'checkSub' fails closed on cyclic supertype edges (every supertype
-- must strictly precede its subtype, so no cycle survives parsing)
-- and 'checkHeapValid' fails closed on dangling heap immediates that
-- occur inside instruction bodies, but neither sees heap references
-- that occur only in *declared* positions: a struct field, a function
-- signature slot, a global type, or an import signature can name a
-- type index that is never defined, and no body ever forces
-- 'heapSub' to look at it.  Real engines reject such modules at
-- validation ("unknown type"), so 'checkScopes' walks every declared
-- composite, import signature, and global type -- plus the 'BT_Val'
-- annotations threaded through 'resolveBT' -- refusing the first
-- dangling heap index fail-closed with the same diagnostic as
-- 'checkHeapValid'.  Cyclic edges keep the existing 'checkSub'
-- refusal; this Note covers the declaration-site dangling half.

-- | Every reference type mentioned by a value type.
valRefs :: ValType -> [RefType]
valRefs (VT_Ref r) = [r]
valRefs _ = []

-- | Every reference type mentioned by a storage type.
storageRefs :: StorageType -> [RefType]
storageRefs (ST_Val v) = valRefs v
storageRefs _ = []

-- | Every reference type mentioned by one composite definition.
compositeRefs :: CompositeType -> [RefType]
compositeRefs (CT_Struct fs) = concatMap (storageRefs . ftStorage) fs
compositeRefs (CT_Array f) = storageRefs (ftStorage f)
compositeRefs (CT_Func (FuncType ps rs)) = concatMap valRefs (ps ++ rs)

-- Note [Declaration-site reference bounds and import compatibility]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'checkScopes' bounds every concrete heap index named in a
-- declared position and refuses non-null references to empty heap
-- types there (See Note [Non-null empty-heap references in the byte
-- verifier]). 'checkImportCompat' refuses the same
-- @(module, name)@ pair imported twice with incompatible
-- signatures: two host bindings for one import name with different
-- function types cannot both be honoured at link time, so the
-- module refuses fail-closed instead of letting the later import
-- silently shadow the earlier (See Note [Declaration-site reference
-- bounds and import compatibility]).

-- | Refuse dangling heap indices and non-null empty-heap references
-- in every declared position: each type-section composite, each
-- import signature, and each global type (See Note [W194-07
-- declaration-site heap scopes]; See Note [Declaration-site
-- reference bounds and import compatibility]).
checkScopes :: [SubType] -> [WasmImport] -> [WasmGlobal] -> Either String ()
checkScopes flat imps gs = mapM_ checkRef allRefs
  where
    allRefs =
      concatMap (compositeRefs . stComp) flat
        ++ concatMap importRefs imps
        ++ concatMap (valRefs . wgType) gs
    importRefs w =
      let FuncType ps rs = wiType w
       in concatMap valRefs (ps ++ rs)
    checkRef r = case rtHeap r of
      HT_Var t
        | fromIntegral t < length flat -> checkEmpty r
        | otherwise -> Left "heap type index out of range"
      _ -> checkEmpty r
    checkEmpty r
      | rtNullable r = Right ()
      | otherwise = case rtHeap r of
          HT_NoFunc -> Left "non-null reference to empty heap type"
          HT_NoExtern -> Left "non-null reference to empty heap type"
          _ -> Right ()

-- | Refuse duplicate imports of one @(module, name)@ pair: with an
-- incompatible signature, or at all -- an exact repeat is a second
-- binding for one canonical import key and refuses like the
-- canonical writer's duplicate-import gate (See Note [W282
-- rec-group prefix subtyping and import uniqueness]).
checkImportCompat :: [WasmImport] -> Either String ()
checkImportCompat = go []
  where
    go _ [] = Right ()
    go seen (w : ws) = case lookup (wiModule w, wiName w) seen of
      Just sig
        | sig == wiType w ->
            Left ("duplicate import " ++ wiModule w ++ "." ++ wiName w)
        | otherwise ->
            Left
              ( "incompatible import signature for duplicate import "
                  ++ wiModule w ++ "." ++ wiName w
              )
      Nothing -> go (((wiModule w, wiName w), wiType w) : seen) ws

-- | Check a whole module and produce its summary.
checkModule :: WasmModule -> Either String WasmModuleSummary
checkModule mod_ = do
  let flat = flattenTypes (wmTypes mod_)
  -- See Note [W276 supertype and rec-group fuzz hardening].
  if any (\(RecGroup ss) -> null ss) (wmTypes mod_)
    then Left "empty rec group"
    else Right ()
  checkRecScopes (wmTypes mod_)
  mapM_ (\(i, s) -> checkSub flat i s) (zip [0 ..] flat)
  checkScopes flat (wmImports mod_) (wmGlobals mod_)
  checkImportCompat (wmImports mod_)
  if length (wmMems mod_) > 1
    then Left "at most one linear memory is modeled"
    else Right ()
  mapM_ checkMem (wmMems mod_)
  let nImp = length (wmImports mod_)
      nDef = length (wmFuncs mod_)
  defSigs <- mapM (definedSig flat) (wmFuncs mod_)
  tagSigs <- mapM (tagSig flat) (wmTags mod_)
  let cx0 =
        Ctx
          flat
          (map wiType (wmImports mod_) ++ defSigs)
          (importTypeIdxs flat (wmImports mod_) ++ map wfTypeIdx (wmFuncs mod_))
          (map (\g -> (wgMut g, wgType g)) (wmGlobals mod_))
          (length (wmMems mod_))
          tagSigs
  mapM_ (checkExport nImp nDef (length (wmGlobals mod_)) (length (wmMems mod_))) (wmExports mod_)
  let expNames = [n | ExpFunc n _ <- wmExports mod_] ++ [n | ExpGlobal n _ <- wmExports mod_] ++ [n | ExpMem n _ <- wmExports mod_]
  if length (nub expNames) == length expNames
    then Right ()
    else Left "duplicate export name"
  checkStart cx0 nImp nDef (wmStart mod_)
  mapM_ (checkElemFuncs (nImp + nDef)) (wmElems mod_)
  mapM_ (checkGlobal cx0) (zip [0 ..] (wmGlobals mod_))
  mapM_ (uncurry (checkFunc cx0)) (zip defSigs (wmFuncs mod_))
  checkCoverage mod_
  Right
    WasmModuleSummary
      { sumTypeCount = length flat,
        sumFuncCount = nImp + nDef,
        sumExports = map (summaryExport cx0 (wmGlobals mod_)) (wmExports mod_),
        sumElemFuncs = sort (nub (concatMap weFuncIdxs (wmElems mod_)))
      }

-- | Resolve one exception tag to its payload signature: the type
-- index must name a function type with no results
-- (See Note [WasmGC exceptions and tags] in 'WasmGcAst').
tagSig :: [SubType] -> WasmTag -> Either String FuncType
tagSig flat tg = case totalIndexVer flat (fromIntegral (wtTypeIdx tg)) of
  Nothing -> Left "tag type index out of range"
  Just sub -> case stComp sub of
    CT_Func sig@(FuncType _ rs)
      | null rs -> Right sig
      | otherwise -> Left "tag type must have no results"
    _ -> Left "tag type is not a function type"

-- | Check one linear-memory definition: a single memory is
-- modeled (See Note [WASI linear-memory operators] in 'WasmGcAst'),
-- and its bounds must be well-formed 64 KiB pages.
checkMem :: WasmMem -> Either String ()
checkMem m
  | memMinPages m < 1 = Left "memory must declare at least one page"
  | memMaxPages m < memMinPages m = Left "memory max below min"
  | memMaxPages m > 65536 = Left "memory exceeds 65536 pages"
  | otherwise = Right ()

-- Note [W276 supertype and rec-group fuzz hardening]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Corrupt type sections can declare edges the precedes-only check
-- accepted: a @sub@ naming two (or duplicate) supertypes, a subtype
-- extending a @final@ type (a bare composite is final, so every
-- ordinary base type was extendable), and an empty @rec@ group
-- (@0x4E 0x00@) contributing no types at all. Real engines refuse
-- all three. 'checkSub' now refuses more than one declared
-- supertype and any final supertype, in addition to the existing
-- strict-precedes rule that already fails closed on self and
-- cyclic supertype edges (mutually-recursive /field/ references
-- inside a @rec@ group remain valid and are unaffected: only
-- /supertype/ edges must precede). 'pTypeEntry' refuses an empty
-- byte-level @rec@ group and 'checkModule' refuses an empty AST
-- 'RecGroup', so both entry points fail closed. Truncated LEB128
-- immediates and out-of-range struct field indices already refused
-- through 'WasmGcLeb128' canonical decoders and 'structField';
-- the w276 triad pins those refusals (live and dead code) so a
-- future refactor cannot silently reopen them.

-- Note [W279 rec-group forward-reference refusal]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'checkScopes' bounds heap indices but allowed a definition in
-- one @rec@ group to name a type in a /later/ group (a singleton
-- struct field referencing the next singleton), which the spec
-- forbids: a heap reference inside the type section may target
-- its own group (in any member position, so mutual recursion
-- inside one explicit group stays valid) or an earlier group,
-- never a later one. References outside the type section
-- (imports, globals, bodies) keep the whole-table scope. The
-- byte parser assembles groups in file order, so this one check
-- covers both entry points. See Note [W279 rec-group
-- forward-reference refusal].
--
-- Note [W283 supertype rec-group scope]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'checkRecScopes' scoped composite heap references but left
-- supertype edges to 'checkSub' index arithmetic alone; a
-- supertype naming a later group now refuses at the same
-- rec-group gate with its own diagnostic, so multi-module type
-- tables assembled group-by-group fail closed on forward
-- supertype edges regardless of check order (See Note [W283
-- supertype rec-group scope]).

-- | Refuse a type-section heap reference to a later @rec@ group.
checkRecScopes :: [RecGroup] -> Either String ()
checkRecScopes groups = mapM_ checkSubRefs entries
  where
    starts = scanl (+) 0 [length ss | RecGroup ss <- groups]
    indexed = zip3 [0 :: Int ..] starts groups
    groupOf = Map.fromList
      [ (start + k, gi)
      | (gi, start, RecGroup ss) <- indexed
      , k <- [0 .. length ss - 1]
      ]
    entries =
      [ (gi, s)
      | (gi, _, RecGroup ss) <- indexed
      , s <- ss
      ]
    -- See Note [W283 supertype rec-group scope]: supertype edges
    -- are scoped here too, not only by 'checkSub' index order, so
    -- a forward supertype crossing a group boundary refuses at
    -- the rec-group gate whichever check runs first.
    checkSubRefs (gi, s) =
      mapM_ (checkRef gi) (compositeRefs (stComp s))
        >> mapM_ (checkSuperRef gi) (stSupers s)
    checkRef gi r = case rtHeap r of
      HT_Var t
        | Just gj <- Map.lookup (fromIntegral t) groupOf
        , gj > gi ->
            Left "heap type reference to later rec group"
      _ -> Right ()
    checkSuperRef gi t = case Map.lookup (fromIntegral t) groupOf of
      Just gj
        | gj > gi -> Left "supertype type reference to later rec group"
      _ -> Right ()

-- Note [W282 rec-group prefix subtyping and import uniqueness]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'checkSub' pinned only the supertype's kind and finality, so a
-- subtype whose payload disagreed with its supertype -- fewer
-- struct fields than the parent, a parent field retyped or made
-- mutable, a mutable array element retyped, a function supertype
-- with different arity or variance -- verified here yet every
-- engine refuses it ("sub type must match super type").  The
-- payload half now refuses fail-closed: struct subtypes repeat
-- the parent fields as a prefix (the only encoding 'structField'
-- indexes), each prefix field keeps the parent's mutability and,
-- for immutable fields, a storage subtype of the parent's (for
-- mutable fields, the identical storage); an array subtype keeps
-- the element mutability with the same mutable/immutable rule;
-- a function subtype keeps both arities, with parameters
-- contravariant and results covariant over the declared-supertype
-- closure.  Exact-duplicate @(module, name)@ imports refuse too:
-- the canonical writer refuses every duplicate import key
-- (See Note [W276 deterministic multi-module linking] in
-- 'WasmGcBinaryWriter'), so the verifier no longer lets an exact
-- repeat shadow the first binding.  A supertype inside the same
-- rec group (earlier member) stays valid, matching wasmtime.
-- See Note [W282 rec-group prefix subtyping and import uniqueness].
--
-- | Check one subtype: at most one supertype, supertypes precede
-- it, are non-final, kinds match, and the payload is a subtype of
-- the supertype payload (See Note [W276 supertype and rec-group
-- fuzz hardening]; See Note [W282 rec-group prefix subtyping and
-- import uniqueness]).
checkSub :: [SubType] -> Int -> SubType -> Either String ()
checkSub flat i s
  | length (stSupers s) > 1 = Left "at most one supertype per subtype"
  | otherwise = mapM_ checkSuper (stSupers s)
  where
    cx = Ctx flat [] [] [] 0 []
    checkSuper sup
      | fromIntegral sup < i = case totalIndexVer flat (fromIntegral sup) of
          Just supS
            | kindOf (stComp supS) /= kindOf (stComp s) ->
                Left "supertype kind mismatch"
            | stFinal supS -> Left "supertype is final subtype"
            | not (compSub (stComp s) (stComp supS)) ->
                Left "subtype does not match supertype"
            | otherwise -> Right ()
          Nothing -> Left "supertype index must precede subtype"
      | otherwise = Left "supertype index must precede subtype"
    kindOf :: CompositeType -> Int
    kindOf (CT_Struct _) = 0
    kindOf (CT_Array _) = 1
    kindOf (CT_Func _) = 2
    storageSub :: StorageType -> StorageType -> Bool
    storageSub (ST_Val a) (ST_Val b) = valSub cx a b
    storageSub ST_Pack8 ST_Pack8 = True
    storageSub ST_Pack16 ST_Pack16 = True
    storageSub _ _ = False
    fieldSub :: FieldType -> FieldType -> Bool
    fieldSub f g
      | ftMut f /= ftMut g = False
      | ftMut g = ftStorage f == ftStorage g
      | otherwise = storageSub (ftStorage f) (ftStorage g)
    compSub :: CompositeType -> CompositeType -> Bool
    compSub (CT_Struct fs) (CT_Struct gs) =
      length gs <= length fs && and (zipWith fieldSub fs gs)
    compSub (CT_Array f) (CT_Array g) = fieldSub f g
    compSub (CT_Func (FuncType ps rs)) (CT_Func (FuncType qs ss)) =
      length ps == length qs
        && length rs == length ss
        && and (zipWith (\a b -> valSub cx b a) ps qs)
        && and (zipWith (valSub cx) rs ss)
    compSub _ _ = False

-- | Resolve a defined function's signature.
definedSig :: [SubType] -> WasmFunc -> Either String FuncType
definedSig flat f = case totalIndexVer flat (fromIntegral (wfTypeIdx f)) of
  Just sub -> case stComp sub of
    CT_Func sig -> Right sig
    _ -> Left "function type is not a function type"
  Nothing -> Left "function type index out of range"

-- | Check an export index is in range.
checkExport :: Int -> Int -> Int -> Int -> WasmExport -> Either String ()
checkExport nImp nDef nGlob nMem e = case e of
  ExpFunc _ i
    | fromIntegral i < nImp + nDef -> Right ()
    | otherwise -> Left "export function index out of range"
  ExpGlobal _ i
    | fromIntegral i < nGlob -> Right ()
    | otherwise -> Left "export global index out of range"
  -- See Note [WASI linear-memory operators] in 'WasmGcAst'.
  ExpMem _ i
    | fromIntegral i < nMem -> Right ()
    | otherwise -> Left "export memory index out of range"

-- | Check the start function: in range with type @[] -> []@.
checkStart :: Ctx -> Int -> Int -> Maybe Word32 -> Either String ()
checkStart _ _ _ Nothing = Right ()
checkStart cx nImp nDef (Just s)
  | fromIntegral s < nImp + nDef = do
      sig <- sigAt cx s
      if sig == FuncType [] []
        then Right ()
        else Left "start function must have type [] -> []"
  | otherwise = Left "start function index out of range"

-- | Check element segment indices.
checkElemFuncs :: Int -> WasmElem -> Either String ()
checkElemFuncs total e = mapM_ check (weFuncIdxs e)
  where
    check f
      | fromIntegral f < total = Right ()
      | otherwise = Left "element function index out of range"

-- | Check a global: constant init expression of the declared type.
checkGlobal :: Ctx -> (Int, WasmGlobal) -> Either String ()
checkGlobal cx (i, g) = do
  let cfg = Cfg [] [wgType g] True
      cx' = cx {cxGlobals = take i (cxGlobals cx)}
      st0 = St [] True []
  st1 <- checkSeq cx' cfg st0 (wgInit g)
  if stLive st1 && stStack st1 == [Just (wgType g)]
    then Right ()
    else Left "global init type mismatch"

-- | Check a function body against its signature.
checkFunc :: Ctx -> FuncType -> WasmFunc -> Either String ()
checkFunc cx (FuncType ps rs) f =
  case runBody of
    Left e -> Left ("in " ++ wfName f ++ ": " ++ e)
    Right () -> Right ()
  where
    runBody = do
      mapM_ (checkRefValid cx) (concatMap valRefs (wfLocals f))
      let cfg = Cfg (ps ++ wfLocals f) rs False
          st0 = St [] True []
      st1 <- checkSeq cx cfg st0 (wfBody f)
      if stLive st1
        then
          if length (stStack st1) == length rs
            && and (zipWith (\v e -> matchOp cx v e) (stStack st1) (reverse rs))
            then Right ()
            else
              if length (stStack st1) /= length rs
                then
                  Left
                    ( "function body result arity mismatch: have "
                        ++ show (length (stStack st1))
                        ++ " want "
                        ++ show (length rs)
                    )
                else Left ("function body result type mismatch: have " ++ show (stStack st1) ++ " want " ++ show (reverse rs))
        else Right ()

-- | Check declarative coverage: every 'ref.func' target must be listed
-- in some element segment.
checkCoverage :: WasmModule -> Either String ()
checkCoverage mod_ = mapM_ check announced
  where
    bodies = map wfBody (wmFuncs mod_) ++ map wgInit (wmGlobals mod_)
    announced = nub (concatMap collectRefs bodies)
    listed = concatMap weFuncIdxs (wmElems mod_)
    check f
      | f `elem` listed = Right ()
      | otherwise = Left "ref.func without declarative element entry"

-- | Collect every 'ref.func' target in an instruction sequence.
collectRefs :: [Instr] -> [Word32]
collectRefs = concatMap go
  where
    go (I_RefFunc f) = [f]
    go (I_Block _ b) = collectRefs b
    go (I_Loop _ b) = collectRefs b
    go (I_If _ t e) = collectRefs t ++ collectRefs e
    go (I_TryTable _ _ b) = collectRefs b
    go _ = []

-- | Export summary entry: function signatures, @([], [type])@ for
-- globals, or @([], [])@ for the single linear memory (See Note [WASI
-- linear-memory operators] in 'WasmGcAst': memories carry no value
-- type, so the neutral signature is exact).
summaryExport :: Ctx -> [WasmGlobal] -> WasmExport -> (String, ([ValType], [ValType]))
summaryExport cx gs e = case e of
  ExpFunc n i -> case totalIndexVer (cxSigs cx) (fromIntegral i) of
    Just (FuncType ps rs) -> (n, (ps, rs))
    Nothing -> (n, ([], []))
  ExpGlobal n i -> case totalIndexVer gs (fromIntegral i) of
    Just g -> (n, ([], [wgType g]))
    Nothing -> (n, ([], []))
  ExpMem n _ -> (n, ([], []))

-- | Mirror of the writer's import-type assignment: resolve every
-- import to the flattened type index it would be encoded with.
importTypeIdxs :: [SubType] -> [WasmImport] -> [Word32]
importTypeIdxs flat imps = snd (go [] imps)
  where
    go acc [] = (acc, [])
    go acc (w : ws) = case findIdx (wiType w) (flat ++ acc) (0 :: Int) of
      Just i ->
        let (a, is) = go acc ws in (a, fromIntegral i : is)
      Nothing ->
        let s = SubType True [] (CT_Func (wiType w))
            (a, is) = go (acc ++ [s]) ws
         in (a, fromIntegral (length flat + length acc) : is)
    findIdx _ [] _ = Nothing
    findIdx sig (s : ss) i = case stComp s of
      CT_Func sig'
        | sig' == sig -> Just i
        | otherwise -> findIdx sig ss (i + 1)
      _ -> findIdx sig ss (i + 1)

-- Note [B11 linear verifier indexes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'declaredSupers' threads a growing @seen@ list tested with
-- 'elem' and concatenates subtrees with @(++)@ at every level,
-- 'checkCoverage' dedups with @nub@ and tests membership with
-- 'elem' per announced function, and 'importTypeIdxs' re-scans
-- @flat ++ acc@ with 'findIdx' per import while growing @acc@
-- the same way: each is quadratic in its table.  The B11
-- entry points keep every order, summary, and refusal
-- byte-identical while running one indexed pass each:
-- 'declaredSupersB11' threads a 'Set' worklist over a
-- position-indexed table, 'checkCoverageB11' builds the listed
-- set once, and 'importTypeIdxsB11' seeds a 'Map' from the
-- flattened table keyed by the derived 'Show' rendering (which
-- is injective on these types, so key equality coincides with
-- signature equality) and threads a count plus a reversed
-- @extra@ accumulator
-- (See Note [B11 linear verifier indexes]).

-- | Transitive declared supertypes of one flattened index as a
-- set, computed in one linear pass.  It takes the flattened
-- table directly (rather than a 'Ctx') so external census
-- passes need no context value.  Membership agrees with
-- 'declaredSupers' on every index
-- (See Note [B11 linear verifier indexes]).
declaredSupersB11 :: [SubType] -> Word32 -> Set.Set Word32
declaredSupersB11 flat t = Set.delete t (go Set.empty [t])
  where
    table :: Map.Map Word32 SubType
    table = Map.fromList (zip [(0 :: Word32) ..] flat)
    go :: Set.Set Word32 -> [Word32] -> Set.Set Word32
    go seen [] = seen
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = case Map.lookup x table of
          Nothing -> go (Set.insert x seen) xs
          Just s -> go (Set.insert x seen) (stSupers s ++ xs)

-- | Check declarative coverage in one indexed pass: every
-- 'ref.func' target must be listed in some element segment.
-- Contract and refusals match 'checkCoverage'
-- (See Note [B11 linear verifier indexes]).
checkCoverageB11 :: WasmModule -> Either String ()
checkCoverageB11 mod_ = mapM_ check (Set.toList announced)
  where
    bodies = map wfBody (wmFuncs mod_) ++ map wgInit (wmGlobals mod_)
    announced = Set.fromList (concatMap collectRefs bodies)
    listed = Set.fromList (concatMap weFuncIdxs (wmElems mod_))
    check f
      | Set.member f listed = Right ()
      | otherwise = Left "ref.func without declarative element entry"

-- | Mirror of the writer's import-type assignment in one linear
-- pass: resolve every import to the flattened type index it
-- would be encoded with.  Output is identical to
-- 'importTypeIdxs'
-- (See Note [B11 linear verifier indexes]).
importTypeIdxsB11 :: [SubType] -> [WasmImport] -> [Word32]
importTypeIdxsB11 flat imps = reverse idxRev
  where
    flatLen :: Int
    flatLen = length flat
    seed :: Map.Map String Word32
    seed = Map.fromListWith
      (\_ old -> old)
      [ (show sig, fromIntegral idx)
      | (sub, idx) <- zip flat [(0 :: Int) ..]
      , sig <- funcSigs (stComp sub)
      ]
    funcSigs :: CompositeType -> [FuncType]
    funcSigs comp = case comp of
      CT_Func sig -> [sig]
      CT_Struct _ -> []
      CT_Array _ -> []
    (_, _, idxRev) = go (seed, flatLen, []) (map wiType imps)
    -- | Total strict import indexing replacing the former lazy
    -- 'foldl' site; identical output on every input.
    go
      :: (Map.Map String Word32, Int, [Word32])
      -> [FuncType]
      -> (Map.Map String Word32, Int, [Word32])
    go acc [] = acc
    go (indexAcc, nextAcc, idxAcc) (sig : rest) =
      case Map.lookup (show sig) indexAcc of
        Just dense ->
          let acc' = (indexAcc, nextAcc, dense : idxAcc)
          in acc' `seq` go acc' rest
        Nothing ->
          let acc' =
                ( Map.insert (show sig) (fromIntegral nextAcc) indexAcc
                , nextAcc + 1
                , fromIntegral nextAcc : idxAcc
                )
          in acc' `seq` go acc' rest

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

-- | Transitive declared supertypes of one flattened index as a
-- set, computed in one indexed pass.  Agrees with
-- 'declaredSupersB11' (and as a set with 'declaredSupers') on
-- every index (See Note [B3 WasmGC Host FFI Perf]).
declaredSupersB3 :: [SubType] -> Word32 -> Set.Set Word32
declaredSupersB3 = declaredSupersB11

-- | Mirror of the writer's import-type assignment in one indexed
-- pass.  Output is identical to 'importTypeIdxs' and
-- 'importTypeIdxsB11' (See Note [B3 WasmGC Host FFI Perf]).
importTypeIdxsB3 :: [SubType] -> [WasmImport] -> [Word32]
importTypeIdxsB3 = importTypeIdxsB11

-- | Duplicate export-name check in one indexed pass: @duplicate
-- export name@ on the first repeated name.  Agrees with the
-- @nub@-length comparison in 'checkModule' on every module
-- (See Note [B3 WasmGC Host FFI Perf]).
checkExportDupesB3 :: [WasmExport] -> Either String ()
checkExportDupesB3 = go Set.empty
  where
    go :: Set.Set String -> [WasmExport] -> Either String ()
    go _ [] = Right ()
    go seen (e : rest)
      | Set.member (exportName e) seen = Left "duplicate export name"
      | otherwise = go (Set.insert (exportName e) seen) rest
    exportName :: WasmExport -> String
    exportName (ExpFunc n _) = n
    exportName (ExpGlobal n _) = n
    exportName (ExpMem n _) = n
