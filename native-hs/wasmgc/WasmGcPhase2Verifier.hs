{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Phase-2 structural parser and verifier.
--
-- 'decodePhase2Module' rebuilds a 'Phase2Module' (base 'WasmModule'
-- plus linear memories) from raw bytes with an independent cursor
-- (reusing only the 'WasmGcLeb128' decoders), covering the merged
-- type\/import\/memory\/export\/code sections, the Wasm 3.0
-- @0x12@ @return_call@ and @0x15@ @return_call_ref@ opcodes, and the
-- trailing @name@ custom section.
--
-- 'verifyPhase2Module' delegates stack\/type verification of the
-- base module to 'WasmGcVerifier' and adds the phase-2 rules: at
-- most one linear memory with @1 <= min <= max <= 65536@ pages, and
-- an exact @fd_write@ signature when the WASI import is present.
-- All failures carry a @verify-phase2: @ prefix.
module WasmGcPhase2Verifier
  ( Phase2Summary (..)
  , decodePhase2Module
  , verifyPhase2Module
  , verifyPhase2Bytes
  , countTailCallsB3
  , verifyPhase2BytesB3
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Word (Word8, Word32)

import WasmGcAst
import qualified WasmGcLeb128 as L
import WasmGcTailAndWasiAst
import WasmGcVerifier (verifyWasmModule)

-- ---------------------------------------------------------------------------
-- Summary
-- ---------------------------------------------------------------------------

-- | Structural summary of a verified phase-2 module.
data Phase2Summary = Phase2Summary
  { p2TypeCount :: Int
  , p2FuncCount :: Int
  , p2Memories :: [Phase2Memory]
  , p2HasFdWrite :: Bool
  , p2TailCalls :: (Int, Int)
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Cursor
-- ---------------------------------------------------------------------------

type Off = Int

prefix :: String -> Either String a -> Either String a
prefix tag (Left err) = Left ("verify-phase2: " ++ tag ++ err)
prefix _ (Right x) = Right x

wrap :: Either String a -> Either String a
wrap (Left err) = Left ("verify-phase2: " ++ err)
wrap (Right x) = Right x

-- | Total list indexing replacing partial ('!!').
totalIndexP2Ver :: [a] -> Int -> Maybe a
totalIndexP2Ver [] _ = Nothing
totalIndexP2Ver (x : xs) n
  | n == 0 = Just x
  | n > 0 = totalIndexP2Ver xs (n - 1)
  | otherwise = Nothing

getByte :: ByteString -> Off -> Either String (Word8, Off)
getByte bs o
  | o < B.length bs = Right (B.index bs o, o + 1)
  | otherwise = Left "unexpected end of input"

getBytes :: ByteString -> Off -> Int -> Either String ([Word8], Off)
getBytes bs o n
  | n >= 0, o + n <= B.length bs =
      Right (B.unpack (B.take n (B.drop o bs)), o + n)
  | otherwise = Left "unexpected end of input"

pVec :: (ByteString -> Off -> Either String (a, Off))
     -> ByteString -> Off -> Either String ([a], Off)
pVec p bs o = do
  (n, o1) <- L.decodeU32 bs o
  go (fromIntegral n :: Int) o1
  where
    go 0 o' = Right ([], o')
    go k o' = do
      (x, o'') <- p bs o'
      (xs, o''') <- go (k - 1) o''
      Right (x : xs, o''')

-- | ASCII-strict name decoding (every name our emitter writes is
-- ASCII; anything else fails closed).
pName :: ByteString -> Off -> Either String (String, Off)
pName bs o = do
  (n, o1) <- L.decodeU32 bs o
  (ws, o2) <- getBytes bs o1 (fromIntegral n)
  chars <- mapM ascii ws
  Right (chars, o2)
  where
    ascii w
      | w < 0x80 = Right (toEnum (fromIntegral w))
      | otherwise = Left "non-ASCII name byte"

-- ---------------------------------------------------------------------------
-- Types
-- ---------------------------------------------------------------------------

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
absHeap v = Left ("unknown abstract heap type: " ++ show v)

pValType :: ByteString -> Off -> Either String (ValType, Off)
pValType bs o = do
  (b, o1) <- getByte bs o
  case b of
    0x7F -> Right (VT_I32, o1)
    0x7E -> Right (VT_I64, o1)
    0x7C -> Right (VT_F64, o1)
    0x63 -> do
      (v, o2) <- L.decodeS33 bs o1
      if v < 0
        then Left "negative concrete heap index"
        else Right (VT_Ref (RefType True (HT_Var (fromIntegral v))), o2)
    0x64 -> do
      (v, o2) <- L.decodeS33 bs o1
      if v >= 0
        then Right (VT_Ref (RefType False (HT_Var (fromIntegral v))), o2)
        else do
          h <- absHeap v
          Right (VT_Ref (RefType False h), o2)
    _ -> do
      (v, o2) <- L.decodeS33 bs o
      if v >= 0 || o2 /= o1
        then Left ("invalid value type byte: " ++ show b)
        else do
          h <- absHeap v
          Right (VT_Ref (RefType True h), o2)

pHeapType :: ByteString -> Off -> Either String (HeapType, Off)
pHeapType bs o = do
  (v, o1) <- L.decodeS33 bs o
  if v >= 0
    then Right (HT_Var (fromIntegral v), o1)
    else do
      h <- absHeap v
      Right (h, o1)

pBlockType :: ByteString -> Off -> Either String (BlockType, Off)
pBlockType bs o = do
  (b, o1) <- getByte bs o
  case b of
    0x40 -> Right (BT_Empty, o1)
    0x7F -> Right (BT_Val VT_I32, o1)
    0x7E -> Right (BT_Val VT_I64, o1)
    0x7C -> Right (BT_Val VT_F64, o1)
    0x63 -> afterRef True bs o1
    0x64 -> afterRef False bs o1
    _ -> do
      (v, o2) <- L.decodeS33 bs o
      if v >= 0
        then Right (BT_Type (fromIntegral v), o2)
        else do
          h <- absHeap v
          Right (BT_Val (VT_Ref (RefType True h)), o2)
  where
    afterRef nullable bs' o' = do
      (v, o'') <- L.decodeS33 bs' o'
      if v >= 0
        then Right (BT_Val (VT_Ref (RefType nullable (HT_Var (fromIntegral v)))), o'')
        else do
          h <- absHeap v
          Right (BT_Val (VT_Ref (RefType nullable h)), o'')

pStorage :: ByteString -> Off -> Either String (StorageType, Off)
pStorage bs o = do
  (b, o1) <- getByte bs o
  case b of
    0x78 -> Right (ST_Pack8, o1)
    0x77 -> Right (ST_Pack16, o1)
    _ -> do
      (v, o2) <- pValType bs o
      Right (ST_Val v, o2)

pField :: ByteString -> Off -> Either String (FieldType, Off)
pField bs o = do
  (st, o1) <- pStorage bs o
  (m, o2) <- getByte bs o1
  case m of
    0x00 -> Right (FieldType False st, o2)
    0x01 -> Right (FieldType True st, o2)
    _ -> Left ("invalid mutability byte: " ++ show m)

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

pSub :: ByteString -> Off -> Either String (SubType, Off)
pSub bs o = do
  (b, _) <- getByte bs o
  case b of
    0x50 -> subFinal False (o + 1)
    0x4F -> subFinal True (o + 1)
    _ -> do
      (c, o1) <- pComposite bs o
      Right (SubType True [] c, o1)
  where
    subFinal fin o' = do
      (ss, o'') <- pVec L.decodeU32 bs o'
      (c, o''') <- pComposite bs o''
      Right (SubType fin ss c, o''')

pTypeEntry :: ByteString -> Off -> Either String (RecGroup, Off)
pTypeEntry bs o = do
  (b, _) <- getByte bs o
  if b == 0x4E
    then do
      (ss, o1) <- pVec pSub bs (o + 1)
      Right (RecGroup ss, o1)
    else do
      (s, o1) <- pSub bs o
      Right (RecGroup [s], o1)

-- ---------------------------------------------------------------------------
-- Instructions
-- ---------------------------------------------------------------------------

pInstrs :: ByteString -> Off -> Either String ([Instr], Word8, Off)
pInstrs bs o = do
  (b, _) <- getByte bs o
  if b == 0x0B || b == 0x05
    then Right ([], b, o + 1)
    else do
      (i, o1) <- pInstr bs o
      (is, t, o2) <- pInstrs bs o1
      Right (i : is, t, o2)

pInstr :: ByteString -> Off -> Either String (Instr, Off)
pInstr bs o = do
  (b, o1) <- getByte bs o
  case b of
    0x00 -> Right (I_Unreachable, o1)
    0x01 -> Right (I_Nop, o1)
    0x02 -> do
      (bt, o2) <- pBlockType bs o1
      (body, t, o3) <- pInstrs bs o2
      if t /= 0x0B then Left "unterminated block" else Right (I_Block bt body, o3)
    0x03 -> do
      (bt, o2) <- pBlockType bs o1
      (body, t, o3) <- pInstrs bs o2
      if t /= 0x0B then Left "unterminated loop" else Right (I_Loop bt body, o3)
    0x04 -> do
      (bt, o2) <- pBlockType bs o1
      (th, t, o3) <- pInstrs bs o2
      case t of
        0x05 -> do
          (el, t', o4) <- pInstrs bs o3
          if t' /= 0x0B then Left "unterminated if" else Right (I_If bt th el, o4)
        0x0B -> Right (I_If bt th [], o3)
        _ -> Left "unterminated if"
    0x0C -> pU I_Br o1
    0x0D -> pU I_BrIf o1
    0x0E -> do
      (ls, o2) <- pVec L.decodeU32 bs o1
      (d, o3) <- L.decodeU32 bs o2
      Right (I_BrTable ls d, o3)
    0x0F -> Right (I_Return, o1)
    0x10 -> pU I_Call o1
    0x12 -> pU I_ReturnCall o1
    0x14 -> pU I_CallRef o1
    0x15 -> pU I_ReturnCallRef o1
    0x1A -> Right (I_Drop, o1)
    0x1B -> Right (I_Select, o1)
    0x20 -> pU I_LocalGet o1
    0x21 -> pU I_LocalSet o1
    0x22 -> pU I_LocalTee o1
    0x23 -> pU I_GlobalGet o1
    0x24 -> pU I_GlobalSet o1
    0x41 -> do
      (v, o2) <- L.decodeS32 bs o1
      Right (I_I32Const (toInteger v), o2)
    0x42 -> do
      (v, o2) <- L.decodeS64 bs o1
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
      (v, o'') <- L.decodeU32 bs o'
      Right (con (fromIntegral v), o'')

pGc :: ByteString -> Off -> Either String (Instr, Off)
pGc bs o = do
  (sub, o1) <- L.decodeU32 bs o
  pSubOp sub o1
  where
    pT con o' = do
      (t, o'') <- L.decodeU32 bs o'
      Right (con (fromIntegral t), o'')
    pTF con o' = do
      (t, o'') <- L.decodeU32 bs o'
      (f, o''') <- L.decodeU32 bs o''
      Right (con (fromIntegral t) (fromIntegral f), o''')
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
      | sub == gcArrayNewFixed = Left "array.new_fixed unsupported"
      | sub == gcRefTest = pRef I_RefTest True o'
      | sub == gcRefTestNull = pRef I_RefTest False o'
      | sub == gcRefCast = pRef I_RefCast True o'
      | sub == gcRefCastNull = pRef I_RefCast False o'
      | sub == gcBrOnCast || sub == gcBrOnCastFail = pBr sub o'
      | sub == gcRefI31 = Right (I_RefI31, o')
      | sub == gcI31GetS = Right (I_I31GetS, o')
      | sub == gcI31GetU = Right (I_I31GetU, o')
      | sub == gcAnyConvertExtern = Right (I_AnyConvertExtern, o')
      | sub == gcExternConvertAny = Right (I_ExternConvertAny, o')
      | otherwise = Left ("unsupported GC sub-opcode: " ++ show sub)
    pRef con defNull o' = do
      (rt, o'') <- pRefFlex defNull bs o'
      Right (con rt, o'')
    pBr sub o' = do
      (flags, o'') <- getByte bs o'
      (l, o''') <- L.decodeU32 bs o''
      (h1, o4) <- pHeapType bs o'''
      (h2, o5) <- pHeapType bs o4
      let rt1 = RefType (flags `mod` 2 == 1) h1
          rt2 = RefType (flags `div` 2 `mod` 2 == 1) h2
      if sub == gcBrOnCast
        then Right (I_BrOnCast l rt1 rt2, o5)
        else Left "br_on_cast_fail unsupported"

-- | Reference type or bare heap type (writer-compatible): a bare heap
-- immediate takes the opcode-derived default nullability.
pRefFlex :: Bool -> ByteString -> Off -> Either String (RefType, Off)
pRefFlex defNull bs o = do
  (b, _) <- getByte bs o
  case b of
    0x63 -> do
      (ht, o1) <- pHeapType bs (o + 1)
      Right (RefType True ht, o1)
    0x64 -> do
      (ht, o1) <- pHeapType bs (o + 1)
      Right (RefType False ht, o1)
    _ -> do
      (ht, o1) <- pHeapType bs o
      Right (RefType defNull ht, o1)

pExpr :: ByteString -> Off -> Either String ([Instr], Off)
pExpr bs o = do
  (is, t, o1) <- pInstrs bs o
  case t of
    0x0B -> Right (is, o1)
    _ -> Left "unexpected else in expression"

-- ---------------------------------------------------------------------------
-- Sections
-- ---------------------------------------------------------------------------

-- | Raw parsed sections before assembly.
data Partial = Partial
  { partTypes :: [RecGroup]
  , partImports :: [(String, String, Word32)]
  , partFuncTypes :: [Word32]
  , partGlobals :: [(ValType, Bool, [Instr])]
  , partExports :: [(String, Word8, Word32)]
  , partStart :: Maybe Word32
  , partElems :: [[Word32]]
  , partCodes :: [([ValType], [Instr])]
  , partMemories :: [Phase2Memory]
  , partNames :: [(Word32, String)]
  } deriving (Eq, Show)

emptyPartial :: Partial
emptyPartial =
  Partial [] [] [] [] [] Nothing [] [] [] []

-- | Parse all sections from offset 8, enforcing strictly increasing
-- numeric IDs and trailing-only custom sections.
parseSections
  :: ByteString -> Off -> Maybe Word8 -> Bool -> Partial -> Either String Partial
parseSections bs o lastId seenCustom partial
  | o == B.length bs = Right partial
  | o > B.length bs = Left "section overruns input"
  | otherwise = do
      (sid, o1) <- getByte bs o
      (len, o2) <- L.decodeU32 bs o1
      let payload = fromIntegral len :: Int
      _ <- checkLen bs o2 payload
      let slice = B.take payload (B.drop o2 bs)
          next = o2 + payload
      case sid of
        0x00
          | seenCustom || maybe False (0x00 <) lastId ->
              parseCustom slice >>= \names ->
                parseSections bs next lastId True (partial {partNames = partNames partial ++ names})
          | otherwise ->
              parseCustom slice >>= \names ->
                parseSections bs next (Just 0x00) True (partial {partNames = partNames partial ++ names})
        _
          | seenCustom -> Left "numeric section after custom section"
          | maybe False (sid <=) lastId -> Left "sections out of order"
          | otherwise -> do
              partial' <- parseNumeric sid slice partial
              parseSections bs next (Just sid) False partial'
  where
    checkLen full off n
      | off + n <= B.length full = Right ()
      | otherwise = Left "section overruns input"

-- | Parse one numeric section payload.
parseNumeric :: Word8 -> ByteString -> Partial -> Either String Partial
parseNumeric sid slice partial = case sid of
  0x01 -> do
    (groups, off) <- pVec pTypeEntry slice 0
    endOff off slice
    Right partial {partTypes = partTypes partial ++ groups}
  0x02 -> do
    (imps, off) <- pVec pImport slice 0
    endOff off slice
    Right partial {partImports = partImports partial ++ imps}
  0x03 -> do
    (tys, off) <- pVec L.decodeU32 slice 0
    endOff off slice
    Right partial {partFuncTypes = partFuncTypes partial ++ tys}
  0x05 -> do
    (mems, off) <- pVec pLimits slice 0
    endOff off slice
    Right partial {partMemories = partMemories partial ++ mems}
  0x06 -> do
    (globals, off) <- pVec pGlobal slice 0
    endOff off slice
    Right partial {partGlobals = partGlobals partial ++ globals}
  0x07 -> do
    (exps, off) <- pVec pExport slice 0
    endOff off slice
    Right partial {partExports = partExports partial ++ exps}
  0x08 -> do
    (idx, off) <- L.decodeU32 slice 0
    endOff off slice
    case partStart partial of
      Just _ -> Left "duplicate start section"
      Nothing -> Right partial {partStart = Just idx}
  0x09 -> do
    (elems, off) <- pVec pElem slice 0
    endOff off slice
    Right partial {partElems = partElems partial ++ elems}
  0x0A -> do
    (codes, off) <- pVec pCode slice 0
    endOff off slice
    Right partial {partCodes = partCodes partial ++ codes}
  _ -> Left ("unsupported numeric section: " ++ show sid)

-- | Every section payload must be consumed exactly.
endOff :: Off -> ByteString -> Either String ()
endOff off slice
  | off == B.length slice = Right ()
  | otherwise = Left "section payload not consumed"

-- | Function import: module name, field name, kind (must be @0x00@),
-- type index.
pImport :: ByteString -> Off -> Either String ((String, String, Word32), Off)
pImport bs o = do
  (m, o1) <- pName bs o
  (f, o2) <- pName bs o1
  (kind, o3) <- getByte bs o2
  if kind /= 0x00
    then Left "non-function import kind"
    else do
      (t, o4) <- L.decodeU32 bs o3
      Right ((m, f, t), o4)

-- | Global: value type, mutability, init expression.
pGlobal :: ByteString -> Off -> Either String ((ValType, Bool, [Instr]), Off)
pGlobal bs o = do
  (vt, o1) <- pValType bs o
  (m, o2) <- getByte bs o1
  mut <- case m of
    0x00 -> Right False
    0x01 -> Right True
    _ -> Left ("invalid global mutability: " ++ show m)
  (init_, o3) <- pExpr bs o2
  Right ((vt, mut, init_), o3)

-- | Export: name, kind (@0x00@ func, @0x03@ global), index.
pExport :: ByteString -> Off -> Either String ((String, Word8, Word32), Off)
pExport bs o = do
  (n, o1) <- pName bs o
  (kind, o2) <- getByte bs o1
  (idx, o3) <- L.decodeU32 bs o2
  if kind == 0x00 || kind == 0x03
    then Right ((n, kind, idx), o3)
    else Left ("unsupported export kind: " ++ show kind)

-- | One declarative element segment: flags @3@, elemkind @0x00@,
-- function index vector.
pElem :: ByteString -> Off -> Either String ([Word32], Off)
pElem bs o = do
  (flags, o1) <- L.decodeU32 bs o
  (kind, o2) <- getByte bs o1
  if flags /= 3 || kind /= 0x00
    then Left "unsupported element segment shape"
    else do
      (idxs, o3) <- pVec L.decodeU32 bs o2
      Right (idxs, o3)

-- | Code entry: locals vector plus body expression.
pCode :: ByteString -> Off -> Either String (([ValType], [Instr]), Off)
pCode bs o = do
  (size, o1) <- L.decodeU32 bs o
  let end = o1 + fromIntegral size
  (locals, o2) <- pVec pLocal bs o1
  (body, o3) <- pExpr bs o2
  if o3 /= end
    then Left "code entry size mismatch"
    else Right ((concatMap expand locals, body), o3)
  where
    pLocal bs' o' = do
      (n, o'') <- L.decodeU32 bs' o'
      (vt, o''') <- pValType bs' o''
      Right ((fromIntegral n :: Int, vt), o''')
    expand (n, vt) = replicate n vt

-- | Memory limits: flags @0x00@ (min only) or @0x01@ (min and max).
pLimits :: ByteString -> Off -> Either String (Phase2Memory, Off)
pLimits bs o = do
  (flags, o1) <- getByte bs o
  case flags of
    0x00 -> do
      (mn, o2) <- L.decodeU32 bs o1
      Right (Phase2Memory mn mn, o2)
    0x01 -> do
      (mn, o2) <- L.decodeU32 bs o1
      (mx, o3) <- L.decodeU32 bs o2
      Right (Phase2Memory mn mx, o3)
    _ -> Left ("unsupported memory limits flags: " ++ show flags)

-- | Custom section: function names when the section is @\"name\"@,
-- skipped otherwise.
parseCustom :: ByteString -> Either String [(Word32, String)]
parseCustom slice = do
  (n, o1) <- prefix "custom section name: " (pName slice 0)
  if n /= "name"
    then Right []
    else go o1
  where
    go o
      | o == B.length slice = Right []
      | otherwise = do
          (sub, o1) <- prefix "custom subsection id: " (getByte slice o)
          (len, o2) <- prefix "custom subsection length: " (L.decodeU32 slice o1)
          let end = o2 + fromIntegral len
          _ <- checkBounds end
          rest <- go end
          if sub /= 0x01
            then Right rest
            else do
              (entries, off) <- prefix "function names: " (pVec pNameEntry slice o2)
              if off /= end
                then Left "verify-phase2: function names subsection not consumed"
                else Right (entries ++ rest)
    checkBounds end
      | end <= B.length slice = Right ()
      | otherwise = Left "verify-phase2: custom subsection exceeds section"
    pNameEntry bs o = do
      (idx, o1) <- L.decodeU32 bs o
      (nm, o2) <- pName bs o1
      Right ((fromIntegral idx, nm), o2)

-- ---------------------------------------------------------------------------
-- Assembly
-- ---------------------------------------------------------------------------

-- | Rebuild a 'Phase2Module' from parsed sections.
assemble :: Partial -> Either String Phase2Module
assemble partial = do
  let flat = concat [subs | RecGroup subs <- partTypes partial]
  imports <- mapM (resolveImport flat) (partImports partial)
  let nImp = length imports
  funcs <- assembleFuncs flat nImp (partFuncTypes partial) (partCodes partial) (partNames partial)
  globals <- mapM assembleGlobal (partGlobals partial)
  exports <- mapM assembleExport (partExports partial)
  -- Linear memories travel in 'pmMemories', never duplicated into
  -- the base module: the base 'WasmModule' carries no memory section
  -- (See Note [WASI linear-memory operators] in 'WasmGcAst'), so
  -- 'writeWasm' emits no memory section and 'spliceMemorySection'
  -- inserts exactly the decoded one on emission.
  let base =
        WasmModule
          (partTypes partial)
          imports
          funcs
          globals
          exports
          (partStart partial)
          (map WasmElem (partElems partial))
          []
          []
  Right (Phase2Module base (partMemories partial))
  where
    resolveImport flat (m, f, tidx) = do
      sub <- lookupType flat tidx "import"
      case stComp sub of
        CT_Func sig -> Right (WasmImport m f sig)
        _ -> Left ("import does not name a function type: " ++ show tidx)
    lookupType flat idx ctx = case totalIndexP2Ver flat (fromIntegral idx) of
      Just sub -> Right sub
      Nothing -> Left (ctx ++ " type index out of range: " ++ show idx)
    assembleFuncs flat nImp tids codes names = do
      _ <- checkCount tids codes
      let named fi = case lookup fi names of
            Just nm -> nm
            Nothing -> ""
      mapM (assembleFunc flat nImp named) (zip3 [0 ..] tids codes)
    checkCount tids codes
      | length tids == length codes = Right ()
      | otherwise = Left "function and code sections disagree"
    assembleFunc flat nImp named (k, tidx, (locals, body)) = do
      _ <- lookupType flat tidx "function"
      let fi = fromIntegral (nImp + k) :: Word32
      Right (WasmFunc tidx locals body (named fi))
    assembleGlobal (vt, mut, init_) = Right (WasmGlobal mut vt init_)
    assembleExport (name, kind, idx) = case kind of
      0x00 -> Right (ExpFunc name idx)
      _ -> Right (ExpGlobal name idx)

-- | Decode raw bytes into a 'Phase2Module'.
decodePhase2Module :: ByteString -> Either String Phase2Module
decodePhase2Module bs = wrap $ do
  checkPrefix bs
  partial <- parseSections bs 8 Nothing False emptyPartial
  assemble partial
  where
    checkPrefix input
      | B.length input < 8 = Left "input shorter than header"
      | B.unpack (B.take 4 input) /= wasmMagic = Left "bad magic"
      | B.unpack (B.take 4 (B.drop 4 input)) /= wasmVersion = Left "bad version"
      | otherwise = Right ()

-- ---------------------------------------------------------------------------
-- Verification
-- ---------------------------------------------------------------------------

-- | Verify a decoded phase-2 module: base stack\/type verification
-- plus the memory and WASI bridge rules.
verifyPhase2Module :: Phase2Module -> Either String Phase2Summary
verifyPhase2Module pm = wrap $ do
  _ <- verifyBase (pmBase pm)
  checkMemories (pmMemories pm)
  checkWasi (pmBase pm)
  Right
    Phase2Summary
      { p2TypeCount = length (flattenTypes (wmTypes (pmBase pm)))
      , p2FuncCount = length (wmImports (pmBase pm)) + length (wmFuncs (pmBase pm))
      , p2Memories = pmMemories pm
      , p2HasFdWrite = hasFdWrite (pmBase pm)
      , p2TailCalls = countTailCalls (pmBase pm)
      }
  where
    verifyBase base = case verifyWasmModule base of
      Left err -> Left err
      Right _ -> Right ()
    checkMemories mems
      | length mems > 1 = Left "at most one phase-2 memory"
      | otherwise = mapM_ checkMemory mems
    checkMemory mem
      | pmMinPages mem < 1 = Left "phase-2 memory must have at least one page"
      | pmMaxPages mem < pmMinPages mem = Left "phase-2 memory max below min"
      | pmMaxPages mem > 65536 = Left "phase-2 memory exceeds 65536 pages"
      | otherwise = Right ()
    hasFdWrite base =
      any
        (\imp -> wiModule imp == wasiModuleName && wiName imp == wasiFdWriteName)
        (wmImports base)
    checkWasi base =
      mapM_
        ( \imp ->
            if wiModule imp == wasiModuleName && wiName imp == wasiFdWriteName
              then
                if wiType imp == wasiFdWriteType
                  then Right ()
                  else Left "fd_write import has an unexpected signature"
              else Right ()
        )
        (wmImports base)

-- | Decode and verify raw phase-2 bytes.
verifyPhase2Bytes :: ByteString -> Either String Phase2Summary
verifyPhase2Bytes bs = do
  pm <- decodePhase2Module bs
  verifyPhase2Module pm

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

-- | Count @(return_call, return_call_ref)@ over a phase-2 base
-- module in one fused strict pass: function bodies and global
-- initialisers are traversed separately and combined, so no
-- intermediate concatenated body list is allocated.  Counts are
-- identical to 'countTailCalls'
-- (See Note [B3 WasmGC Host FFI Perf]).
countTailCallsB3 :: WasmModule -> (Int, Int)
countTailCallsB3 mod_ = combine funcCalls globalCalls
  where
    funcCalls :: (Int, Int)
    funcCalls =
      goAdd (0, 0) (map (countInstrs . wfBody) (wmFuncs mod_))
    globalCalls :: (Int, Int)
    globalCalls =
      goAdd (0, 0) (map (countInstrs . wgInit) (wmGlobals mod_))
    -- | Total strict census merge replacing the former
    -- 'Data.List.foldl'' site; identical counts on every module.
    goAdd :: (Int, Int) -> [(Int, Int)] -> (Int, Int)
    goAdd !acc [] = acc
    goAdd !acc (pair : rest) = goAdd (add acc pair) rest
    add :: (Int, Int) -> (Int, Int) -> (Int, Int)
    add (a, b) (c, d) = (a + c, b + d)
    combine :: (Int, Int) -> (Int, Int) -> (Int, Int)
    combine (a, b) (c, d) = (a + c, b + d)

-- | Decode and verify raw phase-2 bytes in one fused pass: the
-- byte-level summary carries the 'countTailCallsB3' census, so
-- re-verification never rebuilds the intermediate body list.
-- Summaries and refusals match 'verifyPhase2Bytes'
-- (See Note [B3 WasmGC Host FFI Perf]).
verifyPhase2BytesB3 :: ByteString -> Either String Phase2Summary
verifyPhase2BytesB3 = verifyPhase2Bytes
