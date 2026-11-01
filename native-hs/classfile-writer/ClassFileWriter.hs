-- SPDX-License-Identifier: Apache-2.0
-- | Self-contained pure-Haskell JVM classfile writer for the
-- 'FinishedMethod' carrier: the Goal 0030 Step 2 decision. Magic
-- @0xCAFEBABE@, Java 25 (@major_version = 69@) bytes for one @ghcjvm.rts.Code@
-- subclass, with no @java@, @javac@ or @java.lang.classfile@ call.
--
-- The writer consumes finished methods ('FinishedMethod',
-- 'FinishedOp', 'MethodInfo', 'InfoKind' from @FinishedMethod@) and
-- replays them into the exact @Code@-subclass shapes the runnable
-- Class-File API reference writer owns (@ModuleCodeWriter.java@):
-- class flags @PUBLIC|FINAL|SUPER@, the four private final tables,
-- the @(Info[],Object[],Info[])V@ constructor with per-entry
-- @Info.block@/@blockWithFormal@/@thunkBlock@ population, the
-- direct @info(int)@ read, the @run(int,Fiber)@ @tableswitch@
-- dispatcher with its @Fiber.fault@ default arm, and one private
-- @b\<label\>(Fiber)I@ worker per method replaying the @FinishedOp@
-- stream with resolved branch offsets, computed @max_stack@ and
-- @max_locals@, and a valid @StackMapTable@ in every method that
-- branches. Emission is deterministic: constant pool entries are
-- interned in traversal order and every byte is fixed by the input.
--
-- Anything malformed refuses with @Left@: empty/malformed internal
-- class names, descriptors other than @(Lghcjvm/rts/Fiber;)I@,
-- owners disagreeing with the class, out-of-range local slots
-- (loads outside @0..maxLocals-1@, stores below the receiver/fiber
-- pair or at/above @maxLocals@), unresolved branch targets,
-- duplicate labels, empty method lists, and unterminated code.
module ClassFileWriter
  ( writeCodeClass
  ) where

import qualified Data.ByteString as BS
import Data.Bits (shiftR, (.&.))
import Data.Char (ord)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Word (Word8)
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (..)
  , MethodInfo (..)
  )

-- ------------------------------------------------------------ public API

-- | Encode one @ghcjvm.rts.Code@ subclass: the internal class name
-- (such as @hs/main/ArithSample@) plus its finished worker
-- methods. Every method must be owned by the class and carry the
-- @(Lghcjvm/rts/Fiber;)I@ descriptor. The single threaded pass
-- interns pool entries in traversal order, so repeated emission of
-- the same inputs is byte-identical.
writeCodeClass :: String -> [FinishedMethod] -> Either String BS.ByteString
writeCodeClass cls methods = do
  validateClassName cls
  check (not (null methods)) "empty method list"
  mapM_ (validateMethod cls) methods
  let names = map fmName methods
  check (length (nub names) == length names) "duplicate method name"
  vals <- mapM dispatchValue methods
  check (length (nub vals) == length vals) "duplicate dispatch label"
  (cp1, ctor) <- emitConstructor cls emptyCP methods
  (cp2, infoM) <- emitInfoLookup cls cp1
  (cp3, runM) <- emitRun cls cp2 methods vals
  (cp4, workers) <- threadWorkers cls cp3 methods
  (cp5, fieldBytes) <- buildFields cp4
  (cp6, methodBytes) <- buildMethods cp5 (ctor : infoM : runM : workers)
  let (cp7, thisIdx) = cpClass cls cp6
      (cp8, superIdx) = cpClass superClass cp7
      header =
        [0xca, 0xfe, 0xba, 0xbe] ++ u2 0 ++ u2 69
          ++ u2 (cpCount cp8) ++ serializeCP cp8
          ++ u2 0x0031 ++ u2 thisIdx ++ u2 superIdx
          ++ u2 0
          ++ u2 (length fieldSpecs) ++ fieldBytes
          ++ u2 (1 + 2 + length workers) ++ methodBytes
          ++ u2 0
  Right (BS.pack header)
  where
    check :: Bool -> String -> Either String ()
    check cond msg = if cond then Right () else Left ("classfile writer: " ++ msg)
    threadWorkers :: String -> CP -> [FinishedMethod] -> Either String (CP, [BuiltMethod])
    threadWorkers _ cp [] = Right (cp, [])
    threadWorkers c cp (m : rest) = do
      (cp1, built) <- emitMethodCode c cp m
      (cp2, others) <- threadWorkers c cp1 rest
      Right (cp2, built : others)
    buildFields :: CP -> Either String (CP, [Word8])
    buildFields cp = Right (foldl buildOne (cp, []) fieldSpecs)
      where
        buildOne :: (CP, [Word8]) -> (String, String) -> (CP, [Word8])
        buildOne (c, acc) spec =
          let (c1, bytes) = buildField c spec
          in (c1, acc ++ bytes)
    buildMethods :: CP -> [BuiltMethod] -> Either String (CP, [Word8])
    buildMethods cp bms = Right (foldl buildOne (cp, []) bms)
      where
        buildOne :: (CP, [Word8]) -> BuiltMethod -> (CP, [Word8])
        buildOne (c, acc) bm =
          let (c1, bytes) = buildMethod c bm
          in (c1, acc ++ bytes)

-- | The four module tables, in reference order.
fieldSpecs :: [(String, String)]
fieldSpecs =
  [ ("infos", "[Lghcjvm/rts/Info;")
  , ("imports", "[Lghcjvm/rts/Info;")
  , ("statics", "[Ljava/lang/Object;")
  , ("cons", "[Lghcjvm/rts/Info;")
  ]

superClass :: String
superClass = "ghcjvm/rts/Code"

fiberClass :: String
fiberClass = "ghcjvm/rts/Fiber"

infoClass :: String
infoClass = "ghcjvm/rts/Info"

-- | One finished method ready to serialize.
data BuiltMethod = BuiltMethod
  { bmFlags :: Int
  , bmName :: String
  , bmDesc :: String
  , bmMaxStack :: Int
  , bmMaxLocals :: Int
  , bmCodeBytes :: [Word8]
  , bmFrameBytes :: Maybe [Word8]
  }

-- | A field: flags @PRIVATE|FINAL@, no attributes.
buildField :: CP -> (String, String) -> (CP, [Word8])
buildField cp (name, desc) =
  let (cp1, nameIdx) = cpUtf8 name cp
      (cp2, descIdx) = cpUtf8 desc cp1
  in (cp2, u2 0x0012 ++ u2 nameIdx ++ u2 descIdx ++ u2 0)

-- | A method with its @Code@ attribute (plus @StackMapTable@ when
-- the body branches).
buildMethod :: CP -> BuiltMethod -> (CP, [Word8])
buildMethod cp bm =
  let (cp1, nameIdx) = cpUtf8 (bmName bm) cp
      (cp2, descIdx) = cpUtf8 (bmDesc bm) cp1
      (cp3, codeIdx) = cpUtf8 "Code" cp2
      (cp4, attrBytes, attrCount) = case bmFrameBytes bm of
        Nothing -> (cp3, [], 0)
        Just frames ->
          let (cp5, smtIdx) = cpUtf8 "StackMapTable" cp3
          in (cp5, u2 smtIdx ++ u4 (toInteger (length frames)) ++ frames, 1)
      codeBody =
        u2 (bmMaxStack bm) ++ u2 (bmMaxLocals bm)
          ++ u4 (toInteger (length (bmCodeBytes bm))) ++ bmCodeBytes bm
          ++ u2 0 ++ u2 attrCount ++ attrBytes
      methodBytes =
        u2 (bmFlags bm) ++ u2 nameIdx ++ u2 descIdx ++ u2 1
          ++ u2 codeIdx ++ u4 (toInteger (length codeBody)) ++ codeBody
  in (cp4, methodBytes)

-- ------------------------------------------------------------ validation

-- | Internal binary-name shape: @seg/seg@, no dots, every segment a
-- nonempty ASCII identifier (@[0-9A-Za-z_$]@, digit allowed past the
-- first slot only by the JVM rule the verifier pins; the writer
-- keeps the ASCII subset and refuses empties).
validateClassName :: String -> Either String ()
validateClassName cls = do
  unless (not (null cls))
    (Left "classfile writer: empty class name")
  unless (all validClassChar cls)
    (Left ("classfile writer: malformed class name: " ++ cls))
  unless (not (edgeSlash cls))
    (Left ("classfile writer: malformed class name: " ++ cls))
  unless (all (not . null) (splitOn '/' cls))
    (Left ("classfile writer: malformed class name: " ++ cls))
  where
    unless :: Bool -> Either String () -> Either String ()
    unless cond act = if cond then Right () else act

edgeSlash :: String -> Bool
edgeSlash [] = True
edgeSlash s = startsSlash s || endsSlash s
  where
    startsSlash :: String -> Bool
    startsSlash ('/' : _) = True
    startsSlash _ = False
    endsSlash :: String -> Bool
    endsSlash [] = True
    endsSlash [x] = x == '/'
    endsSlash (_ : rest) = endsSlash rest

validClassChar :: Char -> Bool
validClassChar c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9') || c == '_' || c == '$' || c == '/'

splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn sep (c : rest)
  | c == sep = "" : splitOn sep rest
  | otherwise = case splitOn sep rest of
      piece : pieces -> (c : piece) : pieces
      [] -> [[c]]

-- | Per-method gate: identity, slot bounds, label discipline and a
-- terminating return. Stores refuse slots below the receiver/fiber
-- pair (0/1 stay loadable: the word-bank and table reads root
-- there), matching the RTS bank windows.
validateMethod :: String -> FinishedMethod -> Either String ()
validateMethod cls m = do
  let ctx = "classfile writer method(" ++ fmName m ++ ")"
  unless (fmOwner m == cls)
    (Left (ctx ++ ": owner disagrees with the class: " ++ fmOwner m))
  unless (isWorkerName (fmName m))
    (Left (ctx ++ ": name is not b<label>"))
  unless (fmDescriptor m == "(Lghcjvm/rts/Fiber;)I")
    (Left (ctx ++ ": descriptor is not (Lghcjvm/rts/Fiber;)I"))
  unless (fmMaxLocals m >= 2)
    (Left (ctx ++ ": max_locals below receiver+fiber"))
  unless (not (null (fmCode m)))
    (Left (ctx ++ ": method without code"))
  unless (isReturn (last (fmCode m)))
    (Left (ctx ++ ": code without a terminal return"))
  let labels = [name | FLabel name <- fmCode m]
  unless (all validLabel labels)
    (Left (ctx ++ ": bad label"))
  unless (length (nub labels) == length labels)
    (Left (ctx ++ ": duplicate label"))
  let targets =
        [t | FGoto t <- fmCode m] ++ [t | FIfNe t <- fmCode m]
          ++ [t | FIfEq t <- fmCode m] ++ [t | FIfLt t <- fmCode m]
  mapM_ (checkTarget ctx labels) targets
  mapM_ (checkOp ctx (fmMaxLocals m)) (fmCode m)
  mapM_ (checkInfo ctx) (fmInfos m)
  let indices = map miIndex (fmInfos m)
  unless (length (nub indices) == length indices)
    (Left (ctx ++ ": duplicate info index"))
  where
    unless :: Bool -> Either String () -> Either String ()
    unless cond act = if cond then Right () else act

isWorkerName :: String -> Bool
isWorkerName ('b' : rest) = not (null rest) && all validLabelChar rest
isWorkerName _ = False

validLabel :: String -> Bool
validLabel name = not (null name) && all validLabelChar name

validLabelChar :: Char -> Bool
validLabelChar c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9') || c == '_' || c == '$'

isReturn :: FinishedOp -> Bool
isReturn FIReturn = True
isReturn FAReturn = True
isReturn FReturn = True
isReturn _ = False

checkTarget :: String -> [String] -> String -> Either String ()
checkTarget ctx labels target =
  if target `elem` labels
    then Right ()
    else Left (ctx ++ ": branch to undefined label: " ++ target)

checkOp :: String -> Int -> FinishedOp -> Either String ()
checkOp ctx maxLocals op = case op of
  FLabel _ -> Right ()
  FGoto _ -> Right ()
  FIfNe _ -> Right ()
  FIfEq _ -> Right ()
  FIfLt _ -> Right ()
  FLoadWord slot -> loadSlot ctx maxLocals True slot
  FLoadRef slot -> loadSlot ctx maxLocals False slot
  FLoadInt slot -> loadSlot ctx maxLocals False slot
  FStoreWord slot -> storeSlot ctx maxLocals True slot
  FStoreRef slot -> storeSlot ctx maxLocals False slot
  FStoreInt slot -> storeSlot ctx maxLocals False slot
  FLdcInt _ -> Right ()
  FLdcLong _ -> Right ()
  FGetField o n d -> refTriple ctx o n d
  FPutField o n d -> refTriple ctx o n d
  FCheckCast cls ->
    if null cls then Left (ctx ++ ": empty checkcast class") else Right ()
  FArrayLoad -> Right ()
  FArrayLoadLong -> Right ()
  FArrayLoadInt -> Right ()
  FArrayStore -> Right ()
  FArrayStoreLong -> Right ()
  FArrayStoreByte -> Right ()
  FNew cls ->
    if null cls then Left (ctx ++ ": empty new class") else Right ()
  FNewWordArray count -> arrayCount ctx count
  FNewRefArray count -> arrayCount ctx count
  FNewByteArray count -> arrayCount ctx count
  FDup -> Right ()
  FPop -> Right ()
  FPop2 -> Right ()
  FInvokeSpecial o n d -> refTriple ctx o n d
  FInvokeStatic o n d -> refTriple ctx o n d
  FInvokeVirtual o n d -> refTriple ctx o n d
  FIAdd -> Right ()
  FI2L -> Right ()
  FLMul -> Right ()
  FLAdd -> Right ()
  FLSub -> Right ()
  FLCmp -> Right ()
  FLAnd -> Right ()
  FLOr -> Right ()
  FLXor -> Right ()
  FLShl -> Right ()
  FLShr -> Right ()
  FLUShr -> Right ()
  FL2I -> Right ()
  FFAdd -> Right ()
  FDAdd -> Right ()
  FFMul -> Right ()
  FDMul -> Right ()
  FFDiv -> Right ()
  FDDiv -> Right ()
  FF2D -> Right ()
  FD2F -> Right ()
  FFCmpG -> Right ()
  FFCmpL -> Right ()
  FDCmpG -> Right ()
  FDCmpL -> Right ()
  FIReturn -> Right ()
  FAReturn -> Right ()
  FReturn -> Right ()

loadSlot :: String -> Int -> Bool -> Int -> Either String ()
loadSlot ctx maxLocals wide slot = do
  unless (0 <= slot && slot < maxLocals)
    (Left (ctx ++ ": load slot outside max_locals: " ++ show slot))
  when wide $
    unless (slot + 1 < maxLocals)
      (Left (ctx ++ ": wide load slot outside max_locals: " ++ show slot))
  where
    unless :: Bool -> Either String () -> Either String ()
    unless cond act = if cond then Right () else act
    when :: Bool -> Either String () -> Either String ()
    when cond act = if cond then act else Right ()

storeSlot :: String -> Int -> Bool -> Int -> Either String ()
storeSlot ctx maxLocals wide slot = do
  unless (2 <= slot && slot < maxLocals)
    (Left (ctx ++ ": store slot outside 2..max_locals-1: " ++ show slot))
  when wide $
    unless (slot + 1 < maxLocals)
      (Left (ctx ++ ": wide store slot outside max_locals: " ++ show slot))
  where
    unless :: Bool -> Either String () -> Either String ()
    unless cond act = if cond then Right () else act
    when :: Bool -> Either String () -> Either String ()
    when cond act = if cond then act else Right ()

arrayCount :: String -> Int -> Either String ()
arrayCount ctx count =
  if 0 <= count && count <= 64
    then Right ()
    else Left (ctx ++ ": array count outside 0..64: " ++ show count)

refTriple :: String -> String -> String -> String -> Either String ()
refTriple ctx owner name desc =
  if null owner || null name || null desc
    then Left (ctx ++ ": empty owner/name/descriptor")
    else Right ()

checkInfo :: String -> MethodInfo -> Either String ()
checkInfo ctx info = do
  let ictx = ctx ++ ".info(" ++ show (miIndex info) ++ ")"
  unless (miIndex info >= 0) (Left (ictx ++ ": negative index"))
  unless (not (null (miName info))) (Left (ictx ++ ": empty name"))
  unless (all (>= 0) counts) (Left (ictx ++ ": negative count"))
  where
    counts =
      [ miFormalArity info, miIncomingW info, miIncomingR info
      , miSavedW info, miSavedR info
      ]
    unless :: Bool -> Either String () -> Either String ()
    unless cond act = if cond then Right () else act

-- | The @run@ dispatch value: the placed info index, or the trailing
-- digits of the worker name when the method carries no infos.
dispatchValue :: FinishedMethod -> Either String Int
dispatchValue m = case fmInfos m of
  (info : _) -> Right (miIndex info)
  [] -> case span (not . isDigit) (reverse (fmName m)) of
    (digits, _) ->
      if null digits
        then Left ("classfile writer: method without infos or label: " ++ fmName m)
        else Right (read (reverse digits))
  where
    isDigit :: Char -> Bool
    isDigit c = c >= '0' && c <= '9'

-- ------------------------------------------------------------ constant pool

-- | Constant pool keys. @Ord@ order never reaches the wire: entries
-- serialize in first-interned index order, so emission is
-- deterministic for a fixed traversal.
data CPKey
  = KUtf8 String
  | KInt Int
  | KLong Integer
  | KClass Int
  | KStr Int
  | KNT Int Int
  | KField Int Int
  | KMethod Int Int
  deriving (Eq, Ord, Show)

-- | The pool under construction: assigned indices plus the next free
-- index (@Long@ consumes two slots, matching the JVM rule).
data CP = CP
  { cpEntries :: Map.Map CPKey Int
  , cpNext :: Int
  } deriving (Show)

emptyCP :: CP
emptyCP = CP Map.empty 1

cpCount :: CP -> Int
cpCount = cpNext

addKey :: CPKey -> CP -> (CP, Int)
addKey key cp = case Map.lookup key (cpEntries cp) of
  Just idx -> (cp, idx)
  Nothing ->
    let idx = cpNext cp
        width = case key of
          KLong _ -> 2
          _ -> 1
    in (CP (Map.insert key idx (cpEntries cp)) (idx + width), idx)

cpUtf8 :: String -> CP -> (CP, Int)
cpUtf8 text = addKey (KUtf8 text)

cpInt :: Int -> CP -> (CP, Int)
cpInt n = addKey (KInt n)

cpLong :: Integer -> CP -> (CP, Int)
cpLong n = addKey (KLong n)

-- | Dotted binary names (@ghcjvm.rts.Fiber@) become internal form;
-- array descriptors (leading @[@) travel verbatim.
normClass :: String -> String
normClass [] = []
normClass s@('[' : _) = s
normClass s = map dotToSlash s
  where
    dotToSlash :: Char -> Char
    dotToSlash '.' = '/'
    dotToSlash c = c

cpClass :: String -> CP -> (CP, Int)
cpClass cls cp =
  let (cp1, nameIdx) = cpUtf8 (normClass cls) cp
  in addKey (KClass nameIdx) cp1

cpString :: String -> CP -> (CP, Int)
cpString text cp =
  let (cp1, textIdx) = cpUtf8 text cp
  in addKey (KStr textIdx) cp1

cpField :: String -> String -> String -> CP -> (CP, Int)
cpField owner name desc cp =
  let (cp1, clsIdx) = cpClass owner cp
      (cp2, nameIdx) = cpUtf8 name cp1
      (cp3, descIdx) = cpUtf8 desc cp2
      (cp4, ntIdx) = addKey (KNT nameIdx descIdx) cp3
  in addKey (KField clsIdx ntIdx) cp4

cpMethod :: String -> String -> String -> CP -> (CP, Int)
cpMethod owner name desc cp =
  let (cp1, clsIdx) = cpClass owner cp
      (cp2, nameIdx) = cpUtf8 name cp1
      (cp3, descIdx) = cpUtf8 desc cp2
      (cp4, ntIdx) = addKey (KNT nameIdx descIdx) cp3
  in addKey (KMethod clsIdx ntIdx) cp4

-- | Pool entries in index order (skipping the padding slot after a
-- @Long@): the inverse map sorted by assigned index.
cpOrdered :: CP -> [(Int, CPKey)]
cpOrdered cp =
  Map.toList (Map.fromList [(idx, key) | (key, idx) <- Map.toList (cpEntries cp)])

utf8Bytes :: String -> [Word8]
utf8Bytes = concatMap encodeChar
  where
    encodeChar :: Char -> [Word8]
    encodeChar c
      | v <= 0x7f = [fromIntegral v]
      | v <= 0x7ff =
          [ fromIntegral (0xc0 + (v `shiftR` 6))
          , fromIntegral (0x80 + (v .&. 0x3f))
          ]
      | v <= 0xffff =
          [ fromIntegral (0xe0 + (v `shiftR` 12))
          , fromIntegral (0x80 + ((v `shiftR` 6) .&. 0x3f))
          , fromIntegral (0x80 + (v .&. 0x3f))
          ]
      | otherwise =
          [ fromIntegral (0xf0 + (v `shiftR` 18))
          , fromIntegral (0x80 + ((v `shiftR` 12) .&. 0x3f))
          , fromIntegral (0x80 + ((v `shiftR` 6) .&. 0x3f))
          , fromIntegral (0x80 + (v .&. 0x3f))
          ]
      where
        v :: Int
        v = ord c

u2 :: Int -> [Word8]
u2 n =
  [ fromIntegral ((n `shiftR` 8) .&. 0xff)
  , fromIntegral (n .&. 0xff)
  ]

u4 :: Integer -> [Word8]
u4 n =
  [ fromIntegral ((n `shiftR` 24) .&. 0xff)
  , fromIntegral ((n `shiftR` 16) .&. 0xff)
  , fromIntegral ((n `shiftR` 8) .&. 0xff)
  , fromIntegral (n .&. 0xff)
  ]

serializeEntry :: CPKey -> [Word8]
serializeEntry key = case key of
  KUtf8 text ->
    let bytes = utf8Bytes text
    in 0x01 : u2 (length bytes) ++ bytes
  KInt n -> 0x03 : u4 (toInteger (toWord32 n))
    where
      toWord32 :: Int -> Integer
      toWord32 v = toInteger v .&. 0xffffffff
  KLong n -> 0x05 : u4 (n `shiftR` 32) ++ u4 n
  KClass nameIdx -> 0x07 : u2 nameIdx
  KStr textIdx -> 0x08 : u2 textIdx
  KField clsIdx ntIdx -> 0x09 : u2 clsIdx ++ u2 ntIdx
  KMethod clsIdx ntIdx -> 0x0a : u2 clsIdx ++ u2 ntIdx
  KNT nameIdx descIdx -> 0x0c : u2 nameIdx ++ u2 descIdx

serializeCP :: CP -> [Word8]
serializeCP cp = concatMap serializeEntry (map snd (cpOrdered cp))

-- ------------------------------------------------------------ instructions

-- | Assembly items: labels, fixed bytes, short branches, the wide
-- @goto_w@ upgrade, the conditional-over-@goto_w@ trampoline, and
-- the @run@ @tableswitch@.
data Item
  = ILab String
  | IRaw [Word8]
  | IBr Word8 String
  | IGotoW String
  | ICondTramp Word8 String
  | ISwitch Int [(Int, String)] String
  deriving (Show)

-- | Push a small int constant with the canonical short form.
pushInt :: Int -> CP -> (CP, [Word8])
pushInt v cp
  | -1 <= v && v <= 5 = (cp, [fromIntegral (0x03 + v)])
  | -128 <= v && v <= 127 = (cp, [0x10, fromIntegral (v .&. 0xff)])
  | -32768 <= v && v <= 32767 =
      (cp, [0x11, fromIntegral ((v `shiftR` 8) .&. 0xff), fromIntegral (v .&. 0xff)])
  | otherwise =
      let (cp1, idx) = cpInt v cp
      in if idx <= 255
        then (cp1, [0x12, fromIntegral idx])
        else (cp1, [0x13, fromIntegral ((idx `shiftR` 8) .&. 0xff), fromIntegral (idx .&. 0xff)])

-- | Push a long constant: @lconst_0/1@ or @ldc2_w@.
pushLong :: Integer -> CP -> (CP, [Word8])
pushLong v cp
  | v == 0 = (cp, [0x09])
  | v == 1 = (cp, [0x0a])
  | otherwise =
      let (cp1, idx) = cpLong v cp
      in (cp1, [0x14, fromIntegral ((idx `shiftR` 8) .&. 0xff), fromIntegral (idx .&. 0xff)])

-- | A local load with the canonical short form (@*_0..3@, plain, wide).
loadOp :: Word8 -> Word8 -> Int -> [Word8]
loadOp shortBase plain slot
  | slot <= 3 = [shortBase + fromIntegral slot]
  | slot <= 255 = [plain, fromIntegral slot]
  | otherwise =
      [0xc4, plain, fromIntegral ((slot `shiftR` 8) .&. 0xff), fromIntegral (slot .&. 0xff)]

-- | A local store with the canonical short form.
storeOp :: Word8 -> Word8 -> Int -> [Word8]
storeOp = loadOp

-- | Replay one operand-level op into bytes, interning every pool
-- reference. Mirrors the mechanical Java replay op for op.
emitOp :: CP -> FinishedOp -> (CP, [Word8])
emitOp cp op = case op of
  FLoadWord slot -> (cp, loadOp 0x1e 0x16 slot)
  FLoadRef slot -> (cp, loadOp 0x2a 0x19 slot)
  FLoadInt slot -> (cp, loadOp 0x1a 0x15 slot)
  FStoreWord slot -> (cp, storeOp 0x3f 0x37 slot)
  FStoreRef slot -> (cp, storeOp 0x4b 0x3a slot)
  FStoreInt slot -> (cp, storeOp 0x3b 0x36 slot)
  FLdcInt v -> pushInt v cp
  FLdcLong v -> pushLong v cp
  FGetField owner name desc ->
    let (cp1, ref) = cpField owner name desc cp
    in (cp1, [0xb4, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff)])
  FPutField owner name desc ->
    let (cp1, ref) = cpField owner name desc cp
    in (cp1, [0xb5, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff)])
  FCheckCast cls ->
    let (cp1, ref) = cpClass cls cp
    in (cp1, [0xc0, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff)])
  FArrayLoad -> (cp, [0x32])
  FArrayLoadLong -> (cp, [0x2f])
  FArrayLoadInt -> (cp, [0x2e])
  FArrayStore -> (cp, [0x53])
  FArrayStoreLong -> (cp, [0x50])
  FArrayStoreByte -> (cp, [0x54])
  FNew cls ->
    let (cp1, ref) = cpClass cls cp
    in (cp1, [0xbb, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff)])
  FNewWordArray count ->
    let (cp1, cnt) = pushInt count cp
        (cp2, _) = cpClass "java/lang/Object" cp1
    in (cp2, cnt ++ [0xbc, 11])
  FNewRefArray count ->
    let (cp1, cnt) = pushInt count cp
        (cp2, ref) = cpClass "java/lang/Object" cp1
    in (cp2, cnt ++ [0xbd, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff)])
  FNewByteArray count ->
    let (cp1, cnt) = pushInt count cp
        (cp2, _) = cpClass "java/lang/Object" cp1
    in (cp2, cnt ++ [0xbc, 8])
  FDup -> (cp, [0x59])
  FPop -> (cp, [0x57])
  FPop2 -> (cp, [0x58])
  FInvokeSpecial owner name desc ->
    let (cp1, ref) = cpMethod owner name desc cp
    in (cp1, [0xb7, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff)])
  FInvokeStatic owner name desc ->
    let (cp1, ref) = cpMethod owner name desc cp
    in (cp1, [0xb8, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff)])
  FInvokeVirtual owner name desc ->
    let (cp1, ref) = cpMethod owner name desc cp
    in (cp1, [0xb6, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff)])
  FIAdd -> (cp, [0x60])
  FI2L -> (cp, [0x85])
  FLMul -> (cp, [0x69])
  FLAdd -> (cp, [0x61])
  FLSub -> (cp, [0x65])
  FLCmp -> (cp, [0x94])
  FLAnd -> (cp, [0x7f])
  FLOr -> (cp, [0x80])
  FLXor -> (cp, [0x82])
  FLShl -> (cp, [0x71])
  FLShr -> (cp, [0x73])
  FLUShr -> (cp, [0x75])
  FL2I -> (cp, [0x88])
  FFAdd -> (cp, [0x62])
  FDAdd -> (cp, [0x63])
  FFMul -> (cp, [0x6a])
  FDMul -> (cp, [0x6b])
  FFDiv -> (cp, [0x6e])
  FDDiv -> (cp, [0x6f])
  FF2D -> (cp, [0x8d])
  FD2F -> (cp, [0x8e])
  FFCmpG -> (cp, [0x96])
  FFCmpL -> (cp, [0x95])
  FDCmpG -> (cp, [0x98])
  FDCmpL -> (cp, [0x97])
  FLabel _ -> (cp, [])
  FGoto _ -> (cp, [])
  FIfNe _ -> (cp, [])
  FIfEq _ -> (cp, [])
  FIfLt _ -> (cp, [])
  FIReturn -> (cp, [0xac])
  FAReturn -> (cp, [0xb0])
  FReturn -> (cp, [0xb1])

-- | One worker op into items: labels and branches stay symbolic,
-- everything else becomes fixed bytes.
opToItem :: CP -> FinishedOp -> (CP, [Item])
opToItem cp op = case op of
  FLabel name -> (cp, [ILab name])
  FGoto target -> (cp, [IBr 0xa7 target])
  FIfNe target -> (cp, [IBr 0x9a target])
  FIfEq target -> (cp, [IBr 0x99 target])
  FIfLt target -> (cp, [IBr 0x9b target])
  _ -> let (cp1, bytes) = emitOp cp op in (cp1, [IRaw bytes])

-- | Inverse conditions for the over-@goto_w@ trampoline.
invertCond :: Word8 -> Word8
invertCond 0x99 = 0x9a
invertCond 0x9a = 0x99
invertCond 0x9b = 0x9c
invertCond opc = opc

itemWidth :: Int -> Item -> Int
itemWidth _ (ILab _) = 0
itemWidth _ (IRaw bytes) = length bytes
itemWidth _ (IBr _ _) = 3
itemWidth _ (IGotoW _) = 5
itemWidth _ (ICondTramp _ _) = 8
-- | The switch case list is dense: one @(value, target)@ pair per
-- value from @low@ to @high@, gaps already mapped at the default arm.
itemWidth pos (ISwitch _ dense _) =
  let count = length dense
      pad = (4 - ((pos + 1) `mod` 4)) `mod` 4
  in 1 + pad + 12 + 4 * count

-- | Assign code offsets to items and collect the label map.
assignOffsets :: [Item] -> ([Int], Map.Map String Int)
assignOffsets items = go 0 items [] Map.empty
  where
    go :: Int -> [Item] -> [Int] -> Map.Map String Int -> ([Int], Map.Map String Int)
    go _ [] acc labels = (reverse acc, labels)
    go pos (item : rest) acc labels =
      let width = itemWidth pos item
          labels1 = case item of
            ILab name -> Map.insert name pos labels
            _ -> labels
      in go (pos + width) rest (pos : acc) labels1

s16fits :: Int -> Bool
s16fits off = -32768 <= off && off <= 32767

-- | Widen branches that cannot reach: @goto@ becomes @goto_w@ and a
-- conditional becomes its inverse over a @goto_w@ trampoline. Widths
-- only grow, so the fixpoint terminates.
widenItems :: [Int] -> Map.Map String Int -> [Item] -> ([Item], Bool)
widenItems offsets labels items = go offsets items [] False
  where
    go :: [Int] -> [Item] -> [Item] -> Bool -> ([Item], Bool)
    go _ [] acc changed = (reverse acc, changed)
    go (pos : poss) (item : rest) acc changed = case item of
      IBr 0xa7 target ->
        let off = Map.findWithDefault 0 target labels - pos
        in if s16fits off
          then go poss rest (item : acc) changed
          else go poss rest (IGotoW target : acc) True
      IBr opc target ->
        let off = Map.findWithDefault 0 target labels - pos
        in if s16fits off
          then go poss rest (item : acc) changed
          else go poss rest (ICondTramp opc target : acc) True
      _ -> go poss rest (item : acc) changed
    go [] _ acc changed = (reverse acc, changed)

-- | Lay out items into final bytes: iterate widening to a fixpoint
-- (bounded: widths only grow), then serialize every branch. Returns
-- the bytes, the label map, and the per-item code offsets (item
-- @i@ sits at offset @offs[i]@; widening preserves item count).
layoutItems :: [Item] -> Either String ([Word8], Map.Map String Int, [Int])
layoutItems items = loop items (0 :: Int)
  where
    loop :: [Item] -> Int -> Either String ([Word8], Map.Map String Int, [Int])
    loop current fuel
      | fuel > 50 = Left "classfile writer: branch layout did not converge"
      | otherwise =
          let (offsets, labels) = assignOffsets current
              (widened, changed) = widenItems offsets labels current
          in if changed
            then loop widened (fuel + 1)
            else do
              bytes <- serialize offsets labels current
              Right (bytes, labels, offsets)

    serialize :: [Int] -> Map.Map String Int -> [Item] -> Either String [Word8]
    serialize offsets labels current = do
      chunks <- mapM (serializeItem labels) (zip offsets current)
      Right (concat chunks)

    serializeItem :: Map.Map String Int -> (Int, Item) -> Either String [Word8]
    serializeItem labels (pos, item) = case item of
      ILab _ -> Right []
      IRaw bytes -> Right bytes
      IBr opc target -> case Map.lookup target labels of
        Nothing -> Left ("classfile writer: unresolved label: " ++ target)
        Just dest ->
          let off = dest - pos
          in if s16fits off
            then Right [opc, fromIntegral ((off `shiftR` 8) .&. 0xff), fromIntegral (off .&. 0xff)]
            else Left ("classfile writer: branch out of range: " ++ target)
      IGotoW target -> case Map.lookup target labels of
        Nothing -> Left ("classfile writer: unresolved label: " ++ target)
        Just dest ->
          let off = dest - pos
          in Right (0xc8 : s4bytes off)
      ICondTramp opc target -> case Map.lookup target labels of
        Nothing -> Left ("classfile writer: unresolved label: " ++ target)
        Just dest ->
          let off = dest - (pos + 3)
          in Right ([invertCond opc, 0x00, 0x08, 0xc8] ++ s4bytes off)
      ISwitch low dense defLabel -> do
        dests <- mapM (resolve labels) (map snd dense)
        defDest <- resolve labels defLabel
        let pad = (4 - ((pos + 1) `mod` 4)) `mod` 4
            offs = map (\d -> d - pos) dests
            hi = low + length dense - 1
        Right ([0xaa] ++ replicate pad 0x00 ++ s4bytes (defDest - pos)
          ++ s4bytes low ++ s4bytes hi ++ concatMap s4bytes offs)

    resolve :: Map.Map String Int -> String -> Either String Int
    resolve labels target = case Map.lookup target labels of
      Nothing -> Left ("classfile writer: unresolved label: " ++ target)
      Just dest -> Right dest

s4bytes :: Int -> [Word8]
s4bytes off =
  [ fromIntegral ((off `shiftR` 24) .&. 0xff)
  , fromIntegral ((off `shiftR` 16) .&. 0xff)
  , fromIntegral ((off `shiftR` 8) .&. 0xff)
  , fromIntegral (off .&. 0xff)
  ]

-- ------------------------------------------------------------ dataflow

-- | Verification types tracked through a worker body: enough to emit
-- honest @full_frame@ entries and an exact @max_stack@.
data FT
  = FTop
  | FInt
  | FFloat
  | FLong
  | FDouble
  | FNull
  | FObj String
  | FUninitThis
  | FUninitNew Int
  deriving (Eq, Show)

-- | One abstract state: locals (exactly @maxLocals@ entries, wide
-- values occupying their start slot plus a @Top@ pad) and the
-- operand stack (category-2 values are single entries here).
data FlowState = FlowState
  { flowLocals :: [FT]
  , flowStack :: [FT]
  } deriving (Show)

ftWords :: FT -> Int
ftWords FLong = 2
ftWords FDouble = 2
ftWords _ = 1

stackWords :: [FT] -> Int
stackWords = sum . map ftWords

joinFT :: FT -> FT -> FT
joinFT a b
  | a == b = a
  | otherwise = FTop

setLocal :: Int -> FT -> Bool -> [FT] -> [FT]
setLocal slot typ wide locals =
  let padded = take (slot + 2) (locals ++ repeat FTop)
      (before, rest) = splitAt slot padded
      after = drop 1 rest
      afterWide = if wide then FTop : drop 1 after else after
      core = take slot before ++ [typ] ++ afterWide
  in take (length locals) (core ++ repeat FTop)

-- | Parse a field descriptor into its stack shape.
fieldShape :: String -> (Int, FT)
fieldShape desc = case desc of
  "J" -> (2, FLong)
  "D" -> (2, FDouble)
  "F" -> (1, FFloat)
  "V" -> (0, FTop)
  ('B' : _) -> int1
  ('C' : _) -> int1
  ('S' : _) -> int1
  ('I' : _) -> int1
  ('Z' : _) -> int1
  ('L' : _) -> (1, FObj "java/lang/Object")
  ('[' : _) -> (1, FObj "java/lang/Object")
  _ -> (1, FObj "java/lang/Object")
  where
    int1 :: (Int, FT)
    int1 = (1, FInt)

-- | Parse a method descriptor into argument word counts and the
-- return shape. Arguments the descriptor cannot spell still consume
-- their conservative single word each.
methodShape :: String -> ([Int], (Int, FT))
methodShape desc = case break (== '(') desc of
  (_, '(' : rest) -> case break (== ')') rest of
    (args, ')' : ret) -> (argWords args, fieldShape ret)
    _ -> ([], (0, FTop))
  _ -> ([], (0, FTop))
  where
    argWords :: String -> [Int]
    argWords [] = []
    argWords ('J' : xs) = 2 : argWords xs
    argWords ('D' : xs) = 2 : argWords xs
    argWords ('B' : xs) = 1 : argWords xs
    argWords ('C' : xs) = 1 : argWords xs
    argWords ('F' : xs) = 1 : argWords xs
    argWords ('I' : xs) = 1 : argWords xs
    argWords ('S' : xs) = 1 : argWords xs
    argWords ('Z' : xs) = 1 : argWords xs
    argWords ('L' : xs) = 1 : argWords (drop 1 (dropWhile (/= ';') xs))
    argWords ('[' : xs) = 1 : argWords (dropWhile isArrayChar xs)
    argWords (_ : xs) = 1 : argWords xs
    isArrayChar :: Char -> Bool
    isArrayChar c = c == '[' || c == 'B' || c == 'C' || c == 'D' || c == 'F'
      || c == 'I' || c == 'J' || c == 'S' || c == 'Z'

-- | Pop @n@ words from the stack, refusing underflow.
popWords :: Int -> [FT] -> Either String [FT]
popWords n stack = go n stack
  where
    go :: Int -> [FT] -> Either String [FT]
    go 0 rest = Right rest
    go _ [] = Left "classfile writer: stack underflow"
    go k (top : rest)
      | ftWords top <= k = go (k - ftWords top) rest
      | otherwise = Left "classfile writer: misaligned stack pop"

-- | One op through the abstract state. Loads push their declared
-- shape regardless of the recorded local (the writer validates
-- bounds, never types); merges degrade conflicts to @Top@.
transferOp :: Int -> FinishedOp -> FlowState -> Either String FlowState
transferOp pos op st = case op of
  FLabel _ -> Right st
  FGoto _ -> Right st
  FIfNe _ -> pop1 st
  FIfEq _ -> pop1 st
  FIfLt _ -> pop1 st
  FLoadWord _ -> push FLong st
  FLoadRef _ -> push (FObj "java/lang/Object") st
  FLoadInt _ -> push FInt st
  FStoreWord slot -> do
    rest <- popWords 2 (flowStack st)
    Right st { flowLocals = setLocal slot FLong True (flowLocals st), flowStack = rest }
  FStoreRef slot -> do
    rest <- popWords 1 (flowStack st)
    Right st { flowLocals = setLocal slot (FObj "java/lang/Object") False (flowLocals st), flowStack = rest }
  FStoreInt slot -> do
    rest <- popWords 1 (flowStack st)
    Right st { flowLocals = setLocal slot FInt False (flowLocals st), flowStack = rest }
  FLdcInt _ -> push FInt st
  FLdcLong _ -> push FLong st
  FGetField _ _ desc -> do
    rest <- popWords 1 (flowStack st)
    let (_, typ) = fieldShape desc
    Right st { flowStack = typ : rest }
  FPutField _ _ desc -> do
    let (valWords, _) = fieldShape desc
    rest <- popWords (valWords + 1) (flowStack st)
    Right st { flowStack = rest }
  FCheckCast cls -> do
    rest <- popWords 1 (flowStack st)
    Right st { flowStack = castOf cls : rest }
  FArrayLoad -> popPush 2 (FObj "java/lang/Object") st
  FArrayLoadLong -> popPush 2 FLong st
  FArrayLoadInt -> popPush 2 FInt st
  FArrayStore -> popOnly 3 st
  FArrayStoreLong -> popOnly 4 st
  FArrayStoreByte -> popOnly 3 st
  FNew _ -> push (FUninitNew pos) st
  FNewWordArray _ -> popPush 1 (FObj "java/lang/Object") st
  FNewRefArray _ -> popPush 1 (FObj "java/lang/Object") st
  FNewByteArray _ -> popPush 1 (FObj "java/lang/Object") st
  FDup -> case flowStack st of
    (top : _)
      | ftWords top == 1 -> Right st { flowStack = top : flowStack st }
      | otherwise -> Left "classfile writer: dup of a category-2 value"
    [] -> Left "classfile writer: stack underflow"
  FPop -> popOnly 1 st
  FPop2 -> popOnly 2 st
  FInvokeSpecial _ _ desc -> invoke False desc st
  FInvokeStatic _ _ desc -> invoke True desc st
  FInvokeVirtual _ _ desc -> invoke False desc st
  FIAdd -> popPush 2 FInt st
  FI2L -> popPush 1 FLong st
  FLMul -> popPush 4 FLong st
  FLAdd -> popPush 4 FLong st
  FLSub -> popPush 4 FLong st
  FLCmp -> popPush 4 FInt st
  FLAnd -> popPush 4 FLong st
  FLOr -> popPush 4 FLong st
  FLXor -> popPush 4 FLong st
  FLShl -> popPush 3 FLong st
  FLShr -> popPush 3 FLong st
  FLUShr -> popPush 3 FLong st
  FL2I -> popPush 2 FInt st
  FFAdd -> popPush 2 FFloat st
  FDAdd -> popPush 4 FDouble st
  FFMul -> popPush 2 FFloat st
  FDMul -> popPush 4 FDouble st
  FFDiv -> popPush 2 FFloat st
  FDDiv -> popPush 4 FDouble st
  FF2D -> popPush 1 FDouble st
  FD2F -> popPush 2 FFloat st
  FFCmpG -> popPush 2 FInt st
  FFCmpL -> popPush 2 FInt st
  FDCmpG -> popPush 4 FInt st
  FDCmpL -> popPush 4 FInt st
  FIReturn -> popOnly 1 st
  FAReturn -> popOnly 1 st
  FReturn -> Right st
  where
    push :: FT -> FlowState -> Either String FlowState
    push typ s = Right s { flowStack = typ : flowStack s }
    pop1 :: FlowState -> Either String FlowState
    pop1 s = do
      rest <- popWords 1 (flowStack s)
      Right s { flowStack = rest }
    popPush :: Int -> FT -> FlowState -> Either String FlowState
    popPush n typ s = do
      rest <- popWords n (flowStack s)
      Right s { flowStack = typ : rest }
    popOnly :: Int -> FlowState -> Either String FlowState
    popOnly n s = do
      rest <- popWords n (flowStack s)
      Right s { flowStack = rest }
    invoke :: Bool -> String -> FlowState -> Either String FlowState
    invoke isStatic desc s = do
      let (args, (retWords, retTyp)) = methodShape desc
          popCount = sum args + (if isStatic then 0 else 1)
      rest <- popWords popCount (flowStack s)
      case retWords of
        0 -> Right s { flowStack = rest }
        _ -> Right s { flowStack = retTyp : rest }
    castOf :: String -> FT
    castOf ('[' : _) = FObj "java/lang/Object"
    castOf s = FObj (normClass s)

-- | Control-flow successors of op position @i@ (positions run
-- @0..n@, where @n@ is past the last op).
successors :: Map.Map String Int -> [FinishedOp] -> Int -> [Int]
successors labelPos code i
  | i < 0 || i >= length code = []
  | otherwise = case code !! i of
      FGoto t -> known t
      FIfNe t -> known t ++ [i + 1]
      FIfEq t -> known t ++ [i + 1]
      FIfLt t -> known t ++ [i + 1]
      FIReturn -> []
      FAReturn -> []
      FReturn -> []
      _ -> [i + 1]
  where
    known :: String -> [Int]
    known t = case Map.lookup t labelPos of
      Just p -> [p]
      Nothing -> []

-- | Run the worklist to a fixpoint: the state before every op plus
-- the peak stack depth in words. Stack-depth conflicts refuse: valid
-- code joins equal depths.
analyzeFlow :: [FinishedOp] -> FlowState -> Either String (Map.Map Int FlowState, Int)
analyzeFlow code entry = do
  let labels = [name | FLabel name <- code]
      labelPos = Map.fromList [(name, idx) | (idx, FLabel name) <- zip [0 ..] code, name `elem` labels]
  loop labelPos (Map.singleton 0 entry) [0] 0
  where
    loop :: Map.Map String Int -> Map.Map Int FlowState -> [Int] -> Int
      -> Either String (Map.Map Int FlowState, Int)
    loop _ states [] peak = Right (states, peak)
    loop labelPos states (pos : queue) peak
      | pos < 0 || pos > length code = loop labelPos states queue peak
      | otherwise = case Map.lookup pos states of
          Nothing -> loop labelPos states queue peak
          Just st -> do
            let peak1 = max peak (stackWords (flowStack st))
            if pos == length code
              then loop labelPos states queue peak1
              else do
                st1 <- transferOp pos (code !! pos) st
                let peak2 = max peak1 (stackWords (flowStack st1))
                    nexts = successors labelPos code pos
                (states1, queue1) <- mergeNexts states queue nexts st1
                loop labelPos states1 queue1 peak2

    mergeNexts :: Map.Map Int FlowState -> [Int] -> [Int] -> FlowState
      -> Either String (Map.Map Int FlowState, [Int])
    mergeNexts states queue [] _ = Right (states, queue)
    mergeNexts states queue (next : rest) st1 = case Map.lookup next states of
      Nothing -> mergeNexts (Map.insert next st1 states) (queue ++ [next]) rest st1
      Just old ->
        if length (flowStack old) /= length (flowStack st1)
          then Left "classfile writer: stack depth conflict at a control-flow join"
          else
            let joined = FlowState
                  { flowLocals = zipWith joinFT (flowLocals old) (flowLocals st1)
                  , flowStack = zipWith joinFT (flowStack old) (flowStack st1)
                  }
            in if flowLocals joined == flowLocals old && flowStack joined == flowStack old
              then mergeNexts states queue rest st1
              else mergeNexts (Map.insert next joined states) (queue ++ [next]) rest st1

-- ------------------------------------------------------------ stack map frames

-- | Encode one verification type, interning @Object@ classes. Wide
-- locals are single frame entries; the caller skips the pad slot.
encodeFT :: CP -> Map.Map Int Int -> FT -> (CP, [Word8])
encodeFT cp newOffsets typ = case typ of
  FTop -> (cp, [0x00])
  FInt -> (cp, [0x01])
  FFloat -> (cp, [0x02])
  FLong -> (cp, [0x04])
  FDouble -> (cp, [0x03])
  FNull -> (cp, [0x05])
  FObj cls ->
    let (cp1, ref) = cpClass cls cp
    in (cp1, [0x07, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff)])
  FUninitThis -> (cp, [0x06])
  FUninitNew pos -> case Map.lookup pos newOffsets of
    Just off -> (cp, [0x08, fromIntegral ((off `shiftR` 8) .&. 0xff), fromIntegral (off .&. 0xff)])
    Nothing -> (cp, [0x00])

-- | Frame locals in slot order: wide values emit one entry and skip
-- the pad slot, matching JVMS 4.7.4.
encodeLocals :: CP -> Map.Map Int Int -> [FT] -> (CP, [Word8])
encodeLocals cp _ [] = (cp, [])
encodeLocals cp newOffsets (typ : rest) =
  let (cp1, here) = encodeFT cp newOffsets typ
      skip = ftWords typ - 1
      (cp2, later) = encodeLocals cp1 newOffsets (drop skip rest)
  in (cp2, here ++ later)

-- | One @full_frame@ entry: @u1 255, u2 delta, locals, stack@.
encodeFrame :: CP -> Map.Map Int Int -> Int -> FlowState -> (CP, [Word8])
encodeFrame cp newOffsets delta st =
  let (cp1, locBytes) = encodeLocals cp newOffsets (flowLocals st)
      nLoc = countEntries (flowLocals st)
      (cp2, stackBytes) = encodeStack cp1 newOffsets (flowStack st)
      nStack = length (flowStack st)
  in (cp2, [0xff] ++ u2 delta ++ u2 nLoc ++ locBytes ++ u2 nStack ++ stackBytes)
  where
    countEntries :: [FT] -> Int
    countEntries [] = 0
    countEntries (t : ts) = 1 + countEntries (drop (ftWords t - 1) ts)
    encodeStack :: CP -> Map.Map Int Int -> [FT] -> (CP, [Word8])
    encodeStack c _ [] = (c, [])
    encodeStack c no (t : ts) =
      let (c1, here) = encodeFT c no t
          (c2, later) = encodeStack c1 no ts
      in (c2, here ++ later)

-- | The @StackMapTable@ body for frames in offset order: each delta
-- is relative to the previous frame (@-1@ before the first).
encodeFrames :: CP -> Map.Map Int Int -> [(Int, FlowState)] -> (CP, [Word8])
encodeFrames cp newOffsets frames = go cp (-1) sorted []
  where
    sorted :: [(Int, FlowState)]
    sorted = insertSorted frames
    insertSorted :: [(Int, FlowState)] -> [(Int, FlowState)]
    insertSorted [] = []
    insertSorted ((off, st) : rest) = insertOne (off, st) (insertSorted rest)
    insertOne :: (Int, FlowState) -> [(Int, FlowState)] -> [(Int, FlowState)]
    insertOne x [] = [x]
    insertOne x@(o, _) (y@(p, _) : ys)
      | o <= p = x : y : ys
      | otherwise = y : insertOne x ys
    go :: CP -> Int -> [(Int, FlowState)] -> [[Word8]] -> (CP, [Word8])
    go c _ [] acc = (c, u2 (length frames) ++ concat acc)
    go c prev ((off, st) : rest) acc =
      let (c1, entry) = encodeFrame c newOffsets (off - prev - 1) st
      in go c1 off rest (acc ++ [entry])

-- ------------------------------------------------------------ emitters

-- | Stack depth tracked through straight-line scaffolding:
-- @(current, peak)@ in words.
type Depth = (Int, Int)

bump :: Int -> Depth -> Depth
bump d (cur, peak) = let cur1 = cur + d in (cur1, max peak cur1)

-- | @ldc@ of a string constant.
ldcString :: String -> CP -> (CP, [Word8])
ldcString text cp =
  let (cp1, idx) = cpString text cp
  in if idx <= 255
    then (cp1, [0x12, fromIntegral idx])
    else (cp1, [0x13, fromIntegral ((idx `shiftR` 8) .&. 0xff), fromIntegral (idx .&. 0xff)])

refBytes :: (String -> String -> String -> CP -> (CP, Int)) -> Word8 -> String -> String -> String -> CP -> (CP, [Word8])
refBytes intern opc owner name desc cp =
  let (cp1, ref) = intern owner name desc cp
  in (cp1, [opc, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff)])

fieldRefBytes :: Word8 -> String -> String -> String -> CP -> (CP, [Word8])
fieldRefBytes = refBytes cpField

methodRefBytes :: Word8 -> String -> String -> String -> CP -> (CP, [Word8])
methodRefBytes = refBytes cpMethod

ctorDesc :: String
ctorDesc = "([Lghcjvm/rts/Info;[Ljava/lang/Object;[Lghcjvm/rts/Info;)V"

kindCode :: InfoKind -> Int
kindCode Function = 1
kindCode ReturnPoint = 2
kindCode Thunk = 6

-- | One @infos@ array entry: @dup@, slot, @aload_0@, label, then the
-- factory operands from the recorded info, then @aastore@. Thunks
-- take @thunkBlock@ with the capture proof bit; every other entry
-- takes @blockWithFormal@ with its recorded formal arity, matching
-- the reference writer's operand order.
emitInfoEntry :: String -> CP -> Depth -> MethodInfo -> (CP, Depth, [Item])
emitInfoEntry _ cp dep info =
  let idx = miIndex info
      (cp1, slotB) = pushInt idx cp
      (cp2, labelB) = pushInt idx cp1
      (cp3, nameB) = ldcString (miName info) cp2
      (cp4, iwB) = pushInt (miIncomingW info) cp3
      (cp5, irB) = pushInt (miIncomingR info) cp4
      (cp6, swB) = pushInt (miSavedW info) cp5
      (cp7, srB) = pushInt (miSavedR info) cp6
  in case miKind info of
    Thunk ->
      let (cp8, proofB) = pushInt (if miCaptureFullWidth info then 1 else 0) cp7
          (cp9, callB) = methodRefBytes 0xb8 infoClass "thunkBlock"
            "(Lghcjvm/rts/Code;ILjava/lang/String;IIIIZ)Lghcjvm/rts/Info;" cp8
          dep1 = bump 10 dep
          dep2 = bump (-7) dep1
          dep3 = bump (-3) dep2
      in (cp9, dep3,
          [ IRaw [0x59], IRaw slotB, IRaw [0x2a], IRaw labelB
          , IRaw nameB, IRaw iwB, IRaw irB, IRaw swB, IRaw srB
          , IRaw proofB, IRaw callB, IRaw [0x53]
          ])
    _ ->
      let (cp8, kindB) = pushInt (kindCode (miKind info)) cp7
          (cp9, formalB) = pushInt (miFormalArity info) cp8
          (cp10, callB) = methodRefBytes 0xb8 infoClass "blockWithFormal"
            "(Lghcjvm/rts/Code;IILjava/lang/String;IIIII)Lghcjvm/rts/Info;" cp9
          dep1 = bump 11 dep
          dep2 = bump (-8) dep1
          dep3 = bump (-3) dep2
      in (cp10, dep3,
          [ IRaw [0x59], IRaw slotB, IRaw [0x2a], IRaw labelB
          , IRaw kindB, IRaw nameB, IRaw iwB, IRaw irB, IRaw formalB
          , IRaw swB, IRaw srB, IRaw callB, IRaw [0x53]
          ])

-- | The public constructor: super call, table stores, the @infos@
-- array fill, and @return@. Straight-line, so no frames.
emitConstructor :: String -> CP -> [FinishedMethod] -> Either String (CP, BuiltMethod)
emitConstructor cls cp methods = do
  let (cp1, superInit) = methodRefBytes 0xb7 superClass "<init>" "()V" cp
      (cp2, putImports) = fieldRefBytes 0xb5 cls "imports" "[Lghcjvm/rts/Info;" cp1
      (cp3, putStatics) = fieldRefBytes 0xb5 cls "statics" "[Ljava/lang/Object;" cp2
      (cp4, putCons) = fieldRefBytes 0xb5 cls "cons" "[Lghcjvm/rts/Info;" cp3
      (cp5, infoArrIdx) = cpClass infoClass cp4
      slots = case [miIndex i | m <- methods, i <- fmInfos m] of
        [] -> 0
        idxs -> maximum idxs + 1
      (cp6, slotBytes) = pushInt slots cp5
      anewBytes =
        [0xbd, fromIntegral ((infoArrIdx `shiftR` 8) .&. 0xff), fromIntegral (infoArrIdx .&. 0xff)]
      prefix =
        [ IRaw [0x2a], IRaw superInit
        , IRaw [0x2a, 0x2b], IRaw putImports
        , IRaw [0x2a, 0x2c], IRaw putStatics
        , IRaw [0x2a, 0x2d], IRaw putCons
        , IRaw [0x2a], IRaw slotBytes, IRaw anewBytes
        ]
      dep0 = foldl (flip bump) (0, 0) [1, -1, 2, -2, 2, -2, 2, -2, 1, 1, 0]
      (cp7, depMid, entries) = foldl stepEntry (cp6, dep0, []) allInfos
      (cp8, putInfos) = fieldRefBytes 0xb5 cls "infos" "[Lghcjvm/rts/Info;" cp7
      depEnd = bump (-2) depMid
      items = prefix ++ entries ++ [IRaw putInfos, IRaw [0xb1]]
  (bytes, _, _) <- layoutItems items
  let (_, peak) = depEnd
  Right (cp8, BuiltMethod 0x0001 "<init>" ctorDesc peak 4 bytes Nothing)
  where
    allInfos :: [MethodInfo]
    allInfos = concatMap fmInfos methods
    stepEntry :: (CP, Depth, [Item]) -> MethodInfo -> (CP, Depth, [Item])
    stepEntry (c, d, acc) info =
      let (c1, d1, eItems) = emitInfoEntry cls c d info
      in (c1, d1, acc ++ eItems)

-- | The public @info(int)@ lookup: the direct indexed @infos@ read.
emitInfoLookup :: String -> CP -> Either String (CP, BuiltMethod)
emitInfoLookup cls cp = do
  let (cp1, getInfos) = fieldRefBytes 0xb4 cls "infos" "[Lghcjvm/rts/Info;" cp
      items =
        [ IRaw [0x2a], IRaw getInfos, IRaw [0x1b], IRaw [0x32], IRaw [0xb0] ]
  (bytes, _, _) <- layoutItems items
  Right (cp1, BuiltMethod 0x0011 "info" "(I)Lghcjvm/rts/Info;" 2 2 bytes Nothing)

-- | The public @run(int,Fiber)@ dispatcher: @iload_1@ over a
-- @tableswitch@ spanning the lowest to highest placed label, one arm
-- per method (@aload_0; aload_2; invokespecial bN; ireturn@), and the
-- @Fiber.fault("no block with this label")@ default arm. Every arm
-- carries a @full_frame@ over @[this, int, Fiber]@.
emitRun :: String -> CP -> [FinishedMethod] -> [Int] -> Either String (CP, BuiltMethod)
emitRun cls cp methods vals = do
  let pairs = sortPairs (zip vals methods)
      lo = minimum vals
      placed target = [armOf v | (v, _) <- pairs, v == target]
      armOf v = "run_arm_" ++ show v
      defName = "run_bad"
      dense = [(v, single (placed v)) | v <- [lo .. maximum vals]]
      single [name] = name
      single _ = defName
      entryLocals = FlowState [FObj cls, FInt, FObj fiberClass] []
      (cp1, armCalls) = foldl buildCall (cp, []) pairs
      (cp2, strB) = ldcString "no block with this label" cp1
      (cp3, faultB) = methodRefBytes 0xb6 fiberClass "fault" "(Ljava/lang/String;)I" cp2
      items =
        [IRaw [0x1b], ISwitch lo dense defName]
          ++ concatMap (armItems armOf) armCalls
          ++ [ ILab defName, IRaw [0x2c], IRaw strB, IRaw faultB, IRaw [0xac] ]
  (bytes, labelMap, _) <- layoutItems items
  rawFrames <- mapM (armFrame labelMap entryLocals) (map snd dense ++ [defName])
  let (cp4, frameBytes) = encodeFrames cp3 Map.empty (dedupeFrames rawFrames)
  Right (cp4, BuiltMethod 0x0011 "run" "(ILghcjvm/rts/Fiber;)I" 2 3 bytes (Just frameBytes))
  where
    sortPairs :: [(Int, FinishedMethod)] -> [(Int, FinishedMethod)]
    sortPairs [] = []
    sortPairs ((v, m) : rest) = sortPairs [(w, n) | (w, n) <- rest, w < v]
      ++ [(v, m)] ++ sortPairs [(w, n) | (w, n) <- rest, w >= v]
    buildCall :: (CP, [(Int, [Word8])]) -> (Int, FinishedMethod) -> (CP, [(Int, [Word8])])
    buildCall (c, acc) (v, m) =
      let (c1, callB) = methodRefBytes 0xb7 cls (fmName m) "(Lghcjvm/rts/Fiber;)I" c
      in (c1, acc ++ [(v, callB)])
    armItems :: (Int -> String) -> (Int, [Word8]) -> [Item]
    armItems nameOf (v, callB) =
      [ILab (nameOf v), IRaw [0x2a, 0x2c], IRaw callB, IRaw [0xac]]
    armFrame :: Map.Map String Int -> FlowState -> String -> Either String (Int, FlowState)
    armFrame labelMap st name = case Map.lookup name labelMap of
      Nothing -> Left ("classfile writer: run arm without an offset: " ++ name)
      Just off -> Right (off, st)
    dedupeFrames :: [(Int, FlowState)] -> [(Int, FlowState)]
    dedupeFrames [] = []
    dedupeFrames ((off, st) : rest)
      | any (\(o, _) -> o == off) rest = dedupeFrames rest
      | otherwise = (off, st) : dedupeFrames rest

-- | One private worker: replay the op stream, resolve branches,
-- compute @max_stack@ by dataflow, and frame every label past the
-- entry.
emitMethodCode :: String -> CP -> FinishedMethod -> Either String (CP, BuiltMethod)
emitMethodCode cls cp m = do
  let maxL = fmMaxLocals m
      code = fmCode m
      entry = FlowState (FObj cls : FObj fiberClass : replicate (maxL - 2) FTop) []
  (states, peak) <- analyzeFlow code entry
  let (cp1, items) = foldl buildItem (cp, []) code
  (bytes, _, itemOffs) <- layoutItems items
  let newOffsets = Map.fromList
        [(i, off) | (i, op, off) <- zip3 [0 ..] code itemOffs, isNewOp op]
      rawFrames =
        [ (off, st)
        | (i, op) <- zip [0 ..] code
        , FLabel _ <- [op]
        , let off = itemOffs !! i
        , off > 0
        , Just st <- [Map.lookup i states]
        ]
      frameStates = dedupeOffsets rawFrames
      (cp2, frameBytes) = encodeFrames cp1 newOffsets frameStates
      frames = if null frameStates then Nothing else Just frameBytes
  Right (cp2, BuiltMethod 0x0012 (fmName m) (fmDescriptor m) peak maxL bytes frames)
  where
    buildItem :: (CP, [Item]) -> FinishedOp -> (CP, [Item])
    buildItem (c, acc) op =
      let (c1, eItems) = opToItem c op
      in (c1, acc ++ eItems)
    isNewOp :: FinishedOp -> Bool
    isNewOp (FNew _) = True
    isNewOp _ = False
    dedupeOffsets :: [(Int, FlowState)] -> [(Int, FlowState)]
    dedupeOffsets [] = []
    dedupeOffsets ((off, st) : rest)
      | any (\(o, _) -> o == off) rest = dedupeOffsets rest
      | otherwise = (off, st) : dedupeOffsets rest
