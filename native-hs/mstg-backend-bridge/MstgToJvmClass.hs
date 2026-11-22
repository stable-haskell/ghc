-- SPDX-License-Identifier: Apache-2.0
-- | @MSTG 3.0@ to JVM codegen bridge: direct @MstgModule -> ClassFile@.
--
-- Optimized ('jvm25Profile') 'MstgModule' programs lower through
-- 'toJstgDoc' (every managed node returns to valid base-subset JSTG)
-- into a self-contained JVM @ClassFile v69@ (Java 25) emitter with
-- @StackMapTable@ frames. General STG is supported: arity-@n > 0@
-- closures lower to a static worker method plus a @bridge\/rt\/Fun@
-- subclass (arity-@0@ updatable\/single-entry closures to
-- @bridge\/rt\/Thunk@ subclasses), recursive lets tie the knot with
-- pre-allocated slots and back-patching, @Word#@\/@Double#@\/@Char#@\/
-- string\/tag\/exception\/state primops lower to JDK unsigned
-- arithmetic, conversion, @tableswitch@, exception-table, and
-- @System.out@ forms, and over-wide constructors use field
-- back-patching creators. Anything outside the subset is refused with
-- a named reason. Zero @java@ calls at compile time ('INV-COMP-006'):
-- output is verified two ways, first structurally in
-- pure Haskell (magic, version, constant pool, @StackMapTable@
-- presence), then live with @javap -v -c@ and @java -cp@ execution.
module MstgToJvmClass
  ( JvmProgram (..)
  , ProbeReport (..)
  , jvmCompileDoc
  , jvmCompileModules
  , mstgToJvmProgram
  , probeBootArchiveJvm
  , jvmAssembleJar
  , jvmClassBytes
  , hasStackMapTable
  , jvmMainClassName
  ) where

import Data.Bits (shiftR, (.&.))
import Data.Char (isAlphaNum, ord)
import Data.List (nub, sort, sortOn)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Jstg.Ast
import JarWriter (writeJar)
import qualified JvmClosureLower as Closure
import qualified JvmPrimopLower as Primop
import JvmPureRtsGen (pureRtsClasses)
import MstgAst (MstgModule)
import MstgBridge (toJstgDoc)

-- ---------------------------------------------------------------------------
-- Public surface
-- ---------------------------------------------------------------------------

-- | One compiled JVM program: the main class binary name plus every
-- class file (main plus synthetic @bridge\/rt@ data classes) as
-- @(binary-name, bytes)@ pairs with @/@ separators.
data JvmProgram = JvmProgram
  { jvmMainClass :: String
  , jvmClasses :: [(String, BS.ByteString)]
  } deriving (Eq, Show)

-- | Compile one JSTG document (usually via 'toJstgDoc' of an optimized
-- 'MstgModule') to a runnable JVM program. The named top-level binding
-- is the entry; the baked integer arguments specialize the generated
-- @main@, which prints the integer result. Every program embeds the
-- shared @bridge\/rt@ runtime classes ('pureRtsClasses').
jvmCompileDoc :: AstDoc -> String -> [Integer] -> Either String JvmProgram
jvmCompileDoc doc entry args = do
  classes <- compileModule doc entry args
  Right (JvmProgram (jvmMainClassName doc) classes)

-- | Compile several JSTG documents to one JVM program with
-- cross-module static calls. Each document becomes one
-- @bridge\/\<Sanitized\>@ class; the entry is spelled @Module.func@
-- and its class carries the generated @main@. Shared @bridge\/rt@
-- runtime bytes are embedded once.
jvmCompileModules :: [AstDoc] -> String -> [Integer] -> Either String JvmProgram
jvmCompileModules docs entry args = do
  (entryMod, entryFun) <- splitEntry entry
  entryDoc <- case [doc | doc <- docs, astModule doc == entryMod] of
    [doc] -> Right doc
    [] -> refuse ("unknown entry module " ++ entryMod)
    _ -> refuse ("duplicate module " ++ entryMod)
  let namer doc = "bridge/" ++ sanitize (astModule doc)
  globals <- buildGlobals namer docs
  parts <- mapM (compileOneModule globals namer entryMod entryFun args) docs
  let names = [name | (name, _, _) <- parts]
  _ <- if length (nub names) == length names
    then Right ()
    else refuse "duplicate sanitized module class"
  let classes = [(name, bytes) | (name, bytes, _) <- parts]
        ++ concat [extras | (_, _, extras) <- parts]
        ++ pureRtsClasses
      mainCls = namer entryDoc
  Right (JvmProgram mainCls classes)

-- | Split a @Module.func@ entry spelling at the last dot.
splitEntry :: String -> Either String (String, String)
splitEntry entry =
  case break (== '.') (reverse entry) of
    (revFun, '.' : revMod)
      | not (null revFun) && not (null revMod) ->
          Right (reverse revMod, reverse revFun)
    _ -> refuse ("entry must be spelled Module.func, got " ++ entry)

-- | Boot-archive probe: total documents, how many lower end to end,
-- and refusal reasons with occurrence counts.
data ProbeReport = ProbeReport
  { prTotal :: Int
  , prLowered :: Int
  , prRefused :: [(String, Int)]
  } deriving (Eq, Show)

-- | Probe a list of documents without emitting code: every document
-- runs constructor, binding, top-level, and method lowering; successes
-- count as lowered and failures bucket by refusal reason.
probeBootArchiveJvm :: [AstDoc] -> ProbeReport
probeBootArchiveJvm docs =
  ProbeReport (length docs) lowered (sort (Map.toList buckets))
  where
    (lowered, buckets) = foldl' step (0, Map.empty) docs
    step (ok, counts) doc = case probeDoc doc of
      Right () -> (ok + 1, counts)
      Left why -> (ok, Map.insertWith (+) why 1 counts)

-- | Lower one document end to end, discarding emission.
probeDoc :: AstDoc -> Either String ()
probeDoc doc = do
  cons <- buildCons (astConstructors doc)
  binds <- topBinds doc
  tops <- buildTops binds
  let tycons = buildTyCons (astTycons doc)
      clsName = "bridge/" ++ sanitize (astModule doc)
      st0 = freshState tops cons clsName (astModule doc) Map.empty tycons
  (_, _) <- compileBinds binds clsName st0
  Right ()

-- | Compile an 'MstgModule' through 'toJstgDoc' to a runnable JVM
-- program. Any managed node lowers back to base-subset JSTG first, so
-- @0@-pass and @6@-pass modules compile identically.
mstgToJvmProgram :: MstgModule -> String -> [Integer] -> Either String JvmProgram
mstgToJvmProgram mm entry args = do
  doc <- toJstgDoc mm
  jvmCompileDoc doc entry args

-- | Pack a compiled program as an executable @.jar@ with the main
-- class recorded in the manifest.
jvmAssembleJar :: JvmProgram -> Either String BS.ByteString
jvmAssembleJar prog = writeJar (Just (dotName (jvmMainClass prog))) entries
  where
    entries = [(name ++ ".class", bytes) | (name, bytes) <- jvmClasses prog]
    dotName = map (\c -> if c == '/' then '.' else c)

-- | Look up one class file inside a compiled program.
jvmClassBytes :: JvmProgram -> String -> Either String BS.ByteString
jvmClassBytes prog name = case lookup name (jvmClasses prog) of
  Just bytes -> Right bytes
  Nothing -> Left ("jvm: unknown class in program: " ++ name)

-- | Binary name of the generated main class for a module.
jvmMainClassName :: AstDoc -> String
jvmMainClassName doc = "bridge/" ++ sanitize (astModule doc) ++ "Main"

sanitize :: String -> String
sanitize = map (\c -> if isAlphaNum c || c == '_' then c else '_')

-- | Structural check: the class bytes carry a @StackMapTable@ attribute
-- (required for verification of branched v69 code). Pure Haskell, no
-- @java@ involved.
hasStackMapTable :: BS.ByteString -> Bool
hasStackMapTable bytes =
  let text = map (toEnum . fromEnum) (BS.unpack bytes) :: String
      needle = "StackMapTable"
  in contains needle text
  where
    contains _ [] = False
    contains needle hay@( _ : rest)
      | take (length needle) hay == needle = True
      | otherwise = contains needle rest

-- ---------------------------------------------------------------------------
-- Class file emission
-- ---------------------------------------------------------------------------

-- Verification types tracked by the compiler. 'VLong' and 'VDouble'
-- are two-word JVM values ('J' and 'D' descriptors); every other
-- scalar is a single word.
data VType = VInt | VLong | VDouble | VRef deriving (Eq, Show)

-- | Word size of one verification type on the JVM operand stack and in
-- the local variable array.
slotWords :: VType -> Int
slotWords VLong = 2
slotWords VDouble = 2
slotWords _ = 1

-- | Word size of a whole verification stack.
stackWords :: [VType] -> Int
stackWords = sum . map slotWords

-- Raw JVM opcodes used by the emitter (operands resolved to pool
-- indices or relative labels before layout).
data Op
  = OLabel String
  | OGoto String
  | OIfNe String | OIfEq String
  | OIfNull String | OIfNonNull String
  | OIfIcmp EqKind String
  | OLoadInt Int | OStoreInt Int
  | OLoadLong Int | OStoreLong Int
  | OLoadDouble Int | OStoreDouble Int
  | OLoadRef Int | OStoreRef Int
  | OConstInt Int
  | OLdcInt Int
  | OLdcString String
  | OLdcLong Integer
  | OLdcDouble Integer
  | OIAdd | OISub | OIMul | OIDiv | OIRem | OINeg
  | OLongAdd | OLongSub | OLongMul | OLongDiv | OLongRem
  | OLongAnd | OLongOr | OLongXor | OLongNeg | OLongCmp
  | OLongShl | OLongShr | OLongUshr
  | ODoubleAdd | ODoubleSub | ODoubleMul | ODoubleDiv | ODoubleCmpG
  | OIntToLong | OIntToDouble | OIntToChar
  | OLongToInt | OLongToDouble | ODoubleToInt | ODoubleToLong
  | OSwap | OPop | OPop2 | ODup | ODupX1 | ODup2
  | OGetStatic String String String
  | OInvokeStatic String String String
  | OInvokeVirtual String String String
  | OInvokeSpecial String String String
  | OGetField String String String
  | ONew String | OCheckCast String | OInstanceOf String
  | ONewArray Int | OANewArray String | OArrayLength
  | OBALoad | OBAStore | OAALoad | OAAStore | OIALoad | OIAStore
  | ONull
  | OPutField String String String
  | OAThrow
  | OTableSwitch String Int Int [String]
  | OLookupSwitch String [(Integer, String)]
  | OAReturn | OIReturn | OLReturn | ODReturn | OReturn
  deriving (Eq, Show)

data EqKind = KEq | KNe | KLt | KLe | KGe | KGl deriving (Eq, Show)

-- Constant pool entries.
data Cp
  = CpUtf8 String
  | CpInt Int
  | CpLong Integer
  | CpDouble Integer
  | CpClass Int
  | CpString Int
  | CpNameAndType Int Int
  | CpFieldref Int Int
  | CpMethodref Int Int
  deriving (Eq, Ord, Show)

-- Pool builder: interned entries plus next-index assignment. Long and
-- double constants occupy two pool slots, so the next index tracks
-- wide entries explicitly instead of counting mappings.
data Pool = Pool { unPool :: Map.Map Cp Int, poolNextFree :: Int }
  deriving (Show)

emptyPool :: Pool
emptyPool = Pool Map.empty 1

-- | Pool slots occupied by one entry.
cpSlots :: Cp -> Int
cpSlots (CpLong _) = 2
cpSlots (CpDouble _) = 2
cpSlots _ = 1

intern :: Cp -> Pool -> (Int, Pool)
intern entry (Pool mapping next) = case Map.lookup entry mapping of
  Just idx -> (idx, Pool mapping next)
  Nothing -> (next, Pool (Map.insert entry next mapping) (next + cpSlots entry))

-- Byte writers.

putU2 :: Int -> [Word8]
putU2 n = [fromIntegral ((n `shiftR` 8) .&. 0xFF), fromIntegral (n .&. 0xFF)]

putU4 :: Int -> [Word8]
putU4 n =
  [ fromIntegral ((n `shiftR` 24) .&. 0xFF)
  , fromIntegral ((n `shiftR` 16) .&. 0xFF)
  , fromIntegral ((n `shiftR` 8) .&. 0xFF)
  , fromIntegral (n .&. 0xFF)
  ]

putU8 :: Integer -> [Word8]
putU8 n =
  [ fromIntegral ((n `shiftR` 56) .&. 0xFF)
  , fromIntegral ((n `shiftR` 48) .&. 0xFF)
  , fromIntegral ((n `shiftR` 40) .&. 0xFF)
  , fromIntegral ((n `shiftR` 32) .&. 0xFF)
  , fromIntegral ((n `shiftR` 24) .&. 0xFF)
  , fromIntegral ((n `shiftR` 16) .&. 0xFF)
  , fromIntegral ((n `shiftR` 8) .&. 0xFF)
  , fromIntegral (n .&. 0xFF)
  ]

putUtf8Body :: String -> [Word8]
putUtf8Body = concatMap encodeChar
  where
    encodeChar c =
      let n = ord c
      in if n < 0x80 then [fromIntegral n]
        else if n < 0x800
          then [fromIntegral (0xC0 + (n `shiftR` 6)), fromIntegral (0x80 + (n .&. 0x3F))]
          else [ fromIntegral (0xE0 + (n `shiftR` 12))
               , fromIntegral (0x80 + ((n `shiftR` 6) .&. 0x3F))
               , fromIntegral (0x80 + (n .&. 0x3F)) ]

-- Frame-tracked instruction: opcode bytes plus stack effect and jump
-- targets for the layout\/frame pass.
data Insn = Insn
  { insnBytes :: [Word8]
  , insnDelta :: Int
  , insnTargets :: [String]
  } deriving (Show)

-- Exception-table entry: protected range plus handler label. A 'Nothing'
-- catch class is a finally-style catch-all (catch_type 0); a 'Just'
-- class carries the binary name of the caught throwable.
data ExHandler = ExHandler
  { ehStart :: String
  , ehEnd :: String
  , ehHandler :: String
  , ehCatch :: Maybe String
  } deriving (Show)

-- Assembled method: code ops plus locals, stack depth, and exception
-- table info.
data AsmMethod = AsmMethod
  { amName :: String
  , amDesc :: String
  , amAccess :: Int
  , amMaxLocals :: Int
  , amLocals :: [VType]
  , amOps :: [Op]
  , amHandlers :: [ExHandler]
  } deriving (Show)

-- ---------------------------------------------------------------------------
-- Instruction encoding
-- ---------------------------------------------------------------------------

-- One laid-out chunk: optional label, bytes (branches carry a zero
-- placeholder patched after layout), stack delta, branch targets, and
-- an optional switch patch resolved with alignment padding.
data Chunk = Chunk
  { chunkLabel :: Maybe String
  , chunkBytes :: [Word8]
  , chunkDelta :: Int
  , chunkTargets :: [String]
  , chunkFalls :: Bool
  , chunkSwitch :: Maybe SwitchSpec
  } deriving (Show)

-- | Switch dispatch patch: default label plus sorted case labels.
-- 'swTable' selects @tableswitch@ (dense) over @lookupswitch@.
data SwitchSpec = SwitchSpec
  { swDefault :: String
  , swCases :: [(Integer, String)]
  , swTable :: Bool
  , swLow :: Int
  , swHigh :: Int
  } deriving (Show)

-- | Placeholder length of a switch chunk before alignment is known
-- (the maximum over all alignments).
switchPlacedLen :: SwitchSpec -> Int
switchPlacedLen spec = switchLenAt 0 spec

-- | Final length of a switch chunk starting at the given offset.
switchLenAt :: Int -> SwitchSpec -> Int
switchLenAt off spec = 1 + pad + bodyLen
  where
    pad = (4 - ((off + 1) `mod` 4)) `mod` 4
    bodyLen
      | swTable spec = 4 * (3 + (swHigh spec - swLow spec + 1))
      | otherwise = 4 * (2 + length (swCases spec))

-- Count single-word argument slots in a method descriptor.
descArgCount :: String -> Int
descArgCount desc = count (takeWhile (/= ')') (drop 1 desc))
  where
    count [] = 0
    count ('L' : rest) = 1 + count (drop 1 (dropWhile (/= ';') rest))
    count ('[' : rest) = 1 + count (skipElem (dropWhile (== '[') rest))
    count (_ : rest) = 1 + count rest
    skipElem [] = []
    skipElem ('L' : rest) = drop 1 (dropWhile (/= ';') rest)
    skipElem (_ : rest) = rest

descReturnsValue :: String -> Bool
descReturnsValue desc = case dropWhile (/= ')') desc of
  (')' : 'V' : _) -> False
  _ -> True

encodeOp :: Op -> Pool -> Either String (Chunk, Pool)
encodeOp op pool = case op of
  OLabel name -> Right (plain (Just name) [] 0 [] True, pool)
  OGoto target -> Right (plain Nothing [0xA7, 0, 0] 0 [target] False, pool)
  OIfNe target -> Right (plain Nothing [0x9A, 0, 0] (-1) [target] True, pool)
  OIfEq target -> Right (plain Nothing [0x99, 0, 0] (-1) [target] True, pool)
  OIfNull target -> Right (plain Nothing [0xC6, 0, 0] (-1) [target] True, pool)
  OIfNonNull target -> Right (plain Nothing [0xC7, 0, 0] (-1) [target] True, pool)
  OIfIcmp kind target ->
    let opcode = case kind of
          KEq -> 0x9F
          KNe -> 0xA0
          KLt -> 0xA1
          KGe -> 0xA2
          KGl -> 0xA3
          KLe -> 0xA4
    in Right (plain Nothing [opcode, 0, 0] (-2) [target] True, pool)
  OLoadInt slot -> Right (plain Nothing (shortOrWide 0x1A 0x15 slot) 1 [] True, pool)
  OStoreInt slot -> Right (plain Nothing (shortOrWide 0x3B 0x36 slot) (-1) [] True, pool)
  OLoadLong slot -> Right (plain Nothing (shortOrWide 0x1E 0x16 slot) 2 [] True, pool)
  OStoreLong slot -> Right (plain Nothing (shortOrWide 0x3F 0x37 slot) (-2) [] True, pool)
  OLoadDouble slot -> Right (plain Nothing (shortOrWide 0x27 0x18 slot) 2 [] True, pool)
  OStoreDouble slot -> Right (plain Nothing (shortOrWide 0x4F 0x39 slot) (-2) [] True, pool)
  OLoadRef slot -> Right (plain Nothing (shortOrWide 0x2A 0x19 slot) 1 [] True, pool)
  OStoreRef slot -> Right (plain Nothing (shortOrWide 0x4B 0x3A slot) (-1) [] True, pool)
  OConstInt n
    | n == -1 -> Right (plain Nothing [0x02] 1 [] True, pool)
    | n >= 0 && n <= 5 -> Right (plain Nothing [0x03 + fromIntegral n] 1 [] True, pool)
    | n >= -128 && n <= 127 ->
        Right (plain Nothing [0x10, fromIntegral (n `mod` 256)] 1 [] True, pool)
    | n >= -32768 && n <= 32767 ->
        Right (plain Nothing [0x11, fromIntegral ((n `shiftR` 8) .&. 0xFF)
                             , fromIntegral (n .&. 0xFF)] 1 [] True, pool)
    | otherwise -> encodeOp (OLdcInt n) pool
  OLdcInt n -> do
    let (utfIdx, pool1) = intern (CpInt n) pool
    if utfIdx > 255
      then Left "jvm-bridge refuses: constant pool index overflow on ldc"
      else Right (plain Nothing [0x12, fromIntegral utfIdx] 1 [] True, pool1)
  OLdcString text -> do
    let (utfIdx, pool1) = intern (CpUtf8 text) pool
        (strIdx, pool2) = intern (CpString utfIdx) pool1
    if strIdx > 255
      then Right (plain Nothing ([0x13] ++ putU2 strIdx) 1 [] True, pool2)
      else Right (plain Nothing [0x12, fromIntegral strIdx] 1 [] True, pool2)
  OLdcLong n -> do
    let (longIdx, pool1) = intern (CpLong n) pool
    if longIdx > 65535
      then Left "jvm-bridge refuses: constant pool index overflow on ldc2_w"
      else Right (plain Nothing ([0x14] ++ putU2 longIdx) 2 [] True, pool1)
  OLdcDouble bits -> do
    let (dblIdx, pool1) = intern (CpDouble bits) pool
    if dblIdx > 65535
      then Left "jvm-bridge refuses: constant pool index overflow on ldc2_w"
      else Right (plain Nothing ([0x14] ++ putU2 dblIdx) 2 [] True, pool1)
  OIAdd -> Right (plain Nothing [0x60] (-1) [] True, pool)
  OISub -> Right (plain Nothing [0x64] (-1) [] True, pool)
  OIMul -> Right (plain Nothing [0x68] (-1) [] True, pool)
  OIDiv -> Right (plain Nothing [0x6C] (-1) [] True, pool)
  OIRem -> Right (plain Nothing [0x70] (-1) [] True, pool)
  OINeg -> Right (plain Nothing [0x74] 0 [] True, pool)
  OLongAdd -> Right (plain Nothing [0x61] (-2) [] True, pool)
  OLongSub -> Right (plain Nothing [0x65] (-2) [] True, pool)
  OLongMul -> Right (plain Nothing [0x69] (-2) [] True, pool)
  OLongDiv -> Right (plain Nothing [0x6D] (-2) [] True, pool)
  OLongRem -> Right (plain Nothing [0x71] (-2) [] True, pool)
  OLongAnd -> Right (plain Nothing [0x7F] (-2) [] True, pool)
  OLongOr -> Right (plain Nothing [0x81] (-2) [] True, pool)
  OLongXor -> Right (plain Nothing [0x83] (-2) [] True, pool)
  OLongNeg -> Right (plain Nothing [0x75] 0 [] True, pool)
  OLongCmp -> Right (plain Nothing [0x94] (-3) [] True, pool)
  OLongShl -> Right (plain Nothing [0x79] (-1) [] True, pool)
  OLongShr -> Right (plain Nothing [0x7B] (-1) [] True, pool)
  OLongUshr -> Right (plain Nothing [0x7D] (-1) [] True, pool)
  ODoubleAdd -> Right (plain Nothing [0x63] (-2) [] True, pool)
  ODoubleSub -> Right (plain Nothing [0x67] (-2) [] True, pool)
  ODoubleMul -> Right (plain Nothing [0x6B] (-2) [] True, pool)
  ODoubleDiv -> Right (plain Nothing [0x6F] (-2) [] True, pool)
  ODoubleCmpG -> Right (plain Nothing [0x98] (-3) [] True, pool)
  OIntToLong -> Right (plain Nothing [0x85] 1 [] True, pool)
  OIntToDouble -> Right (plain Nothing [0x87] 1 [] True, pool)
  OIntToChar -> Right (plain Nothing [0x92] 0 [] True, pool)
  OLongToInt -> Right (plain Nothing [0x88] (-1) [] True, pool)
  OLongToDouble -> Right (plain Nothing [0x8A] 0 [] True, pool)
  ODoubleToInt -> Right (plain Nothing [0x8E] (-1) [] True, pool)
  ODoubleToLong -> Right (plain Nothing [0x8F] (-1) [] True, pool)
  OSwap -> Right (plain Nothing [0x5F] 0 [] True, pool)
  OPop -> Right (plain Nothing [0x57] (-1) [] True, pool)
  OPop2 -> Right (plain Nothing [0x58] (-2) [] True, pool)
  ODup -> Right (plain Nothing [0x59] 1 [] True, pool)
  ODupX1 -> Right (plain Nothing [0x5A] 1 [] True, pool)
  ODup2 -> Right (plain Nothing [0x5C] 2 [] True, pool)
  OGetStatic owner name desc -> do
    (bytes, pool1) <- fieldRef 0xB2 owner name desc pool
    Right (plain Nothing bytes 1 [] True, pool1)
  OInvokeStatic owner name desc -> do
    (bytes, pool1) <- methodRef 0xB8 owner name desc pool
    let delta = (if descReturnsValue desc then 1 else 0) - descArgCount desc
    Right (plain Nothing bytes delta [] True, pool1)
  OInvokeVirtual owner name desc -> do
    (bytes, pool1) <- methodRef 0xB6 owner name desc pool
    let delta = (if descReturnsValue desc then 1 else 0) - descArgCount desc - 1
    Right (plain Nothing bytes delta [] True, pool1)
  OInvokeSpecial owner name desc -> do
    (bytes, pool1) <- methodRef 0xB7 owner name desc pool
    let delta = (if descReturnsValue desc then 1 else 0) - descArgCount desc - 1
    Right (plain Nothing bytes delta [] True, pool1)
  OGetField owner name desc -> do
    (bytes, pool1) <- fieldRef 0xB4 owner name desc pool
    Right (plain Nothing bytes 0 [] True, pool1)
  ONew cls -> do
    (bytes, pool1) <- classRef 0xBB cls pool
    Right (plain Nothing bytes 1 [] True, pool1)
  ONull -> Right (plain Nothing [0x01] 1 [] True, pool)
  OPutField owner name desc -> do
    (bytes, pool1) <- fieldRef 0xB5 owner name desc pool
    Right (plain Nothing bytes (-2) [] True, pool1)
  OCheckCast cls -> do
    (bytes, pool1) <- classRef 0xC0 cls pool
    Right (plain Nothing bytes 0 [] True, pool1)
  OInstanceOf cls -> do
    (bytes, pool1) <- classRef 0xC1 cls pool
    Right (plain Nothing bytes 0 [] True, pool1)
  ONewArray atype -> Right (plain Nothing [0xBC, fromIntegral atype] 0 [] True, pool)
  OANewArray cls -> do
    (bytes, pool1) <- classRef 0xBD cls pool
    Right (plain Nothing bytes 0 [] True, pool1)
  OArrayLength -> Right (plain Nothing [0xBE] 0 [] True, pool)
  OBALoad -> Right (plain Nothing [0x33] (-1) [] True, pool)
  OBAStore -> Right (plain Nothing [0x54] (-3) [] True, pool)
  OAALoad -> Right (plain Nothing [0x32] (-1) [] True, pool)
  OAAStore -> Right (plain Nothing [0x53] (-3) [] True, pool)
  OIALoad -> Right (plain Nothing [0x2E] (-1) [] True, pool)
  OIAStore -> Right (plain Nothing [0x4F] (-3) [] True, pool)
  -- @athrow@ never falls through in JVMS §4.10.1.6; unreachable
  -- continuation instructions are stripped before layout.
  OAThrow -> Right (plain Nothing [0xBF] (-1) [] False, pool)
  OTableSwitch def low high labels ->
    Right (switchChunk 0xAA (SwitchSpec def (zip [toInteger low ..] labels) True low high) pool)
  OLookupSwitch def pairs ->
    Right (switchChunk 0xAB (SwitchSpec def (sortOn fst pairs) False 0 0) pool)
  OAReturn -> Right (plain Nothing [0xB0] (-1) [] False, pool)
  OIReturn -> Right (plain Nothing [0xAC] (-1) [] False, pool)
  OLReturn -> Right (plain Nothing [0xAD] (-1) [] False, pool)
  ODReturn -> Right (plain Nothing [0xAF] (-1) [] False, pool)
  OReturn -> Right (plain Nothing [0xB1] 0 [] False, pool)
  where
    plain label bytes delta targets falls =
      Chunk label bytes delta targets falls Nothing
    switchChunk opcode spec pool0 =
      let targets = swDefault spec : map snd (swCases spec)
          placeholder = opcode : replicate (switchPlacedLen spec - 1) 0
       in (Chunk Nothing placeholder 0 targets False (Just spec), pool0)
    shortOrWide _ _ slot | slot > 255 =
      -- Compiler-allocated slots stay far below this bound; the
      -- compiler refuses pathological modules first.
      error "jvm-bridge: local slot overflow"
    shortOrWide base _ slot | slot < 4 = [fromIntegral (base + slot)]
    shortOrWide _ wide slot = [wide, fromIntegral slot]

-- | Intern @(owner, name, descriptor)@ in canonical Utf8-first order
-- and encode a field-access instruction.
fieldRef :: Word8 -> String -> String -> String -> Pool -> Either String ([Word8], Pool)
fieldRef opcode owner name desc pool =
  let (oIdx, p1) = intern (CpUtf8 owner) pool
      (nIdx, p2) = intern (CpUtf8 name) p1
      (dIdx, p3) = intern (CpUtf8 desc) p2
      (cIdx, p4) = intern (CpClass oIdx) p3
      (tIdx, p5) = intern (CpNameAndType nIdx dIdx) p4
      (rIdx, p6) = intern (CpFieldref cIdx tIdx) p5
  in Right (opcode : putU2 rIdx, p6)

-- | Intern @(owner, name, descriptor)@ in canonical order and encode
-- a method-invocation instruction.
methodRef :: Word8 -> String -> String -> String -> Pool -> Either String ([Word8], Pool)
methodRef opcode owner name desc pool =
  let (oIdx, p1) = intern (CpUtf8 owner) pool
      (nIdx, p2) = intern (CpUtf8 name) p1
      (dIdx, p3) = intern (CpUtf8 desc) p2
      (cIdx, p4) = intern (CpClass oIdx) p3
      (tIdx, p5) = intern (CpNameAndType nIdx dIdx) p4
      (rIdx, p6) = intern (CpMethodref cIdx tIdx) p5
  in Right (opcode : putU2 rIdx, p6)

-- | Intern a class name in canonical order and encode a
-- single-operand type instruction.
classRef :: Word8 -> String -> Pool -> Either String ([Word8], Pool)
classRef opcode cls pool =
  let (oIdx, p1) = intern (CpUtf8 cls) pool
      (cIdx, p2) = intern (CpClass oIdx) p1
  in Right (opcode : putU2 cIdx, p2)

-- ---------------------------------------------------------------------------
-- Layout, stack\/type inference, StackMapTable
-- ---------------------------------------------------------------------------

-- | Static type effect of one op: values popped and pushed. 'ODup'
-- and 'OSwap' are handled directly on the type stack (see 'applyOp').
opEffect :: Op -> (Int, [VType])
opEffect op = case op of
  OLabel _ -> (0, [])
  OGoto _ -> (0, [])
  OIfNe _ -> (1, [])
  OIfEq _ -> (1, [])
  OIfNull _ -> (1, [])
  OIfNonNull _ -> (1, [])
  OIfIcmp _ _ -> (2, [])
  OLoadInt _ -> (0, [VInt])
  OStoreInt _ -> (1, [])
  OLoadLong _ -> (0, [VLong])
  OStoreLong _ -> (1, [])
  OLoadDouble _ -> (0, [VDouble])
  OStoreDouble _ -> (1, [])
  OLoadRef _ -> (0, [VRef])
  OStoreRef _ -> (1, [])
  OConstInt _ -> (0, [VInt])
  OLdcInt _ -> (0, [VInt])
  OLdcString _ -> (0, [VRef])
  OLdcLong _ -> (0, [VLong])
  OLdcDouble _ -> (0, [VDouble])
  OIAdd -> (2, [VInt])
  OISub -> (2, [VInt])
  OIMul -> (2, [VInt])
  OIDiv -> (2, [VInt])
  OIRem -> (2, [VInt])
  OINeg -> (1, [VInt])
  OLongAdd -> (2, [VLong])
  OLongSub -> (2, [VLong])
  OLongMul -> (2, [VLong])
  OLongDiv -> (2, [VLong])
  OLongRem -> (2, [VLong])
  OLongAnd -> (2, [VLong])
  OLongOr -> (2, [VLong])
  OLongXor -> (2, [VLong])
  OLongNeg -> (1, [VLong])
  OLongCmp -> (2, [VInt])
  OLongShl -> (2, [VLong])
  OLongShr -> (2, [VLong])
  OLongUshr -> (2, [VLong])
  ODoubleAdd -> (2, [VDouble])
  ODoubleSub -> (2, [VDouble])
  ODoubleMul -> (2, [VDouble])
  ODoubleDiv -> (2, [VDouble])
  ODoubleCmpG -> (2, [VInt])
  OIntToLong -> (1, [VLong])
  OIntToDouble -> (1, [VDouble])
  OIntToChar -> (1, [VInt])
  OLongToInt -> (1, [VInt])
  OLongToDouble -> (1, [VDouble])
  ODoubleToInt -> (1, [VInt])
  ODoubleToLong -> (1, [VLong])
  OSwap -> (2, [])
  OPop -> (1, [])
  OPop2 -> (2, [])
  ODup -> (1, [])
  ODupX1 -> (2, [])
  ODup2 -> (2, [])
  OGetStatic _ _ desc -> (0, fieldType desc)
  OInvokeStatic _ _ desc -> (descArgCount desc, retType desc)
  OInvokeVirtual _ _ desc -> (1 + descArgCount desc, retType desc)
  OInvokeSpecial _ _ desc -> (1 + descArgCount desc, retType desc)
  OGetField _ _ desc -> (1, fieldType desc)
  OPutField _ _ _ -> (2, [])
  ONew _ -> (0, [VRef])
  OCheckCast _ -> (1, [VRef])
  OInstanceOf _ -> (1, [VInt])
  ONewArray _ -> (1, [VRef])
  OANewArray _ -> (1, [VRef])
  OArrayLength -> (1, [VInt])
  OBALoad -> (2, [VInt])
  OBAStore -> (3, [])
  OAALoad -> (2, [VRef])
  OAAStore -> (3, [])
  OIALoad -> (2, [VInt])
  OIAStore -> (3, [])
  ONull -> (0, [VRef])
  OAThrow -> (1, [])
  OTableSwitch _ _ _ _ -> (1, [])
  OLookupSwitch _ _ -> (1, [])
  OAReturn -> (1, [])
  OIReturn -> (1, [])
  OLReturn -> (1, [])
  ODReturn -> (1, [])
  OReturn -> (0, [])
  where
    fieldType "I" = [VInt]
    fieldType "J" = [VLong]
    fieldType "D" = [VDouble]
    fieldType _ = [VRef]
    retType desc = case dropWhile (/= ')') desc of
      (')' : 'V' : _) -> []
      (')' : 'I' : _) -> [VInt]
      (')' : 'J' : _) -> [VLong]
      (')' : 'D' : _) -> [VDouble]
      _ -> [VRef]

-- | True for single-word verification types.
oneWord :: VType -> Bool
oneWord VLong = False
oneWord VDouble = False
oneWord _ = True

-- | Apply one op to the type stack.
applyOp :: Op -> [VType] -> Either String [VType]
applyOp OSwap stack = case stack of
  (a : b : rest) -> Right (b : a : rest)
  _ -> Left "jvm-bridge: stack underflow on swap"
applyOp ODup stack = case stack of
  (a : rest) -> Right (a : a : rest)
  _ -> Left "jvm-bridge: stack underflow on dup"
applyOp ODupX1 stack = case stack of
  (a : b : rest)
    | oneWord a && oneWord b -> Right (a : b : a : rest)
    | otherwise -> Left "jvm-bridge refuses: dup_x1 over wide values"
  _ -> Left "jvm-bridge: stack underflow on dup_x1"
applyOp ODup2 stack = case stack of
  (a : b : rest)
    | oneWord a && oneWord b -> Right (a : b : a : b : rest)
    | otherwise -> Left "jvm-bridge refuses: dup2 over wide values"
  _ -> Left "jvm-bridge: stack underflow on dup2"
applyOp OPop2 stack = case stack of
  (a : rest)
    | not (oneWord a) -> Right rest
    | otherwise -> case rest of
        (_ : rest2) -> Right rest2
        [] -> Left "jvm-bridge: stack underflow on pop2"
  [] -> Left "jvm-bridge: stack underflow on pop2"
applyOp op stack =
  let (popped, pushed) = opEffect op
  in if length stack < popped
    then Left ("jvm-bridge: stack underflow on " ++ show op)
    else Right (pushed ++ drop popped stack)

-- | Lay out chunks, resolve branches, infer max stack, and collect
-- jump-target frames. Single linear pass: every jump target merges
-- identical stacks by construction of the compiler, while assigned
-- locals narrow to the intersection over all recorded incoming paths
-- (a slot bound on only one path is not definitely assigned after
-- the join, so the frame must not claim its type).
layoutMethod :: [(Op, Chunk)] -> Map.Map Int VType -> Map.Map String [VType]
             -> [ExHandler] -> Either String ([Word8], Int, [(Int, [(Int, VType)], [VType])], Map.Map String Int)
layoutMethod opChunks entryLive handlerEntry handlers = do
  placed <- fixpoint (1024 :: Int) (map snd opChunks)
  let chunks = placed
      offsets = scanl (+) 0 (map (length . chunkBytes) chunks)
      labelOff = Map.fromList
        [(name, off) | (off, chunk) <- zip offsets chunks, Just name <- [chunkLabel chunk]]
      handlerNames = map ehHandler handlers
      targets = nub (concatMap chunkTargets chunks ++ handlerNames)
  (code, maxDepth, frames) <- go labelOff targets offsets (zip (map fst opChunks) chunks) True [] entryLive 0 Map.empty Map.empty
  let ordered = [(off, Map.toList live, stack) | (name, (live, stack)) <- Map.toList frames
                                               , Just off <- [Map.lookup name labelOff]]
  Right (code, maxDepth, ordered, labelOff)
  where
    -- Switch chunk lengths depend on their start offset (alignment
    -- padding); iterate the layout to a fixpoint, then fail closed.
    fixpoint 0 _ = Left "jvm-bridge refuses: switch layout did not converge"
    fixpoint n chunks = do
      let offsets = scanl (+) 0 (map (length . chunkBytes) chunks)
          resized = [resize off chunk | (off, chunk) <- zip offsets chunks]
      if map (length . chunkBytes) resized == map (length . chunkBytes) chunks
        then Right resized
        else fixpoint (n - 1) resized
    resize off chunk = case chunkSwitch chunk of
      Nothing -> chunk
      Just spec ->
        let want = switchLenAt off spec
            have = length (chunkBytes chunk)
        in if want == have
          then chunk
          else chunk { chunkBytes = take 1 (chunkBytes chunk) ++ replicate (want - 1) 0 }
    go _ _ _ [] _ _ _ maxDepth known _ = Right ([], maxDepth, known)
    go labelOff targets (off : rest) ((op, chunk) : more) reachable curStack curLive maxDepth known seenStart = do
      (cur1, live1, known0) <- labelMerge targets known handlerEntry seenStart (chunkLabel chunk) reachable curStack curLive
      let seenStart1 = case chunkLabel chunk of
            Just name ->
              foldr (\h m -> if ehStart h == name then Map.insert (ehHandler h) live1 m else m) seenStart handlers
            Nothing -> seenStart
      after <- applyOp op cur1
      let assigned = markAssigned op live1
          maxDepth1 = max maxDepth (stackWords after)
      known1 <- mergeTargets (chunkTargets chunk) after assigned known0
      patched <- patchChunk labelOff off chunk
      if chunkFalls chunk
        then do
          (rest_, md, k) <- go labelOff targets rest more True after assigned maxDepth1 known1 seenStart1
          Right (patched ++ rest_, md, k)
        else do
          case more of
            ((_, next) : _) -> case chunkLabel next of
              Just _ -> Right ()
              Nothing -> Left "jvm-bridge: unreachable code after non-falling chunk"
            [] -> Right ()
          (rest_, md, k) <- go labelOff targets rest more False [] Map.empty maxDepth1 known1 seenStart1
          Right (patched ++ rest_, md, k)
    go _ _ _ _ _ _ _ _ _ _ = Left "jvm-bridge: layout overrun"
    markAssigned (OStoreInt slot) live = Map.insert slot VInt live
    markAssigned (OStoreLong slot) live = Map.insert slot VLong live
    markAssigned (OStoreDouble slot) live = Map.insert slot VDouble live
    markAssigned (OStoreRef slot) live = Map.insert slot VRef live
    markAssigned _ live = live
    narrow old new = Map.intersection old new
    labelMerge _ known _ _ Nothing reachable curStack curLive
      | reachable = Right (curStack, curLive, known)
      | otherwise = Left "jvm-bridge: unreachable non-target code"
    labelMerge targets known handlerStacks seenStart (Just name) reachable curStack curLive
      | name `elem` targets = case Map.lookup name known of
          Just (wantLive, want)
            | reachable ->
                if want == curStack
                then let live = narrow wantLive curLive
                      in Right (curStack, live, Map.insert name (live, curStack) known)
                else Left ("jvm-bridge: inconsistent merge at " ++ name)
            | otherwise -> Right (want, wantLive, known)
          Nothing
            | reachable -> Right (curStack, curLive, Map.insert name (curLive, curStack) known)
            | otherwise -> case Map.lookup name handlerStacks of
                Just handlerStack ->
                  let handlerLive = Map.findWithDefault Map.empty name seenStart
                   in Right (handlerStack, handlerLive, Map.insert name (handlerLive, handlerStack) known)
                Nothing -> Left ("jvm-bridge: unreachable label " ++ name)
      | reachable = Right (curStack, curLive, known)
      | otherwise = Left ("jvm-bridge: unreachable non-target label " ++ name)
    mergeTargets [] _ _ known = Right known
    mergeTargets (t : ts) stack live known = case Map.lookup t known of
      Nothing -> mergeTargets ts stack live (Map.insert t (live, stack) known)
      Just (wantLive, want)
        | want == stack -> mergeTargets ts stack live (Map.insert t (narrow wantLive live, stack) known)
        | otherwise -> Left ("jvm-bridge: inconsistent branch merge at " ++ t)
    patchChunk labelOff off chunk = case chunkSwitch chunk of
      Just spec -> patchSwitch labelOff off chunk spec
      Nothing -> case chunkTargets chunk of
        [] -> Right (chunkBytes chunk)
        (target : _) -> case Map.lookup target labelOff of
          Nothing -> Left ("jvm-bridge: unknown label " ++ target)
          Just targetOff ->
            let delta = targetOff - off
            in if delta < -32768 || delta > 32767
              then Left ("jvm-bridge: branch out of range to " ++ target)
              else Right (take (length (chunkBytes chunk) - 2) (chunkBytes chunk)
                ++ [fromIntegral ((delta `shiftR` 8) .&. 0xFF), fromIntegral (delta .&. 0xFF)])
    patchSwitch labelOff off chunk spec = do
      let opcode = case chunkBytes chunk of
            (byte : _) -> byte
            [] -> 0xAB
          pad = (4 - ((off + 1) `mod` 4)) `mod` 4
      let resolve target = case Map.lookup target labelOff of
            Nothing -> Left ("jvm-bridge: unknown switch label " ++ target)
            Just targetOff -> Right (targetOff - off)
      defRel <- resolve (swDefault spec)
      caseRel <- mapM (resolve . snd) (swCases spec)
      let body
            | swTable spec =
                let pairs = Map.fromList (zip (map fst (swCases spec)) caseRel)
                    get i = Map.findWithDefault defRel (toInteger i) pairs
                in putU4 defRel ++ putU4 (swLow spec) ++ putU4 (swHigh spec)
                  ++ concat [putU4 (get i) | i <- [swLow spec .. swHigh spec]]
            | otherwise =
                putU4 defRel ++ putU4 (length (swCases spec))
                  ++ concat [putU4 (fromInteger key) ++ putU4 rel | ((key, _), rel) <- zip (swCases spec) caseRel]
      Right ([opcode] ++ replicate pad 0 ++ body)

-- ---------------------------------------------------------------------------
-- Method and class emission
-- ---------------------------------------------------------------------------

-- | Encode one op stream: pool interning plus layout\/frames.
encodeOps :: [Op] -> Pool -> Either String ([(Op, Chunk)], Pool)
encodeOps [] pool = Right ([], pool)
encodeOps (op : ops) pool = do
  (chunk, pool1) <- encodeOp op pool
  (rest, pool2) <- encodeOps ops pool1
  Right ((op, chunk) : rest, pool2)

-- | Strip provably unreachable instructions after non-falling
-- terminators (@athrow@, @goto@, switches, returns) up to the next
-- reachable label, iterating to a fixed point so dead labels and
-- dead exception-table entries are pruned cleanly.
stripDeadOps :: [ExHandler] -> [Op] -> ([Op], [ExHandler])
stripDeadOps handlers0 ops0 = fixTargets handlers0 ops0
  where
    fixTargets hs ops =
      let refs = [ehHandler h | h <- hs] ++ concatMap opTargets ops
          ops' = sweep True refs ops
          keptLabels = [lbl | OLabel lbl <- ops']
          hs' =
            [ h
            | h <- hs
            , ehStart h `elem` keptLabels
            , ehEnd h `elem` keptLabels
            , ehHandler h `elem` keptLabels
            , ehStart h /= ehEnd h
            ]
       in if length ops' == length ops && length hs' == length hs
            then (ops', hs')
            else fixTargets hs' ops'
    sweep _ _ [] = []
    sweep True refs (op : rest) =
      op : sweep (not (isTerminator op)) refs rest
    sweep False refs (op@(OLabel name) : rest)
      | name `elem` refs = op : sweep True refs rest
      | otherwise = sweep False refs rest
    sweep False refs (_ : rest) = sweep False refs rest
    isTerminator op = case op of
      OGoto _ -> True
      OAThrow -> True
      OTableSwitch _ _ _ _ -> True
      OLookupSwitch _ _ -> True
      OAReturn -> True
      OIReturn -> True
      OLReturn -> True
      ODReturn -> True
      OReturn -> True
      _ -> False
    opTargets op = case op of
      OGoto t -> [t]
      OIfNe t -> [t]
      OIfEq t -> [t]
      OIfNull t -> [t]
      OIfNonNull t -> [t]
      OIfIcmp _ t -> [t]
      OTableSwitch def _ _ ts -> def : ts
      OLookupSwitch def ps -> def : map snd ps
      _ -> []

-- | Assemble one method into a @method_info@: access, name, descriptor,
-- and one @Code@ attribute with max stack, max locals, code, and a
-- @StackMapTable@ of @full_frame@ entries.
assembleMethod :: AsmMethod -> Pool -> Either String ([Word8], Pool)
assembleMethod method pool = do
  let (nameIdx, pool0) = intern (CpUtf8 (amName method)) pool
      (descIdx, pool1) = intern (CpUtf8 (amDesc method)) pool0
      (liveOps, liveHandlers) = stripDeadOps (amHandlers method) (amOps method)
  (opChunks, pool2) <- encodeOps liveOps pool1
  -- Entry-assigned slots: parameters (plus @this@ for instance
  -- methods such as @<init>@) occupy the leading word slots; wide
  -- values occupy two slots with an unassigned upper half.
  let isStatic = amAccess method .&. 0x0008 /= 0
      paramTypes = (if isStatic then [] else [VRef]) ++ descParamTypes (amDesc method)
      entryLive = Map.fromList (expandWordSlots 0 paramTypes)
      handlerEntry = Map.fromList [(ehHandler handler, [VRef]) | handler <- liveHandlers]
  (code, maxStack, frames, labelOff) <- case layoutMethod opChunks entryLive handlerEntry liveHandlers of
    Left why -> Left (amName method ++ ": " ++ why)
    Right laidOut -> Right laidOut
  (codeIdx, pool3) <- internUtf8 "Code" pool2
  (smtIdx, pool4) <- internUtf8 "StackMapTable" pool3
  (objIdx, pool5) <- internUtf8 "java/lang/Object" pool4
  let (objCls, pool6) = intern (CpClass objIdx) pool5
  _ <- mapM (resolveHandler labelOff) liveHandlers
  frameBytes <- case encodeFrames objCls frames of
    Left why -> Left (amName method ++ ": " ++ why)
    Right bytes -> Right bytes
  (handlerBytes, pool7) <- encodeHandlers labelOff liveHandlers pool6
  let localsCount = amMaxLocals method
      attrBody = putU2 maxStack ++ putU2 localsCount
        ++ putU4 (length code) ++ code
        ++ putU2 (length liveHandlers) ++ handlerBytes
        ++ putU2 (if null frames then 0 else 1)
        ++ (if null frames then []
            else putU2 smtIdx ++ putU4 (length frameBytes) ++ frameBytes)
  Right (putU2 (amAccess method)
    ++ putU2 nameIdx ++ putU2 descIdx
    ++ putU2 1
    ++ putU2 codeIdx ++ putU4 (length attrBody) ++ attrBody, pool7)
  where
    resolveHandler labelOff handler =
      case (Map.lookup (ehStart handler) labelOff, Map.lookup (ehEnd handler) labelOff, Map.lookup (ehHandler handler) labelOff) of
        (Just _, Just _, Just handlerOff) -> Right handlerOff
        _ -> Left ("jvm-bridge: unknown exception-table label in " ++ amName method)

-- | Parse a method descriptor into parameter verification types.
descParamTypes :: String -> [VType]
descParamTypes desc = parse (takeWhile (/= ')') (drop 1 desc))
  where
    parse [] = []
    parse ('L' : rest) = VRef : parse (skipClass rest)
    parse ('[' : rest) = VRef : parse (skipElem (dropWhile (== '[') rest))
    parse ('J' : rest) = VLong : parse rest
    parse ('D' : rest) = VDouble : parse rest
    parse (_ : rest) = VInt : parse rest
    skipClass rest = case dropWhile (/= ';') rest of
      [] -> []
      (_ : more) -> more
    skipElem [] = []
    skipElem ('L' : rest) = skipClass rest
    skipElem (_ : rest) = rest

-- | Assign cumulative word slots to leading parameter types.
expandWordSlots :: Int -> [VType] -> [(Int, VType)]
expandWordSlots _ [] = []
expandWordSlots slot (vtype : rest) =
  (slot, vtype) : expandWordSlots (slot + slotWords vtype) rest

-- | Encode one method's exception table.
encodeHandlers :: Map.Map String Int -> [ExHandler] -> Pool -> Either String ([Word8], Pool)
encodeHandlers _ [] pool = Right ([], pool)
encodeHandlers labelOff (handler : rest) pool = do
  (start, end, target) <- case (Map.lookup (ehStart handler) labelOff, Map.lookup (ehEnd handler) labelOff, Map.lookup (ehHandler handler) labelOff) of
    (Just s, Just e, Just t) -> Right (s, e, t)
    _ -> Left "jvm-bridge: unknown exception-table label"
  (catchIdx, pool1) <- case ehCatch handler of
    Nothing -> Right (0, pool)
    Just cls -> do
      let (utfIdx, poolA) = intern (CpUtf8 cls) pool
          (clsIdx, poolB) = intern (CpClass utfIdx) poolA
      Right (clsIdx, poolB)
  (tailBytes, pool2) <- encodeHandlers labelOff rest pool1
  Right (putU2 start ++ putU2 end ++ putU2 target ++ putU2 catchIdx ++ tailBytes, pool2)

-- | Encode @full_frame@ entries sorted by offset. Locals stamping
-- uses the per-target liveness from layout: assigned slots carry
-- their static type, unassigned slots @top@ (tag @0x00@). Claiming a
-- type for a slot that is @top@ on some incoming path fails
-- verification, so frames must not over-approximate.
encodeFrames :: Int -> [(Int, [(Int, VType)], [VType])] -> Either String [Word8]
encodeFrames _ [] = Right []
encodeFrames objCls frames = do
  merged <- mergeFrames (sortByOffset frames)
  entries <- encodeEach merged (-1)
  Right (putU2 (length merged) ++ entries)
  where
    sortByOffset = sortOn (\(off, _, _) -> off)
    -- | Coinciding labels (a nested case directly in default-last
    -- position ends with its join label, and the enclosing case
    -- appends its own) denote the same program point, so they share
    -- one frame: stacks must agree exactly while liveness narrows to
    -- the intersection, mirroring the join rule in layout. Anything
    -- else fails closed.
    mergeFrames [] = Right []
    mergeFrames [frame] = Right [frame]
    mergeFrames ((off1, live1, stack1) : (off2, live2, stack2) : rest)
      | off1 == off2 = do
          _ <- if stack1 == stack2
            then Right ()
            else Left ("jvm-bridge: inconsistent duplicate frame at " ++ show off1)
          let merged = Map.toList (Map.intersection (Map.fromList live1) (Map.fromList live2))
          mergeFrames ((off1, merged, stack1) : rest)
      | otherwise = ((off1, live1, stack1) :) <$> mergeFrames ((off2, live2, stack2) : rest)
    encodeEach [] _ = Right []
    encodeEach ((off, live, stack) : rest) prev = do
      let delta = off - prev - 1
      if delta < 0 || delta > 65535
        then Left ("jvm-bridge: frame offset out of range at " ++ show off ++ " after " ++ show prev)
        else do
          tailBytes <- encodeEach rest off
          let topSlot = if null live then -1 else maximum [slot + slotWords vtype - 1 | (slot, vtype) <- live]
              localEncs = [maybe [0x00] (encodeVType objCls) (lookup slot live) | slot <- [0 .. topSlot]]
          Right (fullFrame delta localEncs topSlot stack ++ tailBytes)
    fullFrame delta localEncs topSlot stack =
      [0xFF] ++ putU2 delta
        ++ putU2 (topSlot + 1)
        ++ concat localEncs
        ++ putU2 (length stack)
        ++ concatMap (encodeVType objCls) stack
    encodeVType _ VInt = [0x01]
    encodeVType _ VLong = [0x04]
    encodeVType _ VDouble = [0x03]
    encodeVType obj VRef = [0x07] ++ putU2 obj

internUtf8 :: String -> Pool -> Either String (Int, Pool)
internUtf8 text pool = Right (intern (CpUtf8 text) pool)

-- | Emit one constant pool entry body (without tag).
encodeCp :: Cp -> [Word8]
encodeCp entry = case entry of
  CpUtf8 text -> putU2 (length (putUtf8Body text)) ++ putUtf8Body text
  CpInt n -> putU4 (n `mod` 4294967296)
  CpLong n -> putU8 (n `mod` 18446744073709551616)
  CpDouble bits -> putU8 (bits `mod` 18446744073709551616)
  CpClass idx -> putU2 idx
  CpString idx -> putU2 idx
  CpNameAndType name desc -> putU2 name ++ putU2 desc
  CpFieldref cls nat -> putU2 cls ++ putU2 nat
  CpMethodref cls nat -> putU2 cls ++ putU2 nat

cpTag :: Cp -> Word8
cpTag entry = case entry of
  CpUtf8 _ -> 1
  CpInt _ -> 3
  CpLong _ -> 5
  CpDouble _ -> 6
  CpClass _ -> 7
  CpString _ -> 8
  CpNameAndType _ _ -> 12
  CpFieldref _ _ -> 9
  CpMethodref _ _ -> 10

-- | Serialize the pool: entries in index order. Wide entries occupy
-- two slots; the second slot contributes no bytes.
encodePool :: Pool -> [Word8]
encodePool (Pool mapping next) =
  putU2 next ++ concatMap encodeIdx [1 .. next - 1]
  where
    inverted = Map.fromList [(idx, entry) | (entry, idx) <- Map.toList mapping]
    encodeIdx idx = case Map.lookup idx inverted of
      Just entry -> [cpTag entry] ++ encodeCp entry
      Nothing -> []

-- | A class field with its access flags. Volatile fields (0x0040)
-- back the @MutVar@ shared cells; capture fields stay private.
data FieldSpec = FieldSpec
  { fsName :: String
  , fsDesc :: String
  , fsFlags :: Int
  } deriving (Show)

-- | Assemble a complete @ClassFile v69@.
assembleClass :: String -> [(String, String)] -> [AsmMethod] -> Either String BS.ByteString
assembleClass clsName fields methods =
  assembleClassWith clsName "java/lang/Object"
    [FieldSpec name desc 0x0001 | (name, desc) <- fields] methods

-- | Assemble a complete @ClassFile v69@ with an explicit superclass
-- and per-field access flags (used for @Fun@\/@Thunk@ subclasses and
-- volatile @MutVar@ cells).
assembleClassWith :: String -> String -> [FieldSpec] -> [AsmMethod] -> Either String BS.ByteString
assembleClassWith clsName superName fields methods = do
  let pool0 = emptyPool
  (thisIdx, pool1) <- internUtf8 clsName pool0
  let (thisCls, pool2) = intern (CpClass thisIdx) pool1
  (superIdx, pool3) <- internUtf8 superName pool2
  let (superCls, pool4) = intern (CpClass superIdx) pool3
  (methodBytes, pool5) <- emitMethods methods pool4
  (fieldBytes, pool6) <- emitFields fields pool5
  let bytes =
        [0xCA, 0xFE, 0xBA, 0xBE]
        ++ putU2 0 ++ putU2 69
        ++ encodePool pool6
        ++ putU2 0x0021 ++ putU2 thisCls ++ putU2 superCls
        ++ putU2 0
        ++ putU2 (length fields) ++ fieldBytes
        ++ putU2 (length methods) ++ methodBytes
        ++ putU2 0
  Right (BS.pack bytes)

-- | Emit method infos (names\/descs pre-interned by the compiler).
emitMethods :: [AsmMethod] -> Pool -> Either String ([Word8], Pool)
emitMethods [] pool = Right ([], pool)
emitMethods (method : rest) pool = do
  (bytes, pool1) <- assembleMethod method pool
  (mTail, pool2) <- emitMethods rest pool1
  Right (bytes ++ mTail, pool2)

-- | Emit field infos.
emitFields :: [FieldSpec] -> Pool -> Either String ([Word8], Pool)
emitFields [] pool = Right ([], pool)
emitFields (field : rest) pool = do
  let (nIdx, pool1) = intern (CpUtf8 (fsName field)) pool
      (dIdx, pool2) = intern (CpUtf8 (fsDesc field)) pool1
      bytes = putU2 (fsFlags field) ++ putU2 nIdx ++ putU2 dIdx ++ putU2 0
  (fTail, pool3) <- emitFields rest pool2
  Right (bytes ++ fTail, pool3)

-- ---------------------------------------------------------------------------
-- JSTG \/ MSTG compiler
-- ---------------------------------------------------------------------------

refuse :: String -> Either String a
refuse msg = Left ("jvm-bridge refuses: " ++ msg)

-- | Constructor table info.
data ConInfo = ConInfo
  { ciClass :: Maybe String
  , ciFields :: [VType]
  , ciArity :: Integer
  } deriving (Show)

-- | Top-level function info.
data TopInfo = TopInfo
  { tiDesc :: String
  , tiParams :: [VType]
  , tiRet :: VType
  , tiArity :: Int
  , tiFunClass :: Maybe String
  } deriving (Show)

-- | Local closure info: static worker plus the 'Fun' subclass that
-- carries the captures.
data LocalFun = LocalFun
  { lfWorker :: String
  , lfOwner :: String
  , lfClass :: String
  , lfCaptures :: [(String, VType)]
  , lfArity :: Int
  , lfParams :: [VType]
  , lfRet :: VType
  , lfDesc :: String
  } deriving (Show)

-- | Compiler state: locals, tables, and fresh-name supply.
data CState = CState
  { csNextSlot :: Int
  , csNextLabel :: Int
  , csLocals :: Map.Map (String, Maybe Integer) (Int, VType)
  , csTops :: Map.Map String TopInfo
  , csCons :: Map.Map String ConInfo
  , csClass :: String
  , csModule :: String
  , csGlobals :: Map.Map (String, String) (String, TopInfo)
  , csTyCons :: Map.Map String [(String, Integer)]
  , csLocalFuns :: Map.Map (String, Maybe Integer) LocalFun
  , csLazyThunks :: Map.Map (String, Maybe Integer) VType
  , csStateToks :: Map.Map (String, Maybe Integer) ()
  , csExtraMethods :: [AsmMethod]
  , csExtraClasses :: [(String, BS.ByteString)]
  , csHandlers :: [ExHandler]
  } deriving (Show)

-- | Fresh compiler state for one module class.
freshState :: Map.Map String TopInfo -> Map.Map String ConInfo -> String -> String
           -> Map.Map (String, String) (String, TopInfo) -> Map.Map String [(String, Integer)]
           -> CState
freshState tops cons clsName modName globals tycons =
  CState 0 0 Map.empty tops cons clsName modName globals tycons
    Map.empty Map.empty Map.empty [] [] []

freshTemp :: VType -> CState -> (Int, CState)
freshTemp vtype st =
  (csNextSlot st, st {csNextSlot = csNextSlot st + slotWords vtype})

-- | Assign cumulative word slots to a list of types.
assignSlots :: Int -> [VType] -> ([Int], Int)
assignSlots next [] = ([], next)
assignSlots next (vtype : rest) =
  let (slots, final) = assignSlots (next + slotWords vtype) rest
  in (next : slots, final)

freshLabel :: String -> CState -> (String, CState)
freshLabel base st =
  (base ++ "$" ++ show (csNextLabel st), st {csNextLabel = csNextLabel st + 1})

-- | Binder key shared by locals, lazy thunks, and state tokens.
binderKey :: AstBinder -> (String, Maybe Integer)
binderKey binder = (identName (binderIdent binder), identOrdinal (binderIdent binder))

allocLocal :: AstBinder -> VType -> CState -> Either String (Int, CState)
allocLocal binder vtype st =
  let key = binderKey binder
      (slot, st1) = freshTemp vtype st
      st2 = st1 {csLocals = Map.insert key (slot, vtype) (csLocals st1)}
  in Right (slot, markState binder st2)

-- | Record state-token binders so primop lowering can erase them.
markState :: AstBinder -> CState -> CState
markState binder st
  | any (Primop.isStateRep . repSpelling) (binderReps binder) =
      st {csStateToks = Map.insert (binderKey binder) () (csStateToks st)}
  | otherwise = st

lookupLocal :: AstIdent -> CState -> Either String (Int, VType)
lookupLocal ident st =
  case Map.lookup (identName ident, identOrdinal ident) (csLocals st) of
    Just slot -> Right slot
    Nothing -> refuse ("unbound variable " ++ identName ident)

-- | True for erased @State# RealWorld@ token variables.
isStateVar :: AstIdent -> CState -> Bool
isStateVar ident st =
  Map.member (identName ident, identOrdinal ident) (csStateToks st)

-- | Load one variable, forcing lazy recursive thunks on demand.
loadOperand :: AstIdent -> CState -> Either String (VType, [Op], CState)
loadOperand ident st = do
  (slot, vtype) <- lookupLocal ident st
  let key = (identName ident, identOrdinal ident)
  case Map.lookup key (csLazyThunks st) of
    Just want -> Right
      ( want
      , [OLoadRef slot, OInvokeStatic "bridge/rt/Thunk" "force" Closure.thunkForceDesc]
        ++ unboxOps want
      , st
      )
    Nothing -> Right (vtype, [loadTyped slot vtype], st)

-- | Typed local load.
loadTyped :: Int -> VType -> Op
loadTyped slot VInt = OLoadInt slot
loadTyped slot VLong = OLoadLong slot
loadTyped slot VDouble = OLoadDouble slot
loadTyped slot VRef = OLoadRef slot

-- | Typed local store.
storeTyped :: Int -> VType -> Op
storeTyped slot VInt = OStoreInt slot
storeTyped slot VLong = OStoreLong slot
storeTyped slot VDouble = OStoreDouble slot
storeTyped slot VRef = OStoreRef slot

-- | Box one stack value to @java.lang.Object@.
boxOps :: VType -> [Op]
boxOps VInt = [OInvokeStatic "java/lang/Integer" "valueOf" "(I)Ljava/lang/Integer;"]
boxOps VLong = [OInvokeStatic "java/lang/Long" "valueOf" "(J)Ljava/lang/Long;"]
boxOps VDouble = [OInvokeStatic "java/lang/Double" "valueOf" "(D)Ljava/lang/Double;"]
boxOps VRef = []

-- | Unbox the @Thunk.force@\/@Fun.apply@ object result to one value.
unboxOps :: VType -> [Op]
unboxOps VInt =
  [OCheckCast "java/lang/Integer", OInvokeVirtual "java/lang/Integer" "intValue" "()I"]
unboxOps VLong =
  [OCheckCast "java/lang/Long", OInvokeVirtual "java/lang/Long" "longValue" "()J"]
unboxOps VDouble =
  [OCheckCast "java/lang/Double", OInvokeVirtual "java/lang/Double" "doubleValue" "()D"]
unboxOps VRef = []

repType :: AstRep -> VType
repType rep = case Primop.laneOfRep (repSpelling rep) of
  Primop.IntLane -> VInt
  Primop.WordLane -> VLong
  Primop.DoubleLane -> VDouble
  Primop.CharLane -> VInt
  Primop.OtherLane -> VRef

vtypeDesc :: VType -> String
vtypeDesc VInt = "I"
vtypeDesc VLong = "J"
vtypeDesc VDouble = "D"
vtypeDesc VRef = "Ljava/lang/Object;"

-- | Field descriptor for one constructor field type.
fieldDesc :: VType -> String
fieldDesc = vtypeDesc

-- | Zero value for dead code after a diverging @raise#@.
zeroOps :: VType -> [Op]
zeroOps VInt = [OConstInt 0]
zeroOps VLong = [OLdcLong 0]
zeroOps VDouble = [OLdcDouble 0]
zeroOps VRef = [ONull]

-- | Build the tycon table from the document's declarations.
buildTyCons :: [AstTycon] -> Map.Map String [(String, Integer)]
buildTyCons decls = Map.fromList
  [(identName tycon, [(identName con, tag) | (con, tag) <- ctors]) | AstTycon tycon ctors <- decls]

-- | Build the cross-module global table: @(module, name)@ to the
-- owning class and top-level info.
buildGlobals :: (AstDoc -> String)
             -> [AstDoc]
             -> Either String (Map.Map (String, String) (String, TopInfo))
buildGlobals namer docs = do
  _ <- if length (nub (map astModule docs)) == length docs
    then Right ()
    else refuse "duplicate module in multi-module compile"
  fmap Map.unions (mapM docGlobals docs)
  where
    docGlobals doc = do
      binds <- topBinds doc
      tops <- buildTops binds
      Right (Map.fromList [((astModule doc, name), (namer doc, info)) | (name, info) <- Map.toList tops])

-- | Binary name of a synthetic data class for a constructor.
dataClassName :: String -> String
dataClassName con = "bridge/rt/" ++ sanitize con

-- | Build the constructor table from the document's declarations.
buildCons :: [AstConstructor] -> Either String (Map.Map String ConInfo)
buildCons decls = foldr insert (Right Map.empty) decls
  where
    insert (AstConstructor con _ _tag arity layout) acc = do
      table <- acc
      let name = identName con
      fields <- case layout of
        FieldReps reps -> Right (map repType reps)
        UnboxedLayout _ -> refuse ("unboxed constructor layout " ++ name)
      if toInteger (length fields) /= arity
        then refuse ("constructor arity mismatch " ++ name)
        else Right (Map.insert name
          (ConInfo (if arity == 0 then Nothing else Just (dataClassName name)) fields arity) table)

-- | Collect every top-level binding across bind groups.
topBinds :: AstDoc -> Either String [(AstBinder, AstRhs)]
topBinds doc = concatMapM itemBinds (astItems doc)
  where
    itemBinds (AstBindGroup _ binds) = Right [(binder, rhs) | AstBind binder rhs <- binds]
    itemBinds (AstString _ _) = refuse "top-level string items are outside the runnable subset"
    concatMapM _ [] = Right []
    concatMapM f (x : xs) = do
      first <- f x
      rest <- concatMapM f xs
      Right (first ++ rest)

-- | Build the top-level function table (descriptors from reps).
buildTops :: [(AstBinder, AstRhs)] -> Either String (Map.Map String TopInfo)
buildTops binds = foldr insert (Right Map.empty) binds
  where
    insert (binder, rhs) acc = do
      table <- acc
      let name = identName (binderIdent binder)
      case rhs of
        AstClosure _ _ free args _ typeReps _ -> do
          if not (null free)
            then refuse ("top-level closure captures free variables: " ++ name)
            else Right ()
          let paramTypes = map (repType . headOrLifted . binderReps) args
              ret = case typeReps of
                Just [rep] -> repType rep
                Just [] -> VRef
                Just _ -> VRef
                -- Unannotated closures declare their result type on the
                -- binder; entries produced without rhsTypeReps resolve
                -- through the binder instead of refusing.
                Nothing -> repType (headOrLifted (binderReps binder))
              desc = "(" ++ concatMap vtypeDesc paramTypes ++ ")" ++ vtypeDesc ret
          Right (Map.insert name (TopInfo desc paramTypes ret (length args) Nothing) table)
        _ -> refuse ("top-level non-closure binding " ++ name)
    headOrLifted [] = AstRep "lifted"
    headOrLifted (rep : _) = rep

-- | Compile one document plus entry\/args to class bytes. Returns
-- @[(binary-name, bytes)]@ with the main class first.
compileModule :: AstDoc -> String -> [Integer] -> Either String [(String, BS.ByteString)]
compileModule doc entry args = do
  globals <- buildGlobals jvmMainClassName [doc]
  (_, mainBytes, extras) <-
    compileOneModule globals jvmMainClassName (astModule doc) entry args doc
  Right ((jvmMainClassName doc, mainBytes) : extras ++ pureRtsClasses)

-- | Compile one module to its class bytes, entry method, and extra
-- classes (data classes plus 'Fun'\/'Thunk' subclasses). The entry
-- function and baked arguments are checked only for the entry module;
-- other modules compile their bindings for cross-module calls.
compileOneModule :: Map.Map (String, String) (String, TopInfo)
                 -> (AstDoc -> String)
                 -> String
                 -> String
                 -> [Integer]
                 -> AstDoc
                 -> Either String (String, BS.ByteString, [(String, BS.ByteString)])
compileOneModule globals namer entryMod entryFun args doc = do
  cons <- buildCons (astConstructors doc)
  binds <- topBinds doc
  tops <- buildTops binds
  let clsName = namer doc
      tycons = buildTyCons (astTycons doc)
      st0 = freshState tops cons clsName (astModule doc) globals tycons
  (methods, st1) <- compileBinds binds clsName st0
  mains <- if astModule doc == entryMod
    then do
      entryInfo <- case Map.lookup entryFun tops of
        Just info -> Right info
        Nothing -> refuse ("unknown entry binding " ++ entryFun)
      _ <- if tiRet entryInfo /= VInt
        then refuse ("entry " ++ entryFun ++ " does not return Int")
        else Right ()
      _ <- if tiArity entryInfo /= length args
        then refuse ("entry " ++ entryFun ++ " arity mismatch")
        else Right ()
      argInts <- mapM toInt32 args
      mainMethod <- compileMain clsName entryFun (tiDesc entryInfo) argInts
      Right [mainMethod]
    else Right []
  mainBytes <- assembleClass clsName [] (methods ++ csExtraMethods st1 ++ mains)
  dataBytes <- mapM (emitDataClass cons) [pair | pair@(_, info) <- Map.toList cons, ciClass info /= Nothing]
  Right (clsName, mainBytes, dataBytes ++ csExtraClasses st1)

-- | Emit a synthetic data class for one non-nullary constructor.
emitDataClass :: Map.Map String ConInfo -> (String, ConInfo) -> Either String (String, BS.ByteString)
emitDataClass _ (_, info) = case ciClass info of
  Nothing -> refuse "nullary constructor has no data class"
  Just cls -> do
    let fieldNames = ["f" ++ show i | i <- [0 .. length (ciFields info) - 1]]
        fieldDescs = map fieldDesc (ciFields info)
        fields = zip fieldNames fieldDescs
        fieldWords = sum (map slotWords (ciFields info))
    if fieldWords > Closure.maxJvmMethodParams - 5
      then do
        -- Over-wide constructors take a no-arg @<init>@; the creator
        -- back-patches every field with @putfield@.
        let ctor = AsmMethod "<init>" "()V" 0x0001 1 [VRef]
              [OLoadRef 0, OInvokeSpecial "java/lang/Object" "<init>" "()V", OReturn] []
        bytes <- assembleClass cls fields [ctor]
        Right (cls, bytes)
      else do
        let ctorDesc = "(" ++ concatMap fieldDesc (ciFields info) ++ ")V"
            locals = VRef : ciFields info
            (slots, next) = assignSlots 1 (ciFields info)
            storeOps = concat
              [ [OLoadRef 0, loadTyped slot vtype, OPutField cls name (fieldDesc vtype)]
              | ((slot, (name, vtype))) <- zip slots (zip fieldNames (ciFields info))
              ]
            ctor = AsmMethod "<init>" ctorDesc 0x0001 next locals
              ([OLoadRef 0, OInvokeSpecial "java/lang/Object" "<init>" "()V"]
                ++ storeOps ++ [OReturn]) []
            -- No-arg constructor for knot-tying back-patch creators in
            -- recursive groups (fields are stored after allocation).
            ctorOpen = AsmMethod "<init>" "()V" 0x0001 1 [VRef]
              [OLoadRef 0, OInvokeSpecial "java/lang/Object" "<init>" "()V", OReturn] []
        bytes <- assembleClass cls fields [ctor, ctorOpen]
        Right (cls, bytes)

-- | Compile every top-level binding to a static method.
compileBinds :: [(AstBinder, AstRhs)] -> String -> CState -> Either String ([AsmMethod], CState)
compileBinds [] _ st = Right ([], st)
compileBinds ((binder, rhs) : rest) clsName st = do
  (method, st1) <- compileBind binder rhs clsName st
  (bTail, st2) <- compileBinds rest clsName st1
  Right (method : bTail, st2)

-- | Compile one top-level closure binding.
compileBind :: AstBinder -> AstRhs -> String -> CState -> Either String (AsmMethod, CState)
compileBind binder rhs clsName st = case rhs of
  AstClosure update _ _ args body typeReps _ -> do
    let name = identName (binderIdent binder)
        info = case Map.lookup name (csTops st) of
          Just found -> found
          Nothing -> TopInfo "(Ljava/lang/Object;)Ljava/lang/Object;" [VRef] VRef 1 Nothing
        paramTypes = map (repType . headOrLifted . binderReps) args
        -- Parameters occupy the leading word slots: fresh body locals
        -- start after them, or the first local would clobber the first
        -- parameter (observed as tak printing -1 instead of 7).
        (paramSlots, nextSlot) = assignSlots 0 paramTypes
        stParams = st { csNextSlot = nextSlot
                      , csLocals = Map.fromList
                          [ ((identName (binderIdent param), identOrdinal (binderIdent param)), (slot, vtype))
                          | (slot, (param, vtype)) <- zip paramSlots (zip args paramTypes) ]
                      , csLocalFuns = Map.empty
                      , csLazyThunks = Map.empty
                      , csStateToks = Map.empty
                      , csClass = clsName }
        stMarked = foldr markState stParams args
    stChecked <- checkParams args paramTypes stMarked
    let h0 = length (csHandlers stChecked)
    (retType, ops, stBody) <- cExpr body stChecked
    let ret = case typeReps of
          Just [rep] -> repType rep
          _ -> retType
    _ <- if ret == retType then Right () else refuse ("result type mismatch in " ++ name)
    let endOp = case ret of
          VInt -> OIReturn
          VLong -> OLReturn
          VDouble -> ODReturn
          VRef -> OAReturn
        locals = methodLocals stBody
        newHandlers = drop h0 (csHandlers stBody)
        method = AsmMethod name (tiDesc info) 0x0009
          (csNextSlot stBody) locals (ops ++ [endOp]) newHandlers
        stRestored = stBody { csHandlers = take h0 (csHandlers stBody) }
    case Closure.classifyClosure (length args) update of
      Closure.ThunkClosure -> Right (method, stRestored)
      Closure.FunClosure -> do
        let funCls = Closure.funClassFor clsName name Nothing
            info1 = info { tiFunClass = Just funCls }
            stTops = stRestored { csTops = Map.insert name info1 (csTops stRestored) }
        (funCls2, funBytes) <- emitFunClass funCls clsName [] name (tiDesc info) (tiRet info)
        Right (method, stTops { csExtraClasses = csExtraClasses stTops ++ [(funCls2, funBytes)] })
  _ -> refuse "top-level non-closure binding"
  where
    headOrLifted [] = AstRep "lifted"
    headOrLifted (rep : _) = rep
    checkParams [] [] stP = Right stP
    checkParams (param : params) (vtype : vtypes) stP = do
      whenMismatch param vtype
      checkParams params vtypes stP
    checkParams _ _ _ = refuse "parameter table skew"
    whenMismatch _ _ = Right ()
    -- Locals in slot order (every slot has exactly one static type).
    methodLocals stB =
      map snd (sortOn fst [(slot, vtype) | (_, (slot, vtype)) <- Map.toList (csLocals stB)])

-- | Compile the generated @main@: print @entry(args)@ to stdout.
compileMain :: String -> String -> String -> [Int] -> Either String AsmMethod
compileMain clsName entry entryDesc argInts = Right (AsmMethod "main" "([Ljava/lang/String;)V" 0x0009 1 [VRef] ops [])
  where
    ops = [OGetStatic "java/lang/System" "out" "Ljava/io/PrintStream;"]
      ++ map OConstInt argInts
      ++ [ OInvokeStatic clsName entry entryDesc
         , OInvokeVirtual "java/io/PrintStream" "println" "(I)V"
         , OReturn ]

-- | 32-bit bounds check for baked entry arguments.
toInt32 :: Integer -> Either String Int
toInt32 n
  | n >= -2147483648 && n <= 2147483647 = Right (fromInteger n)
  | otherwise = refuse "entry argument out of Int range"

-- ---------------------------------------------------------------------------
-- Closure emission: Fun\/Thunk subclasses plus static workers
-- ---------------------------------------------------------------------------

-- | 'Fun' subclass binary name for a top-level binding.
topFunClass :: TopInfo -> String -> String -> String
topFunClass info owner name = case tiFunClass info of
  Just cls -> cls
  Nothing -> Closure.funClassFor owner name Nothing

-- | Emit one @bridge\/rt\/Fun@ subclass. Captures become public
-- fields (so recursive knot-tying back-patch stores from the owner
-- class are accessible); @arity@ reports the worker arity; @apply@
-- unboxes the argument array, reloads the captures, and delegates to
-- the static worker on the owner class.
emitFunClass :: String -> String -> [(AstIdent, VType)] -> String -> String -> VType
             -> Either String (String, BS.ByteString)
emitFunClass funCls owner captures worker desc ret = do
  let capNames = Closure.closureFieldNames (length captures)
      capFields =
        [FieldSpec field (fieldDesc vtype) 0x0001 | (field, (_, vtype)) <- zip capNames captures]
      argTypes = drop (length captures) (descParamTypes desc)
      ctorDesc = "(" ++ concatMap (fieldDesc . snd) captures ++ ")V"
      (capSlots, afterCap) = assignSlots 1 (map snd captures)
      ctor = AsmMethod "<init>" ctorDesc 0x0001 afterCap (VRef : map snd captures)
        ([OLoadRef 0, OInvokeSpecial "bridge/rt/Fun" "<init>" "()V"]
          ++ concat
            [ [OLoadRef 0, loadTyped slot vtype, OPutField funCls field (fieldDesc vtype)]
            | ((field, (_, vtype)), slot) <- zip (zip capNames captures) capSlots
            ]
          ++ [OReturn]) []
      arityM = AsmMethod "arity" "()I" 0x0001 1 [VRef]
        [OConstInt (length argTypes), OIReturn] []
      (argSlots, afterArgs) = assignSlots 2 argTypes
      unboxArgs = concat
        [ [OLoadRef 1, OConstInt idx, OAALoad] ++ unboxOps vtype ++ [storeTyped slot vtype]
        | ((idx, vtype), slot) <- zip (zip ([0 ..] :: [Int]) argTypes) argSlots
        ]
      reloadCaps = concat
        [ [OLoadRef 0, OGetField funCls field (fieldDesc vtype)]
        | (field, (_, vtype)) <- zip capNames captures
        ]
      reloadArgs =
        [ loadTyped slot vtype
        | (slot, vtype) <- zip argSlots argTypes
        ]
      applyM = AsmMethod "apply" Closure.funApplyDesc 0x0001
        afterArgs (VRef : VRef : argTypes)
        (unboxArgs ++ reloadCaps ++ reloadArgs ++ [OInvokeStatic owner worker desc] ++ boxOps ret ++ [OAReturn]) []
  bytes <- assembleClassWith funCls "bridge/rt/Fun" capFields [ctor, arityM, applyM]
  Right (funCls, bytes)

-- | Emit one @bridge\/rt\/Thunk@ subclass. Captures become public
-- fields (so recursive knot-tying back-patch stores from the owner
-- class are accessible); @compute@ copies them to locals and then
-- runs the body ops.
emitThunkClass :: String -> [(AstIdent, VType)] -> Int -> [Op] -> VType -> [ExHandler]
               -> Either String (String, BS.ByteString)
emitThunkClass thunkCls captures bodyMaxLocals bodyOps ret handlers = do
  let capNames = Closure.closureFieldNames (length captures)
      capFields =
        [FieldSpec field (fieldDesc vtype) 0x0001 | (field, (_, vtype)) <- zip capNames captures]
      (capSlots, afterCap) = assignSlots 1 (map snd captures)
      prologue = concat
        [ [OLoadRef 0, OGetField thunkCls field (fieldDesc vtype), storeTyped slot vtype]
        | ((field, (_, vtype)), slot) <- zip (zip capNames captures) capSlots
        ]
      ctorDesc = "(" ++ concatMap (fieldDesc . snd) captures ++ ")V"
      ctor = AsmMethod "<init>" ctorDesc 0x0001 afterCap (VRef : map snd captures)
        ([OLoadRef 0, OInvokeSpecial "bridge/rt/Thunk" "<init>" "()V"]
          ++ concat
            [ [OLoadRef 0, loadTyped slot vtype, OPutField thunkCls field (fieldDesc vtype)]
            | ((field, (_, vtype)), slot) <- zip (zip capNames captures) capSlots
            ]
          ++ [OReturn]) []
      computeM = AsmMethod "compute" Closure.thunkComputeDesc 0x0001
        (max afterCap bodyMaxLocals) (VRef : map snd captures)
        (prologue ++ bodyOps ++ boxOps ret ++ [OAReturn]) handlers
  bytes <- assembleClassWith thunkCls "bridge/rt/Thunk" capFields [ctor, computeM]
  Right (thunkCls, bytes)

-- | Compile a closure body for a 'Fun'\/'Thunk' subclass method: field
-- captures and explicit parameters are copied to fresh locals starting
-- at @baseSlot@ (@0@ for static workers, @1@ for instance @compute@),
-- then the body compiles against those locals (plus globals) and
-- returns @(ops, retType, innerMaxLocals, mergedState)@.
compileClosureBody :: Int -> [(AstIdent, VType)] -> [(AstBinder, VType)] -> AstExpr -> CState
                   -> Either String ([Op], VType, Int, CState)
compileClosureBody baseSlot captures params body st = do
  let capTypes = map snd captures
      parTypes = map snd params
      (capSlots, afterCap) = assignSlots baseSlot capTypes
      (parSlots, afterAll) = assignSlots afterCap parTypes
      localMap = Map.fromList
        [ ((identName ident, identOrdinal ident), (slot, vtype))
        | ((ident, vtype), slot) <- zip captures capSlots
        ]
        `Map.union` Map.fromList
        [ (binderKey binder, (slot, vtype))
        | ((binder, vtype), slot) <- zip params parSlots
        ]
      keepKeys = Map.keysSet localMap
      stW = st
        { csNextSlot = afterAll
        , csLocals = localMap
        , csLazyThunks = Map.filterWithKey (\key _ -> key `elem` keepKeys) (csLazyThunks st)
        , csStateToks = Map.filterWithKey (\key _ -> key `elem` keepKeys) (csStateToks st)
        }
      stW1 = foldr markState stW (map fst params)
  (retType, ops, stW2) <- cExpr body stW1
  Right (ops, retType, csNextSlot stW2, mergeWorkerState st stW2)

-- | Merge a worker-body state back into the enclosing state: the
-- enclosing frame and local slot allocator stay untouched while label
-- supply, extra methods, extra classes, and handlers flow through.
mergeWorkerState :: CState -> CState -> CState
mergeWorkerState outer inner = outer
  { csNextLabel = csNextLabel inner
  , csExtraMethods = csExtraMethods inner
  , csExtraClasses = csExtraClasses inner
  , csHandlers = csHandlers inner
  }

-- | Allocate a top-level 'Fun' value for a saturated-arity binding
-- used in value position.
topFunValue :: TopInfo -> String -> String -> [Op]
topFunValue info owner name =
  [ONew funCls, ODup, OInvokeSpecial funCls "<init>" "()V"]
  where
    funCls = topFunClass info owner name

-- | Compile an expression to stack code plus its static type.
cExpr :: AstExpr -> CState -> Either String (VType, [Op], CState)
cExpr expr st = case expr of
  AstLit lit -> do
    (vtype, ops) <- cLit lit
    Right (vtype, ops, st)
  AstApp fun [] -> case loadOperand fun st of
    Right (vtype, ops, st1) -> Right (vtype, ops, st1)
    Left _ -> cApp fun [] st
  AstOp (PrimOp name) args reps tycon -> cPrimOp name args reps tycon st
  AstOp _ _ _ _ -> refuse "foreign/primcall operations are outside the runnable subset"
  AstApp fun args -> cApp fun args st
  AstCon con args _ -> cCon con args st
  AstCase scrut binder altType alts -> cCase scrut binder altType alts st
  AstLet rec binds body -> cLet rec binds body st
  AstLetNoEscape rec binds body -> cLet rec binds body st
  AstTick _ body -> cExpr body st

-- | Compile a literal.
cLit :: AstLiteral -> Either String (VType, [Op])
cLit (NumberLiteral rep text)
  | rep == "int" = case (reads text :: [(Integer, String)]) of
      [(n, "")] -> if n >= -2147483648 && n <= 2147483647
        then Right (VInt, [OConstInt (fromInteger n)])
        else refuse "integer literal out of Int range"
      _ -> refuse ("bad integer literal " ++ text)
  | rep == "word" || rep == "word64" = case (reads text :: [(Integer, String)]) of
      [(n, "")] -> if n >= 0 && n <= 18446744073709551615
        then Right (VLong, [OLdcLong n])
        else refuse "word literal out of Word range"
      _ -> refuse ("bad word literal " ++ text)
  | rep == "double" || rep == "float" = case (reads text :: [(Integer, String)]) of
      [(n, "")] -> Right (VDouble, [OLdcDouble n])
      _ -> refuse ("bad double literal " ++ text)
  | rep == "char" = case (reads text :: [(Integer, String)]) of
      [(n, "")] -> if n >= 0 && n <= 1114111
        then Right (VInt, [OConstInt (fromInteger n)])
        else refuse "char literal out of Char range"
      _ -> refuse ("bad char literal " ++ text)
cLit (CharLiteral text) = case (reads text :: [(Integer, String)]) of
  [(n, "")] -> if n >= 0 && n <= 1114111
    then Right (VInt, [OConstInt (fromInteger n)])
    else refuse "char literal out of Char range"
  _ -> case text of
    [c] -> Right (VInt, [OConstInt (ord c)])
    _ -> refuse ("bad char literal " ++ text)
cLit (StringLiteral bytes) = Right (VRef, [OLdcString bytes])
cLit NullAddrLiteral = Right (VRef, [ONull])
cLit (FloatBits bits) = case (reads bits :: [(Integer, String)]) of
  [(n, "")] -> Right (VDouble, [OLdcDouble n])
  _ -> refuse ("bad float bits " ++ bits)
cLit (DoubleBits bits) = case (reads bits :: [(Integer, String)]) of
  [(n, "")] -> Right (VDouble, [OLdcDouble n])
  _ -> refuse ("bad double bits " ++ bits)
cLit _ = refuse "non-Int literals are outside the runnable subset"

-- | Compile a call argument.
cArg :: AstArg -> CState -> Either String (VType, [Op], CState)
cArg (AstVar ident) st = loadOperand ident st
cArg (AstLitArg lit) st = do
  (vtype, ops) <- cLit lit
  Right (vtype, ops, st)

-- | Compile one argument unless it is an erased state token.
cArgErased :: AstArg -> CState -> Either String (Maybe (VType, [Op]), CState)
cArgErased (AstVar ident) st
  | isStateVar ident st = Right (Nothing, st)
  | otherwise = do
      (vtype, ops, st1) <- loadOperand ident st
      Right (Just (vtype, ops), st1)
cArgErased (AstLitArg lit) st = do
  (vtype, ops) <- cLit lit
  Right (Just (vtype, ops), st)

-- | Compile a primitive operation application. Lane dispatch is by
-- result representation spelling: @int@ keeps the scalar kernel path,
-- @word@\/@double@\/@char@ use the JDK unsigned, floating-point, and
-- character forms, and state tokens erase to null references.
cPrimOp :: String -> [AstArg] -> [AstRep] -> Maybe AstIdent -> CState
        -> Either String (VType, [Op], CState)
cPrimOp name args reps tycon st
  | Primop.isSeqOp name = cSeq name args st
  | Primop.isExceptionOp name = cExceptionOp name args reps st
  | Primop.isStdoutOp name = cStdoutOp name args st
  | Primop.isTagOp name = cTagOp name args reps tycon st
  | name == "unpackCharList#" = cUnpackCharList args tycon st
  | otherwise = case reps of
      (rep : _) -> case Primop.laneOfRep (repSpelling rep) of
        Primop.IntLane -> cIntPrimOp name args st
        Primop.WordLane -> cWordPrimOp name args st
        Primop.DoubleLane -> cDoublePrimOp name args st
        Primop.CharLane -> cCharPrimOp name args st
        Primop.OtherLane -> refuse ("non-Int primop result " ++ name)
      [] -> refuse ("non-Int primop result " ++ name)

-- | The scalar integer kernel path: every existing export, signature,
-- and refusal message is preserved.
cIntPrimOp :: String -> [AstArg] -> CState -> Either String (VType, [Op], CState)
cIntPrimOp name args st = do
  (types, ops, st1) <- cArgs args st
  _ <- if all (== VInt) types then Right () else refuse ("non-Int primop argument " ++ name)
  case name of
    "+#" -> Right (VInt, ops ++ [OIAdd], st1)
    "-#" -> Right (VInt, ops ++ [OISub], st1)
    "*#" -> Right (VInt, ops ++ [OIMul], st1)
    "quot#" -> Right (VInt, ops ++ [OIDiv], st1)
    "rem#" -> Right (VInt, ops ++ [OIRem], st1)
    "==#" -> cCompare KEq ops st1
    "/=#" -> cCompare KNe ops st1
    "<#" -> cCompare KLt ops st1
    "<=#" -> cCompare KLe ops st1
    ">#" -> cCompare KGl ops st1
    ">=#" -> cCompare KGe ops st1
    _ -> refuse ("unknown primop " ++ name)

-- | @Word#@ primops: unsigned division, remainder, and comparison go
-- through @java\/lang\/Long@ JDK helpers; the rest are long ops.
cWordPrimOp :: String -> [AstArg] -> CState -> Either String (VType, [Op], CState)
cWordPrimOp name args st
  | not (Primop.isWordOp name) = refuse ("unknown primop " ++ name)
  | name == "int2Word#" = cWordConv OIntToLong VInt args st
  | name == "word2Int#" = cWordConv OLongToInt VLong args st
  | Primop.isShiftWordOp name = do
      (types, ops, st1) <- cArgs args st
      _ <- case types of
        [VLong, VInt] -> Right ()
        _ -> refuse ("non-Word primop argument " ++ name)
      case name of
        "uncheckedShiftL#" -> Right (VLong, ops ++ [OLongShl], st1)
        "uncheckedShiftRL#" -> Right (VLong, ops ++ [OLongUshr], st1)
        _ -> Right (VLong, ops ++ [OLongShr], st1)
  | Primop.isUnsignedWordOp name = do
      (types, ops, st1) <- cArgs args st
      _ <- if all (== VLong) types then Right () else refuse ("non-Word primop argument " ++ name)
      case name of
        "quotWord#" -> Right (VLong, ops ++
          [OInvokeStatic "java/lang/Long" "divideUnsigned" "(JJ)J"], st1)
        "remWord#" -> Right (VLong, ops ++
          [OInvokeStatic "java/lang/Long" "remainderUnsigned" "(JJ)J"], st1)
        "gtWord#" -> cUnsignedCompare KGl ops st1
        "geWord#" -> cUnsignedCompare KGe ops st1
        "ltWord#" -> cUnsignedCompare KLt ops st1
        -- The guard above admits exactly the six unsigned forms, so
        -- the fallthrough is @leWord#@.
        _ -> cUnsignedCompare KLe ops st1
  | otherwise = do
      (types, ops, st1) <- cArgs args st
      _ <- if all (== VLong) types then Right () else refuse ("non-Word primop argument " ++ name)
      case name of
        "plusWord#" -> Right (VLong, ops ++ [OLongAdd], st1)
        "subWord#" -> Right (VLong, ops ++ [OLongSub], st1)
        "mulWord#" -> Right (VLong, ops ++ [OLongMul], st1)
        "and#" -> Right (VLong, ops ++ [OLongAnd], st1)
        "or#" -> Right (VLong, ops ++ [OLongOr], st1)
        "xor#" -> Right (VLong, ops ++ [OLongXor], st1)
        "not#" -> Right (VLong, ops ++ [OLdcLong (-1), OLongXor], st1)
        "eqWord#" -> cLongCompare KEq ops st1
        "neWord#" -> cLongCompare KNe ops st1
        _ -> refuse ("unknown primop " ++ name)

-- | Single-argument @Word#@ conversions.
cWordConv :: Op -> VType -> [AstArg] -> CState -> Either String (VType, [Op], CState)
cWordConv conv want [arg] st = do
  (vtype, ops, st1) <- cArg arg st
  _ <- if vtype == want then Right () else refuse "non-Word conversion argument"
  Right ((if want == VInt then VLong else VInt), ops ++ [conv], st1)
cWordConv _ _ _ _ = refuse "conversion primop arity mismatch"

-- | @Double#@ primops over the JVM double lane.
cDoublePrimOp :: String -> [AstArg] -> CState -> Either String (VType, [Op], CState)
cDoublePrimOp name args st
  | not (Primop.isDoubleOp name) = refuse ("unknown primop " ++ name)
  | name == "int2Double#" = cDoubleConv OIntToDouble VInt VDouble args st
  | name == "double2Int#" = cDoubleConv ODoubleToInt VDouble VInt args st
  | otherwise = do
      (types, ops, st1) <- cArgs args st
      _ <- if all (== VDouble) types then Right () else refuse ("non-Double primop argument " ++ name)
      case name of
        "+#" -> Right (VDouble, ops ++ [ODoubleAdd], st1)
        "-#" -> Right (VDouble, ops ++ [ODoubleSub], st1)
        "*#" -> Right (VDouble, ops ++ [ODoubleMul], st1)
        "/#" -> Right (VDouble, ops ++ [ODoubleDiv], st1)
        "==#" -> cDoubleCompare KEq ops st1
        "/=#" -> cDoubleCompare KNe ops st1
        "<#" -> cDoubleCompare KLt ops st1
        "<=#" -> cDoubleCompare KLe ops st1
        ">#" -> cDoubleCompare KGl ops st1
        ">=#" -> cDoubleCompare KGe ops st1
        _ -> refuse ("unknown primop " ++ name)

-- | Single-argument @Double#@ conversions.
cDoubleConv :: Op -> VType -> VType -> [AstArg] -> CState
            -> Either String (VType, [Op], CState)
cDoubleConv conv want give [arg] st = do
  (vtype, ops, st1) <- cArg arg st
  _ <- if vtype == give then Right () else refuse "non-Double conversion argument"
  Right (want, ops ++ [conv], st1)
cDoubleConv _ _ _ _ _ = refuse "conversion primop arity mismatch"

-- | @Char#@ primops: characters ride the integer lane, so @chr#@ and
-- @ord#@ are identities and comparisons reuse the integer decision.
cCharPrimOp :: String -> [AstArg] -> CState -> Either String (VType, [Op], CState)
cCharPrimOp name args st
  | not (Primop.isCharOp name) = refuse ("unknown primop " ++ name)
  | name == "chr#" || name == "ord#" = do
      (types, ops, st1) <- cArgs args st
      _ <- case types of
        [VInt] -> Right ()
        _ -> refuse ("non-Char primop argument " ++ name)
      Right (VInt, ops, st1)
  | otherwise = do
      (types, ops, st1) <- cArgs args st
      _ <- if all (== VInt) types then Right () else refuse ("non-Char primop argument " ++ name)
      case name of
        "eqChar#" -> cCompare KEq ops st1
        "neChar#" -> cCompare KNe ops st1
        "gtChar#" -> cCompare KGl ops st1
        "geChar#" -> cCompare KGe ops st1
        "ltChar#" -> cCompare KLt ops st1
        "leChar#" -> cCompare KLe ops st1
        _ -> refuse ("unknown primop " ++ name)

-- | Strict sequencing: evaluate, discard one word, and continue.
cSeq :: String -> [AstArg] -> CState -> Either String (VType, [Op], CState)
cSeq name args st = case args of
  [first, second] -> do
    (discard, opsA, st1) <- cArg first st
    (vtype, opsB, st2) <- cArg second st1
    let pop = if slotWords discard == 2 then OPop2 else OPop
    Right (vtype, opsA ++ [pop] ++ opsB, st2)
  _ -> refuse ("seq# arity mismatch " ++ name)

-- | Exception primops over JVM exception tables. @raise#@ throws a
-- reference; @catch#@ runs a @Fun@ action under an @HsExn@ handler.
cExceptionOp :: String -> [AstArg] -> [AstRep] -> CState -> Either String (VType, [Op], CState)
cExceptionOp name args reps st = case name of
  "raise#" -> cRaise name args reps st
  "raiseIO#" -> cRaise name args reps st
  "catch#" -> cCatch args reps st
  _ -> refuse ("unknown primop " ++ name)

-- | Throw a payload wrapped in @bridge\/rt\/HsExn@, then push dead
-- zero code so the op stream stays verifiable past the diverging
-- @athrow@. Wrapping (instead of throwing the reference directly)
-- keeps @athrow@ verifiable: the thrown value is always a
-- @RuntimeException@, and @catch#@ handlers match exactly @HsExn@.
cRaise :: String -> [AstArg] -> [AstRep] -> CState -> Either String (VType, [Op], CState)
cRaise name args reps st = case args of
  [arg] -> do
    (vtype, ops, st1) <- cArg arg st
    _ <- if vtype == VRef then Right () else refuse ("raise# needs a reference " ++ name)
    let want = repType (headOrLifted reps)
        (tmp, st2) = freshTemp VRef st1
    Right (want
      , ops ++ [OStoreRef tmp, ONew hsExnCls, ODup, OLoadRef tmp
               , OInvokeSpecial hsExnCls "<init>" "(Ljava/lang/Object;)V", OAThrow]
        ++ zeroOps want
      , st2)
  _ -> refuse ("raise# arity mismatch " ++ name)
  where
    headOrLifted [] = AstRep "lifted"
    headOrLifted (rep : _) = rep
    hsExnCls = "bridge/rt/HsExn"

-- | @catch# action handler@: @action@ runs inside the protected
-- range; an @HsExn@ transfers control to @handler@ applied to the
-- exception. The handler is a @Fun@ value applied to a boxed array.
-- The action is a lazily-allocated @Thunk@ object whose forcing goes
-- inside the try range: a strict @let@ would run the action before
-- the handler is installed, and a @Fun@ has no nullary application
-- protocol, so only thunk objects are runnable actions.
cCatch :: [AstArg] -> [AstRep] -> CState -> Either String (VType, [Op], CState)
cCatch args reps st = case args of
  [AstVar ident, handler] | Just slot <- thunkObjectSlot ident st ->
    cCatchThunk slot handler reps st
  [action, handler] -> do
    (actionType, actionOps, st1) <- cArg action st
    _ <- if actionType == VRef then Right () else refuse "catch# action must be a Fun value"
    (handlerType, handlerOps, st2) <- cArg handler st1
    _ <- if handlerType == VRef then Right () else refuse "catch# handler must be a Fun value"
    let want = repType (headOrLifted reps)
        (resSlot, st3) = freshTemp want st2
        (exnSlot, st4) = freshTemp VRef st3
        (tryStart, st5) = freshLabel "tryS" st4
        (tryHandler, st6) = freshLabel "tryH" st5
        (join, st7) = freshLabel "tryJ" st6
        runAction = actionOps
          ++ [ OCheckCast "bridge/rt/Fun"
             , OConstInt 0, OANewArray "java/lang/Object"
             , OInvokeVirtual "bridge/rt/Fun" "apply" Closure.funApplyDesc
             ]
          ++ unboxOps want ++ [storeTyped resSlot want]
        runHandler =
          [ OCheckCast "bridge/rt/HsExn"
          , OGetField "bridge/rt/HsExn" "payload" "Ljava/lang/Object;"
          , OStoreRef exnSlot
          ]
          ++ handlerOps
          ++ [ OCheckCast "bridge/rt/Fun"
             , OConstInt 1, OANewArray "java/lang/Object"
             , ODup, OConstInt 0, OLoadRef exnSlot, OAAStore
             , OInvokeVirtual "bridge/rt/Fun" "apply" Closure.funApplyDesc
             ]
          ++ unboxOps want ++ [storeTyped resSlot want]
        st8 = st7 { csHandlers = csHandlers st7 ++ [ExHandler tryStart tryHandler tryHandler (Just "bridge/rt/HsExn")] }
    Right (want
      , [OLabel tryStart] ++ runAction
        ++ [OGoto join, OLabel tryHandler] ++ runHandler
        ++ [OLabel join, loadTyped resSlot want]
      , st8)
  _ -> refuse "catch# arity mismatch"
  where
    headOrLifted [] = AstRep "lifted"
    headOrLifted (rep : _) = rep

-- | Raw slot of a lazily-allocated thunk object: the binder must be a
-- thunk binding (so the slot holds a @Thunk@ instance rather than a
-- forced value) with reference type (so the frame stays consistent).
-- Anything else leaves @catch#@ to the @Fun@ action path.
thunkObjectSlot :: AstIdent -> CState -> Maybe Int
thunkObjectSlot ident st = case Map.lookup key (csLazyThunks st) of
  Just VRef -> case Map.lookup key (csLocals st) of
    Just (slot, VRef) -> Just slot
    _ -> Nothing
  _ -> Nothing
  where
    key = (identName ident, identOrdinal ident)

-- | @catch#@ over a thunk action: the object loads raw (no forcing at
-- the use site) and @Thunk.force@ runs inside the try range, so a
-- diverging action transfers control to the handler while a clean
-- action stores its unboxed value. The handler protocol matches the
-- @Fun@ action path exactly.
cCatchThunk :: Int -> AstArg -> [AstRep] -> CState -> Either String (VType, [Op], CState)
cCatchThunk slot handler reps st = do
  (handlerType, handlerOps, st1) <- cArg handler st
  _ <- if handlerType == VRef then Right () else refuse "catch# handler must be a Fun value"
  let want = repType (headOrLifted reps)
      (resSlot, st2) = freshTemp want st1
      (exnSlot, st3) = freshTemp VRef st2
      (tryStart, st4) = freshLabel "tryS" st3
      (tryHandler, st5) = freshLabel "tryH" st4
      (join, st6) = freshLabel "tryJ" st5
      runAction = [ OLoadRef slot
                  , OInvokeStatic "bridge/rt/Thunk" "force" Closure.thunkForceDesc
                  ]
        ++ unboxOps want ++ [storeTyped resSlot want]
      runHandler =
        [ OCheckCast "bridge/rt/HsExn"
        , OGetField "bridge/rt/HsExn" "payload" "Ljava/lang/Object;"
        , OStoreRef exnSlot
        ]
        ++ handlerOps
        ++ [ OCheckCast "bridge/rt/Fun"
           , OConstInt 1, OANewArray "java/lang/Object"
           , ODup, OConstInt 0, OLoadRef exnSlot, OAAStore
           , OInvokeVirtual "bridge/rt/Fun" "apply" Closure.funApplyDesc
           ]
        ++ unboxOps want ++ [storeTyped resSlot want]
      st7 = st6 { csHandlers = csHandlers st6 ++ [ExHandler tryStart tryHandler tryHandler (Just "bridge/rt/HsExn")] }
  Right (want
    , [OLabel tryStart] ++ runAction
      ++ [OGoto join, OLabel tryHandler] ++ runHandler
      ++ [OLabel join, loadTyped resSlot want]
    , st7)
  where
    headOrLifted [] = AstRep "lifted"
    headOrLifted (rep : _) = rep

-- | Standard output through @System.out@: the string prints, state
-- tokens erase, and a null token is produced.
cStdoutOp :: String -> [AstArg] -> CState -> Either String (VType, [Op], CState)
cStdoutOp name args st = do
  (kept, st1) <- cStdoutArgs args st
  case kept of
    [(VRef, strOps)] ->
      let printDesc = "(Ljava/lang/String;)V"
          printOp = if name == "printString#"
            then OInvokeVirtual "java/io/PrintStream" "println" printDesc
            else OInvokeVirtual "java/io/PrintStream" "print" printDesc
      in Right (VRef
        , [OGetStatic "java/lang/System" "out" "Ljava/io/PrintStream;"]
          ++ strOps ++ [printOp, ONull]
        , st1)
    _ -> refuse ("stdout primop needs one string argument " ++ name)

-- | Collect non-erased stdout arguments.
cStdoutArgs :: [AstArg] -> CState -> Either String ([(VType, [Op])], CState)
cStdoutArgs [] st = Right ([], st)
cStdoutArgs (arg : rest) st = do
  (kept, st1) <- cArgErased arg st
  (tailKept, st2) <- cStdoutArgs rest st1
  case kept of
    Nothing -> Right (tailKept, st2)
    Just pair -> Right (pair : tailKept, st2)

-- | Tag conversions. @dataToTag#@ dispatches over the non-nullary
-- constructors of the annotated tycon; @tagToEnum#@ covers only the
-- single-nullary-enum case and otherwise refuses.
cTagOp :: String -> [AstArg] -> [AstRep] -> Maybe AstIdent -> CState
       -> Either String (VType, [Op], CState)
cTagOp name args reps tycon st = case name of
  "dataToTag#" -> case args of
    [arg] -> do
      tyconIdent <- case tycon of
        Just ident -> Right ident
        Nothing -> refuse "dataToTag# needs a tycon annotation"
      ctors <- case Map.lookup (identName tyconIdent) (csTyCons st) of
        Just pairs -> Right pairs
        Nothing -> refuse ("dataToTag# over unknown tycon " ++ identName tyconIdent)
      classes <- mapM (conClassFor st) ctors
      _ <- if all (/= Nothing) (map snd classes)
        then Right ()
        else refuse ("dataToTag# over nullary constructor in " ++ identName tyconIdent)
      (vtype, argOps, st1) <- cArg arg st
      _ <- if vtype == VRef then Right () else refuse "dataToTag# needs a reference scrutinee"
      let want = repType (headOrLifted reps)
      _ <- if want == VInt then Right () else refuse "dataToTag# must return Int#"
      let (tmp, st2) = freshTemp VRef st1
          (join, st3) = freshLabel "tagJ" st2
          arms = [(cls, tag) | ((_, tag), Just cls) <- zip ctors (map snd classes)]
      (armOps, st4) <- cTagArms tmp join arms st3
      Right (VInt, argOps ++ [storeTyped tmp VRef] ++ armOps, st4)
    _ -> refuse "dataToTag# arity mismatch"
  "tagToEnum#" -> case args of
    [arg] -> do
      tyconIdent <- case tycon of
        Just ident -> Right ident
        Nothing -> refuse "tagToEnum# needs a tycon annotation"
      ctors <- case Map.lookup (identName tyconIdent) (csTyCons st) of
        Just pairs -> Right pairs
        Nothing -> refuse ("tagToEnum# over unknown tycon " ++ identName tyconIdent)
      con <- case ctors of
        [(c, _)] -> Right c
        _ -> refuse ("tagToEnum# needs a single-constructor enum " ++ identName tyconIdent)
      info <- case Map.lookup con (csCons st) of
        Just found -> Right found
        Nothing -> refuse ("tagToEnum# over unknown constructor " ++ con)
      _ <- case ciClass info of
        Nothing -> Right ()
        Just _ -> refuse ("tagToEnum# needs a nullary enum " ++ con)
      (vtype, argOps, st1) <- cArg arg st
      _ <- if vtype == VInt then Right () else refuse "tagToEnum# needs an Int# tag"
      Right (VRef, argOps ++ [OPop, ONull], st1)
    _ -> refuse "tagToEnum# arity mismatch"
  _ -> refuse ("unknown primop " ++ name)
  where
    headOrLifted [] = AstRep "lifted"
    headOrLifted (rep : _) = rep
    conClassFor state (con, _) = case Map.lookup con (csCons state) of
      Just info -> Right ((con, ciArity info), ciClass info)
      Nothing -> refuse ("tag primop over unknown constructor " ++ con)

-- | One @instanceof@ arm per constructor, yielding its tag.
cTagArms :: Int -> String -> [(String, Integer)] -> CState
         -> Either String ([Op], CState)
cTagArms _ join [] st = Right ([OLabel join], st)
cTagArms tmp join ((cls, tag) : rest) st = do
  let (next, st1) = freshLabel "tagN" st
  (tailOps, st2) <- cTagArmsTail tmp join rest st1
  Right ([OLoadRef tmp, OInstanceOf cls, OIfEq next
    , OConstInt (fromInteger tag), OGoto join, OLabel next] ++ tailOps, st2)
  where
    cTagArmsTail _ joinLabel [] stT = Right ([OLabel joinLabel], stT)
    cTagArmsTail tmpT joinLabel ((clsT, tagT) : restT) stT = do
      let (nextT, stT1) = freshLabel "tagN" stT
      (tailOps, stT2) <- cTagArmsTail tmpT joinLabel restT stT1
      Right ([OLoadRef tmpT, OInstanceOf clsT, OIfEq nextT
        , OConstInt (fromInteger tagT), OGoto joinLabel, OLabel nextT] ++ tailOps, stT2)

-- | Unpack a @[Char]@ cons list to a @java.lang.String@ through JDK
-- @StringBuilder@ methods only. The tycon annotation resolves the
-- unique two-field @(char, list)@ constructor; anything else refuses.
cUnpackCharList :: [AstArg] -> Maybe AstIdent -> CState -> Either String (VType, [Op], CState)
cUnpackCharList args tycon st = case args of
  [arg] -> do
    tyconIdent <- case tycon of
      Just ident -> Right ident
      Nothing -> refuse "unpackCharList# needs a tycon annotation"
    ctors <- case Map.lookup (identName tyconIdent) (csTyCons st) of
      Just pairs -> Right pairs
      Nothing -> refuse ("unpackCharList# over unknown tycon " ++ identName tyconIdent)
    consCls <- case [cls | con <- map fst ctors, Just cls <- [consCellClass st con]] of
      [cls] -> Right cls
      _ -> refuse ("unpackCharList# needs a unique cons cell in " ++ identName tyconIdent)
    (vtype, argOps, st1) <- cArg arg st
    _ <- if vtype == VRef then Right () else refuse "unpackCharList# needs a reference list"
    let (listSlot, st2) = freshTemp VRef st1
        (sbSlot, st3) = freshTemp VRef st2
        (loop, st4) = freshLabel "unpackL" st3
        (done, st5) = freshLabel "unpackD" st4
    Right (VRef
      , argOps ++ [storeTyped listSlot VRef]
        ++ [ ONew "java/lang/StringBuilder", ODup
           , OInvokeSpecial "java/lang/StringBuilder" "<init>" "()V"
           , storeTyped sbSlot VRef
           , OLabel loop
           , OLoadRef listSlot, OIfNull done
           , OLoadRef listSlot, OCheckCast consCls
           , ODup, OGetField consCls "f0" "I"
           , OLoadRef sbSlot, OSwap
           , OInvokeVirtual "java/lang/StringBuilder" "append" "(C)Ljava/lang/StringBuilder;"
           , OPop
           , OGetField consCls "f1" "Ljava/lang/Object;"
           , storeTyped listSlot VRef
           , OGoto loop
           , OLabel done
           , OLoadRef sbSlot
           , OInvokeVirtual "java/lang/StringBuilder" "toString" "()Ljava/lang/String;"
           ]
      , st5)
  _ -> refuse "unpackCharList# arity mismatch"
  where
    consCellClass state con = case Map.lookup con (csCons state) of
      Just info
        | ciFields info == [VInt, VRef] -> ciClass info
        | otherwise -> Nothing
      Nothing -> Nothing

-- | Compile a comparison to @0\/1@ with fresh labels.
cCompare :: EqKind -> [Op] -> CState -> Either String (VType, [Op], CState)
cCompare kind ops st =
  let (ltrue, st1) = freshLabel "cmpT" st
      (lend, st2) = freshLabel "cmpE" st1
  in Right (VInt, ops ++ [OIfIcmp kind ltrue, OConstInt 0, OGoto lend
    , OLabel ltrue, OConstInt 1, OLabel lend], st2)

-- | Compile a @Word#@ equality to @0\/1@ through @lcmp@.
cLongCompare :: EqKind -> [Op] -> CState -> Either String (VType, [Op], CState)
cLongCompare kind ops st =
  let (ltrue, st1) = freshLabel "cmpT" st
      (lend, st2) = freshLabel "cmpE" st1
  in Right (VInt, ops ++ [OLongCmp, OConstInt 0, OIfIcmp kind ltrue
    , OConstInt 0, OGoto lend
    , OLabel ltrue, OConstInt 1, OLabel lend], st2)

-- | Compile an unsigned @Word#@ comparison to @0\/1@ through the
-- @Long.compareUnsigned@ JDK helper.
cUnsignedCompare :: EqKind -> [Op] -> CState -> Either String (VType, [Op], CState)
cUnsignedCompare kind ops st =
  let (ltrue, st1) = freshLabel "cmpT" st
      (lend, st2) = freshLabel "cmpE" st1
  in Right (VInt, ops
    ++ [OInvokeStatic "java/lang/Long" "compareUnsigned" "(JJ)I"
       , OConstInt 0, OIfIcmp kind ltrue
       , OConstInt 0, OGoto lend
       , OLabel ltrue, OConstInt 1, OLabel lend], st2)

-- | Compile a @Double#@ comparison to @0\/1@ through @dcmpg@.
cDoubleCompare :: EqKind -> [Op] -> CState -> Either String (VType, [Op], CState)
cDoubleCompare kind ops st =
  let (ltrue, st1) = freshLabel "cmpT" st
      (lend, st2) = freshLabel "cmpE" st1
  in Right (VInt, ops ++ [ODoubleCmpG, OConstInt 0, OIfIcmp kind ltrue
    , OConstInt 0, OGoto lend
    , OLabel ltrue, OConstInt 1, OLabel lend], st2)

-- | Compile call arguments left to right.
cArgs :: [AstArg] -> CState -> Either String ([VType], [Op], CState)
cArgs args st = do
  (split, st1) <- cArgsSplit args st
  Right (map fst split, concatMap snd split, st1)

-- | Compile call arguments keeping per-argument op boundaries (used by
-- back-patching creators that store each field to its own temp).
cArgsSplit :: [AstArg] -> CState -> Either String ([(VType, [Op])], CState)
cArgsSplit [] st = Right ([], st)
cArgsSplit (arg : args) st = do
  (vtype, ops, st1) <- cArg arg st
  (rest, st2) <- cArgsSplit args st1
  Right ((vtype, ops) : rest, st2)

-- | An application target: a static worker on an owning class, a
-- local closure applied through its worker (saturated) or a fresh
-- @Pap@ (under-applied), or a closure-valued variable applied
-- through @Fun.apply@ (integer results only).
data AppTarget
  = TopTarget TopInfo String
  | LocalTarget LocalFun
  | ValueTarget Int
  deriving (Show)

-- | Resolve an application head: module-local top-level bindings
-- first (preserving scalar-kernel behaviour), then local closures,
-- then cross-module globals qualified by the identifier's module.
resolveAppTarget :: AstIdent -> CState -> Either String AppTarget
resolveAppTarget fun st =
  let name = identName fun
  in case Map.lookup name (csTops st) of
    Just info -> Right (TopTarget info (csClass st))
    Nothing -> case Map.lookup (identName fun, identOrdinal fun) (csLocalFuns st) of
      Just local -> Right (LocalTarget local)
      Nothing -> case identModule fun of
        Just modName -> case Map.lookup (modName, name) (csGlobals st) of
          Just (owner, info) -> Right (TopTarget info owner)
          Nothing -> refuse ("call to unknown binding " ++ name)
        Nothing -> refuse ("call to unknown binding " ++ name)

-- | Compile a top-level application.
cApp :: AstIdent -> [AstArg] -> CState -> Either String (VType, [Op], CState)
cApp fun args st = do
  target <- case resolveAppTarget fun st of
    Right found -> Right found
    Left err -> case valueHeadSlot fun st of
      Just slot -> Right (ValueTarget slot)
      Nothing -> Left err
  case target of
    ValueTarget slot -> cValueApp fun slot args st
    TopTarget info owner
      | tiArity info > 0 && null args ->
          Right (VRef, topFunValue info owner (identName fun), st)
      | length args /= tiArity info ->
          refuse ("arity mismatch calling " ++ identName fun)
      | otherwise -> do
          (types, ops, st1) <- cArgs args st
          _ <- if types == tiParams info
            then Right ()
            else refuse ("argument type mismatch calling " ++ identName fun)
          Right (tiRet info, ops ++ [OInvokeStatic owner (identName fun) (tiDesc info)], st1)
    LocalTarget local -> cLocalApp fun local args st

-- | Raw slot of a closure-valued variable applied by name: the head
-- names no top-level binding, local closure, or cross-module global,
-- but it is bound to a reference-typed local (a @Fun@, @Pap@, or
-- thunk-held partial application). Anything else (including
-- unbound names) stays refused by 'resolveAppTarget'.
valueHeadSlot :: AstIdent -> CState -> Maybe Int
valueHeadSlot fun st = case Map.lookup (identName fun, identOrdinal fun) (csLocals st) of
  Just (slot, VRef) -> Just slot
  _ -> Nothing

-- | Apply a closure-valued variable: the object casts to @Fun@ (a
-- genuine @Thunk@ or data object fails here with
-- @ClassCastException@ rather than running), the supplied arguments
-- box into the application array, and the forced result unboxes to
-- @Int#@. Only integer-returning functions are runnable by value;
-- this is the same subset rule as integer-case scrutinees and
-- primop operands, stated once at the application site instead of
-- refusing the program.
cValueApp :: AstIdent -> Int -> [AstArg] -> CState -> Either String (VType, [Op], CState)
cValueApp fun slot args st = do
  (split, st1) <- cArgsSplit args st
  let types = map fst split
  _ <- if all (== VInt) types
    then Right ()
    else refuse ("non-Int value-application argument calling " ++ identName fun)
  let boxed = map (\(vtype, ops) -> ops ++ boxOps vtype) split
      (tmpSlots, st2) = allocTemps (replicate (length boxed) VRef) st1
      (arraySlot, st3) = freshTemp VRef st2
      storeVals = concat boxed ++ [OStoreRef tmp | tmp <- reverse tmpSlots]
      fillArray = [OConstInt (length boxed), OANewArray "java/lang/Object", OStoreRef arraySlot]
        ++ concat
          [ [OLoadRef arraySlot, OConstInt idx, OLoadRef tmp, OAAStore]
          | (idx, tmp) <- zip ([0 ..] :: [Int]) tmpSlots
          ]
  Right (VInt
    , storeVals ++ fillArray
      ++ [ OLoadRef slot, OCheckCast "bridge/rt/Fun", OLoadRef arraySlot
         , OInvokeVirtual "bridge/rt/Fun" "apply" Closure.funApplyDesc
         , OInvokeStatic "bridge/rt/Thunk" "force" Closure.thunkForceDesc
         ]
      ++ unboxOps VInt
    , st3)

-- | Compile an application of a local closure value. Saturated calls
-- reload the captures from the closure object and invoke the static
-- worker; partial applications allocate a @Pap@ node.
cLocalApp :: AstIdent -> LocalFun -> [AstArg] -> CState -> Either String (VType, [Op], CState)
cLocalApp fun local args st
  | length args == lfArity local = do
      (slot, _) <- lookupLocal fun st
      (types, ops, st1) <- cArgs args st
      _ <- if types == lfParams local
        then Right ()
        else refuse ("argument type mismatch calling " ++ identName fun)
      let reload = concat
            [ [OLoadRef slot, OGetField (lfClass local) field (fieldDesc vtype)]
            | (field, vtype) <- lfCaptures local
            ]
      Right (lfRet local
        , reload ++ ops ++ [OInvokeStatic (lfOwner local) (lfWorker local) (lfDesc local)], st1)
  | length args < lfArity local = cPapAlloc fun local args st
  | otherwise = refuse ("over-application of " ++ identName fun)

-- | Allocate anonymous temp slots without binding names.
allocTemps :: [VType] -> CState -> ([Int], CState)
allocTemps types st =
  let (slots, next) = assignSlots (csNextSlot st) types
  in (slots, st {csNextSlot = next})

-- | Allocate a @Pap@ partial-application node over a 'Fun' value and
-- the boxed supplied arguments.
cPapAlloc :: AstIdent -> LocalFun -> [AstArg] -> CState -> Either String (VType, [Op], CState)
cPapAlloc fun _local args st = do
  (slot, _) <- lookupLocal fun st
  (split, st1) <- cArgsSplit args st
  let boxed = map (\(vtype, ops) -> ops ++ boxOps vtype) split
      (tmpSlots, st2) = allocTemps (replicate (length boxed) VRef) st1
      (arraySlot, st3) = freshTemp VRef st2
      storeVals = concat boxed ++ [OStoreRef tmp | tmp <- reverse tmpSlots]
      fillArray = [OConstInt (length boxed), OANewArray "java/lang/Object", OStoreRef arraySlot]
        ++ concat
          [ [OLoadRef arraySlot, OConstInt idx, OLoadRef tmp, OAAStore]
          | (idx, tmp) <- zip ([0 ..] :: [Int]) tmpSlots
          ]
  Right (VRef
    , storeVals ++ fillArray
      ++ [ ONew Closure.papClassName, ODup
         , OLoadRef slot, OLoadRef arraySlot
         , OInvokeSpecial Closure.papClassName "<init>" Closure.papCtorDesc
         ]
    , st3)

-- | Compile a constructor allocation.
cCon :: AstIdent -> [AstArg] -> CState -> Either String (VType, [Op], CState)
cCon con args st = do
  let name = identName con
  info <- case Map.lookup name (csCons st) of
    Just found -> Right found
    Nothing -> refuse ("unknown constructor " ++ name)
  if toInteger (length args) /= ciArity info
    then refuse ("constructor arity mismatch " ++ name)
    else Right ()
  case ciClass info of
    Nothing -> Right (VRef, [ONull], st)
    Just cls -> do
      (split, st1) <- cArgsSplit args st
      let types = map fst split
      _ <- if types == ciFields info
        then Right ()
        else refuse ("constructor field type mismatch " ++ name)
      let fieldWords = sum (map (slotWords . fst) split)
      if fieldWords > Closure.maxJvmMethodParams - 5
        then cConWide cls split st1
        else do
          let desc = "(" ++ concatMap fieldDesc (ciFields info) ++ ")V"
          Right (VRef, [ONew cls, ODup] ++ concatMap snd split
            ++ [OInvokeSpecial cls "<init>" desc], st1)

-- | Over-wide constructor creator: field values spill to temps, one
-- no-arg object is allocated, and every field is back-patched with
-- @putfield@ (no mega-arity @\<init\>@).
cConWide :: String -> [(VType, [Op])] -> CState
         -> Either String (VType, [Op], CState)
cConWide cls split st = do
  let fieldNames = ["f" ++ show idx | idx <- ([0 ..] :: [Int])]
      (tmpSlots, st1) = allocTemps (map fst split) st
      (objSlot, st2) = freshTemp VRef st1
      storeVals = concat
        [ ops ++ [storeTyped tmp vtype]
        | ((vtype, ops), tmp) <- zip split tmpSlots
        ]
      patchFields = concat
        [ [OLoadRef objSlot, loadTyped tmp vtype, OPutField cls field (fieldDesc vtype)]
        | ((vtype, _), tmp, field) <- zip3 split tmpSlots fieldNames
        ]
  Right (VRef
    , storeVals
      ++ [ONew cls, ODup, OInvokeSpecial cls "<init>" "()V", OStoreRef objSlot]
      ++ patchFields
      ++ [OLoadRef objSlot]
    , st2)

-- | Compile a case expression.
cCase :: AstExpr -> AstBinder -> AstAltType -> [AstAlt] -> CState -> Either String (VType, [Op], CState)
cCase scrut binder altType alts st = case altType of
  PrimAlt rep
    | repSpelling rep == "int" -> cIntCase scrut binder alts st
    | otherwise -> refuse "non-Int case discriminant"
  AlgAlt _ -> cAlgCase scrut binder alts st
  _ -> refuse "poly/multi case is outside the runnable subset"

-- | Compile an integer case: lane dispatch over 'Int#' and 'Word#'
-- scrutinees to decision lists and switches.
cIntCase :: AstExpr -> AstBinder -> [AstAlt] -> CState -> Either String (VType, [Op], CState)
cIntCase scrut binder alts st = do
  (scrutType, scrutOps, st1) <- cExpr scrut st
  case scrutType of
    VInt -> do
      (slot, st2) <- allocLocal binder VInt st1
      cIntCaseArms slot scrutOps st2 alts
    VLong -> cLongCase scrutOps st1 binder alts
    _ -> refuse "non-Int integer-case scrutinee"

-- | Integer-case arms over an @Int@ slot: switches for dense literal
-- groups, decision lists otherwise.
cIntCaseArms :: Int -> [Op] -> CState -> [AstAlt] -> Either String (VType, [Op], CState)
cIntCaseArms slot scrutOps st2 alts = do
  let (join, st3) = freshLabel "join" st2
  let storeOps = scrutOps ++ [OStoreInt slot]
  case switchLits alts of
    Just pairs | length pairs >= 4 -> do
      (armType, switchOps, st4) <- cIntSwitch slot join pairs st3
      Right (armType, storeOps ++ switchOps ++ [OLabel join], st4)
    _ -> do
      (armType, armOps, st4) <- cIntAlts slot join alts st3
      Right (armType, storeOps ++ armOps ++ [OLabel join], st4)

-- | Word-case over a @Word#@ slot: decision lists over unsigned
-- literals through @lcmp@.
cLongCase :: [Op] -> CState -> AstBinder -> [AstAlt] -> Either String (VType, [Op], CState)
cLongCase scrutOps st1 binder alts = do
  (slot, st2) <- allocLocal binder VLong st1
  let (join, st3) = freshLabel "join" st2
      storeOps = scrutOps ++ [OStoreLong slot]
  (armType, armOps, st4) <- cLongAlts slot join alts st3
  Right (armType, storeOps ++ armOps ++ [OLabel join], st4)

-- | Compile word-case alternatives.
cLongAlts :: Int -> String -> [AstAlt] -> CState -> Either String (VType, [Op], CState)
cLongAlts _ join [] st = Right (VLong, [OLabel join], st)
cLongAlts slot join (alt : rest) st = case alt of
  AstAlt (LitAlt (NumberLiteral rep text)) [] body
    | rep == "word" || rep == "word64" -> do
        n <- case (reads text :: [(Integer, String)]) of
          [(k, "")] -> Right k
          _ -> refuse ("bad word case literal " ++ text)
        _ <- if n >= 0 && n <= 18446744073709551615 then Right () else refuse "word case literal out of range"
        let (next, st1) = freshLabel "caseNext" st
        (armType, armOps, st2) <- cExpr body st1
        (tailType, tailOps, st3) <- cLongAltsTail slot join rest armType st2
        _ <- if tailType == armType then Right () else refuse "word-case arm type mismatch"
        Right (armType, [OLoadLong slot, OLdcLong n, OLongCmp, OConstInt 0, OIfIcmp KNe next]
          ++ armOps ++ [OGoto join, OLabel next] ++ tailOps, st3)
  AstAlt DefaultAlt [] body
    | null rest -> do
        (armType, armOps, st1) <- cExpr body st
        Right (armType, armOps, st1)
    | otherwise -> refuse "default alternative must come last"
  _ -> refuse "word-case alternative shape"
  where
    cLongAltsTail _ _ [] wantT stT = Right (wantT, [], stT)
    cLongAltsTail slotT joinT (altT : restT) wantT stT = case altT of
      AstAlt (LitAlt (NumberLiteral rep text)) [] body
        | rep == "word" || rep == "word64" -> do
            n <- case (reads text :: [(Integer, String)]) of
              [(k, "")] -> Right k
              _ -> refuse ("bad word case literal " ++ text)
            _ <- if n >= 0 && n <= 18446744073709551615 then Right () else refuse "word case literal out of range"
            let (next, st1) = freshLabel "caseNext" stT
            (armType, armOps, st2) <- cExpr body st1
            _ <- if armType == wantT then Right () else refuse "word-case arm type mismatch"
            (tailType, tailOps, st3) <- cLongAltsTail slotT joinT restT wantT st2
            _ <- if tailType == wantT then Right () else refuse "word-case arm type mismatch"
            Right (wantT, [OLoadLong slotT, OLdcLong n, OLongCmp, OConstInt 0, OIfIcmp KNe next]
              ++ armOps ++ [OGoto joinT, OLabel next] ++ tailOps, st3)
      AstAlt DefaultAlt [] body
        | null restT -> do
            (armType, armOps, st1) <- cExpr body stT
            _ <- if armType == wantT then Right () else refuse "word-case default arm type mismatch"
            Right (wantT, armOps, st1)
        | otherwise -> refuse "default alternative must come last"
      _ -> refuse "word-case alternative shape"

-- | Collect dense integer-case literals for switch lowering: every
-- arm must be an in-range @Int#@ literal with no binders and no
-- duplicates (duplicates keep first-match if-chain semantics).
switchLits :: [AstAlt] -> Maybe [(Integer, AstExpr)]
switchLits alts = do
  pairs <- mapM litOf alts
  let keys = map fst pairs
  _ <- if length (nub keys) == length keys then Just () else Nothing
  _ <- if length pairs >= 1 then Just () else Nothing
  Just pairs
  where
    litOf (AstAlt (LitAlt (NumberLiteral rep text)) [] body)
      | rep == "int" = case (reads text :: [(Integer, String)]) of
          [(n, "")] -> if n >= -2147483648 && n <= 2147483647 then Just (n, body) else Nothing
          _ -> Nothing
    litOf _ = Nothing

-- | Compile an integer case over a switch: dense ranges use
-- @tableswitch@, sparse ones @lookupswitch@.
cIntSwitch :: Int -> String -> [(Integer, AstExpr)] -> CState
           -> Either String (VType, [Op], CState)
cIntSwitch slot join pairs st = do
  let keys = map fst pairs
      low = minimum keys
      high = maximum keys
      (labels, st1) = freshLabels "swC" (length pairs) st
      labelMap = Map.fromList (zip keys labels)
      tableLabels = [Map.findWithDefault join key labelMap | key <- [low .. high]]
      switchOp
        | high - low <= 2 * toInteger (length pairs) =
            OTableSwitch join (fromInteger low) (fromInteger high) tableLabels
        | otherwise = OLookupSwitch join (zip keys labels)
  (firstPair, restPairs) <- case pairs of
    [] -> refuse "empty switch arms"
    (p : ps) -> Right (p, ps)
  (firstType, firstOps, st2) <- cExpr (snd firstPair) st1
  (tailArms, st3) <- cSwitchArms firstType (zip labels (map snd restPairs)) st2
  let armBlocks = concat
        [ [OLabel label] ++ ops ++ [OGoto join]
        | (label, ops) <- zip labels (firstOps : map snd tailArms)
        ]
  Right (firstType, [OLoadInt slot, switchOp] ++ armBlocks, st3)
  where
    cSwitchArms _ [] stT = Right ([], stT)
    cSwitchArms want ((label, body) : rest) stT = do
      (armType, armOps, stT1) <- cExpr body stT
      _ <- if armType == want then Right () else refuse "integer-case arm type mismatch"
      (tailArms, stT2) <- cSwitchArms want rest stT1
      Right ((label, armOps) : tailArms, stT2)

-- | Fresh labels with a shared base.
freshLabels :: String -> Int -> CState -> ([String], CState)
freshLabels _ 0 st = ([], st)
freshLabels base count st =
  let (label, st1) = freshLabel base st
      (rest, st2) = freshLabels base (count - 1) st1
  in (label : rest, st2)

-- | Compile integer-case alternatives. The scrutinee is always an
-- @Int@, but arms share one result type of either lane: an integer
-- scrutinee may return a boxed value (e.g. @case x# of v -> Box v@),
-- so the first arm fixes the result type and the rest must match it.
cIntAlts :: Int -> String -> [AstAlt] -> CState -> Either String (VType, [Op], CState)
cIntAlts _ join [] st = Right (VInt, [OLabel join], st)
cIntAlts slot join (alt : rest) st = case alt of
  AstAlt (LitAlt (NumberLiteral rep text)) [] body
    | rep == "int" -> do
        n <- case (reads text :: [(Integer, String)]) of
          [(k, "")] -> Right k
          _ -> refuse ("bad case literal " ++ text)
        _ <- if n >= -2147483648 && n <= 2147483647 then Right () else refuse "case literal out of Int range"
        let (next, st1) = freshLabel "caseNext" st
        (armType, armOps, st2) <- cExpr body st1
        (tailType, tailOps, st3) <- cIntAltsTail slot join rest armType st2
        _ <- if tailType == armType then Right () else refuse "integer-case arm type mismatch"
        Right (armType, [OLoadInt slot, OConstInt (fromInteger n), OIfIcmp KNe next]
          ++ armOps ++ [OGoto join, OLabel next] ++ tailOps, st3)
  AstAlt DefaultAlt [] body
    | null rest -> do
        (armType, armOps, st1) <- cExpr body st
        Right (armType, armOps, st1)
    | otherwise -> refuse "default alternative must come last"
  _ -> refuse "integer-case alternative shape"
  where
    -- Tail alternatives after a literal arm (no leading join label).
    cIntAltsTail _ _ [] wantT stT = Right (wantT, [], stT)
    cIntAltsTail slotT joinT (altT : restT) wantT stT = case altT of
      AstAlt (LitAlt (NumberLiteral rep text)) [] body
        | rep == "int" -> do
            n <- case (reads text :: [(Integer, String)]) of
              [(k, "")] -> Right k
              _ -> refuse ("bad case literal " ++ text)
            let (next, st1) = freshLabel "caseNext" stT
            (armType, armOps, st2) <- cExpr body st1
            _ <- if armType == wantT then Right () else refuse "integer-case arm type mismatch"
            (tailType, tailOps, st3) <- cIntAltsTail slotT joinT restT wantT st2
            _ <- if tailType == wantT then Right () else refuse "integer-case arm type mismatch"
            Right (wantT, [OLoadInt slotT, OConstInt (fromInteger n), OIfIcmp KNe next]
              ++ armOps ++ [OGoto joinT, OLabel next] ++ tailOps, st3)
      AstAlt DefaultAlt [] body
        | null restT -> do
            (armType, armOps, st1) <- cExpr body stT
            _ <- if armType == wantT then Right () else refuse "integer-case default arm type mismatch"
            Right (wantT, armOps, st1)
        | otherwise -> refuse "default alternative must come last"
      _ -> refuse "integer-case alternative shape"

-- | Compile a constructor case: @instanceof@ dispatch over 'DataAlt'.
cAlgCase :: AstExpr -> AstBinder -> [AstAlt] -> CState -> Either String (VType, [Op], CState)
cAlgCase scrut binder alts st = do
  (scrutType, scrutOps, st1) <- cExpr scrut st
  _ <- if scrutType == VRef then Right () else refuse "non-reference constructor-case scrutinee"
  (slot, st2) <- allocLocal binder VRef st1
  let (join, st3) = freshLabel "join" st2
  (armType, armOps, st4) <- cAlgAlts slot join alts st3
  Right (armType, scrutOps ++ [OStoreRef slot] ++ armOps ++ [OLabel join], st4)

-- | Compile constructor-case alternatives.
cAlgAlts :: Int -> String -> [AstAlt] -> CState -> Either String (VType, [Op], CState)
cAlgAlts _ join [] st = Right (VRef, [OLabel join], st)
cAlgAlts slot join (alt : rest) st = case alt of
  AstAlt (DataAlt con) binds body -> do
    let name = identName con
    info <- case Map.lookup name (csCons st) of
      Just found -> Right found
      Nothing -> refuse ("unknown constructor " ++ name)
    if length binds /= length (ciFields info)
      then refuse ("field binder count mismatch " ++ name)
      else Right ()
    if null rest
      then do
        let castOps = case ciClass info of
              Nothing -> []
              Just cls -> [OLoadRef slot, OCheckCast cls]
        (st2, extractOps) <- cExtractFields slot info binds st
        (armType, armOps, st3) <- cExpr body st2
        Right (armType, castOps ++ extractOps ++ armOps, st3)
      else do
        let (next, st1) = freshLabel "conNext" st
            checkOps = case ciClass info of
              Nothing -> [OLoadRef slot, OIfNonNull next]
              Just cls -> [OLoadRef slot, OInstanceOf cls, OIfEq next, OLoadRef slot, OCheckCast cls]
        (st2, extractOps) <- cExtractFields slot info binds st1
        (armType, armOps, st3) <- cExpr body st2
        (tailType, tailOps, st4) <- cAlgAltsTail slot join rest armType st3
        _ <- if tailType == armType then Right () else refuse "constructor-case arm type mismatch"
        Right (armType, checkOps ++ extractOps ++ armOps ++ [OGoto join, OLabel next] ++ tailOps, st4)
  AstAlt DefaultAlt [] body
    | null rest -> do
        (armType, armOps, st1) <- cExpr body st
        Right (armType, armOps, st1)
    | otherwise -> refuse "default alternative must come last"
  _ -> refuse "constructor-case alternative shape"
  where
    -- Remaining alternatives share the first arm's result type.
    cAlgAltsTail _ _ [] wantT stT = Right (wantT, [], stT)
    cAlgAltsTail slotT joinT (altT : restT) wantT stT = case altT of
      AstAlt (DataAlt con) binds body -> do
        let name = identName con
        info <- case Map.lookup name (csCons stT) of
          Just found -> Right found
          Nothing -> refuse ("unknown constructor " ++ name)
        if null restT
          then do
            let castOps = case ciClass info of
                  Nothing -> []
                  Just cls -> [OLoadRef slotT, OCheckCast cls]
            (st2, extractOps) <- cExtractFields slotT info binds stT
            (armType, armOps, st3) <- cExpr body st2
            _ <- if armType == wantT then Right () else refuse "constructor-case arm type mismatch"
            Right (wantT, castOps ++ extractOps ++ armOps, st3)
          else do
            let (next, st1) = freshLabel "conNext" stT
                checkOps = case ciClass info of
                  Nothing -> [OLoadRef slotT, OIfNonNull next]
                  Just cls -> [OLoadRef slotT, OInstanceOf cls, OIfEq next, OLoadRef slotT, OCheckCast cls]
            (st2, extractOps) <- cExtractFields slotT info binds st1
            (armType, armOps, st3) <- cExpr body st2
            _ <- if armType == wantT then Right () else refuse "constructor-case arm type mismatch"
            (tailType, tailOps, st4) <- cAlgAltsTail slotT joinT restT wantT st3
            _ <- if tailType == wantT then Right () else refuse "constructor-case arm type mismatch"
            Right (wantT, checkOps ++ extractOps ++ armOps ++ [OGoto joinT, OLabel next] ++ tailOps, st4)
      AstAlt DefaultAlt [] body
        | null restT -> do
            (armType, armOps, st1) <- cExpr body stT
            _ <- if armType == wantT then Right () else refuse "constructor-case arm type mismatch"
            Right (wantT, armOps, st1)
        | otherwise -> refuse "default alternative must come last"
      _ -> refuse "constructor-case alternative shape"

-- | Compile a let group: non-recursive groups keep the strict
-- scalar-kernel behaviour (nullary closures evaluated once into a
-- fresh local); recursive groups tie the knot with pre-allocated
-- slots, placeholder objects, and back-patching.
cLet :: Bool -> [AstBind] -> AstExpr -> CState -> Either String (VType, [Op], CState)
cLet rec binds body st
  | rec = cLetRec binds body st
  | otherwise = cLetStrict binds body st

-- | Compile a strict let group: every binding is a nullary closure or
-- thunk evaluated once into a fresh local.
cLetStrict :: [AstBind] -> AstExpr -> CState -> Either String (VType, [Op], CState)
cLetStrict [] body st = cExpr body st
cLetStrict (AstBind binder rhs : rest) body st = case rhs of
  AstClosure _ _ _ args value _ _ -> do
    if not (null args)
      then refuse ("local function with parameters " ++ identName (binderIdent binder))
      else Right ()
    cLetValue binder value rest body st
  AstConRhs _ con args _ ->
    cLetValue binder (AstCon con args []) rest body st

-- | Declared value type of one binding.
bindWantType :: AstBind -> VType
bindWantType (AstBind binder _) = repType (headOrLifted (binderReps binder))
  where
    headOrLifted [] = AstRep "lifted"
    headOrLifted (rep : _) = rep

-- | The binder of one binding.
bindBinder :: AstBind -> AstBinder
bindBinder (AstBind binder _) = binder

-- | Recursive-group bind descriptor: placeholders first, bodies after.
data RecBind
  = RecFun AstBinder [(AstIdent, VType)] String String String [(AstBinder, VType)] AstExpr VType Int
  | RecThunk AstBinder [(AstIdent, VType)] String Int VType AstExpr
  | RecCon AstBinder String [AstArg] Int
  | RecNull AstBinder Int
  deriving (Show)

-- | Compile a recursive let group with knot-tying: pre-allocate every
-- slot, publish placeholder 'Fun'\/'Thunk'\/data objects (so
-- self and mutual recursion resolve), compile bodies against the full
-- scope, back-patch captures and fields, then compile the body.
cLetRec :: [AstBind] -> AstExpr -> CState -> Either String (VType, [Op], CState)
cLetRec [] body st = cExpr body st
cLetRec binds body st = do
  let wants = map bindWantType binds
      keys = map (binderKey . bindBinder) binds
      binders = map bindBinder binds
      (slots, st1) = allocTemps wants st
      stPre = foldr markState
        (st1 { csLocals = Map.union (Map.fromList (zip keys (zip slots wants))) (csLocals st1) })
        binders
  (phaseAOps, recs, stA) <- recPhaseA (zip binds (zip slots wants)) stPre
  (phaseBOps, stB) <- recPhaseB recs stA
  (bodyType, bodyOps, stC) <- cExpr body stB
  Right (bodyType, phaseAOps ++ phaseBOps ++ bodyOps, stC)

-- | Phase A: publish one placeholder object per binding and register
-- local closures for direct recursive calls.
recPhaseA :: [(AstBind, (Int, VType))] -> CState
          -> Either String ([Op], [RecBind], CState)
recPhaseA [] st = Right ([], [], st)
recPhaseA ((AstBind binder rhs, (slot, want)) : rest) st = case rhs of
  AstClosure update _ frees args closureBody typeReps _ -> do
    captures <- captureTypes frees st
    let base = identName (binderIdent binder)
        uniq = csNextLabel st
        stU = st { csNextLabel = uniq + 1 }
    case Closure.classifyClosure (length args) update of
      Closure.FunClosure -> do
        let paramTypes = map (repType . headOrLifted . binderReps) args
            ret = case typeReps of
              Just [rep] -> repType rep
              _ -> want
            desc = "(" ++ concatMap (fieldDesc . snd) captures
              ++ concatMap fieldDesc paramTypes ++ ")" ++ vtypeDesc ret
            worker = Closure.workerMethodName base uniq
            funCls = Closure.funClassFor (csClass stU) base (Just uniq)
            local = LocalFun worker (csClass stU) funCls
              (zip (Closure.closureFieldNames (length captures)) (map snd captures))
              (length args) paramTypes ret desc
            stReg = stU { csLocalFuns = Map.insert (binderKey binder) local (csLocalFuns stU) }
            ctorDesc = "(" ++ concatMap (fieldDesc . snd) captures ++ ")V"
            placeholder = [ONew funCls, ODup]
              ++ concatMap (zeroOps . snd) captures
              ++ [OInvokeSpecial funCls "<init>" ctorDesc, storeTyped slot VRef]
        (tailOps, tailRecs, stTail) <- recPhaseA rest stReg
        Right (placeholder ++ tailOps
          , RecFun binder captures worker funCls desc (zip args paramTypes) closureBody ret slot : tailRecs
          , stTail)
      Closure.ThunkClosure -> do
        let thunkCls = Closure.thunkClassFor (csClass stU) base (Just uniq)
            key = binderKey binder
            stReg = stU { csLazyThunks = Map.insert key want (csLazyThunks stU) }
            ctorDesc = "(" ++ concatMap (fieldDesc . snd) captures ++ ")V"
            placeholder = [ONew thunkCls, ODup]
              ++ concatMap (zeroOps . snd) captures
              ++ [OInvokeSpecial thunkCls "<init>" ctorDesc, storeTyped slot VRef]
        (tailOps, tailRecs, stTail) <- recPhaseA rest stReg
        Right (placeholder ++ tailOps
          , RecThunk binder captures thunkCls slot want closureBody : tailRecs
          , stTail)
  AstConRhs _ con args _ -> do
    let name = identName con
    info <- case Map.lookup name (csCons st) of
      Just found -> Right found
      Nothing -> refuse ("unknown constructor " ++ name)
    _ <- if toInteger (length args) /= ciArity info
      then refuse ("constructor arity mismatch " ++ name)
      else Right ()
    case ciClass info of
      Nothing -> do
        (tailOps, tailRecs, stTail) <- recPhaseA rest st
        Right ([ONull, storeTyped slot VRef] ++ tailOps
          , RecNull binder slot : tailRecs, stTail)
      Just cls -> do
        (tailOps, tailRecs, stTail) <- recPhaseA rest st
        Right ([ONew cls, ODup
          , OInvokeSpecial cls "<init>" "()V", storeTyped slot VRef] ++ tailOps
          , RecCon binder cls args slot : tailRecs, stTail)
  where
    headOrLifted [] = AstRep "lifted"
    headOrLifted (rep : _) = rep

-- | Capture types from the enclosing (plus placeholder) scope.
captureTypes :: [AstIdent] -> CState -> Either String [(AstIdent, VType)]
captureTypes frees st = mapM captureType frees
  where
    captureType ident = do
      (_, vtype) <- lookupLocal ident st
      Right (ident, vtype)

-- | Phase B: compile worker and thunk bodies, back-patch captures and
-- constructor fields.
recPhaseB :: [RecBind] -> CState -> Either String ([Op], CState)
recPhaseB [] st = Right ([], st)
recPhaseB (rec : rest) st = do
  (ops, st1) <- recPhaseBind rec st
  (tailOps, st2) <- recPhaseB rest st1
  Right (ops ++ tailOps, st2)

-- | Compile one recursive binding body and its back-patch stores.
recPhaseBind :: RecBind -> CState -> Either String ([Op], CState)
recPhaseBind rec st = case rec of
  RecFun _ captures worker funCls desc params closureBody ret slot -> do
    let h0 = length (csHandlers st)
    (bodyOps, retType, innerMaxLocals, st1) <- compileClosureBody 0 captures params closureBody st
    bodyOpsCoerced <-
      if retType == ret
        then Right bodyOps
        else if ret == VRef
          then Right (bodyOps ++ boxOps retType)
          else refuse "recursive function result mismatch"
    let (newHandlers, st2) = takeNewHandlers h0 st1
        method = buildWorker worker captures params innerMaxLocals bodyOpsCoerced ret newHandlers
        st3 = st2 { csExtraMethods = csExtraMethods st2 ++ [method] }
    (funCls2, funBytes) <- emitFunClass funCls (csClass st) captures worker desc ret
    let st4 = st3 { csExtraClasses = csExtraClasses st3 ++ [(funCls2, funBytes)] }
    (patchOps, st5) <- recPatch slot funCls captures st4
    Right (patchOps, st5)
  RecThunk _ captures thunkCls slot want thunkBody -> do
    let h0 = length (csHandlers st)
    (bodyOps, retType, innerMaxLocals, st1) <- compileClosureBody 1 captures [] thunkBody st
    bodyOpsCoerced <-
      if retType == want
        then Right bodyOps
        else if want == VRef
          then Right (bodyOps ++ boxOps retType)
          else refuse "recursive thunk result mismatch"
    let (newHandlers, st2) = takeNewHandlers h0 st1
    (thunkCls2, thunkBytes) <- emitThunkClass thunkCls captures innerMaxLocals bodyOpsCoerced want newHandlers
    let st3 = st2 { csExtraClasses = csExtraClasses st2 ++ [(thunkCls2, thunkBytes)] }
    (patchOps, st4) <- recPatch slot thunkCls captures st3
    Right (patchOps, st4)
  RecCon _ cls args slot -> do
    (split, st1) <- cArgsSplit args st
    (patchTemps, st2) <- recConPatch slot cls split st1
    Right (patchTemps, st2)
  RecNull _ _ -> Right ([], st)

-- | Snapshot the handlers a body compiled, attaching them to its own
-- method while restoring the enclosing accumulator.
takeNewHandlers :: Int -> CState -> ([ExHandler], CState)
takeNewHandlers before after =
  (drop before (csHandlers after)
  , after { csHandlers = take before (csHandlers after) })

-- | Build a static worker method from compiled closure-body ops.
buildWorker :: String -> [(AstIdent, VType)] -> [(AstBinder, VType)] -> Int -> [Op] -> VType
            -> [ExHandler] -> AsmMethod
buildWorker worker captures params bodyMaxLocals bodyOps ret handlers =
  let capTypes = map snd captures
      parTypes = map snd params
      desc = "(" ++ concatMap fieldDesc (capTypes ++ parTypes) ++ ")" ++ vtypeDesc ret
      (_, paramLocals) = assignSlots 0 (capTypes ++ parTypes)
      endOp = case ret of
        VInt -> OIReturn
        VLong -> OLReturn
        VDouble -> ODReturn
        VRef -> OAReturn
  in AsmMethod worker desc 0x0009 (max paramLocals bodyMaxLocals) (capTypes ++ parTypes)
      (bodyOps ++ [endOp]) handlers

-- | Back-patch capture fields of one placeholder object.
recPatch :: Int -> String -> [(AstIdent, VType)] -> CState -> Either String ([Op], CState)
recPatch slot cls captures st = do
  loads <- rawLoads captures st
  let fieldNames = Closure.closureFieldNames (length captures)
      ops = concat
        [ [OLoadRef slot] ++ loadOps ++ [OPutField cls field (fieldDesc vtype)]
        | ((vtype, loadOps), field) <- zip loads fieldNames
        ]
  Right (ops, st)

-- | Load capture references without forcing lazy thunks.
rawLoads :: [(AstIdent, VType)] -> CState -> Either String [(VType, [Op])]
rawLoads [] _ = Right []
rawLoads ((ident, _) : rest) st = do
  (slot, vtype) <- lookupLocal ident st
  tailLoads <- rawLoads rest st
  Right ((vtype, [loadTyped slot vtype]) : tailLoads)

-- | Back-patch constructor fields of a pre-allocated object.
recConPatch :: Int -> String -> [(VType, [Op])] -> CState -> Either String ([Op], CState)
recConPatch objSlot cls split st = do
  let fieldNames = ["f" ++ show idx | idx <- ([0 ..] :: [Int])]
      (tmpSlots, st1) = allocTemps (map fst split) st
      storeVals = concat
        [ ops ++ [storeTyped tmp vtype]
        | ((vtype, ops), tmp) <- zip split tmpSlots
        ]
      patchFields = concat
        [ [OLoadRef objSlot, loadTyped tmp vtype, OPutField cls field (fieldDesc vtype)]
        | ((vtype, _), tmp, field) <- zip3 split tmpSlots fieldNames
        ]
  Right (storeVals ++ patchFields, st1)

-- | Bind one evaluated value to a fresh local.
cLetValue :: AstBinder -> AstExpr -> [AstBind] -> AstExpr -> CState -> Either String (VType, [Op], CState)
cLetValue binder value rest body st = do
  (valType, valOps, st1) <- cExpr value st
  let want = repType (headOrLifted (binderReps binder))
  _ <- if valType == want then Right () else refuse "let binding type mismatch"
  (slot, st2) <- allocLocal binder want st1
  let storeOp = storeTyped slot want
  (bodyType, bodyOps, st3) <- cLetStrict rest body st2
  Right (bodyType, valOps ++ [storeOp] ++ bodyOps, st3)
  where
    headOrLifted [] = AstRep "lifted"
    headOrLifted (rep : _) = rep

-- | Project constructor fields into fresh locals. The scrutinee object
-- reference is on the stack once per field; the final reference is
-- popped.
cExtractFields
  :: Int -> ConInfo -> [AstBinder] -> CState -> Either String (CState, [Op])
cExtractFields _ info [] st = case ciClass info of
  Nothing -> Right (st, [])
  Just _ -> Right (st, [OPop])
cExtractFields slot info (binder : rest) st = do
  cls <- case ciClass info of
    Just name -> Right name
    Nothing -> refuse "nullary constructor with field binders"
  let idx = length (ciFields info) - length rest - 1
  fieldType <- if idx >= 0 && idx < length (ciFields info)
    then Right (ciFields info !! idx)
    else refuse "field binder overflow"
  (fieldSlot, st1) <- allocLocal binder fieldType st
  let fieldName = "f" ++ show idx
      storeOp = storeTyped fieldSlot fieldType
  (st2, tailOps) <- cExtractFields slot info rest st1
  Right (st2, [ODup, OGetField cls fieldName (fieldDesc fieldType), storeOp] ++ tailOps)
